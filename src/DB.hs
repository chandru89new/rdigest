{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | All the SQL. The rest of the app only sees it through 'MonadFeeds'.
module DB (withStore) where

import AppM
import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Exception (bracket, bracket_)
import Control.Monad (forM_, unless)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSChar
import Data.Either (partitionEithers)
import Data.FileEmbed (embedDir)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Pool (defaultPoolConfig, destroyAllResources, newPool, withResource)
import Data.String (fromString)
import Data.Time (Day)
import Database.SQLite.Simple
import Effects
import Types
import Utils (trim)

instance MonadFeeds AppM where
  -- Migrations rebuild tables that reference each other, and old data may not
  -- satisfy the foreign keys, so they are not enforced here.
  runMigrations = withConn $ \conn ->
    bracket_
      (execute_' conn "PRAGMA foreign_keys = OFF;")
      (execute_' conn "PRAGMA foreign_keys = ON;")
      (applyMigrations conn)

  findFeedId feedUrl = withConn $ \conn ->
    firstColumn <$> query' conn "SELECT id FROM feeds WHERE url = ?;" (Only feedUrl)

  getFeed feedId = withConn $ \conn ->
    listToMaybe <$> query' conn "SELECT id, title, url, website_url FROM feeds WHERE id = ?;" (Only feedId)

  allFeeds = withConn $ \conn ->
    query_' conn "SELECT id, title, url, website_url FROM feeds ORDER BY id ASC;"

  listFeeds (PageParams limit offset) = withConn $ \conn ->
    query' conn "SELECT id, title, url, website_url FROM feeds ORDER BY id DESC LIMIT ? OFFSET ?;" (limit, offset)

  countFeeds = withConn $ \conn ->
    fromMaybe 0 . firstColumn <$> query_' conn "SELECT COUNT(id) FROM feeds;"

  createFeed feedUrl feedName website = withConn $ \conn -> do
    execute' conn "INSERT INTO feeds (title, url, website_url) VALUES (?, ?, ?);" (feedName, feedUrl, website)
    fromIntegral <$> lastInsertRowId conn

  setFeedInfo feedUrl feedName website = withConn $ \conn ->
    execute' conn "UPDATE feeds SET title = ?, website_url = ? WHERE url = ?;" (feedName, website, feedUrl)

  deleteFeed feedUrl = withConn $ \conn ->
    execute' conn "DELETE FROM feeds WHERE url = ?;" (Only feedUrl)

  saveItems feedId items = do
    lock <- asks writeLock
    pool <- asks connPool
    liftIO $ withMVar lock $ \_ -> withResource pool $ \conn -> do
      (errors, inserted) <- partitionEithers <$> mapM (try' . insertItem conn) items
      pure $ SaveResult (length (filter id inserted)) errors
   where
    insertItem conn (FeedItem itemTitle itemLink itemDate) = do
      existing <- query' conn "SELECT 1 FROM feed_items WHERE link = ?;" (Only itemLink) :: IO [Only Int]
      if null existing
        then do
          execute' conn "INSERT INTO feed_items (title, link, updated, feed_id) VALUES (?, ?, ?, ?);" (itemTitle, itemLink, itemDate, feedId)
          pure True
        else pure False

  listLinks (PageParams limit offset) maybeFeedId = withConn $ \conn -> case maybeFeedId of
    Nothing -> query' conn "SELECT link, title, updated, seen_status FROM feed_items ORDER BY updated DESC LIMIT ? OFFSET ?;" (limit, offset)
    Just feedId -> query' conn "SELECT link, title, updated, seen_status FROM feed_items WHERE feed_id = ? ORDER BY updated DESC LIMIT ? OFFSET ?;" (feedId, limit, offset)

  markSeen links = withConn $ \conn ->
    withTransaction conn $
      executeMany' conn "UPDATE feed_items SET seen_status = 1 WHERE link = ?;" (map Only links)

  digestCounts (PageParams limit offset) = withConn $ \conn ->
    query' conn "SELECT date(updated) AS updated, COUNT(title) AS total FROM feed_items GROUP BY updated ORDER BY updated DESC LIMIT ? OFFSET ?;" (limit, offset)

  countDigests = withConn $ \conn ->
    fromMaybe 0 . firstColumn <$> query_' conn "SELECT COUNT(DISTINCT updated) FROM feed_items;"

  digestRows (PageParams limit offset) = withConn $ \conn ->
    map toDigestRow
      <$> query' conn (selectDigestRows <> "WHERE fi.updated IN (SELECT DISTINCT updated FROM feed_items ORDER BY updated DESC LIMIT ? OFFSET ?) ORDER BY fi.updated DESC;") (limit, offset)

  digestRowsOn maybeDate = withConn $ \conn ->
    map toDigestRow <$> case maybeDate of
      Just date -> query' conn (selectDigestRows <> "WHERE fi.updated = ?;") (Only date)
      Nothing -> query_' conn (selectDigestRows <> "WHERE fi.updated IN (SELECT DISTINCT updated FROM feed_items ORDER BY updated DESC LIMIT 1);")

-- CONNECTIONS

-- | Open the database in the given folder, and close it when the action is done.
withStore :: FilePath -> (Config -> IO a) -> IO a
withStore folder action = do
  lock <- newMVar ()
  bracket
    (newPool $ defaultPoolConfig (openConn (folder ++ "/rdigest.db")) close 60.0 10)
    destroyAllResources
    (\pool -> action Config{connPool = pool, writeLock = lock})

-- | Foreign keys and the busy timeout are settings of a connection, not of the
-- database, so every connection has to set them.
openConn :: FilePath -> IO Connection
openConn path = do
  conn <- open path
  execute_' conn "PRAGMA foreign_keys = ON;"
  execute_' conn "PRAGMA busy_timeout = 10000;"
  execute_' conn "PRAGMA journal_mode = WAL;"
  pure conn

withConn :: (Connection -> IO a) -> AppM a
withConn action = do
  pool <- asks connPool
  liftIO $ withResource pool action

-- ROWS

type DigestRow = (Day, String, Maybe String, Int, Maybe String, String, Int)

selectDigestRows :: Query
selectDigestRows = "SELECT fi.updated, fi.link, fi.title, fi.feed_id, f.title, f.url, fi.seen_status FROM feed_items fi JOIN feeds f ON fi.feed_id = f.id "

toDigestRow :: DigestRow -> (Day, DigestLink)
toDigestRow (day, itemLink, itemTitle, feedId, feedName, feedUrl, seen) =
  (day, DigestLink itemLink itemTitle feedId feedName feedUrl seen)

firstColumn :: [Only a] -> Maybe a
firstColumn = fmap fromOnly . listToMaybe

-- QUERIES THAT FAIL WITH A DatabaseError

query' :: (ToRow a, FromRow r) => Connection -> Query -> a -> IO [r]
query' conn q = failWith DatabaseError . query conn q

query_' :: (FromRow r) => Connection -> Query -> IO [r]
query_' conn = failWith DatabaseError . query_ conn

execute' :: (ToRow a) => Connection -> Query -> a -> IO ()
execute' conn q = failWith DatabaseError . execute conn q

executeMany' :: (ToRow a) => Connection -> Query -> [a] -> IO ()
executeMany' conn q = failWith DatabaseError . executeMany conn q

execute_' :: Connection -> Query -> IO ()
execute_' conn = failWith DatabaseError . execute_ conn

-- MIGRATIONS

migrations :: [(FilePath, BS.ByteString)]
migrations = $(embedDir "migrations")

applyMigrations :: Connection -> IO ()
applyMigrations conn = do
  applied <- appliedMigrations
  forM_ (filter ((`notElem` applied) . fst) migrations) $ \(file, sql) ->
    withTransaction conn $ do
      -- this is just in case someone has already got the updated rdigest.
      alreadyHasTitle <- feedsTableHasTitle
      unless (file == "002_update_columns.sql" && alreadyHasTitle) $
        mapM_ (execute_' conn . fromString) (statements sql)
      execute' conn "INSERT INTO migrations (id) VALUES (?);" (Only file)
 where
  statements = filter (not . null . trim) . map BSChar.unpack . BSChar.split ';'

  -- The table does not exist yet on a new database.
  appliedMigrations = either (const []) (map fromOnly) <$> try' (query_' conn "SELECT id FROM migrations;")

  feedsTableHasTitle = do
    res <- query_' conn "SELECT COUNT(*) FROM pragma_table_info('feeds') WHERE name = 'title';" :: IO [Only Int]
    pure $ any ((> 0) . fromOnly) res

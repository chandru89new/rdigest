{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | What the app does with feeds, posts and digests.
module Feeds where

import Control.DeepSeq (deepseq)
import Control.Monad (forM, forM_, unless, when)
import Control.Monad.Except (catchError, throwError)
import Data.ByteString.Lazy (ByteString)
import qualified Data.Map as Map
import Data.Maybe (catMaybes, fromMaybe, isNothing)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8)
import Data.Time (Day, defaultTimeLocale, formatTime)
import Effects
import Text.HTML.TagSoup (fromAttrib, parseTags)
import Types
import Utils

-- ADDING AND REMOVING

insertFeed :: (App m) => URL -> m (Int, URL)
insertFeed feedUrl = do
  existing <- findFeedId feedUrl
  case existing of
    Just _ -> throwError $ GeneralError "This feed already exists in your list."
    Nothing -> do
      contents <- fetch feedUrl
      let (feedName, website) = getTitleAndWebsiteLink feedUrl contents
      feedId <- createFeed feedUrl feedName website
      pure (feedId, feedUrl)

removeFeed :: (App m) => URL -> m ()
removeFeed feedUrl = do
  existing <- findFeedId feedUrl
  when (isNothing existing) $
    throwError $
      DatabaseError "A feed with that url does not exist. Maybe it's already removed?"
  deleteFeed feedUrl

-- | Add every feed in an OPML document that is not in the list yet. Returns the
-- ones that could be added.
importFeeds :: (App m) => String -> m [(Int, URL)]
importFeeds opml = do
  existing <- map lfrUrl <$> allFeeds
  let new = filter (`notElem` existing) $ catMaybes $ extractXmlUrlsFromOpmlString opml
  fmap catMaybes $ forM new $ \feedUrl -> do
    say $ "Importing " <> feedUrl
    let importOne = do
          feed <- insertFeed feedUrl
          say $ "Imported " <> feedUrl <> "."
          pure $ Just feed
    importOne `catchError` \e -> Nothing <$ say (show e)

-- | All feeds as an OPML document, newest first.
exportOpml :: (App m) => m ByteString
exportOpml = generatelOpmlFile . map (\ListFeedsResponse{..} -> (lfrUrl, lfrTitle)) . reverse <$> allFeeds

-- UPDATING

-- | Fetch a feed and save its new posts.
processFeed :: (App m) => (Int, URL) -> m ()
processFeed (feedId, feedUrl) = do
  say $ "Processing: " ++ feedUrl
  feed <- getFeed feedId
  when (isNothing feed) $
    throwError $
      DatabaseError "You have to first add this feed to your database. Try `rdigest add <url>`."
  contents <- fetch feedUrl
  let items = fromMaybe [] $ extractFeedItems contents
  -- Fully evaluate the parsed items here so the tagsoup parse tree (which is
  -- ~100x the size of the raw feed) can be collected before we wait for our turn
  -- to save and start the slow database inserts.
  items `deepseq` when (null items) (say $ "I couldn't find anything on: " ++ feedUrl ++ ".")
  SaveResult{..} <- saveItems feedId items
  mapM_ (say . show) failures
  unless (null items) $ do
    say $ "Finished processing " ++ feedUrl ++ "."
    say $ "Discovered: " ++ show (length items) ++ " posts."
    say $ "Added: " ++ show added ++ " posts (duplicates are ignored)."
  say "-----"

-- | Process feeds in parallel. A feed that fails does not stop the others.
processFeeds :: (App m) => [(Int, URL)] -> m ()
processFeeds feeds =
  forEachConcurrently 5 feeds $ \feed ->
    processFeed feed `catchError` showAppError

updateAllFeeds :: (App m) => m ()
updateAllFeeds = do
  feeds <- allFeeds
  processFeeds $ map (\ListFeedsResponse{..} -> (lfrId, lfrUrl)) feeds

updateFeed :: (App m) => URL -> m ()
updateFeed feedUrl = do
  existing <- findFeedId feedUrl
  case existing of
    Nothing -> throwError $ DatabaseError "I couldn't find that feed. Maybe you haven't added it yet?"
    Just feedId -> processFeed (feedId, feedUrl)

-- | One round of the server's scheduled refresh.
autoRefresh :: (App m) => m ()
autoRefresh = do
  say "Starting auto-refresh..."
  refresh `catchError` showAppError
 where
  refresh = do
    updateAllFeeds
    time <- localNow
    say $ "Auto-refresh complete at: " <> formatTime defaultTimeLocale "%H:%M:%S %p" time

-- | Fill in the title and website of feeds that were added before we stored them.
updateWebUrls :: (App m) => m ()
updateWebUrls = do
  feeds <- allFeeds `catchError` const (pure [])
  let incomplete = [lfrUrl | ListFeedsResponse{..} <- feeds, isNothing lfrTitle || isNothing lfrWebUrl]
  forM_ incomplete $ \feedUrl -> do
    say $ "Updating title and website_url for: " ++ feedUrl
    contents <- fetch feedUrl
    let (feedName, website) = getTitleAndWebsiteLink feedUrl contents
    (setFeedInfo feedUrl feedName website >> say "Done.") `catchError` showAppError

-- DIGESTS

-- | A page of digests, latest first.
getDigestsFull :: (App m) => PageParams -> m [Digest]
getDigestsFull pageParams = groupDigests <$> digestRows pageParams

groupDigests :: [(Day, DigestLink)] -> [Digest]
groupDigests rows =
  map (uncurry Digest) $ Map.toDescList $ Map.fromListWith (++) [(day, [digestLink]) | (day, digestLink) <- rows]

-- | The digest for the given date, or the latest one.
getDigestForDate :: (App m) => Maybe String -> m (Maybe Digest)
getDigestForDate date = do
  rows <- digestRowsOn date
  pure $ case rows of
    [] -> Nothing
    ((day, _) : _) -> Just $ Digest day (map snd rows)

groupByFeed :: [DigestLink] -> [((String, URL), [(Maybe String, String)])]
groupByFeed digestLinks' =
  Map.toList $ Map.fromListWith (++) [((fromMaybe dfeedUrl dfeedTitle, dfeedUrl), [(dtitle, dlink)]) | DigestLink{..} <- digestLinks']

-- FINDING FEEDS

getFeedUrlFromWebsite :: (MonadHttp m, MonadConsole m) => URL -> m (Maybe URL)
getFeedUrlFromWebsite website = do
  say $ "Getting contents of: " <> website
  contents <- decodeUtf8 <$> fetch website
  pure $ case extractRssLinkTag $ parseTags contents of
    tag : _ -> Just $ T.unpack $ fromAttrib "href" tag
    _ -> Nothing

getYtRssFeeds :: (MonadHttp m, MonadConsole m) => [URL] -> m [URL]
getYtRssFeeds urls = catMaybes <$> mapM getFeedUrlFromWebsite urls

-- ERRORS

showAppError :: (MonadConsole m) => AppError -> m ()
showAppError = say . renderAppError

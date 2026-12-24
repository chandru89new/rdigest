{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}

-- | Everything the app can do to the outside world.
--
-- Only primitive operations belong here. Anything with a decision worth testing
-- is written once, against 'App', in "Feeds", "Commands" or "Api".
--
-- The real instances are in "AppM" and "DB". The pure ones are in test/TestM.hs.
module Effects where

import Control.Monad.Except (MonadError)
import Data.ByteString (ByteString)
import Data.Time (Day, LocalTime)
import Types

type App m =
  ( MonadFeeds m
  , MonadHttp m
  , MonadConsole m
  , MonadSystem m
  , MonadConcurrent m
  , MonadError AppError m
  )

-- | Storage. Two calls may use different connections, so work that must happen
-- together has to be a single method.
class (Monad m) => MonadFeeds m where
  runMigrations :: m ()

  findFeedId :: URL -> m (Maybe Int)
  getFeed :: Int -> m (Maybe ListFeedsResponse)

  -- | Oldest first.
  allFeeds :: m [ListFeedsResponse]

  -- | Newest first.
  listFeeds :: PageParams -> m [ListFeedsResponse]

  countFeeds :: m Int

  -- | URL, title, website. Returns the id of the new feed.
  createFeed :: URL -> String -> String -> m Int

  -- | URL, title, website.
  setFeedInfo :: URL -> String -> String -> m ()

  -- | Also deletes the posts of the feed.
  deleteFeed :: URL -> m ()

  -- | Skips posts whose link is already saved. A post that cannot be saved does
  -- not stop the others.
  saveItems :: Int -> [FeedItem] -> m SaveResult

  -- | Latest first, optionally for a single feed.
  listLinks :: PageParams -> Maybe Int -> m [FeedLinksResponse]

  markSeen :: [URL] -> m ()

  -- | Number of posts per day, latest day first.
  digestCounts :: PageParams -> m [(Day, Int)]

  countDigests :: m Int

  -- | Posts for a page of days, latest day first.
  digestRows :: PageParams -> m [(Day, DigestLink)]

  -- | Posts for the given day, or for the latest day if none is given.
  digestRowsOn :: Maybe String -> m [(Day, DigestLink)]

class (Monad m) => MonadHttp m where
  fetch :: URL -> m ByteString

class (Monad m) => MonadConsole m where
  say :: String -> m ()

  -- | Show a prompt and read one line.
  prompt :: String -> m String

class (Monad m) => MonadSystem m where
  readTextFile :: FilePath -> m String
  localNow :: m LocalTime

class (Monad m) => MonadConcurrent m where
  -- | Run an action for each element, with at most this many at a time.
  forEachConcurrently :: Int -> [a] -> (a -> m ()) -> m ()

  -- | Start an action without waiting for it.
  runInBackground :: m () -> m ()

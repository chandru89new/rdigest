{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | The app's effects as pure functions over a 'World'.
--
-- The storage here has to follow the same rules as the SQL in "DB". The store
-- tests in Spec.hs run against both to keep them in step.
module TestM where

import Control.Monad.Except (ExceptT, MonadError, catchError, runExceptT, throwError)
import Control.Monad.State (MonadState, State, gets, modify, runState, state)
import Data.ByteString (ByteString)
import Data.List (sortOn)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Time
import Effects
import Types

data World = World
  { wFeeds :: [ListFeedsResponse] -- oldest first
  , wPosts :: [Post]
  , wWeb :: Map.Map URL ByteString
  , wFiles :: Map.Map FilePath String
  , wInputs :: [String] -- what the user will type
  , wOutput :: [String]
  , wTime :: LocalTime
  , wMigrated :: Bool
  }
  deriving (Eq, Show)

data Post = Post {postFeedId :: Int, postItem :: FeedItem, postSeen :: Bool} deriving (Eq, Show)

emptyWorld :: World
emptyWorld =
  World
    { wFeeds = []
    , wPosts = []
    , wWeb = Map.empty
    , wFiles = Map.empty
    , wInputs = []
    , wOutput = []
    , wTime = LocalTime (fromGregorian 2026 12 24) (TimeOfDay 9 30 0)
    , wMigrated = False
    }

-- | State is on the inside, so what happened before an error is not lost.
newtype TestM a = TestM (ExceptT AppError (State World) a)
  deriving (Functor, Applicative, Monad, MonadError AppError, MonadState World)

runTestM :: World -> TestM a -> (Either AppError a, World)
runTestM world (TestM action) = runState (runExceptT action) world

instance MonadHttp TestM where
  fetch u = gets (Map.lookup u . wWeb) >>= maybe (throwError $ FetchError $ "no response for " ++ u) pure

instance MonadConsole TestM where
  say msg = modify $ \w -> w{wOutput = wOutput w ++ [msg]}
  prompt msg = do
    say msg
    state $ \w -> case wInputs w of
      [] -> ("", w)
      (x : xs) -> (x, w{wInputs = xs})

instance MonadSystem TestM where
  readTextFile path = gets (Map.lookup path . wFiles) >>= maybe (throwError $ GeneralError $ "no such file: " ++ path) pure
  localNow = gets wTime

-- | One after the other, so that results do not depend on timing.
instance MonadConcurrent TestM where
  forEachConcurrently _ xs action = mapM_ action xs
  runInBackground action = action `catchError` const (pure ())

instance MonadFeeds TestM where
  runMigrations = modify $ \w -> w{wMigrated = True}

  findFeedId u = gets $ \w -> listToMaybe [lfrId f | f <- wFeeds w, lfrUrl f == u]
  getFeed feedId = gets $ \w -> listToMaybe [f | f <- wFeeds w, lfrId f == feedId]
  allFeeds = gets wFeeds
  listFeeds params = gets $ page params . reverse . wFeeds
  countFeeds = gets $ length . wFeeds

  createFeed u feedName website = state $ \w ->
    let feedId = maximum (0 : map lfrId (wFeeds w)) + 1
     in (feedId, w{wFeeds = wFeeds w ++ [ListFeedsResponse feedId (Just feedName) u (Just website)]})

  setFeedInfo u feedName website = modify $ \w ->
    w{wFeeds = [if lfrUrl f == u then f{lfrTitle = Just feedName, lfrWebUrl = Just website} else f | f <- wFeeds w]}

  deleteFeed u = modify $ \w ->
    let removed = [lfrId f | f <- wFeeds w, lfrUrl f == u]
     in w
          { wFeeds = filter ((/= u) . lfrUrl) (wFeeds w)
          , wPosts = filter ((`notElem` removed) . postFeedId) (wPosts w)
          }

  saveItems feedId items = do
    feed <- getFeed feedId
    results <- mapM (saveItem $ isNothing feed) items
    pure $ SaveResult (sum $ map added results) (concatMap failures results)
   where
    saveItem :: Bool -> FeedItem -> TestM SaveResult
    saveItem feedMissing item = do
      saved <- gets $ map (link . postItem) . wPosts
      case link item of
        Nothing -> pure $ SaveResult 0 [DatabaseError "a post needs a link"]
        Just _
          | link item `elem` saved -> pure $ SaveResult 0 []
          | feedMissing -> pure $ SaveResult 0 [DatabaseError "a post needs a feed"]
          | otherwise -> do
              modify $ \w -> w{wPosts = wPosts w ++ [Post feedId item False]}
              pure $ SaveResult 1 []

  listLinks params maybeFeedId = do
    posts <- gets $ filter (\p -> maybe True (== postFeedId p) maybeFeedId) . wPosts
    mapM toLink $ page params $ sortOn (Down . updated . postItem) posts
   where
    toLink (Post _ (FeedItem t l d) seen) = do
      day <- needsDate d
      pure $ FeedLinksResponse (fromMaybe "" l) t (show day) (fromEnum seen)

  markSeen links = modify $ \w ->
    w{wPosts = [p{postSeen = postSeen p || link (postItem p) `elem` map Just links} | p <- wPosts w]}

  digestCounts params = do
    days <- gets $ map (updated . postItem) . wPosts
    let counts = Map.toDescList $ Map.fromListWith (+) [(d, 1) | d <- days]
    mapM (\(d, n) -> flip (,) n <$> needsDate d) $ page params counts

  countDigests = gets $ Set.size . Set.fromList . mapMaybe (updated . postItem) . wPosts

  digestRows params = gets $ \w ->
    let days = page params $ Set.toDescList $ Set.fromList $ map (updated . postItem) $ wPosts w
     in sortOn (Down . fst) [row | row@(day, _) <- rows w, Just day `elem` days]

  digestRowsOn maybeDate = gets $ \w ->
    let latest = listToMaybe $ Set.toDescList $ Set.fromList $ mapMaybe (updated . postItem) $ wPosts w
        wanted = maybe (show <$> latest) Just maybeDate
     in [row | row@(day, _) <- rows w, Just (show day) == wanted]

-- | Like SQLite, reading a date that was never saved is an error.
needsDate :: Maybe Day -> TestM Day
needsDate = maybe (throwError $ DatabaseError "the post has no date") pure

rows :: World -> [(Day, DigestLink)]
rows w =
  [ (day, DigestLink l (Just t) feedId (lfrTitle f) (lfrUrl f) (fromEnum seen))
  | Post feedId (FeedItem t (Just l) (Just day)) seen <- wPosts w
  , f <- wFeeds w
  , lfrId f == feedId
  ]

page :: PageParams -> [a] -> [a]
page (PageParams limit offset) = take limit . drop offset

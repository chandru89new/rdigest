{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module Main where

import Api
import AppM
import Commands
import Control.Exception (bracket)
import Control.Monad (forM_, void)
import DB
import Data.Aeson
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS
import Data.List (isInfixOf, sortOn)
import qualified Data.Map as Map
import Data.String (fromString)
import Data.Time (Day, fromGregorian)
import Database.SQLite.Simple (Only (..), close, execute_, open, query_)
import Effects
import Feeds
import Network.HTTP.Types.Status
import Test.Hspec
import TestM
import Types
import UnliftIO.Temporary (withSystemTempDirectory)
import Utils

main :: IO ()
main = hspec $ do
  describe "parsing" parsingSpec
  describe "parseCommand" parseCommandSpec
  describe "feeds" feedsSpec
  describe "runCommand" runCommandSpec
  describe "handleRpc" apiSpec
  describe "store" $ do
    describe "pure" $ storeSpec $ pure . fst . runTestM emptyWorld
    describe "SQLite" $ do
      storeSpec $ \action -> withTempFolder $ \folder ->
        withStore folder $ \config -> runAppM config (runMigrations >> action)
      migrationSpec

-- FIXTURES

blog, news :: URL
blog = "https://blog.example/feed.xml"
news = "https://news.example/atom.xml"

rss :: ByteString
rss =
  "<rss><channel><title>My Blog</title><link>https://blog.example</link>\
  \<item><title>One</title><link>https://blog.example/1</link><pubDate>Mon, 21 Dec 2026 10:00:00 +0000</pubDate></item>\
  \<item><title>Two</title><link>https://blog.example/2</link><pubDate>Tue, 22 Dec 2026 10:00:00 +0000</pubDate></item>\
  \</channel></rss>"

atom :: ByteString
atom =
  "<feed><title>News</title>\
  \<entry><title>Three</title><link href=\"https://news.example/3\"/><updated>2026-12-22T08:00:00Z</updated></entry>\
  \</feed>"

online :: World
online = emptyWorld{wWeb = Map.fromList [(blog, rss), (news, atom)]}

-- | A world after running something in it, with the output cleared.
after' :: World -> TestM a -> World
after' world action = (snd $ runTestM world action){wOutput = []}

withBlog :: World
withBlog = after' online $ runCommand $ AddFeed blog

withBoth :: World
withBoth = after' withBlog $ runCommand $ AddFeed news

december :: Int -> Day
december = fromGregorian 2026 12

links :: World -> [Maybe String]
links = map (link . postItem) . wPosts

-- SPECS

parsingSpec :: Spec
parsingSpec = do
  it "reads RSS items" $
    extractFeedItems rss
      `shouldBe` Just
        [ FeedItem "One" (Just "https://blog.example/1") (Just $ december 21)
        , FeedItem "Two" (Just "https://blog.example/2") (Just $ december 22)
        ]
  it "reads Atom entries" $
    extractFeedItems atom `shouldBe` Just [FeedItem "Three" (Just "https://news.example/3") (Just $ december 22)]
  it "finds nothing in a page that is not a feed" $
    extractFeedItems "<html><body>hello</body></html>" `shouldBe` Nothing
  forM_
    [ "2026-12-21T10:00:00+05:30"
    , "Mon, 21 Dec 2026 10:00:00 +0000"
    , "Mon, 21 Dec 2026 10:00:00 GMT"
    , "2026-12-21T10:00:00Z"
    , "2026-12-21T10:00:00.123Z"
    ]
    $ \date -> it ("reads the date " ++ date) $ parseDate date `shouldBe` Just (december 21)
  it "rejects an unknown date" $ parseDate "yesterday" `shouldBe` Nothing
  it "only accepts http and https URLs" $
    map parseURL ["https://a.example", "http://a.example", "ftp://a.example", "a.example"]
      `shouldBe` [Just "https://a.example", Just "http://a.example", Nothing, Nothing]

parseCommandSpec :: Spec
parseCommandSpec = do
  forM_
    [ ("help", ShowHelp)
    , ("version", ShowVersion)
    , ("--version", ShowVersion)
    , ("init", Run Init)
    , ("feeds add https://a.example", Run $ AddFeed "https://a.example")
    , ("feeds remove x", Run $ RemoveFeed "x")
    , ("feeds list", Run ListFeeds)
    , ("feeds update", Run UpdateFeeds)
    , ("feeds update x", Run $ UpdateFeed "x")
    , ("feeds export", Run ExportOpml)
    , ("feeds import f.opml", Run $ ImportOpml "f.opml")
    , ("digest", Run $ ShowDigest 1)
    , ("digest 3", Run $ ShowDigest 3)
    , ("digest x", Run $ ShowDigest 1)
    , ("start", StartServer 5500)
    , ("start 8080", StartServer 8080)
    , ("start x", StartServer 5500)
    , ("update weburl", Run UpdateWebUrls)
    ]
    $ \(args, expected) -> it args $ parseCommand (words args) `shouldBe` expected
  forM_ ["", "nope", "feeds", "feeds nope", "feeds add", "feeds add nope", "update", "update nope"] $ \args ->
    it ("rejects " ++ show args) $ case parseCommand (words args) of
      InvalidCommand _ -> pure ()
      other -> expectationFailure $ show other

feedsSpec :: Spec
feedsSpec = do
  describe "insertFeed" $ do
    it "stores the title and website" $ do
      let (res, world) = runTestM online (insertFeed blog)
      res `shouldBe` Right (1, blog)
      wFeeds world `shouldBe` [ListFeedsResponse 1 (Just "My Blog") blog (Just "https://blog.example")]
    it "refuses a feed that is already there" $ do
      let (res, world) = runTestM withBlog (insertFeed blog)
      res `shouldBe` Left (GeneralError "This feed already exists in your list.")
      world `shouldBe` withBlog
    it "stores nothing if the feed cannot be fetched" $ do
      let (res, world) = runTestM emptyWorld (insertFeed blog)
      res `shouldBe` Left (FetchError $ "no response for " ++ blog)
      world `shouldBe` emptyWorld

  describe "processFeed" $ do
    it "saves posts and reports what it did" $ do
      let (res, world) = runTestM online (insertFeed blog >>= processFeed)
      res `shouldBe` Right ()
      links world `shouldBe` [Just "https://blog.example/1", Just "https://blog.example/2"]
      wOutput world
        `shouldBe` [ "Processing: " ++ blog
                   , "Finished processing " ++ blog ++ "."
                   , "Discovered: 2 posts."
                   , "Added: 2 posts (duplicates are ignored)."
                   , "-----"
                   ]
    it "does not save a post twice" $ do
      let (_, world) = runTestM withBlog (processFeed (1, blog))
      wPosts world `shouldBe` wPosts withBlog
      wOutput world `shouldContain` ["Added: 0 posts (duplicates are ignored)."]
    it "says so when there are no posts" $ do
      let world = withBlog{wWeb = Map.fromList [(blog, "<html></html>")]}
      wOutput (snd $ runTestM world (processFeed (1, blog)))
        `shouldBe` ["Processing: " ++ blog, "I couldn't find anything on: " ++ blog ++ ".", "-----"]
    it "reports a post that cannot be saved, and saves the rest" $ do
      let noLink = rss <> "<item><title>No link</title></item>"
          (_, world) = runTestM withBlog{wPosts = [], wWeb = Map.fromList [(blog, noLink)]} (processFeed (1, blog))
      length (wPosts world) `shouldBe` 2
      wOutput world `shouldContain` ["DatabaseError \"a post needs a link\""]
      wOutput world `shouldContain` ["Discovered: 3 posts.", "Added: 2 posts (duplicates are ignored)."]
    it "refuses a feed that is not in the list" $
      fst (runTestM online (processFeed (9, blog))) `shouldSatisfy` isDatabaseError

  it "updateAllFeeds carries on when a feed fails" $ do
    let world = withBoth{wPosts = [], wWeb = Map.fromList [(news, atom)]}
        (res, world') = runTestM world updateAllFeeds
    res `shouldBe` Right ()
    links world' `shouldBe` [Just "https://news.example/3"]
    wOutput world' `shouldContain` ["Error fetching URL: no response for " ++ blog]

  it "updateFeed refuses an unknown feed" $
    fst (runTestM online (updateFeed blog)) `shouldSatisfy` isDatabaseError

  it "autoRefresh updates the feeds and logs the time" $ do
    let (_, world) = runTestM withBlog{wPosts = []} autoRefresh
    length (wPosts world) `shouldBe` 2
    take 1 (wOutput world) `shouldBe` ["Starting auto-refresh..."]
    last (wOutput world) `shouldBe` "Auto-refresh complete at: 09:30:00 AM"

  it "importFeeds skips existing feeds and carries on when one fails" $ do
    let opml = concat ["<outline xmlUrl=\"" ++ u ++ "\"/>" | u <- [blog, "https://gone.example", news]]
        (res, world) = runTestM withBlog (importFeeds opml)
    res `shouldBe` Right [(2, news)]
    wOutput world
      `shouldBe` [ "Importing https://gone.example"
                 , "FetchError \"no response for https://gone.example\""
                 , "Importing " ++ news
                 , "Imported " ++ news ++ "."
                 ]

  it "updateWebUrls fills in only what is missing" $ do
    let old = ListFeedsResponse 1 Nothing blog Nothing
        other = ListFeedsResponse 2 (Just "Kept") news (Just "https://kept.example")
        (_, world) = runTestM online{wFeeds = [old, other]} updateWebUrls
    wFeeds world `shouldBe` [ListFeedsResponse 1 (Just "My Blog") blog (Just "https://blog.example"), other]

runCommandSpec :: Spec
runCommandSpec = do
  it "init runs the migrations" $
    wMigrated (snd $ runTestM emptyWorld $ runCommand Init) `shouldBe` True
  it "feeds add also fetches the posts" $ do
    let (_, world) = runTestM online (runCommand $ AddFeed blog)
    length (wPosts world) `shouldBe` 2
    take 1 (wOutput world) `shouldBe` ["I have added the feed: " ++ blog ++ "."]
  it "feeds remove deletes the feed and its posts once confirmed" $ do
    let (_, world) = runTestM withBoth{wInputs = ["y"]} (runCommand $ RemoveFeed blog)
    map lfrUrl (wFeeds world) `shouldBe` [news]
    links world `shouldBe` [Just "https://news.example/3"]
    last (wOutput world) `shouldBe` "Removed."
  it "feeds remove does nothing unless confirmed" $ do
    let (_, world) = runTestM withBlog{wInputs = ["n"]} (runCommand $ RemoveFeed blog)
    wFeeds world `shouldBe` wFeeds withBlog
    wPosts world `shouldBe` wPosts withBlog
    last (wOutput world) `shouldBe` "I have cancelled it."
  it "feeds list shows the newest feed first" $
    output withBoth ListFeeds
      `shouldBe` ["News | " ++ news ++ " | " ++ news ++ "\nMy Blog | " ++ blog ++ " | https://blog.example"]
  it "digest shows the latest day, grouped by feed" $
    output withBoth (ShowDigest 1)
      `shouldBe` [ "# Digest for date: 2026-12-22"
                 , "\n## My Blog"
                 , "[Two](https://blog.example/2)"
                 , "\n## News"
                 , "[Three](https://news.example/3)"
                 ]
  it "digest 2 shows the day before" $
    output withBoth (ShowDigest 2)
      `shouldBe` ["# Digest for date: 2026-12-21", "\n## My Blog", "[One](https://blog.example/1)"]
  it "digest says so when there is none" $
    output emptyWorld (ShowDigest 1) `shouldBe` ["No digests found."]
  it "feeds export and import round-trip" $ do
    let exported = concat $ output withBoth ExportOpml
        (_, world) = runTestM online{wFiles = Map.fromList [("f", exported)]} (runCommand $ ImportOpml "f")
    map lfrUrl (wFeeds world) `shouldMatchList` [blog, news]
 where
  output world = wOutput . snd . runTestM world . runCommand

apiSpec :: Spec
apiSpec = do
  it "health" $ call withBlog Health Test Nothing `shouldBe` (200, Just $ object ["status" .= t "ok"])
  it "lists feeds with a total" $
    call withBoth Feeds List (Just $ object ["limit" .= n 1])
      `shouldBe` ( 200
                 , Just $
                    object
                      [ "feeds" .= [object ["id" .= n 2, "url" .= news, "title" .= t "News", "website_url" .= news]]
                      , "params" .= object ["limit" .= n 1, "offset" .= n 0]
                      , "total" .= n 2
                      ]
                 )
  it "gets a feed" $ fst (call withBlog Feeds Get $ Just $ object ["id" .= n 1]) `shouldBe` 200
  it "404s on an unknown feed" $
    call withBlog Feeds Get (Just $ object ["id" .= n 9]) `shouldBe` (404, err "GeneralError" "No feeds found.")
  it "adds a feed" $
    call online Feeds Add (Just $ object ["urls" .= [blog]]) `shouldBe` (200, Just $ object ["id" .= n 1, "url" .= blog])
  it "needs a url to add" $
    call online Feeds Add Nothing `shouldBe` (400, err "GeneralError" "Need at least one url in the `urls`.")
  it "turns app errors into a 400" $
    call withBlog Feeds Add (Just $ object ["urls" .= [blog]])
      `shouldBe` (400, err "GeneralError" "This feed already exists in your list.")
  it "removes a feed" $ do
    call withBlog Feeds Remove (Just $ toJSON blog) `shouldBe` (204, Nothing)
    wFeeds (callWorld withBlog Feeds Remove $ Just $ toJSON blog) `shouldBe` []
  it "refreshes the feeds" $ do
    let world = withBlog{wPosts = []}
    call world Feeds Refresh Nothing `shouldBe` (204, Nothing)
    length (wPosts $ callWorld world Feeds Refresh Nothing) `shouldBe` 2
  it "imports feeds" $ do
    let opml = Just $ toJSON $ "<outline xmlUrl=\"" ++ blog ++ "\"/>"
    call online Feeds Import opml `shouldBe` (204, Nothing)
    map lfrUrl (wFeeds $ callWorld online Feeds Import opml) `shouldBe` [blog]
  it "lists the links of a feed" $
    call withBoth Links List (Just $ object ["feed_id" .= n 2])
      `shouldBe` ( 200
                 , Just $
                    object
                      [ "links" .= [object ["url" .= t "https://news.example/3", "title" .= t "Three", "updated" .= t "2026-12-22", "seen" .= False]]
                      , "params" .= object ["limit" .= n 10, "offset" .= n 0]
                      ]
                 )
  it "marks links as seen" $ do
    let seen = Just $ toJSON [t "https://blog.example/1"]
    call withBlog Links MarkAsSeen seen `shouldBe` (204, Nothing)
    map postSeen (wPosts $ callWorld withBlog Links MarkAsSeen seen) `shouldBe` [True, False]
  it "needs links to mark" $
    call withBlog Links MarkAsSeen Nothing `shouldBe` (400, err "ArgError" "Need a digest date.")
  it "lists digests" $
    call withBoth Digests List Nothing
      `shouldBe` ( 200
                 , Just $
                    object
                      [ "digests" .= [(december 22, n 2), (december 21, n 1)]
                      , "total" .= n 2
                      , "params" .= object ["limit" .= n 10, "offset" .= n 0]
                      ]
                 )
  it "gets a digest" $ do
    fst (call withBlog Digests Get Nothing) `shouldBe` 200
    fst (call withBlog Digests Get $ Just "2026-12-21") `shouldBe` 200
    call withBlog Digests Get (Just "2020-01-01") `shouldBe` (404, err "DatabaseError" "No digest found.")
  it "explains bad or missing request data" $ do
    call withBlog Feeds Get Nothing `shouldBe` (400, Just $ object ["error" .= t "No request data found"])
    fst (call withBlog Feeds Get $ Just $ toJSON True) `shouldBe` 400
  it "rejects an unknown action" $
    call withBlog Digests Remove Nothing `shouldBe` (400, err "GeneralError" "Invalid resource or action.")
 where
  t = id :: String -> String
  n = id :: Int -> Int
  err kind msg = Just $ object ["error" .= object ["type" .= t kind, "message" .= t msg]]
  callWorld world resource action = snd . runTestM world . handleRpc . RpcRequest resource action
  call world resource action body =
    case fst $ runTestM world $ handleRpc $ RpcRequest resource action body of
      Right (ApiResponse s b) -> (statusCode s, b)
      Left e -> error $ "handleRpc should not fail: " ++ show e

-- | The rules of the store. Both implementations have to follow them.
storeSpec :: (MonadFeeds m) => (forall a. m a -> IO (Either AppError a)) -> Spec
storeSpec run = do
  it "finds a feed by url and id" $
    run ((,,) <$> add blog <*> findFeedId blog <*> getFeed 1)
      `returns` (1, Just 1, Just $ ListFeedsResponse 1 (Just "T") blog (Just "W"))
  it "does not find a feed that is not there" $
    run ((,) <$> findFeedId blog <*> getFeed 1) `returns` (Nothing, Nothing)
  it "orders and pages feeds" $
    run (mapM_ add ["a", "b", "c"] >> (,,) <$> (map lfrUrl <$> allFeeds) <*> (map lfrUrl <$> listFeeds (PageParams 2 1)) <*> countFeeds)
      `returns` (["a", "b", "c"], ["b", "a"], 3)
  it "changes the title and website" $
    run (add blog >> setFeedInfo blog "T2" "W2" >> allFeeds)
      `returns` [ListFeedsResponse 1 (Just "T2") blog (Just "W2")]
  it "skips posts it already has" $
    run (add blog >> (,) <$> saveItems 1 [post "1" 21, post "1" 22] <*> saveItems 1 [post "1" 21, post "2" 22])
      `returns` (SaveResult 1 [], SaveResult 1 [])
  it "saves the other posts when one has no link" $ do
    res <- run (add blog >> saveItems 1 [FeedItem "x" Nothing (Just $ december 21), post "1" 21])
    fmap (\r -> (added r, length $ failures r)) res `shouldBe` Right (1, 1)
  it "does not save posts for a feed that is not there" $ do
    res <- run (saveItems 7 [post "1" 21])
    fmap (\r -> (added r, length $ failures r)) res `shouldBe` Right (0, 1)
  it "deletes the posts of a deleted feed, and only those" $
    run (seed >> deleteFeed "a" >> (,) <$> countFeeds <*> (map fiLink <$> listLinks (PageParams 10 0) Nothing))
      `returns` (1, ["3"])
  it "lists links by date, for all feeds or one" $
    run (seed >> (,) <$> (map fiLink <$> listLinks (PageParams 2 0) Nothing) <*> (map fiLink <$> listLinks (PageParams 10 0) (Just 1)))
      `returns` (["3", "2"], ["2", "1"])
  it "marks only the given links as seen" $
    run (seed >> markSeen ["1", "nope"] >> listLinks (PageParams 10 0) (Just 1))
      `returns` [FeedLinksResponse "2" "post 2" "2026-12-22" 0, FeedLinksResponse "1" "post 1" "2026-12-21" 1]
  it "counts posts per day" $
    run (seed >> void (saveItems 2 [post "4" 21]) >> (,,) <$> digestCounts (PageParams 10 0) <*> digestCounts (PageParams 1 2) <*> countDigests)
      `returns` ([(december 23, 1), (december 22, 1), (december 21, 2)], [(december 21, 2)], 3)
  it "pages digests by day" $
    run (seed >> void (saveItems 2 [post "4" 22]) >> sortOn (dlink . snd) <$> digestRows (PageParams 1 1))
      `returns` [ (december 22, DigestLink "2" (Just "post 2") 1 (Just "T") "a" 0)
                , (december 22, DigestLink "4" (Just "post 4") 2 (Just "T") "b" 0)
                ]
  it "gets the digest of a day, or of the latest day" $
    run (seed >> (,,) <$> days (Just "2026-12-21") <*> days Nothing <*> days (Just "2020-01-01"))
      `returns` (["1"], ["3"], [])
  it "fails to list a post without a date" $
    run (add blog >> saveItems 1 [FeedItem "x" (Just "1") Nothing] >> listLinks (PageParams 10 0) Nothing)
      >>= (`shouldSatisfy` isDatabaseError)
 where
  add u = createFeed u "T" "W"
  post l day = FeedItem ("post " ++ l) (Just l) (Just $ december day)
  seed = do
    a <- add "a"
    b <- add "b"
    _ <- saveItems a [post "1" 21, post "2" 22]
    void $ saveItems b [post "3" 23]
  days date = map (dlink . snd) <$> digestRowsOn date
  returns action expected = action >>= (`shouldBe` Right expected)

migrationSpec :: Spec
migrationSpec = do
  it "can run the migrations again" $ withTempFolder $ \folder ->
    withStore folder (\config -> runAppM config $ runMigrations >> createFeed blog "T" "W" >> runMigrations >> countFeeds)
      `shouldReturn` Right 1

  it "keeps all posts when upgrading an old database" $ withTempFolder $ \folder -> do
    old <- mconcat <$> mapM (BS.readFile . ("migrations/" ++)) ["001_init.sql", "002_update_columns.sql"]
    bracket (open $ folder ++ "/rdigest.db") close $ \conn -> do
      mapM_ (execute_ conn . fromString) $ filter (not . null . trim) $ map BS.unpack $ BS.split ';' old
      mapM_
        (execute_ conn)
        [ "INSERT INTO migrations (id) VALUES ('001_init.sql'), ('002_update_columns.sql')"
        , "INSERT INTO feeds (id, url) VALUES (1, 'a')"
        , "INSERT INTO feed_items (link, title, updated, feed_id) VALUES ('1', 'one', '2026-12-21', 1)"
        , -- its feed was removed while foreign keys were off
          "INSERT INTO feed_items (link, title, updated, feed_id) VALUES ('2', 'orphan', '2026-12-22', 9)"
        ]
    res <- withStore folder $ \config -> runAppM config $ do
      runMigrations
      upgraded <- map fiLink <$> listLinks (PageParams 10 0) Nothing
      deleteFeed "a"
      remaining <- map fiLink <$> listLinks (PageParams 10 0) Nothing
      pure (upgraded, remaining)
    -- the feed's posts are deleted with it, so foreign keys are back on
    res `shouldBe` Right (["2", "1"], ["2"])

  it "sets up every connection" $ withTempFolder $ \folder -> do
    _ <- withStore folder $ \config -> runAppM config runMigrations
    mode <- bracket (open $ folder ++ "/rdigest.db") close $ \conn -> query_ conn "PRAGMA journal_mode"
    map fromOnly mode `shouldBe` ["wal" :: String]

  it "saves feeds that are processed in parallel" $ withTempFolder $ \folder -> do
    let urls = map show [1 .. 30 :: Int]
    res <- withStore folder $ \config -> runAppM config $ do
      runMigrations
      ids <- mapM (\u -> createFeed u "T" "W") urls
      forEachConcurrently 5 ids $ \i ->
        void $ saveItems i [FeedItem "p" (Just $ show i ++ "/" ++ show k) (Just $ december 21) | k <- [1 .. 20 :: Int]]
      digestCounts (PageParams 10 0)
    res `shouldBe` Right [(december 21, 600)]

  it "reports a missing database as an error" $ withTempFolder $ \folder -> do
    res <- withStore folder $ \config -> runAppM config allFeeds
    res `shouldSatisfy` either (("no such table" `isInfixOf`) . show) (const False)

-- HELPERS

withTempFolder :: (FilePath -> IO a) -> IO a
withTempFolder = withSystemTempDirectory "rdigest-test"

isDatabaseError :: Either AppError a -> Bool
isDatabaseError (Left (DatabaseError _)) = True
isDatabaseError _ = False

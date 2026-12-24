{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RecordWildCards #-}

-- | The command line: what the arguments mean, and what each command does.
module Commands (parseCommand, runCommand, progHelp) where

import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import Effects
import Feeds
import Text.Read (readMaybe)
import Types
import Utils (parseURL)

parseCommand :: [String] -> Command
parseCommand args = case args of
  ("help" : _) -> ShowHelp
  ("init" : _) -> Run Init
  ("feeds" : rest) -> case rest of
    ("add" : link' : _) -> case parseURL link' of
      Just feedUrl -> Run $ AddFeed feedUrl
      Nothing -> InvalidCommand "I am not able to parse the URL. Please provide a valid URL."
    ("remove" : feedUrl : _) -> Run $ RemoveFeed feedUrl
    ("list" : _) -> Run ListFeeds
    ("update" : feedUrl : _) -> Run $ UpdateFeed feedUrl
    ("update" : _) -> Run UpdateFeeds
    ("export" : _) -> Run ExportOpml
    ("import" : file : _) -> Run $ ImportOpml file
    _ -> InvalidCommand "I don't recognize that command under `rdigest feeds`. Please try `rdigest help` for a list of all available commands."
  ("digest" : offset : _) -> Run $ ShowDigest $ fromMaybe 1 $ readMaybe offset
  ("digest" : _) -> Run $ ShowDigest 1
  ("version" : _) -> ShowVersion
  ("--version" : _) -> ShowVersion
  ("start" : port : _) -> StartServer $ fromMaybe defaultPort $ readMaybe port
  ("start" : _) -> StartServer defaultPort
  ("update" : "weburl" : _) -> Run UpdateWebUrls
  ("update" : _ : _) -> InvalidCommand "I didnt quite understand that command. Try `rdigest help`?"
  ("update" : _) -> InvalidCommand "I need a command with `update` to know what to do. eg. `rdigest update weburl`"
  _ -> InvalidCommand "I don't recognize that command. Please try `rdigest help`."
 where
  defaultPort = 5500

runCommand :: (App m) => DataCommand -> m ()
runCommand command = case command of
  Init -> do
    say "Initializing rdigest..."
    say "If you ran this already, do not worry: all your current `rdigest` data is safe."
    runMigrations
    say "Done."
  AddFeed feedUrl -> do
    feed <- insertFeed feedUrl
    say $ "I have added the feed: " ++ feedUrl ++ "."
    processFeeds [feed]
  RemoveFeed feedUrl -> do
    confirmed <- userConfirmation "This will remove the feed and all the posts associated with it."
    if confirmed
      then removeFeed feedUrl >> say "Removed."
      else say "I have cancelled it."
  ListFeeds -> do
    feeds <- listFeeds $ PageParams 1000 0
    say $ intercalate "\n" $ map renderFeed feeds
  UpdateFeeds -> updateAllFeeds
  UpdateFeed feedUrl -> updateFeed feedUrl
  UpdateWebUrls -> updateWebUrls
  ShowDigest n -> do
    digests <- getDigestsFull $ PageParams 1 (max n 1 - 1)
    case digests of
      [] -> say "No digests found."
      (digest : _) -> mapM_ say $ renderDigest digest
  ExportOpml -> exportOpml >>= say . LBS.unpack
  ImportOpml file -> do
    opml <- readTextFile file
    _ <- importFeeds opml
    say "Done! To get the latest from the feeds, try `rdigest feeds udpate`."

userConfirmation :: (MonadConsole m) => String -> m Bool
userConfirmation msg = do
  say msg
  input <- prompt "Type 'y' and hit enter to confirm. Any other key to abort: "
  pure $ input == "y" || input == "Y"

renderFeed :: ListFeedsResponse -> String
renderFeed ListFeedsResponse{..} =
  fromMaybe lfrUrl lfrTitle ++ " | " ++ lfrUrl ++ " | " ++ fromMaybe "" lfrWebUrl

renderDigest :: Digest -> [String]
renderDigest Digest{..} =
  ("# Digest for date: " <> show digestDate) : concatMap renderGroup (groupByFeed digestLinks)
 where
  renderGroup ((feedName, _), posts) = ("\n## " <> feedName) : map renderPost posts
  renderPost (postTitle, postUrl) = "[" <> fromMaybe postUrl postTitle <> "](" <> postUrl <> ")"

progHelp :: String
progHelp =
  "Usage: rdigest <command> [args]\n\
  \Commands:\n\
  \  help                           - Show this help.\n\
  \  version                        - Show version info.\n\
  \  init                           - Initialize the database.\n\
  \  feeds add <url>                - Add a feed. <url> must be valid HTTP(S) URL.\n\
  \  feeds remove <url>             - Remove a feed and all its associated posts.\n\
  \  feeds list                     - List all feeds.\n\
  \  feeds update                   - Update/refresh all feeds.\n\
  \  feeds export                   - Export your feeds as OPML data. Prints to stdout.\n\
  \  feeds import <file_path>       - Import feeds from an OPML file.\n\
  \  digest [offset]                - Show a digest by offset (1 = latest, 2 = previous, etc.). Optional. If no offset given, 1 is assumed.\n\
  \  start [port]                   - Start the API server on the given port (optional) or on 5500 if no port given.\n"

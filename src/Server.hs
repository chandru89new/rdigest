{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | The web server. It only translates between HTTP and the app: the UI files
-- are served from here, and everything else is in "Api" and "Feeds".
module Server (startServer) where

import Api
import AppM
import Control.Concurrent (forkIO, threadDelay)
import Control.Monad (forever)
import Control.Monad.IO.Class (liftIO)
import DB ()
import qualified Data.ByteString as BS
import Data.FileEmbed (embedDir)
import Data.List (isSuffixOf)
import qualified Data.Text.Lazy as TL
import Effects (runMigrations)
import Feeds (autoRefresh, exportOpml)
import Network.HTTP.Types.Status (status400, status404)
import Types
import Utils (renderAppError)
import Web.Scotty (ActionM, captureParam, get, json, jsonData, post, raw, regex, scotty, setHeader, status)

startServer :: Config -> Int -> IO ()
startServer config port = do
  migrated <- runAppM config runMigrations
  case migrated of
    Left e -> putStrLn $ renderAppError e
    Right () -> do
      _ <- forkIO $ forever $ do
        threadDelay (1000 * 1000 * 60 * 60) -- 1 hr interval
        runAppM config autoRefresh
      scotty port $ do
        get "/" serveIndex
        get "/export-opml" $
          run exportOpml $ \opml -> do
            setHeader "Content-Type" "application/xml; charset=utf-8"
            setHeader "Content-Disposition" "attachment; filename=\"rdigest-export.xml\""
            raw opml
        get (regex "^/(.+)$") $ do
          path <- captureParam "1"
          maybe serveIndex (serveFile path) (lookup path uiFiles)
        post "/api/v1" $ do
          request <- jsonData
          run (handleRpc request) respond
 where
  run :: AppM a -> (a -> ActionM ()) -> ActionM ()
  run action onSuccess = do
    result <- liftIO $ runAppM config action
    either (respond . errorResponse status400) onSuccess result

respond :: ApiResponse -> ActionM ()
respond (ApiResponse s body) = do
  status s
  mapM_ json body

-- UI

uiFiles :: [(FilePath, BS.ByteString)]
uiFiles = $(embedDir "ui/public")

serveIndex :: ActionM ()
serveIndex = maybe (status status404) (serveFile "index.html") (lookup "index.html" uiFiles)

serveFile :: FilePath -> BS.ByteString -> ActionM ()
serveFile path contents = do
  setHeader "Content-Type" $ contentType path
  raw $ BS.fromStrict contents

contentType :: FilePath -> TL.Text
contentType path
  | ".html" `isSuffixOf` path = "text/html"
  | ".js" `isSuffixOf` path = "application/javascript"
  | ".css" `isSuffixOf` path = "text/css"
  | ".png" `isSuffixOf` path = "image/png"
  | ".svg" `isSuffixOf` path = "image/svg+xml"
  | otherwise = "application/octet-stream"

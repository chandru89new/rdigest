{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The monad the real app runs in. Its storage instance is in "DB".
module AppM (AppM, Config (..), runAppM, failWith, try') where

import Control.Concurrent (MVar, forkIO)
import Control.Exception (SomeException, catch, throwIO, try)
import Control.Monad (void)
import Control.Monad.Except (MonadError (..))
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader (MonadReader, ReaderT (..))
import Data.Pool (Pool)
import Data.Time (getZonedTime, zonedTimeToLocalTime)
import Database.SQLite.Simple (Connection)
import Effects
import Network.HTTP.Simple (getResponseBody, httpBS, parseRequest, setRequestHeader)
import System.IO (hFlush, stdout)
import Types
import UnliftIO (MonadUnliftIO, pooledForConcurrentlyN_, withRunInIO)

data Config = Config
  { connPool :: Pool Connection
  , writeLock :: MVar ()
  -- ^ Held while saving posts, so that feeds fetched in parallel are written one at a time.
  }

newtype AppM a = AppM (ReaderT Config IO a)
  deriving (Functor, Applicative, Monad, MonadIO, MonadReader Config, MonadUnliftIO)

runAppM :: Config -> AppM a -> IO (Either AppError a)
runAppM config = try' . unwrap config

unwrap :: Config -> AppM a -> IO a
unwrap config (AppM action) = runReaderT action config

-- | Errors are thrown as IO exceptions rather than carried in an ExceptT, because
-- running feeds in parallel needs 'MonadUnliftIO', which ExceptT cannot provide.
instance MonadError AppError AppM where
  throwError = liftIO . throwIO
  catchError action handler = AppM $ ReaderT $ \config ->
    unwrap config action `catch` (unwrap config . handler)

instance MonadHttp AppM where
  fetch url' = liftIO $ failWith FetchError $ do
    req <- parseRequest url'
    getResponseBody <$> httpBS (setRequestHeader "User-Agent" [userAgent] req)
   where
    userAgent = "Mozilla/5.0 (Linux; Android 10; K) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/114.0.0.0 Mobile Safari/537.36"

instance MonadConsole AppM where
  say = liftIO . putStrLn
  prompt msg = liftIO $ putStr msg >> hFlush stdout >> getLine

instance MonadSystem AppM where
  readTextFile = liftIO . failWith GeneralError . readFile
  localNow = liftIO $ zonedTimeToLocalTime <$> getZonedTime

instance MonadConcurrent AppM where
  forEachConcurrently = pooledForConcurrentlyN_
  runInBackground action = withRunInIO $ \run -> void $ forkIO $ run action

-- | Turn any exception into an 'AppError'.
failWith :: (String -> AppError) -> IO a -> IO a
failWith mkError action = do
  res <- try action
  case res of
    Left (e :: SomeException) -> throwIO $ mkError $ show e
    Right v -> pure v

try' :: IO a -> IO (Either AppError a)
try' = try

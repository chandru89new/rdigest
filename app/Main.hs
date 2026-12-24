module Main where

import AppM (Config, runAppM)
import Commands (parseCommand, progHelp, runCommand)
import DB (withStore)
import Data.Version (showVersion)
import Paths_rdigest (version)
import Server (startServer)
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitFailure)
import Types
import Utils (renderAppError)

main :: IO ()
main = do
  command <- parseCommand <$> getArgs
  case command of
    ShowHelp -> putStrLn progHelp
    ShowVersion -> putStrLn $ "rdigest v" ++ showVersion version
    InvalidCommand msg -> putStrLn msg >> exitFailure
    StartServer port -> do
      putStrLn $ "Server started at: " <> show port
      withDataFolder $ \config -> startServer config port
    Run dataCommand -> withDataFolder $ \config ->
      runAppM config (runCommand dataCommand) >>= either printError pure

withDataFolder :: (Config -> IO ()) -> IO ()
withDataFolder action = do
  folder <- lookupEnv "RDIGEST_FOLDER"
  case folder of
    Nothing -> printError $ GeneralError "It looks like you have not set the RDIGEST_FOLDER env. `export RDIGEST_FOLDER=<full-path-where-rdigest-should-save-data>"
    Just path -> withStore path action

printError :: AppError -> IO ()
printError = putStrLn . renderAppError

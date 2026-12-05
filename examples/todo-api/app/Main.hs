module Main (main) where

import Ask
  ( ConfigError
  , LogLevel (..)
  , RouteInfo (..)
  , ServerConfig (..)
  , askVersion
  , defaultServerConfig
  , getBoolOr
  , getIntOr
  , getTextOr
  , listRoutes
  , loadConfig
  , methodToText
  , mkStdoutLogger
  , runMigrations
  , runServerWith
  , writeLog
  )
import Ask.Db.Sqlite (defaultSqliteConfig, sqliteDriverName, withSqliteDb)
import Control.Exception (throwIO)
import Data.Aeson (Value (..))
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Environment (getArgs)
import TodoApi.App (globalMiddlewares, mkAppEnv, routes)
import TodoApi.Database.Migrations (todoMigrations)

orThrowConfig :: Either ConfigError a -> IO a
orThrowConfig = either throwIO pure

printRoutes :: IO ()
printRoutes = do
  putStrLn ("Ask Todo API (v" ++ askVersion ++ ", " ++ sqliteDriverName ++ " driver)")
  mapM_
    (\r -> TIO.putStrLn ("  " <> methodToText r.method <> "\t" <> r.path))
    (listRoutes routes)

runMigrateOnly :: IO ()
runMigrateOnly = do
  cfg <- loadConfig
  let dbPath = T.unpack (getTextOr "DB_PATH" "todos.sqlite3" cfg)
  withSqliteDb (defaultSqliteConfig dbPath) $ \db -> do
    applied <- runMigrations db todoMigrations
    case applied of
      [] -> putStrLn "No pending migrations."
      vers -> mapM_ (\v -> TIO.putStrLn ("Applied migration: " <> v)) vers

runApiServer :: IO ()
runApiServer = do
  cfg <- loadConfig
  appPort <- orThrowConfig (getIntOr "APP_PORT" 8080 cfg)
  debugEnabled <- orThrowConfig (getBoolOr "APP_DEBUG" False cfg)
  let dbPath = T.unpack (getTextOr "DB_PATH" "todos.sqlite3" cfg)
      logger = mkStdoutLogger (if debugEnabled then Debug else Info)
      srvCfg =
        defaultServerConfig
          { port = appPort
          , debugMode = debugEnabled
          }
  withSqliteDb (defaultSqliteConfig dbPath) $ \db -> do
    _ <- runMigrations db todoMigrations
    let env = mkAppEnv cfg logger db
    writeLog
      logger
      Info
      "Starting Ask Todo API"
      [ ("port", Number (fromIntegral appPort))
      , ("db", String (T.pack dbPath))
      , ("debug", Bool debugEnabled)
      ]
    runServerWith srvCfg env globalMiddlewares routes

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--routes"] -> printRoutes
    ["--migrate"] -> runMigrateOnly
    _ -> runApiServer

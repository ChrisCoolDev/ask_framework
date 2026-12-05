module Main (main) where

import Ask (AskApp (..), runApp)
import System.Directory (doesDirectoryExist)
import TodoApi.App (app)

resolveMigrationsDir :: IO FilePath
resolveMigrationsDir = do
  hasLocal <- doesDirectoryExist "migrations"
  pure (if hasLocal then "migrations" else "examples/todo-api/migrations")

main :: IO ()
main = do
  migDir <- resolveMigrationsDir
  runApp (app {migrationsDir = Just migDir})

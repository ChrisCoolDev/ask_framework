module TodoApi.App (app) where

import Ask
import Ask.Db.Sqlite (sqliteFromEnv)
import TodoApi.Providers.AppServiceProvider (appProviders)
import TodoApi.Routes.Api (apiRoutes)

app :: AskApp
app = configureApp $ do
  useAppName "TodoApi"
  useDatabase (sqliteFromEnv "todos.sqlite3")
  register appProviders
  useRoutes apiRoutes

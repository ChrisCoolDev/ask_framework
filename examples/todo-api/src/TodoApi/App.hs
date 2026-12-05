module TodoApi.App
  ( AppEnv (..)
  , routes
  , globalMiddlewares
  , mkAppEnv
  , mkWaiApp
  ) where

import Ask
  ( Config
  , DbHandle
  , Has (..)
  , Logger
  , Middleware
  , Router
  , ServerConfig
  , buildRouter
  , corsMiddleware
  , defaultCorsConfig
  , delete
  , get
  , group
  , patch
  , post
  , requestLoggerMiddleware
  , toWaiApplicationWith
  )
import Network.Wai qualified as Wai
import TodoApi.Controllers.HealthController qualified as HealthController
import TodoApi.Controllers.TodoController qualified as TodoController
import TodoApi.Repositories.TodoRepository (mkSqliteTodoRepository)
import TodoApi.Services.TodoService (TodoService, mkTodoService)

data AppEnv = AppEnv
  { config :: !Config
  , logger :: !Logger
  , db :: !DbHandle
  , todoService :: !TodoService
  }

instance Has Config AppEnv where
  getDep env = env.config

instance Has Logger AppEnv where
  getDep env = env.logger

instance Has DbHandle AppEnv where
  getDep env = env.db

instance Has TodoService AppEnv where
  getDep env = env.todoService

routes :: Router AppEnv
routes = buildRouter $ do
  group "/api/v1" $ do
    get "/health" HealthController.index
    group "/todos" $ do
      get "/" TodoController.index
      post "/" TodoController.store
      get "/:id" TodoController.showTodo
      patch "/:id" TodoController.update
      delete "/:id" TodoController.destroy

globalMiddlewares :: [Middleware AppEnv]
globalMiddlewares =
  [ requestLoggerMiddleware
  , corsMiddleware defaultCorsConfig
  ]

mkAppEnv :: Config -> Logger -> DbHandle -> AppEnv
mkAppEnv cfg loggerHandle dbHandle =
  let repo = mkSqliteTodoRepository dbHandle
      svc = mkTodoService loggerHandle repo
   in AppEnv
        { config = cfg
        , logger = loggerHandle
        , db = dbHandle
        , todoService = svc
        }

mkWaiApp :: ServerConfig -> AppEnv -> Wai.Application
mkWaiApp srvCfg env = toWaiApplicationWith srvCfg env globalMiddlewares routes

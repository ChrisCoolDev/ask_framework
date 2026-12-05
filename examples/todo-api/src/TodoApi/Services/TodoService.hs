module TodoApi.Services.TodoService
  ( TodoService (..)
  , mkTodoService
  , registerTodoService
  ) where

import Ask (ContainerBuilder, DbHandle, LogLevel (..), Logger, resolveIn, singleton, writeLog)
import Data.Aeson (Value (..))
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import TodoApi.Domain.Todo (CreateTodoInput (..), Todo (..), UpdateTodoInput (..))
import TodoApi.Repositories.TodoRepository (TodoRepository (..), mkSqliteTodoRepository)

data TodoService = TodoService
  { listTodos :: Maybe Bool -> IO [Todo]
  , getTodo :: Int64 -> IO (Maybe Todo)
  , createTodo :: CreateTodoInput -> IO Todo
  , updateTodo :: Int64 -> UpdateTodoInput -> IO (Maybe Todo)
  , deleteTodo :: Int64 -> IO Bool
  }

normalizeOptionalText :: Maybe Text -> Maybe Text
normalizeOptionalText Nothing = Nothing
normalizeOptionalText (Just raw) =
  let stripped = T.strip raw
   in if T.null stripped then Nothing else Just stripped

mkTodoService :: Logger -> TodoRepository -> TodoService
mkTodoService logger repo =
  TodoService
    { listTodos = repo.listAll
    , getTodo = repo.findById
    , createTodo = \input -> do
        let cleanTitle = T.strip input.title
            cleanDesc = normalizeOptionalText input.description
        todo <- repo.create cleanTitle cleanDesc
        writeLog
          logger
          Info
          "Todo created"
          [ ("id", Number (fromIntegral todo.id))
          , ("title", String todo.title)
          ]
        pure todo
    , updateTodo = \tid input -> do
        let cleanTitle = T.strip <$> input.title
            cleanDesc = normalizeOptionalText input.description
        mTodo <- repo.update tid cleanTitle cleanDesc input.completed
        case mTodo of
          Nothing -> pure ()
          Just todo ->
            writeLog
              logger
              Info
              "Todo updated"
              [("id", Number (fromIntegral todo.id))]
        pure mTodo
    , deleteTodo = \tid -> do
        deleted <- repo.deleteById tid
        if deleted
          then writeLog logger Info "Todo deleted" [("id", Number (fromIntegral tid))]
          else pure ()
        pure deleted
    }

registerTodoService :: ContainerBuilder ()
registerTodoService = do
  db <- resolveIn @DbHandle
  logger <- resolveIn @Logger
  let repo = mkSqliteTodoRepository db
      svc = mkTodoService logger repo
  singleton repo
  singleton svc

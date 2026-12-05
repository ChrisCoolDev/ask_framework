module TodoApi.Repositories.TodoRepository
  ( TodoRepository (..)
  , mkSqliteTodoRepository
  , mkInMemoryTodoRepository
  ) where

import Ask
import Ask.Db.Sqlite (sqliteLastInsertId)
import Data.Function ((&))
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import TodoApi.Domain.Todo (Todo (..))

data TodoRepository = TodoRepository
  { listAll :: Maybe Bool -> IO [Todo]
  , findById :: Int64 -> IO (Maybe Todo)
  , create :: Text -> Maybe Text -> IO Todo
  , update :: Int64 -> Maybe Text -> Maybe Text -> Maybe Bool -> IO (Maybe Todo)
  , deleteById :: Int64 -> IO Bool
  }

todoColumns :: [Text]
todoColumns = ["id", "title", "description", "completed"]

-- | SQLite-backed repository using Ask's dialect-aware QueryBuilder and transactions.
mkSqliteTodoRepository :: DbHandle -> TodoRepository
mkSqliteTodoRepository db =
  TodoRepository
    { listAll = \mDone -> withDbConnection db $ \conn -> do
        let baseQ =
              fromTable "todos"
                & selectCols todoColumns
                & orderByCol "id" Asc
            finalQ = case mDone of
              Nothing -> baseQ
              Just doneFlag -> baseQ & whereEq "completed" doneFlag
        runSelect conn finalQ
    , findById = \tid -> withDbConnection db $ \conn -> do
        rows <-
          runSelect
            conn
            ( fromTable "todos"
                & selectCols todoColumns
                & whereEq "id" tid
                & limitRows 1
            )
        pure $ case rows of
          (t : _) -> Just t
          [] -> Nothing
    , create = \todoTitle mDesc -> withDbTransaction db $ \conn -> do
        _ <-
          runInsert
            conn
            "todos"
            [ ("title", SqlText todoTitle)
            , ("description", toSqlValue mDesc)
            , ("completed", SqlBool False)
            ]
        newId <- sqliteLastInsertId conn
        pure
          Todo
            { id = newId
            , title = todoTitle
            , description = mDesc
            , completed = False
            }
    , update = \tid mTitle mDesc mCompleted -> withDbTransaction db $ \conn -> do
        existingRows <-
          runSelect @Todo
            conn
            ( fromTable "todos"
                & selectCols todoColumns
                & whereEq "id" tid
                & limitRows 1
            )
        case existingRows of
          [] -> pure Nothing
          (existing : _) -> do
            let nextTitle = maybe existing.title id mTitle
                nextDesc = case mDesc of
                  Nothing -> existing.description
                  Just d -> Just d
                nextCompleted = maybe existing.completed id mCompleted
            _ <-
              runUpdate
                conn
                "todos"
                [ ("title", SqlText nextTitle)
                , ("description", toSqlValue nextDesc)
                , ("completed", SqlBool nextCompleted)
                ]
                [CondEq "id" (SqlInteger tid)]
            pure
              ( Just
                  Todo
                    { id = existing.id
                    , title = nextTitle
                    , description = nextDesc
                    , completed = nextCompleted
                    }
              )
    , deleteById = \tid -> withDbConnection db $ \conn -> do
        deletedCount <- runDelete conn "todos" [CondEq "id" (SqlInteger tid)]
        pure (deletedCount > 0)
    }

-- | Pure in-memory repository for fast isolated unit testing of services.
mkInMemoryTodoRepository :: IO TodoRepository
mkInMemoryTodoRepository = do
  ref <- newIORef Map.empty
  pure
    TodoRepository
      { listAll = \mDone -> do
          todos <- Map.elems <$> readIORef ref
          pure $ case mDone of
            Nothing -> todos
            Just flag -> filter (\t -> t.completed == flag) todos
      , findById = \tid -> Map.lookup tid <$> readIORef ref
      , create = \todoTitle mDesc -> atomicModifyIORef' ref $ \m ->
          let nextId = maybe 1 ((+ 1) . fst) (Map.lookupMax m)
              todo =
                Todo
                  { id = nextId
                  , title = todoTitle
                  , description = mDesc
                  , completed = False
                  }
           in (Map.insert nextId todo m, todo)
      , update = \tid mTitle mDesc mCompleted -> atomicModifyIORef' ref $ \m ->
          case Map.lookup tid m of
            Nothing -> (m, Nothing)
            Just existing ->
              let updated =
                    Todo
                      { id = existing.id
                      , title = maybe existing.title id mTitle
                      , description = case mDesc of
                          Nothing -> existing.description
                          Just d -> Just d
                      , completed = maybe existing.completed id mCompleted
                      }
               in (Map.insert tid updated m, Just updated)
      , deleteById = \tid -> atomicModifyIORef' ref $ \m ->
          if Map.member tid m
            then (Map.delete tid m, True)
            else (m, False)
      }

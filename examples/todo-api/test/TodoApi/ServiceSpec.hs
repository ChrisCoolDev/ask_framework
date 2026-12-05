module TodoApi.ServiceSpec (spec) where

import Ask (LogEntry (..), LogLevel (..), mkMemoryLogger)
import Test.Hspec (Spec, describe, it, shouldBe)
import TodoApi.Domain.Todo (CreateTodoInput (..), Todo (..), UpdateTodoInput (..))
import TodoApi.Repositories.TodoRepository (mkInMemoryTodoRepository)
import TodoApi.Services.TodoService (TodoService (..), mkTodoService)

spec :: Spec
spec = describe "TodoApi.Services.TodoService (unit with in-memory repo)" $ do
  it "trims titles, normalizes blank descriptions, manages CRUD, and emits logs" $ do
    repo <- mkInMemoryTodoRepository
    (logger, readLogs) <- mkMemoryLogger Info
    let svc = mkTodoService logger repo

    createdTodo <-
      svc.createTodo
        CreateTodoInput
          { title = "  Write unit tests  "
          , description = Just "   "
          }
    createdTodo
      `shouldBe` Todo
        { id = 1
        , title = "Write unit tests"
        , description = Nothing
        , completed = False
        }

    allTodos <- svc.listTodos Nothing
    allTodos `shouldBe` [createdTodo]

    fetched <- svc.getTodo 1
    fetched `shouldBe` Just createdTodo

    updated <-
      svc.updateTodo
        1
        UpdateTodoInput
          { title = Just "  Updated title  "
          , description = Just "  Details  "
          , completed = Just True
          }
    updated
      `shouldBe` Just
        Todo
          { id = 1
          , title = "Updated title"
          , description = Just "Details"
          , completed = True
          }

    deleted <- svc.deleteTodo 1
    deleted `shouldBe` True

    missing <- svc.getTodo 1
    missing `shouldBe` Nothing

    entries <- readLogs
    map (.message) entries `shouldBe` ["Todo created", "Todo updated", "Todo deleted"]

module TodoApi.Controllers.TodoController
  ( index
  , showTodo
  , store
  , update
  , destroy
  , resource
  ) where

import Ask
  ( AppHandler
  , AppResource
  , ResourceController (..)
  , abortBadRequest
  , abortNotFound
  , created
  , emptyResource
  , liftIO
  , noContent
  , ok
  , orAbortNotFound
  , queryParamAs
  , requireParam
  , resolve
  , validatedJsonBody
  )
import Data.Int (Int64)
import TodoApi.Domain.Todo (validateCreateTodo, validateUpdateTodo)
import TodoApi.Services.TodoService (TodoService (..))

index :: AppHandler
index req = case queryParamAs @Bool "completed" req of
  Left errMsg -> abortBadRequest errMsg
  Right mCompleted -> do
    svc <- resolve @TodoService
    todos <- liftIO (svc.listTodos mCompleted)
    ok todos

showTodo :: AppHandler
showTodo req = do
  tid <- requireParam @Int64 "id" req
  svc <- resolve @TodoService
  mTodo <- liftIO (svc.getTodo tid)
  todo <- orAbortNotFound "Todo not found" mTodo
  ok todo

store :: AppHandler
store req = do
  payload <- validatedJsonBody validateCreateTodo req
  svc <- resolve @TodoService
  todo <- liftIO (svc.createTodo payload)
  created todo

update :: AppHandler
update req = do
  tid <- requireParam @Int64 "id" req
  payload <- validatedJsonBody validateUpdateTodo req
  svc <- resolve @TodoService
  mTodo <- liftIO (svc.updateTodo tid payload)
  todo <- orAbortNotFound "Todo not found" mTodo
  ok todo

destroy :: AppHandler
destroy req = do
  tid <- requireParam @Int64 "id" req
  svc <- resolve @TodoService
  deleted <- liftIO (svc.deleteTodo tid)
  if deleted
    then noContent
    else abortNotFound "Todo not found"

resource :: AppResource
resource =
  emptyResource
    { index = Just index
    , show = Just showTodo
    , store = Just store
    , update = Just update
    , destroy = Just destroy
    }

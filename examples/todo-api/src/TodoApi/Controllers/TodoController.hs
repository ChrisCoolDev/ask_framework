module TodoApi.Controllers.TodoController
  ( index
  , showTodo
  , store
  , update
  , destroy
  ) where

import Ask
  ( Handler
  , Has
  , abortBadRequest
  , abortNotFound
  , created
  , inject
  , liftIO
  , noContent
  , ok
  , orAbortNotFound
  , queryParamAs
  , requireParam
  , validatedJsonBody
  )
import Data.Int (Int64)
import TodoApi.Domain.Todo (validateCreateTodo, validateUpdateTodo)
import TodoApi.Services.TodoService (TodoService (..))

index :: Has TodoService env => Handler env
index req = case queryParamAs @Bool "completed" req of
  Left errMsg -> abortBadRequest errMsg
  Right mCompleted -> do
    svc <- inject @TodoService
    todos <- liftIO (svc.listTodos mCompleted)
    ok todos

showTodo :: Has TodoService env => Handler env
showTodo req = do
  tid <- requireParam @Int64 "id" req
  svc <- inject @TodoService
  mTodo <- liftIO (svc.getTodo tid)
  todo <- orAbortNotFound "Todo not found" mTodo
  ok todo

store :: Has TodoService env => Handler env
store req = do
  payload <- validatedJsonBody validateCreateTodo req
  svc <- inject @TodoService
  todo <- liftIO (svc.createTodo payload)
  created todo

update :: Has TodoService env => Handler env
update req = do
  tid <- requireParam @Int64 "id" req
  payload <- validatedJsonBody validateUpdateTodo req
  svc <- inject @TodoService
  mTodo <- liftIO (svc.updateTodo tid payload)
  todo <- orAbortNotFound "Todo not found" mTodo
  ok todo

destroy :: Has TodoService env => Handler env
destroy req = do
  tid <- requireParam @Int64 "id" req
  svc <- inject @TodoService
  deleted <- liftIO (svc.deleteTodo tid)
  if deleted
    then noContent
    else abortNotFound "Todo not found"

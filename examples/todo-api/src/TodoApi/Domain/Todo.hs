module TodoApi.Domain.Todo
  ( Todo (..)
  , CreateTodoInput (..)
  , UpdateTodoInput (..)
  , validateCreateTodo
  , validateUpdateTodo
  ) where

import Ask
import Data.Aeson (FromJSON, ToJSON)
import Data.Int (Int64)
import Data.Text (Text)
import GHC.Generics (Generic)

data Todo = Todo
  { id :: !Int64
  , title :: !Text
  , description :: !(Maybe Text)
  , completed :: !Bool
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

instance FromSqlRow Todo where
  fromSqlRow row =
    Todo
      <$> col 0 row
      <*> col 1 row
      <*> col 2 row
      <*> col 3 row

data CreateTodoInput = CreateTodoInput
  { title :: !Text
  , description :: !(Maybe Text)
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data UpdateTodoInput = UpdateTodoInput
  { title :: !(Maybe Text)
  , description :: !(Maybe Text)
  , completed :: !(Maybe Bool)
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

validateCreateTodo :: CreateTodoInput -> Validation ValidationErrors CreateTodoInput
validateCreateTodo raw =
  CreateTodoInput
    <$> field "title" [notBlank, lengthBetween 2 140] raw.title
    <*> optionalField "description" [maxLength 500] raw.description

validateUpdateTodo :: UpdateTodoInput -> Validation ValidationErrors UpdateTodoInput
validateUpdateTodo raw =
  UpdateTodoInput
    <$> optionalField "title" [notBlank, lengthBetween 2 140] raw.title
    <*> optionalField "description" [maxLength 500] raw.description
    <*> pure raw.completed

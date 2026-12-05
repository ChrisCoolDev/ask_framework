module Ask.Validation.Types
  ( ValidationErrors (..)
  , fieldError
  , fieldErrorsList
  , prefixErrors
  , hasErrors
  , errorsFor
  , Validation (..)
  , isSuccess
  , isFailure
  , validationToEither
  , eitherToValidation
  , mapErrors
  , bimapValidation
  , Rule (..)
  ) where

import Data.Aeson (ToJSON (toJSON), object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)

-- | Map of field names to lists of validation failure messages.
newtype ValidationErrors = ValidationErrors
  { fieldErrors :: Map Text [Text]
  }
  deriving stock (Eq, Show)

instance Semigroup ValidationErrors where
  ValidationErrors a <> ValidationErrors b =
    ValidationErrors (Map.unionWith (<>) a b)

instance Monoid ValidationErrors where
  mempty = ValidationErrors Map.empty

instance ToJSON ValidationErrors where
  toJSON errs =
    object
      [ Key.fromText fieldName .= msgs
      | (fieldName, msgs) <- Map.toList errs.fieldErrors
      ]

-- | Construct 'ValidationErrors' for a single field and message.
fieldError :: Text -> Text -> ValidationErrors
fieldError fieldName msg = ValidationErrors (Map.singleton fieldName [msg])

-- | Construct 'ValidationErrors' for a field from a list of messages.
-- An empty list produces 'mempty'.
fieldErrorsList :: Text -> [Text] -> ValidationErrors
fieldErrorsList _ [] = mempty
fieldErrorsList fieldName msgs = ValidationErrors (Map.singleton fieldName msgs)

-- | Prefix every field key with @prefix.@ (useful for nested DTO validation).
prefixErrors :: Text -> ValidationErrors -> ValidationErrors
prefixErrors prefix errs =
  ValidationErrors (Map.mapKeys (\k -> prefix <> "." <> k) errs.fieldErrors)

-- | Check whether any validation errors are present.
hasErrors :: ValidationErrors -> Bool
hasErrors errs = not (Map.null errs.fieldErrors)

-- | Retrieve all error messages for a specific field.
errorsFor :: Text -> ValidationErrors -> [Text]
errorsFor fieldName errs = Map.findWithDefault [] fieldName errs.fieldErrors

-- | Applicative validation result that accumulates errors instead of
-- short-circuiting on the first failure.
data Validation err a
  = Failure !err
  | Success !a
  deriving stock (Eq, Show, Functor)

instance Semigroup err => Applicative (Validation err) where
  pure = Success
  Failure e1 <*> Failure e2 = Failure (e1 <> e2)
  Failure e1 <*> Success _ = Failure e1
  Success _ <*> Failure e2 = Failure e2
  Success f <*> Success a = Success (f a)

isSuccess :: Validation err a -> Bool
isSuccess v = case v of
  Success _ -> True
  Failure _ -> False

isFailure :: Validation err a -> Bool
isFailure = not . isSuccess

validationToEither :: Validation err a -> Either err a
validationToEither v = case v of
  Failure e -> Left e
  Success a -> Right a

eitherToValidation :: Either err a -> Validation err a
eitherToValidation = either Failure Success

mapErrors :: (e1 -> e2) -> Validation e1 a -> Validation e2 a
mapErrors f v = case v of
  Failure e -> Failure (f e)
  Success a -> Success a

bimapValidation :: (e1 -> e2) -> (a -> b) -> Validation e1 a -> Validation e2 b
bimapValidation fe fa v = case v of
  Failure e -> Failure (fe e)
  Success a -> Success (fa a)

-- | Composable validation rule returning a list of error messages (empty if valid).
newtype Rule a = Rule
  { runRule :: a -> [Text]
  }

instance Semigroup (Rule a) where
  Rule r1 <> Rule r2 = Rule (\x -> r1 x <> r2 x)

instance Monoid (Rule a) where
  mempty = Rule (const [])

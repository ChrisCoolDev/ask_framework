module Ask.Validation.Runner
  ( field
  , requiredField
  , optionalField
  , nested
  , validateOrAbort
  , validateOrAbortWith
  ) where

import Ask.Core (AskM, abortUnprocessable)
import Ask.Validation.Types
  ( Rule (..)
  , Validation (..)
  , ValidationErrors
  , fieldError
  , fieldErrorsList
  , mapErrors
  , prefixErrors
  )
import Data.Aeson qualified as Aeson
import Data.Text (Text)

-- | Validate a value against a list of 'Rule's for a named field.
field :: Text -> [Rule a] -> a -> Validation ValidationErrors a
field fieldName rules val =
  let combined = mconcat rules
      msgs = combined.runRule val
   in case msgs of
        [] -> Success val
        _ -> Failure (fieldErrorsList fieldName msgs)

-- | Validate a required 'Maybe' field; 'Nothing' produces @"is required"@.
requiredField :: Text -> [Rule a] -> Maybe a -> Validation ValidationErrors a
requiredField fieldName rules mVal = case mVal of
  Nothing -> Failure (fieldError fieldName "is required")
  Just val -> field fieldName rules val

-- | Validate an optional 'Maybe' field; 'Nothing' succeeds with 'Nothing'.
optionalField :: Text -> [Rule a] -> Maybe a -> Validation ValidationErrors (Maybe a)
optionalField fieldName rules mVal = case mVal of
  Nothing -> Success Nothing
  Just val -> Just <$> field fieldName rules val

-- | Prefix all validation error keys in a nested 'Validation' block.
nested :: Text -> Validation ValidationErrors a -> Validation ValidationErrors a
nested prefix = mapErrors (prefixErrors prefix)

-- | Unwrap a 'Validation' in 'AskM' or abort with HTTP 422
-- (@"Validation failed"@ and structured field errors in @details@).
validateOrAbort :: Validation ValidationErrors a -> AskM env a
validateOrAbort = validateOrAbortWith "Validation failed"

-- | Like 'validateOrAbort', with a custom top-level error message.
validateOrAbortWith :: Text -> Validation ValidationErrors a -> AskM env a
validateOrAbortWith errMsg result = case result of
  Success val -> pure val
  Failure errs -> abortUnprocessable errMsg (Aeson.toJSON errs)

module Ask.Http.ExceptionHandler
  ( ExceptionHandler
  , defaultExceptionHandler
  ) where

import Ask.Core (HttpError (..), mkHttpError)
import Ask.Http.Response (Response, jsonResponse)
import Control.Exception (SomeException, displayException, fromException)
import Data.Aeson qualified as Aeson
import Data.Text qualified as T

-- | Converts uncaught synchronous exceptions into HTTP 'Response' values.
type ExceptionHandler = SomeException -> Response

-- | Default JSON exception handler.
--
-- Renders 'HttpError' values with their status/code/message/details, and
-- renders unexpected exceptions as HTTP 500 (including exception details only
-- when @debugMode@ is 'True').
defaultExceptionHandler :: Bool -> ExceptionHandler
defaultExceptionHandler debugMode ex = case fromException @HttpError ex of
  Just httpErr -> jsonResponse httpErr.status httpErr
  Nothing ->
    let errDetails =
          if debugMode
            then Just (Aeson.String (T.pack (displayException ex)))
            else Nothing
     in jsonResponse
          500
          (mkHttpError 500 "INTERNAL_SERVER_ERROR" "Internal Server Error" errDetails)

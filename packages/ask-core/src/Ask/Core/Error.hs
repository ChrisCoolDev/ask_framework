module Ask.Core.Error
  ( HttpError (..)
  , mkHttpError
  , defaultErrorCode
  , abort
  , abortWith
  , abortWithDetails
  , abortBadRequest
  , abortUnauthorized
  , abortForbidden
  , abortNotFound
  , abortConflict
  , abortUnprocessable
  , abortInternal
  , orAbort
  , orAbortNotFound
  , eitherAbort
  , tryHttpError
  , catchHttpError
  ) where

import Ask.Core.Monad (AskM, liftIO, withRunInIO)
import Control.Exception (Exception, catch, throwIO, try)
import Data.Aeson (ToJSON (toJSON), Value, object, (.=))
import Data.Text (Text)

-- | Structured HTTP error thrown by controllers/services and rendered as JSON.
data HttpError = HttpError
  { status :: Int
  , code :: Text
  , message :: Text
  , details :: Maybe Value
  }
  deriving stock (Eq, Show)

instance Exception HttpError

instance ToJSON HttpError where
  toJSON err =
    object $
      [ "status" .= err.status
      , "code" .= err.code
      , "message" .= err.message
      ]
        <> maybe [] (\d -> ["details" .= d]) err.details

-- | Construct an 'HttpError' explicitly.
mkHttpError :: Int -> Text -> Text -> Maybe Value -> HttpError
mkHttpError errStatus errCode errMessage errDetails =
  HttpError
    { status = errStatus
    , code = errCode
    , message = errMessage
    , details = errDetails
    }

-- | Map common HTTP status codes to default machine-readable error codes.
defaultErrorCode :: Int -> Text
defaultErrorCode s = case s of
  400 -> "BAD_REQUEST"
  401 -> "UNAUTHORIZED"
  403 -> "FORBIDDEN"
  404 -> "NOT_FOUND"
  405 -> "METHOD_NOT_ALLOWED"
  409 -> "CONFLICT"
  422 -> "UNPROCESSABLE_ENTITY"
  429 -> "TOO_MANY_REQUESTS"
  500 -> "INTERNAL_SERVER_ERROR"
  _ -> "HTTP_ERROR"

-- | Abort execution with an HTTP status code and message.
abort :: Int -> Text -> AskM env a
abort errStatus msg =
  abortWith (mkHttpError errStatus (defaultErrorCode errStatus) msg Nothing)

-- | Abort execution with a custom 'HttpError'.
abortWith :: HttpError -> AskM env a
abortWith = liftIO . throwIO

-- | Abort execution with an HTTP status code, message, and structured details.
abortWithDetails :: Int -> Text -> Value -> AskM env a
abortWithDetails errStatus msg errDetails =
  abortWith (mkHttpError errStatus (defaultErrorCode errStatus) msg (Just errDetails))

-- | Abort with HTTP 400 Bad Request.
abortBadRequest :: Text -> AskM env a
abortBadRequest = abort 400

-- | Abort with HTTP 401 Unauthorized.
abortUnauthorized :: Text -> AskM env a
abortUnauthorized = abort 401

-- | Abort with HTTP 403 Forbidden.
abortForbidden :: Text -> AskM env a
abortForbidden = abort 403

-- | Abort with HTTP 404 Not Found.
abortNotFound :: Text -> AskM env a
abortNotFound = abort 404

-- | Abort with HTTP 409 Conflict.
abortConflict :: Text -> AskM env a
abortConflict = abort 409

-- | Abort with HTTP 422 Unprocessable Entity and field/validation details.
abortUnprocessable :: Text -> Value -> AskM env a
abortUnprocessable = abortWithDetails 422

-- | Abort with HTTP 500 Internal Server Error.
abortInternal :: Text -> AskM env a
abortInternal = abort 500

-- | Unwrap a 'Maybe' or abort with the given HTTP status and message.
orAbort :: Int -> Text -> Maybe a -> AskM env a
orAbort errStatus msg = maybe (abort errStatus msg) pure

-- | Unwrap a 'Maybe' or abort with HTTP 404 Not Found.
orAbortNotFound :: Text -> Maybe a -> AskM env a
orAbortNotFound = orAbort 404

-- | Unwrap an 'Either' or abort using the provided error mapper.
eitherAbort :: (e -> HttpError) -> Either e a -> AskM env a
eitherAbort toErr = either (abortWith . toErr) pure

-- | Run an 'AskM' action and capture any thrown 'HttpError'.
tryHttpError :: AskM env a -> AskM env (Either HttpError a)
tryHttpError action = withRunInIO $ \runInIO -> try (runInIO action)

-- | Handle an 'HttpError' thrown within an 'AskM' action.
catchHttpError :: AskM env a -> (HttpError -> AskM env a) -> AskM env a
catchHttpError action handler =
  withRunInIO $ \runInIO ->
    catch (runInIO action) (runInIO . handler)

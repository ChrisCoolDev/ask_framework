module Ask.Http.Middleware
  ( Handler
  , Middleware
  , applyMiddlewares
  , requestLoggerMiddleware
  , bearerAuthMiddleware
  , CorsConfig (..)
  , defaultCorsConfig
  , corsMiddleware
  , defaultMiddlewares
  ) where

import Ask.Core
  ( AskM
  , Has
  , HttpError (..)
  , Logger
  , abortUnauthorized
  , abortWith
  , catchHttpError
  , liftIO
  , logErrorFields
  , logInfoFields
  , withRunInIO
  )
import Ask.Http.Request
  ( HttpMethod (..)
  , Request (..)
  , bearerToken
  , header
  , methodToByteString
  , methodToText
  , withAttribute
  )
import Ask.Http.Response (Response (..), jsonResponse, noContentResponse, withHeader)
import Control.Exception (SomeAsyncException, SomeException, displayException, fromException, throwIO, try)
import Data.Aeson (Value (..))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Typeable (Typeable)
import GHC.Clock (getMonotonicTimeNSec)

-- | Core request handler type in Ask.
type Handler env = Request -> AskM env Response

-- | Onion-style middleware wrapping a downstream 'Handler'.
type Middleware env = Handler env -> Handler env

-- | Compose a list of middlewares around a handler (first element is outermost).
applyMiddlewares :: [Middleware env] -> Handler env -> Handler env
applyMiddlewares mws handler = foldr (\mw acc -> mw acc) handler mws

-- | Log incoming HTTP requests with method, path, status code, and monotonic
-- duration in ms. Unexpected synchronous exceptions are logged at 'Error'
-- level with status 500 before being rethrown to the server exception handler.
requestLoggerMiddleware :: Has Logger env => Middleware env
requestLoggerMiddleware next req = do
  startNs <- liftIO getMonotonicTimeNSec
  resOrEx <- withRunInIO $ \runInIO ->
    try @SomeException (runInIO (next req))
  endNs <- liftIO getMonotonicTimeNSec
  let elapsedMs :: Double
      elapsedMs = fromIntegral (endNs - startNs) / 1e6
  case resOrEx of
    Right res -> do
      logInfoFields
        "HTTP request"
        [ ("method", String (methodToText req.method))
        , ("path", String req.path)
        , ("status", Number (fromIntegral res.status))
        , ("duration_ms", Number (realToFrac elapsedMs))
        ]
      pure res
    Left ex -> case fromException @SomeAsyncException ex of
      Just _ -> liftIO (throwIO ex)
      Nothing -> case fromException @HttpError ex of
        Just httpErr -> do
          logInfoFields
            "HTTP request"
            [ ("method", String (methodToText req.method))
            , ("path", String req.path)
            , ("status", Number (fromIntegral httpErr.status))
            , ("duration_ms", Number (realToFrac elapsedMs))
            ]
          abortWith httpErr
        Nothing -> do
          logErrorFields
            "Unhandled HTTP exception"
            [ ("method", String (methodToText req.method))
            , ("path", String req.path)
            , ("status", Number 500)
            , ("duration_ms", Number (realToFrac elapsedMs))
            , ("error", String (T.pack (displayException ex)))
            ]
          liftIO (throwIO ex)

-- | Authenticate requests via an @Authorization: Bearer <token>@ header and attach
-- the resolved user value to 'Request' attributes via 'withAttribute'.
bearerAuthMiddleware ::
  Typeable user =>
  (Text -> AskM env (Maybe user)) ->
  Middleware env
bearerAuthMiddleware verifyToken next req = case bearerToken req of
  Nothing -> abortUnauthorized "Missing or invalid Authorization Bearer token"
  Just tok -> do
    mUser <- verifyToken tok
    case mUser of
      Nothing -> abortUnauthorized "Invalid or expired Bearer token"
      Just user -> next (withAttribute user req)

-- | Configuration for 'corsMiddleware'.
data CorsConfig = CorsConfig
  { allowedOrigins :: ![BS.ByteString]
  , allowedMethods :: ![HttpMethod]
  , allowedHeaders :: ![BS.ByteString]
  , maxAgeSeconds :: !(Maybe Int)
  }
  deriving stock (Eq, Show)

-- | Permissive default CORS configuration suitable for local APIs.
defaultCorsConfig :: CorsConfig
defaultCorsConfig =
  CorsConfig
    { allowedOrigins = ["*"]
    , allowedMethods = [GET, POST, PUT, PATCH, DELETE, OPTIONS]
    , allowedHeaders = ["Content-Type", "Authorization"]
    , maxAgeSeconds = Just 600
    }

resolveAllowOrigin :: CorsConfig -> Request -> Maybe (BS.ByteString, Bool)
resolveAllowOrigin cfg req
  | "*" `elem` cfg.allowedOrigins = Just ("*", False)
  | otherwise = case header "Origin" req of
      Nothing -> Nothing
      Just originText ->
        let originBytes = TE.encodeUtf8 originText
         in if originBytes `elem` cfg.allowedOrigins
              then Just (originBytes, True)
              else Nothing

-- | Handle CORS preflight @OPTIONS@ requests and attach CORS headers to responses.
corsMiddleware :: CorsConfig -> Middleware env
corsMiddleware cfg next req =
  let mAllowOrigin = resolveAllowOrigin cfg req
      isPreflight =
        req.method == OPTIONS
          && isJust (header "Origin" req)
          && isJust (header "Access-Control-Request-Method" req)
      attachOriginHeader res = case mAllowOrigin of
        Nothing -> res
        Just (originVal, varyOrigin) ->
          let withOrigin = withHeader "Access-Control-Allow-Origin" originVal res
           in if varyOrigin
                then withHeader "Vary" "Origin" withOrigin
                else withOrigin
   in if isPreflight
        then
          let methodsVal = BS.intercalate ", " (map methodToByteString cfg.allowedMethods)
              headersVal = BS.intercalate ", " cfg.allowedHeaders
              base =
                attachOriginHeader
                  ( withHeader
                      "Access-Control-Allow-Headers"
                      headersVal
                      (withHeader "Access-Control-Allow-Methods" methodsVal noContentResponse)
                  )
              finalRes = case cfg.maxAgeSeconds of
                Nothing -> base
                Just secs -> withHeader "Access-Control-Max-Age" (BS8.pack (show secs)) base
           in pure finalRes
        else do
          res <-
            catchHttpError
              (next req)
              (\httpErr -> pure (jsonResponse httpErr.status httpErr))
          pure (attachOriginHeader res)

-- | Standard middleware stack for Ask applications: request logging + default CORS.
defaultMiddlewares :: Has Logger env => [Middleware env]
defaultMiddlewares = [requestLoggerMiddleware, corsMiddleware defaultCorsConfig]

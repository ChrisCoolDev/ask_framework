module Ask.Http.Middleware
  ( Handler
  , Middleware
  , applyMiddlewares
  , exceptionHandlerMiddleware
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
  , LogLevel (..)
  , Logger (..)
  , abortUnauthorized
  , abortWith
  , inject
  , liftIO
  , withRunInIO
  , writeLog
  )
import Ask.Http.ExceptionHandler (ExceptionHandler, defaultExceptionHandler)
import Ask.Http.Request
  ( HttpMethod (..)
  , Request (..)
  , attribute
  , bearerToken
  , header
  , methodToByteString
  , methodToText
  , withAttribute
  )
import Ask.Http.Response (Response (..), noContentResponse, withHeader)
import Control.Exception (SomeAsyncException, SomeException, displayException, fromException, throwIO, try)
import Data.Aeson (Value (..))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Maybe (fromMaybe, isJust)
import Data.Scientific (scientific)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Typeable (Typeable)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)

-- | Core request handler type in Ask.
type Handler env = Request -> AskM env Response

-- | Onion-style middleware wrapping a downstream 'Handler'.
type Middleware env = Handler env -> Handler env

-- | Compose a list of middlewares around a handler (first element is outermost).
applyMiddlewares :: [Middleware env] -> Handler env -> Handler env
applyMiddlewares mws handler = foldr (\mw acc -> mw acc) handler mws

-- | Convert synchronous downstream exceptions (including 'HttpError') into HTTP
-- responses inside the middleware pipeline using the provided 'ExceptionHandler'.
exceptionHandlerMiddleware :: ExceptionHandler -> Middleware env
exceptionHandlerMiddleware exHandler next req = do
  resOrEx <- withRunInIO $ \runInIO ->
    try @SomeException (runInIO (next req))
  case resOrEx of
    Right res -> pure res
    Left ex -> case fromException @SomeAsyncException ex of
      Just _ -> liftIO (throwIO ex)
      Nothing -> pure (exHandler ex)

durationMsScientific :: Word64 -> Word64 -> Value
durationMsScientific startNs endNs =
  Number (scientific (fromIntegral ((endNs - startNs) `div` 10000)) (-2))

-- | Log incoming HTTP requests with method, path, status code, and monotonic
-- duration in ms. Skips clock syscalls and field allocations when 'Info' is
-- below the configured 'Logger' threshold, while still logging 5xx responses
-- and unexpected exceptions at 'Error' level.
requestLoggerMiddleware :: Has Logger env => Middleware env
requestLoggerMiddleware next req = do
  logger <- inject @Logger
  let trackInfo = Info >= logger.minLevel
      trackError = Error >= logger.minLevel
  if not trackInfo && not trackError
    then next req
    else do
      startNs <- if trackInfo then liftIO getMonotonicTimeNSec else pure 0
      resOrEx <- withRunInIO $ \runInIO ->
        try @SomeException (runInIO (next req))
      case resOrEx of
        Right res -> do
          let needsLog = if res.status >= 500 then trackError else trackInfo
          if needsLog
            then do
              durVal <-
                if trackInfo
                  then durationMsScientific startNs <$> liftIO getMonotonicTimeNSec
                  else pure (Number 0)
              let logFields =
                    [ ("method", String (methodToText req.method))
                    , ("path", String req.path)
                    , ("status", Number (fromIntegral res.status))
                    , ("duration_ms", durVal)
                    ]
                  lvl = if res.status >= 500 then Error else Info
              liftIO (writeLog logger lvl "HTTP request" logFields)
            else pure ()
          pure res
        Left ex -> case fromException @SomeAsyncException ex of
          Just _ -> liftIO (throwIO ex)
          Nothing -> case fromException @HttpError ex of
            Just httpErr -> do
              if trackInfo
                then do
                  durVal <- durationMsScientific startNs <$> liftIO getMonotonicTimeNSec
                  liftIO $
                    writeLog
                      logger
                      Info
                      "HTTP request"
                      [ ("method", String (methodToText req.method))
                      , ("path", String req.path)
                      , ("status", Number (fromIntegral httpErr.status))
                      , ("duration_ms", durVal)
                      ]
                else pure ()
              abortWith httpErr
            Nothing -> do
              if trackError
                then do
                  durVal <-
                    if trackInfo
                      then durationMsScientific startNs <$> liftIO getMonotonicTimeNSec
                      else pure (Number 0)
                  liftIO $
                    writeLog
                      logger
                      Error
                      "Unhandled HTTP exception"
                      [ ("method", String (methodToText req.method))
                      , ("path", String req.path)
                      , ("status", Number 500)
                      , ("duration_ms", durVal)
                      , ("error", String (T.pack (displayException ex)))
                      ]
                else pure ()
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
  , allowCredentials :: !Bool
  , exposedHeaders :: ![BS.ByteString]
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
    , allowCredentials = False
    , exposedHeaders = []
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

-- | Handle CORS preflight @OPTIONS@ requests and attach CORS headers to responses
-- (including errors converted via the active 'ExceptionHandler').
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
              withVary =
                if varyOrigin
                  then withHeader "Vary" "Origin" withOrigin
                  else withOrigin
              withCreds =
                if cfg.allowCredentials && originVal /= "*"
                  then withHeader "Access-Control-Allow-Credentials" "true" withVary
                  else withVary
           in if null cfg.exposedHeaders
                then withCreds
                else withHeader "Access-Control-Expose-Headers" (BS.intercalate ", " cfg.exposedHeaders) withCreds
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
          let exHandler = fromMaybe (defaultExceptionHandler False) (attribute @ExceptionHandler req)
          resOrEx <- withRunInIO $ \runInIO ->
            try @SomeException (runInIO (next req))
          res <- case resOrEx of
            Right r -> pure r
            Left ex -> case fromException @SomeAsyncException ex of
              Just _ -> liftIO (throwIO ex)
              Nothing -> pure (exHandler ex)
          pure (attachOriginHeader res)

-- | Standard middleware stack for Ask applications: CORS wrapping request logging.
defaultMiddlewares :: Has Logger env => [Middleware env]
defaultMiddlewares = [corsMiddleware defaultCorsConfig, requestLoggerMiddleware]

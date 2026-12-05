module Ask.Http.Middleware
  ( Handler
  , Middleware
  , applyMiddlewares
  , requestLoggerMiddleware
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
  , abortWith
  , catchHttpError
  , liftIO
  , logInfoFields
  )
import Ask.Http.Request (HttpMethod (..), Request (..), header, methodToByteString, methodToText)
import Ask.Http.Response (Response (..), jsonResponse, noContentResponse, withHeader)
import Data.Aeson (Value (..))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Maybe (isJust)
import Data.Text.Encoding qualified as TE
import Data.Time (diffUTCTime, getCurrentTime)

-- | Core request handler type in Ask.
type Handler env = Request -> AskM env Response

-- | Onion-style middleware wrapping a downstream 'Handler'.
type Middleware env = Handler env -> Handler env

-- | Compose a list of middlewares around a handler (first element is outermost).
applyMiddlewares :: [Middleware env] -> Handler env -> Handler env
applyMiddlewares mws handler = foldr (\mw acc -> mw acc) handler mws

-- | Log incoming HTTP requests with method, path, status code, and duration in ms.
requestLoggerMiddleware :: Has Logger env => Middleware env
requestLoggerMiddleware next req = do
  start <- liftIO getCurrentTime
  resOrErr <-
    catchHttpError
      (Right <$> next req)
      (pure . Left)
  end <- liftIO getCurrentTime
  let elapsedMs :: Double
      elapsedMs = realToFrac (diffUTCTime end start) * 1000
      statusCode = case resOrErr of
        Right res -> res.status
        Left err -> err.status
  logInfoFields
    "HTTP request"
    [ ("method", String (methodToText req.method))
    , ("path", String req.path)
    , ("status", Number (fromIntegral statusCode))
    , ("duration_ms", Number (realToFrac elapsedMs))
    ]
  case resOrErr of
    Right res -> pure res
    Left err -> abortWith err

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

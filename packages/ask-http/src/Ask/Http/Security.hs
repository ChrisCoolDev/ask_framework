module Ask.Http.Security
  ( SecurityHeadersConfig (..)
  , defaultSecurityHeadersConfig
  , securityHeadersMiddleware
  , RateLimitConfig (..)
  , defaultRateLimitConfig
  , defaultRateLimitKey
  , newRateLimitMiddleware
  , CompressionConfig (..)
  , defaultCompressionConfig
  , compressionMiddleware
  ) where

import Ask.Core (mkHttpError)
import Ask.Http.Middleware (Middleware)
import Ask.Http.Request (Request (..), header)
import Ask.Http.Response (Response (..), ResponseStreamBody (..), jsonResponse, withHeader)
import Codec.Compression.GZip qualified as GZip
import Control.Concurrent.STM (atomically, newTVarIO, readTVar, writeTVar)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as BSL
import Data.CaseInsensitive (CI)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)

-- | Configuration for 'securityHeadersMiddleware'.
data SecurityHeadersConfig = SecurityHeadersConfig
  { xContentTypeOptions :: !(Maybe BS.ByteString)
  , xFrameOptions :: !(Maybe BS.ByteString)
  , referrerPolicy :: !(Maybe BS.ByteString)
  , xXssProtection :: !(Maybe BS.ByteString)
  , strictTransportSecurity :: !(Maybe BS.ByteString)
  }
  deriving stock (Eq, Show)

-- | Sensible API security header defaults (HSTS disabled by default for local HTTP).
defaultSecurityHeadersConfig :: SecurityHeadersConfig
defaultSecurityHeadersConfig =
  SecurityHeadersConfig
    { xContentTypeOptions = Just "nosniff"
    , xFrameOptions = Just "DENY"
    , referrerPolicy = Just "no-referrer"
    , xXssProtection = Just "0"
    , strictTransportSecurity = Nothing
    }

withHeaderIfMissing :: CI BS.ByteString -> Maybe BS.ByteString -> Response -> Response
withHeaderIfMissing _ Nothing res = res
withHeaderIfMissing name (Just val) res =
  if isJust (lookup name res.headers)
    then res
    else withHeader name val res

-- | Attach standard HTTP security headers to downstream responses (preserving explicit overrides).
securityHeadersMiddleware :: SecurityHeadersConfig -> Middleware env
securityHeadersMiddleware cfg next req = do
  res <- next req
  pure $
    withHeaderIfMissing "Strict-Transport-Security" cfg.strictTransportSecurity
      . withHeaderIfMissing "X-XSS-Protection" cfg.xXssProtection
      . withHeaderIfMissing "Referrer-Policy" cfg.referrerPolicy
      . withHeaderIfMissing "X-Frame-Options" cfg.xFrameOptions
      . withHeaderIfMissing "X-Content-Type-Options" cfg.xContentTypeOptions
      $ res

-- | Configuration for the in-memory STM sliding-window 'newRateLimitMiddleware'.
data RateLimitConfig = RateLimitConfig
  { maxRequests :: !Int
  , windowSeconds :: !Int
  , keyExtractor :: !(Request -> Text)
  }

-- | Default client key extractor using @X-Forwarded-For@ or @X-Real-IP@, falling back to @"global"@.
defaultRateLimitKey :: Request -> Text
defaultRateLimitKey req = case header "X-Forwarded-For" req of
  Just xff ->
    let firstIp = T.strip (fst (T.breakOn "," xff))
     in if T.null firstIp then "global" else firstIp
  Nothing -> case header "X-Real-IP" req of
    Just realIp ->
      let trimmed = T.strip realIp
       in if T.null trimmed then "global" else trimmed
    Nothing -> "global"

-- | Default rate limit configuration: 100 requests per 60 seconds.
defaultRateLimitConfig :: RateLimitConfig
defaultRateLimitConfig =
  RateLimitConfig
    { maxRequests = 100
    , windowSeconds = 60
    , keyExtractor = defaultRateLimitKey
    }

-- | Create a thread-safe in-memory STM rate-limiting middleware returning
-- HTTP 429 TOO_MANY_REQUESTS with @Retry-After@, @X-RateLimit-Limit@, and
-- @X-RateLimit-Remaining@ headers.
newRateLimitMiddleware :: RateLimitConfig -> IO (Middleware env)
newRateLimitMiddleware cfg = do
  bucketsRef <- newTVarIO (Map.empty :: Map.Map Text (Int, Word64))
  let limit = max 1 cfg.maxRequests
      winSecs = max 1 cfg.windowSeconds
      windowNs = fromIntegral winSecs * 1_000_000_000 :: Word64
      limitBs = BS8.pack (show limit)

  pure $ \next req -> do
    let key = cfg.keyExtractor req
    nowNs <- liftIO getMonotonicTimeNSec
    (allowed, remaining, retrySecs) <- liftIO $ atomically $ do
      buckets0 <- readTVar bucketsRef
      let buckets =
            if Map.size buckets0 > 1024
              then Map.filter (\(_, startNs) -> nowNs - startNs < windowNs) buckets0
              else buckets0
      case Map.lookup key buckets of
        Nothing -> do
          writeTVar bucketsRef (Map.insert key (1, nowNs) buckets)
          pure (True, max 0 (limit - 1), 0)
        Just (cnt, startNs)
          | nowNs - startNs >= windowNs -> do
              writeTVar bucketsRef (Map.insert key (1, nowNs) buckets)
              pure (True, max 0 (limit - 1), 0)
          | cnt >= limit -> do
              let elapsedNs = nowNs - startNs
                  remNs = if windowNs > elapsedNs then windowNs - elapsedNs else 0
                  retryS = max 1 (fromIntegral ((remNs + 999_999_999) `div` 1_000_000_000) :: Int)
              whenChanged buckets0 buckets (writeTVar bucketsRef buckets)
              pure (False, 0, retryS)
          | otherwise -> do
              let nextCnt = cnt + 1
              writeTVar bucketsRef (Map.insert key (nextCnt, startNs) buckets)
              pure (True, max 0 (limit - nextCnt), 0)

    if allowed
      then do
        res <- next req
        pure
          ( withHeader
              "X-RateLimit-Remaining"
              (BS8.pack (show remaining))
              (withHeader "X-RateLimit-Limit" limitBs res)
          )
      else do
        let errRes =
              jsonResponse
                429
                (mkHttpError 429 "TOO_MANY_REQUESTS" "Too Many Requests" Nothing)
        pure
          ( withHeader
              "Retry-After"
              (BS8.pack (show retrySecs))
              ( withHeader
                  "X-RateLimit-Remaining"
                  "0"
                  (withHeader "X-RateLimit-Limit" limitBs errRes)
              )
          )
  where
    whenChanged orig pruned act
      | Map.size orig == Map.size pruned = pure ()
      | otherwise = act

-- | Configuration for 'compressionMiddleware'.
data CompressionConfig = CompressionConfig
  { minBytes :: !Int
  }
  deriving stock (Eq, Show)

-- | Default gzip compression threshold: 1024 bytes.
defaultCompressionConfig :: CompressionConfig
defaultCompressionConfig = CompressionConfig {minBytes = 1024}

acceptsGzip :: Request -> Bool
acceptsGzip req = case header "Accept-Encoding" req of
  Nothing -> False
  Just enc -> "gzip" `T.isInfixOf` T.toLower enc

-- | Compress buffered HTTP responses with gzip when the client sends
-- @Accept-Encoding: gzip@ and the response meets 'minBytes'. Streaming and
-- zero-copy file responses are passed through untouched.
compressionMiddleware :: CompressionConfig -> Middleware env
compressionMiddleware cfg next req = do
  res <- next req
  if not (acceptsGzip req)
    || res.status == 204
    || res.status == 304
    || isJust (lookup "Content-Encoding" res.headers)
    then pure res
    else case res.streamBody of
      Just (StreamChunks _) -> pure res
      Just (StreamFile _ _) -> pure res
      _ ->
        let rawBody = res.body
         in if BSL.length rawBody < fromIntegral (max 0 cfg.minBytes)
              then pure res
              else
                let compressed = GZip.compress rawBody
                    resWithBody =
                      res
                        { body = compressed
                        , streamBody = Nothing
                        }
                 in pure
                      ( withHeader
                          "Vary"
                          "Accept-Encoding"
                          (withHeader "Content-Encoding" "gzip" resWithBody)
                      )

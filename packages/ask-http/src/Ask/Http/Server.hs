{-# LANGUAGE CPP #-}

module Ask.Http.Server
  ( ServerConfig (..)
  , defaultServerConfig
  , warpSettingsFromConfig
  , fromWaiRequest
  , fromWaiRequestLazy
  , toWaiResponse
  , toWaiApplicationWith
  , toWaiApplication
  , runServerWith
  , runServer
  ) where

import Ask.Core (HttpError (..), abortNotFound, mkHttpError, runAskM)
import Ask.Http.ExceptionHandler (ExceptionHandler, defaultExceptionHandler)
import Ask.Http.Middleware (Middleware, applyMiddlewares)
import Ask.Http.Request
  ( BodyStream (..)
  , HttpMethod (GET, HEAD)
  , Request (..)
  , RequestAttributes
  , emptyAttributes
  , insertAttribute
  , methodFromByteString
  , methodToText
  , readBodyBounded
  )
import Ask.Http.Response (Response (..), ResponseStreamBody (..), jsonResponse, withHeader)
import Ask.Http.Router (RouteMatch (..), Router, matchRoute)
import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, toException, try)
import Data.Bifunctor (bimap)
import Data.ByteString.Builder qualified as BSB
import Data.ByteString.Lazy qualified as BSL
import Data.IORef (newIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.String (fromString)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.HTTP.Types qualified as HT
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp

#ifndef mingw32_HOST_OS
import System.Posix.Signals (Handler (CatchOnce), installHandler, sigINT, sigTERM)
#endif

-- | Configuration for the WAI/Warp HTTP server.
data ServerConfig = ServerConfig
  { host :: !String
  , port :: !Int
  , maxBodyBytes :: !Int
  , requestTimeoutSeconds :: !Int
  , gracefulShutdownTimeout :: !Int
  , debugMode :: !Bool
  , exceptionHandler :: !(Maybe ExceptionHandler)
  }

-- | Sensible default server configuration (host @"*"@, port 8080, 1 MiB body
-- limit, 30s request timeout, 15s graceful shutdown timeout, non-debug).
defaultServerConfig :: ServerConfig
defaultServerConfig =
  ServerConfig
    { host = "*"
    , port = 8080
    , maxBodyBytes = 1024 * 1024
    , requestTimeoutSeconds = 30
    , gracefulShutdownTimeout = 15
    , debugMode = False
    , exceptionHandler = Nothing
    }

installShutdownSignals :: IO () -> IO ()
#ifndef mingw32_HOST_OS
installShutdownSignals closeSocket = do
  _ <- installHandler sigTERM (CatchOnce closeSocket) Nothing
  _ <- installHandler sigINT (CatchOnce closeSocket) Nothing
  pure ()
#else
installShutdownSignals _ = pure ()
#endif

-- | Build Warp 'Warp.Settings' from 'ServerConfig' with timeouts and SIGTERM/SIGINT graceful shutdown.
warpSettingsFromConfig :: ServerConfig -> Warp.Settings
warpSettingsFromConfig cfg =
  Warp.setPort cfg.port $
    Warp.setHost (fromString cfg.host) $
      Warp.setTimeout cfg.requestTimeoutSeconds $
        Warp.setGracefulShutdownTimeout (Just cfg.gracefulShutdownTimeout) $
          Warp.setInstallShutdownHandler installShutdownSignals Warp.defaultSettings

mkRequestMeta :: Wai.Request -> (T.Text, [T.Text], Map.Map T.Text (Maybe T.Text))
mkRequestMeta waiReq =
  let segs = filter (not . T.null) (Wai.pathInfo waiReq)
      normalizedPath = "/" <> T.intercalate "/" segs
      rawQuery = Wai.queryString waiReq
      qParams =
        if null rawQuery
          then Map.empty
          else
            Map.fromList
              ( map
                  (bimap TE.decodeUtf8Lenient (fmap TE.decodeUtf8Lenient))
                  rawQuery
              )
   in (normalizedPath, segs, qParams)

-- | Convert a WAI 'Wai.Request' into an Ask 'Request', eagerly reading the body
-- up to @maxBytes@.
fromWaiRequest :: Int -> Wai.Request -> IO (Either HttpError Request)
fromWaiRequest maxBytes waiReq = do
  let rawVerb = Wai.requestMethod waiReq
  case methodFromByteString rawVerb of
    Nothing ->
      pure
        ( Left
            ( mkHttpError
                405
                "METHOD_NOT_ALLOWED"
                "Unsupported HTTP method"
                Nothing
            )
        )
    Just m -> do
      bodyRes <- readBodyBounded maxBytes (Wai.getRequestBodyChunk waiReq)
      case bodyRes of
        Left err -> pure (Left err)
        Right bodyBytes ->
          let (normalizedPath, segs, qParams) = mkRequestMeta waiReq
           in pure
                ( Right
                    Request
                      { method = m
                      , rawMethod = rawVerb
                      , path = normalizedPath
                      , pathSegments = segs
                      , headers = Wai.requestHeaders waiReq
                      , queryParams = qParams
                      , routeParams = Map.empty
                      , body = bodyBytes
                      , bodySource = Nothing
                      , attributes = emptyAttributes
                      }
                )

-- | Convert a WAI 'Wai.Request' into an Ask 'Request' lazily without reading
-- any body bytes upfront, allowing routing, auth, and streaming handlers to
-- inspect headers or stream large payloads in O(1) memory.
fromWaiRequestLazy :: Int -> Wai.Request -> IO (Either HttpError Request)
fromWaiRequestLazy = fromWaiRequestLazyWith emptyAttributes

fromWaiRequestLazyWith :: RequestAttributes -> Int -> Wai.Request -> IO (Either HttpError Request)
fromWaiRequestLazyWith baseAttrs maxBytes waiReq = do
  let rawVerb = Wai.requestMethod waiReq
  case methodFromByteString rawVerb of
    Nothing ->
      pure
        ( Left
            ( mkHttpError
                405
                "METHOD_NOT_ALLOWED"
                "Unsupported HTTP method"
                Nothing
            )
        )
    Just m -> do
      let (normalizedPath, segs, qParams) = mkRequestMeta waiReq
      mStream <- case Wai.requestBodyLength waiReq of
        Wai.KnownLength 0 | m == GET || m == HEAD -> pure Nothing
        _ -> do
          consumedRef <- newIORef Nothing
          pure $
            Just
              BodyStream
                { nextChunk = Wai.getRequestBodyChunk waiReq
                , maxBytes = maxBytes
                , consumedRef = consumedRef
                }
      pure
        ( Right
            Request
              { method = m
              , rawMethod = rawVerb
              , path = normalizedPath
              , pathSegments = segs
              , headers = Wai.requestHeaders waiReq
              , queryParams = qParams
              , routeParams = Map.empty
              , body = BSL.empty
              , bodySource = mStream
              , attributes = baseAttrs
              }
        )

statusFromCode :: Int -> HT.Status
statusFromCode code = case code of
  200 -> HT.status200
  201 -> HT.status201
  204 -> HT.status204
  400 -> HT.status400
  401 -> HT.status401
  403 -> HT.status403
  404 -> HT.status404
  405 -> HT.status405
  409 -> HT.status409
  413 -> HT.status413
  422 -> HT.status422
  429 -> HT.status429
  500 -> HT.status500
  501 -> HT.status501
  _ -> HT.mkStatus code ""

-- | Convert an Ask 'Response' into a WAI 'Wai.Response' (supporting buffered,
-- builder-backed, streaming, SSE, and zero-copy file responses).
toWaiResponse :: Response -> Wai.Response
toWaiResponse res =
  let statusCode = statusFromCode res.status
   in case res.streamBody of
        Nothing -> Wai.responseLBS statusCode res.headers res.body
        Just (StreamBuilder b) -> Wai.responseBuilder statusCode res.headers b
        Just (StreamChunks writer) ->
          Wai.responseStream statusCode res.headers $ \writeBuilder flush ->
            writer (writeBuilder . BSB.byteString) flush
        Just (StreamFile path mPart) ->
          Wai.responseFile statusCode res.headers path mPart

-- | Build a WAI 'Wai.Application' from Ask config, environment, global
-- middlewares, and router.
toWaiApplicationWith ::
  ServerConfig ->
  env ->
  [Middleware env] ->
  Router env ->
  Wai.Application
toWaiApplicationWith cfg env globalMiddlewares router =
  let exHandler = fromMaybe (defaultExceptionHandler cfg.debugMode) cfg.exceptionHandler
      baseAttrs = insertAttribute exHandler emptyAttributes
      coreHandler r = case matchRoute router r.method r.pathSegments of
        RouteFound params handler -> handler (r {routeParams = params})
        MethodNotAllowed allowed ->
          let allowHeader = TE.encodeUtf8 (T.intercalate ", " (map methodToText allowed))
              errBody = mkHttpError 405 "METHOD_NOT_ALLOWED" "Method Not Allowed" Nothing
           in pure (withHeader "Allow" allowHeader (jsonResponse 405 errBody))
        RouteNotFound -> abortNotFound "Route not found"
      pipeline = applyMiddlewares globalMiddlewares coreHandler
   in \waiReq respond -> do
        reqOrErr <- fromWaiRequestLazyWith baseAttrs cfg.maxBodyBytes waiReq
        askRes <- case reqOrErr of
          Left httpErr -> pure (exHandler (toException httpErr))
          Right req -> do
            result <- try @SomeException (runAskM env (pipeline req))
            case result of
              Right res -> pure res
              Left ex -> case fromException @SomeAsyncException ex of
                Just _ -> throwIO ex
                Nothing -> pure (exHandler ex)
        respond (toWaiResponse askRes)

-- | Build a WAI 'Wai.Application' using 'defaultServerConfig'.
toWaiApplication :: env -> [Middleware env] -> Router env -> Wai.Application
toWaiApplication = toWaiApplicationWith defaultServerConfig

-- | Start Warp using an explicit 'ServerConfig' with timeouts and graceful shutdown.
runServerWith :: ServerConfig -> env -> [Middleware env] -> Router env -> IO ()
runServerWith cfg env globalMiddlewares router =
  Warp.runSettings (warpSettingsFromConfig cfg) (toWaiApplicationWith cfg env globalMiddlewares router)

-- | Start Warp on the specified port with 'defaultServerConfig'.
runServer :: Int -> env -> [Middleware env] -> Router env -> IO ()
runServer portNum = runServerWith (defaultServerConfig {port = portNum})

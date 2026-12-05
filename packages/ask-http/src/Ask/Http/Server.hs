module Ask.Http.Server
  ( ServerConfig (..)
  , defaultServerConfig
  , fromWaiRequest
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
  ( Request (..)
  , methodFromByteString
  , methodToText
  )
import Ask.Http.Response (Response (..), jsonResponse, withHeader)
import Ask.Http.Router (RouteMatch (..), Router, matchRoute)
import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Data.Bifunctor (bimap)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.HTTP.Types qualified as HT
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp

-- | Configuration for the WAI/Warp HTTP server.
data ServerConfig = ServerConfig
  { port :: !Int
  , maxBodyBytes :: !Int
  , debugMode :: !Bool
  , exceptionHandler :: !(Maybe ExceptionHandler)
  }

-- | Sensible default server configuration (port 8080, 1 MiB body limit, non-debug).
defaultServerConfig :: ServerConfig
defaultServerConfig =
  ServerConfig
    { port = 8080
    , maxBodyBytes = 1024 * 1024
    , debugMode = False
    , exceptionHandler = Nothing
    }

readBodyBounded :: Int -> IO BS.ByteString -> IO (Either HttpError BSL.ByteString)
readBodyBounded limit nextChunk = go 0 []
  where
    go total chunks = do
      chunk <- nextChunk
      if BS.null chunk
        then pure (Right (BSL.fromChunks (reverse chunks)))
        else
          let newTotal = total + BS.length chunk
           in if newTotal > limit
                then
                  pure
                    ( Left
                        ( mkHttpError
                            413
                            "PAYLOAD_TOO_LARGE"
                            "Request body exceeds maximum allowed size"
                            Nothing
                        )
                    )
                else go newTotal (chunk : chunks)

-- | Convert a WAI 'Wai.Request' into an Ask 'Request', enforcing a body size limit.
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
          let segs = filter (not . T.null) (Wai.pathInfo waiReq)
              normalizedPath = "/" <> T.intercalate "/" segs
              qParams =
                Map.fromList
                  ( map
                      (bimap TE.decodeUtf8Lenient (fmap TE.decodeUtf8Lenient))
                      (Wai.queryString waiReq)
                  )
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
                      }
                )

-- | Convert an Ask 'Response' into a WAI 'Wai.Response'.
toWaiResponse :: Response -> Wai.Response
toWaiResponse res =
  Wai.responseLBS (HT.mkStatus res.status "") res.headers res.body

-- | Build a WAI 'Wai.Application' from Ask config, environment, global
-- middlewares, and router.
toWaiApplicationWith ::
  ServerConfig ->
  env ->
  [Middleware env] ->
  Router env ->
  Wai.Application
toWaiApplicationWith cfg env globalMiddlewares router waiReq respond = do
  let exHandler = fromMaybe (defaultExceptionHandler cfg.debugMode) cfg.exceptionHandler
  reqOrErr <- fromWaiRequest cfg.maxBodyBytes waiReq
  askRes <- case reqOrErr of
    Left httpErr -> pure (jsonResponse httpErr.status httpErr)
    Right req -> do
      let coreHandler r = case matchRoute router r.method r.pathSegments of
            RouteFound params handler -> handler (r {routeParams = params})
            MethodNotAllowed allowed ->
              let allowHeader = TE.encodeUtf8 (T.intercalate ", " (map methodToText allowed))
                  errBody = mkHttpError 405 "METHOD_NOT_ALLOWED" "Method Not Allowed" Nothing
               in pure (withHeader "Allow" allowHeader (jsonResponse 405 errBody))
            RouteNotFound -> abortNotFound "Route not found"
          pipeline = applyMiddlewares globalMiddlewares coreHandler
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

-- | Start Warp using an explicit 'ServerConfig'.
runServerWith :: ServerConfig -> env -> [Middleware env] -> Router env -> IO ()
runServerWith cfg env globalMiddlewares router =
  Warp.run cfg.port (toWaiApplicationWith cfg env globalMiddlewares router)

-- | Start Warp on the specified port with 'defaultServerConfig'.
runServer :: Int -> env -> [Middleware env] -> Router env -> IO ()
runServer portNum = runServerWith (defaultServerConfig {port = portNum})

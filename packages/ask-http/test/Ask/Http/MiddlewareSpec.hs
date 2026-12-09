module Ask.Http.MiddlewareSpec (spec) where

import Ask.Core
  ( AskM
  , Has (..)
  , HttpError (..)
  , LogEntry (..)
  , LogLevel (..)
  , Logger
  , abortNotFound
  , abortUnauthorized
  , abortUnprocessable
  , liftIO
  , mkMemoryLogger
  , runAskM
  , tryHttpError
  )
import Ask.Http.ExceptionHandler (ExceptionHandler)
import Ask.Http.Middleware
import Ask.Http.Request (HttpMethod (..), emptyRequest, requireAttribute, withAttribute)
import Ask.Http.Request qualified as Req
import Ask.Http.Response (Response (..), jsonResponse, text, withHeader)
import Control.Exception (SomeException, try)
import Data.Aeson (Value (..), object, (.=))
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

newtype TestEnv = TestEnv
  { logger :: Logger
  }

instance Has Logger TestEnv where
  getDep env = env.logger

spec :: Spec
spec = describe "Ask.Http.Middleware" $ do
  it "executes middlewares in onion order and supports short-circuiting" $ do
    logRef <- newIORef ([] :: [String])
    let record step = modifyIORef' logRef (++ [step])
        mw1 next req = do
          liftIO (record "mw1:before")
          res <- next req
          liftIO (record "mw1:after")
          pure res
        mw2 next req = do
          liftIO (record "mw2:before")
          res <- next req
          liftIO (record "mw2:after")
          pure res
        handler _ = do
          liftIO (record "handler")
          text 200 "done"

    res <- runAskM () (applyMiddlewares [mw1, mw2] handler (emptyRequest GET "/"))
    res.status `shouldBe` 200
    events <- readIORef logRef
    events `shouldBe` ["mw1:before", "mw2:before", "handler", "mw2:after", "mw1:after"]

    -- Short-circuiting auth middleware prevents downstream handler from executing
    logRef2 <- newIORef ([] :: [String])
    let authGuard _ _ = abortUnauthorized "Missing token"
        guarded = applyMiddlewares [authGuard] (\_ -> liftIO (modifyIORef' logRef2 (++ ["ran"])) >> text 200 "ok")
    blocked <- runAskM () (tryHttpError (guarded (emptyRequest GET "/private")))
    blocked `shouldBe` Left (HttpError 401 "UNAUTHORIZED" "Missing token" Nothing)
    ranEvents <- readIORef logRef2
    ranEvents `shouldBe` []

  it "logs 200 and aborted 404 requests with requestLoggerMiddleware" $ do
    (memLogger, readLogs) <- mkMemoryLogger Debug
    let env = TestEnv {logger = memLogger}
        okHandler = requestLoggerMiddleware (\_ -> text 200 "ok")
        notFoundHandler = requestLoggerMiddleware (\_ -> abortNotFound "missing")

    _ <- runAskM env (okHandler (emptyRequest GET "/todos"))
    _ <- runAskM env (tryHttpError (notFoundHandler (emptyRequest GET "/nope")))

    entries <- readLogs
    length entries `shouldBe` 2
    case entries of
      [e1, e2] -> do
        e1.level `shouldBe` Info
        e1.message `shouldBe` "HTTP request"
        lookup "method" e1.fields `shouldBe` Just (String "GET")
        lookup "path" e1.fields `shouldBe` Just (String "/todos")
        lookup "status" e1.fields `shouldBe` Just (Number 200)
        lookup "status" e2.fields `shouldBe` Just (Number 404)
      _ -> fail "expected 2 log entries"

  it "handles CORS preflight OPTIONS and normal requests" $ do
    let mw = corsMiddleware defaultCorsConfig (\_ -> text 200 "ok" >>= \r -> pure (withHeader "X-Handler" "yes" r))
        preflightReq =
          (emptyRequest OPTIONS "/todos")
            { Req.headers =
                [ ("Origin", "https://app.example.com")
                , ("Access-Control-Request-Method", "POST")
                ]
            }
    preRes <- runAskM () (mw preflightReq)
    preRes.status `shouldBe` 204
    lookup "Access-Control-Allow-Origin" preRes.headers `shouldBe` Just "*"
    lookup "Access-Control-Allow-Methods" preRes.headers
      `shouldBe` Just "GET, POST, PUT, PATCH, DELETE, OPTIONS"
    lookup "X-Handler" preRes.headers `shouldBe` Nothing

    let normalReq =
          (emptyRequest GET "/todos")
            {Req.headers = [("Origin", "https://app.example.com")]}
    normRes <- runAskM () (mw normalReq)
    normRes.status `shouldBe` 200
    lookup "Access-Control-Allow-Origin" normRes.headers `shouldBe` Just "*"
    lookup "X-Handler" normRes.headers `shouldBe` Just "yes"

  it "attaches CORS headers to 404 and 422 HttpError responses" $ do
    let mw404 = corsMiddleware defaultCorsConfig (\_ -> abortNotFound "Book not found")
        mw422 = corsMiddleware defaultCorsConfig (\_ -> abortUnprocessable "Validation failed" (object []))
        req404 = (emptyRequest GET "/books/999") {Req.headers = [("Origin", "http://localhost:5173")]}
        req422 = (emptyRequest POST "/books") {Req.headers = [("Origin", "http://localhost:5173")]}

    res404 <- runAskM () (mw404 req404)
    res404.status `shouldBe` 404
    lookup "Access-Control-Allow-Origin" res404.headers `shouldBe` Just "*"

    res422 <- runAskM () (mw422 req422)
    res422.status `shouldBe` 422
    lookup "Access-Control-Allow-Origin" res422.headers `shouldBe` Just "*"

  it "logs unexpected exceptions at Error level with status 500 before rethrowing" $ do
    (memLogger, readLogs) <- mkMemoryLogger Debug
    let env = TestEnv {logger = memLogger}
        boomHandler = requestLoggerMiddleware (\_ -> liftIO (ioError (userError "boom db")))
    res <- try @SomeException (runAskM env (boomHandler (emptyRequest GET "/explode")))
    case res of
      Left _ -> pure ()
      Right _ -> fail "expected SomeException to propagate"
    entries <- readLogs
    length entries `shouldBe` 1
    case entries of
      [e] -> do
        e.level `shouldBe` Error
        e.message `shouldBe` "Unhandled HTTP exception"
        lookup "status" e.fields `shouldBe` Just (Number 500)
        lookup "path" e.fields `shouldBe` Just (String "/explode")
        lookup "error" e.fields `shouldSatisfy` (/= Nothing)
      _ -> fail "expected 1 error log entry"

  it "authenticates Bearer tokens and attaches typed user context via bearerAuthMiddleware" $ do
    let verify :: Text -> AskM () (Maybe Text)
        verify tok = pure (if tok == "secret-123" then Just "user-42" else Nothing)
        mw = bearerAuthMiddleware verify (\req -> requireAttribute @Text req >>= text 200)

    noHdr <- runAskM () (tryHttpError (mw (emptyRequest GET "/me")))
    either (.status) (const 0) noHdr `shouldBe` 401

    badTok <-
      runAskM
        ()
        (tryHttpError (mw ((emptyRequest GET "/me") {Req.headers = [("Authorization", "Bearer wrong")]})))
    either (.status) (const 0) badTok `shouldBe` 401

    okRes <- runAskM () (mw ((emptyRequest GET "/me") {Req.headers = [("Authorization", "Bearer secret-123")]}))
    okRes.status `shouldBe` 200
    okRes.body `shouldBe` "user-42"

  it "respects custom ExceptionHandler, allowCredentials, exposedHeaders, and 500 CORS headers" $ do
    let customExHandler :: ExceptionHandler
        customExHandler _ = jsonResponse 418 (object ["custom" .= True])
        strictCors =
          defaultCorsConfig
            { allowedOrigins = ["https://app.example.com"]
            , allowCredentials = True
            , exposedHeaders = ["X-Request-Id", "X-RateLimit-Remaining"]
            }
        mw = corsMiddleware strictCors (\_ -> abortNotFound "ignored")
        req404 =
          withAttribute customExHandler $
            (emptyRequest GET "/missing") {Req.headers = [("Origin", "https://app.example.com")]}
    res404 <- runAskM () (mw req404)
    res404.status `shouldBe` 418
    lookup "Access-Control-Allow-Origin" res404.headers `shouldBe` Just "https://app.example.com"
    lookup "Vary" res404.headers `shouldBe` Just "Origin"
    lookup "Access-Control-Allow-Credentials" res404.headers `shouldBe` Just "true"
    lookup "Access-Control-Expose-Headers" res404.headers `shouldBe` Just "X-Request-Id, X-RateLimit-Remaining"

    -- Wildcard CORS must never emit Access-Control-Allow-Credentials: true
    let wildcardCreds = defaultCorsConfig {allowCredentials = True}
        mwWildcard = corsMiddleware wildcardCreds (\_ -> text 200 "ok")
        reqWild = (emptyRequest GET "/ok") {Req.headers = [("Origin", "https://app.example.com")]}
    resWild <- runAskM () (mwWildcard reqWild)
    lookup "Access-Control-Allow-Origin" resWild.headers `shouldBe` Just "*"
    lookup "Access-Control-Allow-Credentials" resWild.headers `shouldBe` Nothing

    -- Unhandled 500 inside defaultMiddlewares logs error AND keeps CORS headers
    (memLogger, readLogs) <- mkMemoryLogger Debug
    let env = TestEnv {logger = memLogger}
        pipeline = applyMiddlewares defaultMiddlewares (\_ -> liftIO (ioError (userError "boom 500")))
        req500 = (emptyRequest GET "/boom") {Req.headers = [("Origin", "http://localhost:5173")]}
    res500 <- runAskM env (pipeline req500)
    res500.status `shouldBe` 500
    lookup "Access-Control-Allow-Origin" res500.headers `shouldBe` Just "*"
    entries <- readLogs
    map (.level) entries `shouldBe` [Error]

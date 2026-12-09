{-# LANGUAGE DeriveAnyClass #-}

module Ask.Http.ServerSpec (spec) where

import Ask.Core
  ( Has (..)
  , Logger
  , abortNotFound
  , inject
  , liftIO
  , mkMemoryLogger
  )
import Ask.Http.Middleware (bearerAuthMiddleware, corsMiddleware, defaultCorsConfig, defaultMiddlewares, requestLoggerMiddleware)
import Ask.Http.Request (jsonBody, requireAttribute, requireParam, streamBodyWithLimit, validatedJsonBody)
import Ask.Validation (Validation, ValidationErrors, email, field, minLength, minValue, notBlank)
import Ask.Http.Response (created, fileResponse, jsonResponse, ok, sse, stream)
import Ask.Http.Router (Router, buildRouter, get, group, post, useMiddleware)
import Ask.Http.Server (ServerConfig (..), defaultServerConfig, toWaiApplicationWith)
import Control.Exception (bracket)
import Data.Aeson (FromJSON, ToJSON, Value (..), decode, encode, object, (.=))
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import GHC.Generics (Generic)
import Network.HTTP.Types qualified as HT
import Network.Wai qualified as Wai
import Network.Wai.Test (SRequest (..), SResponse (..), defaultRequest, runSession, setPath, srequest)
import System.Directory (doesFileExist, getTemporaryDirectory, removeFile)
import System.IO (hClose, openTempFile)
import Test.Hspec (Spec, describe, it, shouldBe)

data Todo = Todo
  { id :: !Int
  , title :: !Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

newtype CreateTodoBody = CreateTodoBody
  { title :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data RegisterUserBody = RegisterUserBody
  { name :: Text
  , email :: Text
  , age :: Int
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

validateRegisterUser :: RegisterUserBody -> Validation ValidationErrors RegisterUserBody
validateRegisterUser raw =
  RegisterUserBody
    <$> field "name" [notBlank, minLength 2] raw.name
    <*> field "email" [email] raw.email
    <*> field "age" [minValue 18] raw.age

data TodoStore = TodoStore
  { findById :: Int -> IO (Maybe Todo)
  , create :: Text -> IO Todo
  }

data AppEnv = AppEnv
  { logger :: Logger
  , store :: TodoStore
  }

instance Has Logger AppEnv where
  getDep env = env.logger

instance Has TodoStore AppEnv where
  getDep env = env.store

makeEnv :: IO (AppEnv, IO Int)
makeEnv = do
  (memLogger, readLogs) <- mkMemoryLogger minBound
  ref <- newIORef (Map.singleton 1 (Todo {id = 1, title = "Learn Ask"}))
  let storeHandle =
        TodoStore
          { findById = \tid -> Map.lookup tid <$> readIORef ref
          , create = \t -> atomicModifyIORef' ref $ \m ->
              let nextId = maybe 1 ((+ 1) . fst) (Map.lookupMax m)
                  todo = Todo {id = nextId, title = t}
               in (Map.insert nextId todo m, todo)
          }
      env = AppEnv {logger = memLogger, store = storeHandle}
  pure (env, length <$> readLogs)

testRouter :: Router AppEnv
testRouter = buildRouter $ do
  group "/api/v1" $ do
    get "/todos/:id" $ \req -> do
      tid <- requireParam @Int "id" req
      storeHandle <- inject @TodoStore
      mTodo <- liftIO (storeHandle.findById tid)
      case mTodo of
        Nothing -> abortNotFound "Todo not found"
        Just todo -> ok todo
    post "/todos" $ \req -> do
      payload <- jsonBody @CreateTodoBody req
      storeHandle <- inject @TodoStore
      todo <- liftIO (storeHandle.create payload.title)
      created todo
    post "/users" $ \req -> do
      validUser <- validatedJsonBody validateRegisterUser req
      created validUser
    post "/upload" $ \req -> do
      totalBytes <- streamBodyWithLimit Nothing req (\_ -> pure ())
      ok (object ["uploaded_bytes" .= totalBytes])
    get "/stream" $ \_ ->
      stream 200 "text/plain" $ \writeChunk flush -> do
        writeChunk "part-1|"
        flush
        writeChunk "part-2"
    get "/events" $ \_ ->
      sse $ \sendEvent _ -> do
        sendEvent "data: ping\n\n"
    group "/private" $ do
      useMiddleware (bearerAuthMiddleware (\tok -> pure (if tok == "valid" then Just ("alice" :: Text) else Nothing)))
      post "/ping" $ \req -> do
        user <- requireAttribute @Text req
        ok (object ["user" .= user])
    get "/boom" (\_ -> liftIO (ioError (userError "secret db crash")))

spec :: Spec
spec = describe "Ask.Http.Server (WAI integration)" $ do
  it "handles GET/POST routes with DI handles, middlewares, 400, 404, and 405" $ do
    (env, countLogs) <- makeEnv
    let app =
          toWaiApplicationWith
            defaultServerConfig
            env
            [requestLoggerMiddleware, corsMiddleware defaultCorsConfig]
            testRouter

    runSession
      ( do
          -- 200 OK
          res200 <- srequest (SRequest (setPath defaultRequest "/api/v1/todos/1") "")
          liftIO $ HT.statusCode (simpleStatus res200) `shouldBe` 200
          liftIO $ decode (simpleBody res200) `shouldBe` Just (Todo {id = 1, title = "Learn Ask"})
          liftIO $ lookup "Access-Control-Allow-Origin" (simpleHeaders res200) `shouldBe` Just "*"

          -- 404 from controller abortNotFound
          res404 <- srequest (SRequest (setPath defaultRequest "/api/v1/todos/999") "")
          liftIO $ HT.statusCode (simpleStatus res404) `shouldBe` 404

          -- 201 Created
          let postReq =
                (setPath defaultRequest "/api/v1/todos")
                  { Wai.requestMethod = "POST"
                  }
          res201 <- srequest (SRequest postReq (encode (CreateTodoBody {title = "Ship Phase 2"})))
          liftIO $ HT.statusCode (simpleStatus res201) `shouldBe` 201
          liftIO $ decode (simpleBody res201) `shouldBe` Just (Todo {id = 2, title = "Ship Phase 2"})

          -- 400 Invalid JSON
          res400 <- srequest (SRequest postReq "{bad")
          liftIO $ HT.statusCode (simpleStatus res400) `shouldBe` 400

          -- 405 Method Not Allowed with Allow header
          let delReq =
                (setPath defaultRequest "/api/v1/todos")
                  { Wai.requestMethod = "DELETE"
                  }
          res405 <- srequest (SRequest delReq "")
          liftIO $ HT.statusCode (simpleStatus res405) `shouldBe` 405
          liftIO $ lookup "Allow" (simpleHeaders res405) `shouldBe` Just "POST"

          -- 404 Unknown route
          resUnknown <- srequest (SRequest (setPath defaultRequest "/api/v1/unknown") "")
          liftIO $ HT.statusCode (simpleStatus resUnknown) `shouldBe` 404
      )
      app

    loggedCount <- countLogs
    loggedCount `shouldBe` 6

  it "renders 500 JSON hiding details when debugMode=False and showing when debugMode=True" $ do
    (env, _) <- makeEnv
    let prodApp = toWaiApplicationWith (defaultServerConfig {debugMode = False}) env [] testRouter
        devApp = toWaiApplicationWith (defaultServerConfig {debugMode = True}) env [] testRouter

    runSession
      ( do
          resProd <- srequest (SRequest (setPath defaultRequest "/api/v1/boom") "")
          liftIO $ HT.statusCode (simpleStatus resProd) `shouldBe` 500
          liftIO $
            decode @Value (simpleBody resProd)
              `shouldBe` Just
                ( object
                    [ "status" .= (500 :: Int)
                    , "code" .= ("INTERNAL_SERVER_ERROR" :: Text)
                    , "message" .= ("Internal Server Error" :: Text)
                    ]
                )
      )
      prodApp

    runSession
      ( do
          resDev <- srequest (SRequest (setPath defaultRequest "/api/v1/boom") "")
          liftIO $ HT.statusCode (simpleStatus resDev) `shouldBe` 500
          liftIO $
            case decode @Value (simpleBody resDev) of
              Just (Object _) -> pure ()
              other -> fail ("expected JSON object, got: " ++ show other)
          liftIO $ BSL.null (simpleBody resDev) `shouldBe` False
      )
      devApp

  it "rejects oversized request bodies with 413 PAYLOAD_TOO_LARGE" $ do
    (env, _) <- makeEnv
    let tinyLimitCfg = defaultServerConfig {maxBodyBytes = 10}
        app = toWaiApplicationWith tinyLimitCfg env [] testRouter
        postReq =
          (setPath defaultRequest "/api/v1/todos")
            { Wai.requestMethod = "POST"
            }

    runSession
      ( do
          res413 <- srequest (SRequest postReq "{\"title\":\"way too long for 10 bytes\"}")
          liftIO $ HT.statusCode (simpleStatus res413) `shouldBe` 413
          liftIO $
            decode @Value (simpleBody res413)
              `shouldBe` Just
                ( object
                    [ "status" .= (413 :: Int)
                    , "code" .= ("PAYLOAD_TOO_LARGE" :: Text)
                    , "message" .= ("Request body exceeds maximum allowed size" :: Text)
                    ]
                )
      )
      app

  it "returns HTTP 422 with all field errors when validatedJsonBody fails" $ do
    (env, _) <- makeEnv
    let app = toWaiApplicationWith defaultServerConfig env [] testRouter
        postUsersReq =
          (setPath defaultRequest "/api/v1/users")
            { Wai.requestMethod = "POST"
            }
        invalidPayload =
          RegisterUserBody
            { name = " "
            , email = "bad-email"
            , age = 15
            }

    runSession
      ( do
          res422 <- srequest (SRequest postUsersReq (encode invalidPayload))
          liftIO $ HT.statusCode (simpleStatus res422) `shouldBe` 422
          liftIO $
            decode @Value (simpleBody res422)
              `shouldBe` Just
                ( object
                    [ "status" .= (422 :: Int)
                    , "code" .= ("UNPROCESSABLE_ENTITY" :: Text)
                    , "message" .= ("Validation failed" :: Text)
                    , "details"
                        .= object
                          [ "name" .= (["must not be blank", "must be at least 2 characters"] :: [Text])
                          , "email" .= (["must be a valid email address"] :: [Text])
                          , "age" .= (["must be at least 18"] :: [Text])
                          ]
                    ]
                )
      )
      app

  it "reads request body lazily so 404/401 skip body limit and streaming uploads/responses work" $ do
    (env, _) <- makeEnv
    let tinyLimitCfg = defaultServerConfig {maxBodyBytes = 10}
        app = toWaiApplicationWith tinyLimitCfg env [corsMiddleware defaultCorsConfig] testRouter
        hugeBody = BSL.fromStrict (BS.replicate 100 65)

    runSession
      ( do
          -- 404 on unknown route happens before body is read (not 413!)
          let unknownPost = (setPath defaultRequest "/api/v1/does-not-exist") {Wai.requestMethod = "POST"}
          res404 <- srequest (SRequest unknownPost hugeBody)
          liftIO $ HT.statusCode (simpleStatus res404) `shouldBe` 404

          -- 401 from bearerAuthMiddleware happens before body is read (not 413!)
          let unauthPost = (setPath defaultRequest "/api/v1/private/ping") {Wai.requestMethod = "POST"}
          res401 <- srequest (SRequest unauthPost hugeBody)
          liftIO $ HT.statusCode (simpleStatus res401) `shouldBe` 401

          -- Streaming upload route accepts 100 bytes even when maxBodyBytes = 10
          let uploadReq = (setPath defaultRequest "/api/v1/upload") {Wai.requestMethod = "POST"}
          resUpload <- srequest (SRequest uploadReq hugeBody)
          liftIO $ HT.statusCode (simpleStatus resUpload) `shouldBe` 200
          liftIO $ decode @Value (simpleBody resUpload) `shouldBe` Just (object ["uploaded_bytes" .= (100 :: Int)])

          -- Streaming response
          resStream <- srequest (SRequest (setPath defaultRequest "/api/v1/stream") "")
          liftIO $ HT.statusCode (simpleStatus resStream) `shouldBe` 200
          liftIO $ simpleBody resStream `shouldBe` "part-1|part-2"

          -- SSE response
          resSse <- srequest (SRequest (setPath defaultRequest "/api/v1/events") "")
          liftIO $ HT.statusCode (simpleStatus resSse) `shouldBe` 200
          liftIO $ simpleBody resSse `shouldBe` "data: ping\n\n"
      )
      app

    -- Zero-copy fileResponse
    tmpDir <- getTemporaryDirectory
    bracket
      ( do
          (path, h) <- openTempFile tmpDir "ask-sendfile-.txt"
          hClose h
          BS.writeFile path "hello sendfile"
          pure path
      )
      (\path -> doesFileExist path >>= \ex -> if ex then removeFile path else pure ())
      ( \path -> do
          let fileRouter = buildRouter (get "/download" (\_ -> pure (fileResponse 200 "text/plain" path)))
              fileApp = toWaiApplicationWith defaultServerConfig env [] fileRouter
          runSession
            ( do
                resFile <- srequest (SRequest (setPath defaultRequest "/download") "")
                liftIO $ HT.statusCode (simpleStatus resFile) `shouldBe` 200
                liftIO $ simpleBody resFile `shouldBe` "hello sendfile"
            )
            fileApp
      )

  it "applies custom ExceptionHandler on 404/500 and keeps CORS headers on 500 with defaultMiddlewares" $ do
    (env, countLogs) <- makeEnv
    let customCfg =
          defaultServerConfig
            { exceptionHandler = Just (\_ -> jsonResponse 418 (object ["problem" .= ("custom-teapot" :: Text)]))
            }
        appCustom = toWaiApplicationWith customCfg env defaultMiddlewares testRouter
        appDefault500 = toWaiApplicationWith (defaultServerConfig {debugMode = False}) env defaultMiddlewares testRouter

    runSession
      ( do
          let req404 = (setPath defaultRequest "/api/v1/todos/999") {Wai.requestHeaders = [("Origin", "http://localhost:5173")]}
          res404 <- srequest (SRequest req404 "")
          liftIO $ HT.statusCode (simpleStatus res404) `shouldBe` 418
          liftIO $ lookup "Access-Control-Allow-Origin" (simpleHeaders res404) `shouldBe` Just "*"
          liftIO $ decode @Value (simpleBody res404) `shouldBe` Just (object ["problem" .= ("custom-teapot" :: Text)])

          let reqBoom = (setPath defaultRequest "/api/v1/boom") {Wai.requestHeaders = [("Origin", "http://localhost:5173")]}
          res500 <- srequest (SRequest reqBoom "")
          liftIO $ HT.statusCode (simpleStatus res500) `shouldBe` 418
          liftIO $ lookup "Access-Control-Allow-Origin" (simpleHeaders res500) `shouldBe` Just "*"
      )
      appCustom

    -- Verify 500 with defaultExceptionHandler also gets CORS headers
    runSession
      ( do
          let reqBoom = (setPath defaultRequest "/api/v1/boom") {Wai.requestHeaders = [("Origin", "http://localhost:5173")]}
          res500 <- srequest (SRequest reqBoom "")
          liftIO $ HT.statusCode (simpleStatus res500) `shouldBe` 500
          liftIO $ lookup "Access-Control-Allow-Origin" (simpleHeaders res500) `shouldBe` Just "*"
      )
      appDefault500

    logged <- countLogs
    logged `shouldBe` 3

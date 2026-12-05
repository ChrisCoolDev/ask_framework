module TodoApi.IntegrationSpec (spec) where

import Ask
  ( AskApp (..)
  , BootedApp (..)
  , LogEntry (..)
  , LogLevel (..)
  , emptyConfig
  , liftIO
  , mkMemoryLogger
  , withBootedAppWith
  )
import Ask.Db.Sqlite (sqliteInMemory)
import Data.Aeson (Value (..), decode, encode, object, (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Network.HTTP.Types qualified as HT
import Network.Wai qualified as Wai
import Network.Wai.Test (SRequest (..), SResponse (..), defaultRequest, runSession, setPath, srequest)
import System.Directory (doesDirectoryExist)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import TodoApi.App (app)
import TodoApi.Domain.Todo (CreateTodoInput (..), Todo (..), UpdateTodoInput (..))

resolveMigrationsDir :: IO FilePath
resolveMigrationsDir = do
  hasLocal <- doesDirectoryExist "migrations"
  pure (if hasLocal then "migrations" else "examples/todo-api/migrations")

spec :: Spec
spec = describe "TodoApi E2E (Laravel DX + WAI + SQLite)" $ do
  it "executes full Todo CRUD lifecycle with auto-migrations, validation, filtering, 404/400/422, CORS, and logging" $ do
    migDir <- resolveMigrationsDir
    let testApp =
          app
            { dbOpener = Just sqliteInMemory
            , migrationsDir = Just migDir
            }

    (logger, readLogs) <- mkMemoryLogger Debug
    withBootedAppWith testApp emptyConfig logger $ \booted -> do
      let reqWithMethod verb pathBs =
            (setPath defaultRequest pathBs)
              { Wai.requestMethod = verb
              }

      runSession
        ( do
            -- 1. Health endpoint
            resHealth <- srequest (SRequest (setPath defaultRequest "/api/v1/health") "")
            liftIO $ HT.statusCode (simpleStatus resHealth) `shouldBe` 200
            liftIO $ lookup "Access-Control-Allow-Origin" (simpleHeaders resHealth) `shouldBe` Just "*"
            liftIO $
              decode @Value (simpleBody resHealth)
                `shouldBe` Just
                  ( object
                      [ "status" .= ("ok" :: Text)
                      , "framework" .= ("Ask" :: Text)
                      , "version" .= ("0.1.0.0" :: Text)
                      , "driver" .= ("sqlite" :: Text)
                      ]
                  )

            -- 2. Validation 422 with multiple field errors (and CORS header on error)
            let tooLongDesc = T.replicate 501 "a"
            res422 <-
              srequest
                ( SRequest
                    (reqWithMethod "POST" "/api/v1/todos")
                    (encode (CreateTodoInput {title = " ", description = Just tooLongDesc}))
                )
            liftIO $ HT.statusCode (simpleStatus res422) `shouldBe` 422
            liftIO $ lookup "Access-Control-Allow-Origin" (simpleHeaders res422) `shouldBe` Just "*"
            liftIO $
              decode @Value (simpleBody res422)
                `shouldBe` Just
                  ( object
                      [ "status" .= (422 :: Int)
                      , "code" .= ("UNPROCESSABLE_ENTITY" :: Text)
                      , "message" .= ("Validation failed" :: Text)
                      , "details"
                          .= object
                            [ "title" .= (["must not be blank", "must be at least 2 characters"] :: [Text])
                            , "description" .= (["must be at most 500 characters"] :: [Text])
                            ]
                      ]
                  )

            -- 3. Create Todo (201)
            res201 <-
              srequest
                ( SRequest
                    (reqWithMethod "POST" "/api/v1/todos")
                    (encode (CreateTodoInput {title = "  Build Ask Framework  ", description = Just "  Phase 5  "}))
                )
            liftIO $ HT.statusCode (simpleStatus res201) `shouldBe` 201
            let expectedCreated =
                  Todo
                    { id = 1
                    , title = "Build Ask Framework"
                    , description = Just "Phase 5"
                    , completed = False
                    }
            liftIO $ decode (simpleBody res201) `shouldBe` Just expectedCreated

            -- 4. List + filter by ?completed=
            resList <- srequest (SRequest (setPath defaultRequest "/api/v1/todos") "")
            liftIO $ HT.statusCode (simpleStatus resList) `shouldBe` 200
            liftIO $ decode (simpleBody resList) `shouldBe` Just [expectedCreated]

            resIncomplete <- srequest (SRequest (setPath defaultRequest "/api/v1/todos?completed=false") "")
            liftIO $ HT.statusCode (simpleStatus resIncomplete) `shouldBe` 200
            liftIO $ decode (simpleBody resIncomplete) `shouldBe` Just [expectedCreated]

            resDone <- srequest (SRequest (setPath defaultRequest "/api/v1/todos?completed=true") "")
            liftIO $ HT.statusCode (simpleStatus resDone) `shouldBe` 200
            liftIO $ decode (simpleBody resDone) `shouldBe` Just ([] :: [Todo])

            resBadFilter <- srequest (SRequest (setPath defaultRequest "/api/v1/todos?completed=maybe") "")
            liftIO $ HT.statusCode (simpleStatus resBadFilter) `shouldBe` 400

            -- 5. Show existing (200) and missing (404)
            resShow <- srequest (SRequest (setPath defaultRequest "/api/v1/todos/1") "")
            liftIO $ HT.statusCode (simpleStatus resShow) `shouldBe` 200
            liftIO $ decode (simpleBody resShow) `shouldBe` Just expectedCreated

            resShow404 <- srequest (SRequest (setPath defaultRequest "/api/v1/todos/999") "")
            liftIO $ HT.statusCode (simpleStatus resShow404) `shouldBe` 404

            -- 6. Patch Todo (200), validation failure (422), missing (404)
            resPatch <-
              srequest
                ( SRequest
                    (reqWithMethod "PATCH" "/api/v1/todos/1")
                    (encode (UpdateTodoInput {title = Nothing, description = Nothing, completed = Just True}))
                )
            liftIO $ HT.statusCode (simpleStatus resPatch) `shouldBe` 200
            liftIO $
              decode (simpleBody resPatch)
                `shouldBe` Just
                  ( Todo
                      { id = 1
                      , title = "Build Ask Framework"
                      , description = Just "Phase 5"
                      , completed = True
                      }
                  )

            resPatch422 <-
              srequest
                ( SRequest
                    (reqWithMethod "PATCH" "/api/v1/todos/1")
                    (encode (UpdateTodoInput {title = Just " ", description = Nothing, completed = Nothing}))
                )
            liftIO $ HT.statusCode (simpleStatus resPatch422) `shouldBe` 422

            resPatch404 <-
              srequest
                ( SRequest
                    (reqWithMethod "PATCH" "/api/v1/todos/999")
                    (encode (UpdateTodoInput {title = Just "Valid", description = Nothing, completed = Nothing}))
                )
            liftIO $ HT.statusCode (simpleStatus resPatch404) `shouldBe` 404

            -- 7. Delete Todo (204), subsequent GET (404), second DELETE (404)
            resDel <- srequest (SRequest (reqWithMethod "DELETE" "/api/v1/todos/1") "")
            liftIO $ HT.statusCode (simpleStatus resDel) `shouldBe` 204

            resAfterDel <- srequest (SRequest (setPath defaultRequest "/api/v1/todos/1") "")
            liftIO $ HT.statusCode (simpleStatus resAfterDel) `shouldBe` 404

            resDelAgain <- srequest (SRequest (reqWithMethod "DELETE" "/api/v1/todos/1") "")
            liftIO $ HT.statusCode (simpleStatus resDelAgain) `shouldBe` 404
        )
        booted.waiApp

      entries <- readLogs
      let httpEntries = filter (\e -> e.message == "HTTP request") entries
      length httpEntries `shouldBe` 15
      any (\e -> e.message == "Todo created") entries `shouldSatisfy` id
      any (\e -> e.message == "Todo updated") entries `shouldSatisfy` id
      any (\e -> e.message == "Todo deleted") entries `shouldSatisfy` id

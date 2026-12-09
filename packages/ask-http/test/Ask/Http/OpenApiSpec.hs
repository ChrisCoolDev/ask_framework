module Ask.Http.OpenApiSpec (spec) where

import Ask.Core (runAskM)
import Ask.Http.OpenApi
import Ask.Http.Request (HttpMethod (..), emptyRequest)
import Ask.Http.Response (Response (..), text)
import Ask.Http.Router (ResourceController (..), apiResource, buildRouter, emptyResource, get, group)
import Data.Aeson (Value (..), decode)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as BSL
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Ask.Http.OpenApi" $ do
  it "generates OpenAPI 3.1.0 JSON from Router routes and serves Swagger UI HTML" $ do
    let ctrl =
          emptyResource
            { index = Just (\_ -> text 200 "list")
            , show = Just (\_ -> text 200 "show")
            , store = Just (\_ -> text 201 "create")
            }
        router = buildRouter $ group "/api/v1" $ do
          get "/health" (\_ -> text 200 "ok")
          apiResource "/books" ctrl
        info =
          OpenApiInfo
            { title = "Books API"
            , version = "1.0.0"
            , description = Just "Sample API"
            }
        specVal = generateOpenApiSpec info router

    case specVal of
      Object root -> do
        KM.lookup "openapi" root `shouldBe` Just (String "3.1.0")
        case KM.lookup "paths" root of
          Just (Object paths) -> do
            KM.member "/api/v1/health" paths `shouldBe` True
            KM.member "/api/v1/books" paths `shouldBe` True
            KM.member "/api/v1/books/{id}" paths `shouldBe` True
          other -> fail ("expected paths Object, got: " <> show other)
      other -> fail ("expected OpenAPI Object, got: " <> show other)

    jsonRes <- runAskM () (openApiJsonHandler info router (emptyRequest GET "/openapi.json"))
    jsonRes.status `shouldBe` 200
    decode @Value jsonRes.body `shouldBe` Just specVal

    uiRes <- runAskM () (swaggerUiHandler "/openapi.json" (emptyRequest GET "/docs"))
    uiRes.status `shouldBe` 200
    lookup "Content-Type" uiRes.headers `shouldBe` Just "text/html; charset=utf-8"
    let html = TE.decodeUtf8 (BSL.toStrict uiRes.body)
    T.isInfixOf "/openapi.json" html `shouldSatisfy` id
    T.isInfixOf "SwaggerUIBundle" html `shouldSatisfy` id

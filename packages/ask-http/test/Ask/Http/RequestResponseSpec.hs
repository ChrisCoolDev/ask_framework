{-# LANGUAGE DeriveAnyClass #-}

module Ask.Http.RequestResponseSpec (spec) where

import Ask.Core (HttpError (..), PageRequest (..), runAskM, tryHttpError)
import Ask.Http.Request
import Ask.Http.Request qualified as Req
import Ask.Http.Response
import Ask.Http.Server (toWaiResponse)
import Control.Exception (bracket)
import Data.Aeson (FromJSON, ToJSON, Value (..), decode, encode, object, (.=))
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as BSB
import Data.ByteString.Lazy qualified as BSL
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import GHC.Generics (Generic)
import Network.Wai.Internal qualified as WaiI
import System.Directory (doesFileExist, getTemporaryDirectory, removeFile)
import System.IO (hClose, openTempFile)
import Test.Hspec (Spec, describe, it, shouldBe)

data SamplePayload = SamplePayload
  { title :: !Text
  , done :: !Bool
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

spec :: Spec
spec = describe "Ask.Http.Request & Ask.Http.Response" $ do
  it "normalizes URL paths with splitPathSegments" $ do
    splitPathSegments "" `shouldBe` []
    splitPathSegments "/" `shouldBe` []
    splitPathSegments "/a/b/" `shouldBe` ["a", "b"]
    splitPathSegments "/a//b" `shouldBe` ["a", "b"]

  it "parses FromParam values for Text, Int, and Bool" $ do
    parseParam @Text "hello" `shouldBe` Right "hello"
    parseParam @Int "42" `shouldBe` Right 42
    parseParam @Int "abc" `shouldBe` Left "expected an integer, got: abc"
    parseParam @Bool "true" `shouldBe` Right True
    parseParam @Bool "1" `shouldBe` Right True
    parseParam @Bool "false" `shouldBe` Right False
    parseParam @Bool "0" `shouldBe` Right False
    parseParam @Bool "nope" `shouldBe` Left "expected a boolean (true/false/1/0), got: nope"

  it "extracts routeParams, queryParams, headers, and jsonBody" $ do
    let req =
          (emptyRequest POST "/todos/42")
            { Req.routeParams = Map.fromList [("id", "42"), ("bad", "xyz")]
            , Req.queryParams = Map.fromList [("page", Just "3"), ("flag", Nothing)]
            , Req.headers = [("X-Request-Id", "req-123")]
            , Req.body = encode (SamplePayload {title = "Write Ask", done = False})
            }

    idVal <- runAskM () (requireParam @Int "id" req)
    idVal `shouldBe` 42
    badMissing <- runAskM () (tryHttpError (requireParam @Int "missing" req))
    badMissing `shouldBe` Left (HttpError 400 "BAD_REQUEST" "missing route parameter: missing" Nothing)

    badParse <- runAskM () (tryHttpError (requireParam @Int "bad" req))
    badParse `shouldBe` Left (HttpError 400 "BAD_REQUEST" "expected an integer, got: xyz" Nothing)

    queryParam "page" req `shouldBe` Just "3"
    queryParam "flag" req `shouldBe` Just ""
    queryParam "absent" req `shouldBe` Nothing
    queryParamAs @Int "page" req `shouldBe` Right (Just 3)
    queryParamAs @Int "absent" req `shouldBe` Right Nothing

    header "x-request-id" req `shouldBe` Just "req-123"

    decoded <- runAskM () (jsonBody @SamplePayload req)
    decoded `shouldBe` SamplePayload {title = "Write Ask", done = False}

    invalidJson <- runAskM () (tryHttpError (jsonBody @SamplePayload (req {Req.body = "{not json"})))
    case invalidJson of
      Left err -> err.status `shouldBe` 400
      Right _ -> fail "expected 400 HttpError for invalid JSON"

  it "builds and modifies Response values without duplicate headers" $ do
    let res0 = jsonResponse 201 (object ["id" .= (1 :: Int)])
        res1 = withHeader "x-custom" "v1" res0
        res2 = withStatus 202 (withHeader "X-Custom" "v2" res1)
    res2.status `shouldBe` 202
    res2.headers
      `shouldBe` [ ("X-Custom", "v2")
                 , ("Content-Type", "application/json; charset=utf-8")
                 ]
    decode @Value res2.body `shouldBe` Just (object ["id" .= (1 :: Int)])

    let txtRes = textResponse 200 "hello"
    txtRes.status `shouldBe` 200
    txtRes.body `shouldBe` "hello"
    noContentResponse.status `shouldBe` 204
    noContentResponse.body `shouldBe` ""

  it "parses and validates pagination query parameters with pageRequest" $ do
    defaultRes <- runAskM () (pageRequest (emptyRequest GET "/books"))
    defaultRes `shouldBe` PageRequest {page = 1, perPage = 15}

    let customReq =
          (emptyRequest GET "/books")
            {Req.queryParams = Map.fromList [("page", Just "2"), ("per_page", Just "25")]}
    customRes <- runAskM () (pageRequest customReq)
    customRes `shouldBe` PageRequest {page = 2, perPage = 25}

    let clampedReq =
          (emptyRequest GET "/books")
            {Req.queryParams = Map.fromList [("per_page", Just "500")]}
    clampedRes <- runAskM () (pageRequest clampedReq)
    clampedRes `shouldBe` PageRequest {page = 1, perPage = 100}

    let badPage0 = (emptyRequest GET "/books") {Req.queryParams = Map.fromList [("page", Just "0")]}
    r0 <- runAskM () (tryHttpError (pageRequest badPage0))
    either (.status) (const 0) r0 `shouldBe` 400

    let badPerNeg = (emptyRequest GET "/books") {Req.queryParams = Map.fromList [("per_page", Just "-1")]}
    rNeg <- runAskM () (tryHttpError (pageRequest badPerNeg))
    either (.status) (const 0) rNeg `shouldBe` 400

    let badPageText = (emptyRequest GET "/books") {Req.queryParams = Map.fromList [("page", Just "abc")]}
    rText <- runAskM () (tryHttpError (pageRequest badPageText))
    either (.status) (const 0) rText `shouldBe` 400

  it "stores, reads, requires, and deletes typed RequestAttributes and extracts Bearer tokens" $ do
    let req0 = emptyRequest GET "/me"
    attribute @Int req0 `shouldBe` Nothing
    missing <- runAskM () (tryHttpError (requireAttribute @Int req0))
    either (.status) (const 0) missing `shouldBe` 401

    let req1 = withAttribute @Int 42 (withAttribute @Text "alice" req0)
    attribute @Int req1 `shouldBe` Just 42
    attribute @Text req1 `shouldBe` Just "alice"
    resolved <- runAskM () (requireAttribute @Int req1)
    resolved `shouldBe` 42

    let req2 = deleteAttribute @Int req1
    attribute @Int req2 `shouldBe` Nothing
    attribute @Text req2 `shouldBe` Just "alice"

    bearerToken req0 `shouldBe` Nothing
    bearerToken (req0 {Req.headers = [("Authorization", "Basic abc")]}) `shouldBe` Nothing
    bearerToken (req0 {Req.headers = [("Authorization", "Bearer   ")]}) `shouldBe` Nothing
    bearerToken (req0 {Req.headers = [("Authorization", "bearer my-jwt-token")]}) `shouldBe` Just "my-jwt-token"

  it "streams request bodies, enforces limits, saves to file, and builds streaming/file responses" $ do
    let req = (emptyRequest POST "/upload") {Req.body = BSL.fromChunks ["hello ", "world"]}
    chunksRef <- newIORef ([] :: [BS.ByteString])
    total <- runAskM () (streamBody req (\c -> modifyIORef' chunksRef (++ [c])))
    total `shouldBe` 11
    readIORef chunksRef >>= (`shouldBe` ["hello ", "world"])

    tooBig <- runAskM () (tryHttpError (streamBodyWithLimit (Just 5) req (\_ -> pure ())))
    either (.status) (const 0) tooBig `shouldBe` 413

    tmpDir <- getTemporaryDirectory
    bracket
      ( do
          (path, h) <- openTempFile tmpDir "ask-upload-test-.bin"
          hClose h
          pure path
      )
      (\path -> doesFileExist path >>= \ex -> if ex then removeFile path else pure ())
      ( \path -> do
          written <- runAskM () (saveBodyToFile (Just 64) path req)
          written `shouldBe` 11
          BS.readFile path >>= (`shouldBe` "hello world")
      )

    let sRes = streamResponse 200 "application/octet-stream" (\_ _ -> pure ())
    sRes.status `shouldBe` 200
    lookup "Content-Type" sRes.headers `shouldBe` Just "application/octet-stream"

    let sseRes = sseResponse (\_ _ -> pure ())
    sseRes.status `shouldBe` 200
    lookup "Content-Type" sseRes.headers `shouldBe` Just "text/event-stream; charset=utf-8"
    lookup "Cache-Control" sseRes.headers `shouldBe` Just "no-cache"

    let fRes = fileResponse 200 "text/plain" "/tmp/demo.txt"
    fRes.status `shouldBe` 200
    lookup "Content-Type" fRes.headers `shouldBe` Just "text/plain"

    -- Verify StreamBuilder-backed jsonResponse / textResponse work both via res.body and toWaiResponse
    let jRes = jsonResponse 201 (object ["ok" .= True])
        tRes = textResponse 200 "hello builder"
    decode @Value jRes.body `shouldBe` Just (object ["ok" .= True])
    tRes.body `shouldBe` "hello builder"
    case toWaiResponse jRes of
      WaiI.ResponseBuilder _ _ b -> decode @Value (BSB.toLazyByteString b) `shouldBe` Just (object ["ok" .= True])
      _ -> fail "expected Wai.ResponseBuilder for jsonResponse"
    case toWaiResponse tRes of
      WaiI.ResponseBuilder _ _ b -> BSB.toLazyByteString b `shouldBe` "hello builder"
      _ -> fail "expected Wai.ResponseBuilder for textResponse"

module Ask.Http.SecuritySpec (spec) where

import Ask.Core (runAskM)
import Ask.Http.Request (HttpMethod (..), emptyRequest)
import Ask.Http.Request qualified as Req
import Ask.Http.Response (Response (..), jsonResponse, streamResponse, text)
import Ask.Http.Security
import Codec.Compression.GZip qualified as GZip
import Data.ByteString.Lazy qualified as BSL
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Ask.Http.Security" $ do
  it "attaches default security headers without overwriting explicit overrides" $ do
    let mw = securityHeadersMiddleware defaultSecurityHeadersConfig
        handler _ = do
          r <- text 200 "hello"
          pure r {headers = ("X-Frame-Options", "SAMEORIGIN") : r.headers}
    res <- runAskM () (mw handler (emptyRequest GET "/"))
    lookup "X-Content-Type-Options" res.headers `shouldBe` Just "nosniff"
    lookup "X-Frame-Options" res.headers `shouldBe` Just "SAMEORIGIN"
    lookup "Referrer-Policy" res.headers `shouldBe` Just "no-referrer"
    lookup "X-XSS-Protection" res.headers `shouldBe` Just "0"
    lookup "Strict-Transport-Security" res.headers `shouldBe` Nothing

  it "enforces STM sliding-window rate limits per client key with 429 and Retry-After" $ do
    rlMw <-
      newRateLimitMiddleware
        defaultRateLimitConfig
          { maxRequests = 2
          , windowSeconds = 60
          }
    let pipeline = rlMw (\_ -> text 200 "ok")
        reqA = (emptyRequest GET "/api") {Req.headers = [("X-Forwarded-For", "10.0.0.1, 10.0.0.2")]}
        reqB = (emptyRequest GET "/api") {Req.headers = [("X-Forwarded-For", "10.0.0.9")]}

    r1 <- runAskM () (pipeline reqA)
    r1.status `shouldBe` 200
    lookup "X-RateLimit-Limit" r1.headers `shouldBe` Just "2"
    lookup "X-RateLimit-Remaining" r1.headers `shouldBe` Just "1"

    r2 <- runAskM () (pipeline reqA)
    r2.status `shouldBe` 200
    lookup "X-RateLimit-Remaining" r2.headers `shouldBe` Just "0"

    r3 <- runAskM () (pipeline reqA)
    r3.status `shouldBe` 429
    lookup "X-RateLimit-Remaining" r3.headers `shouldBe` Just "0"
    lookup "Retry-After" r3.headers `shouldSatisfy` (/= Nothing)

    -- Different IP still allowed
    rB <- runAskM () (pipeline reqB)
    rB.status `shouldBe` 200

  it "compresses large gzip responses while skipping small payloads and streaming responses" $ do
    let mw = compressionMiddleware (defaultCompressionConfig {minBytes = 100})
        bigText = T.replicate 200 "hello-ask-"
        gzipReq = (emptyRequest GET "/big") {Req.headers = [("Accept-Encoding", "deflate, gzip")]}
        plainReq = emptyRequest GET "/big"

    resBig <- runAskM () (mw (\_ -> text 200 bigText) gzipReq)
    lookup "Content-Encoding" resBig.headers `shouldBe` Just "gzip"
    lookup "Vary" resBig.headers `shouldBe` Just "Accept-Encoding"
    resBig.streamBody `shouldBe` Nothing
    GZip.decompress resBig.body `shouldBe` BSL.fromStrict (TE.encodeUtf8 bigText)

    -- Without Accept-Encoding: gzip, leave uncompressed
    resPlain <- runAskM () (mw (\_ -> text 200 bigText) plainReq)
    lookup "Content-Encoding" resPlain.headers `shouldBe` Nothing

    -- Below threshold: leave uncompressed
    resSmall <- runAskM () (mw (\_ -> pure (jsonResponse 200 ("tiny" :: T.Text))) gzipReq)
    lookup "Content-Encoding" resSmall.headers `shouldBe` Nothing

    -- Streaming responses: never buffered/compressed
    resStream <- runAskM () (mw (\_ -> pure (streamResponse 200 "text/plain" (\_ _ -> pure ()))) gzipReq)
    lookup "Content-Encoding" resStream.headers `shouldBe` Nothing

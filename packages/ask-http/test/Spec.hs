module Main (main) where

import Ask.Http (httpModuleName)
import Ask.Http.JwtSpec qualified as JwtSpec
import Ask.Http.MiddlewareSpec qualified as MiddlewareSpec
import Ask.Http.OpenApiSpec qualified as OpenApiSpec
import Ask.Http.RequestResponseSpec qualified as RequestResponseSpec
import Ask.Http.RouterSpec qualified as RouterSpec
import Ask.Http.SecuritySpec qualified as SecuritySpec
import Ask.Http.ServerSpec qualified as ServerSpec
import Test.Hspec (describe, hspec, it, shouldBe)

main :: IO ()
main = hspec $ do
  describe "Ask.Http" $ do
    it "exposes the module name" $ do
      httpModuleName `shouldBe` "ask-http"
  RequestResponseSpec.spec
  RouterSpec.spec
  MiddlewareSpec.spec
  ServerSpec.spec
  SecuritySpec.spec
  JwtSpec.spec
  OpenApiSpec.spec

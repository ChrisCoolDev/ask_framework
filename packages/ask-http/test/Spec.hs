module Main (main) where

import Ask.Http (httpModuleName)
import Test.Hspec (describe, hspec, it, shouldBe)

main :: IO ()
main = hspec $ do
  describe "Ask.Http" $ do
    it "exposes the module name" $ do
      httpModuleName `shouldBe` "ask-http"

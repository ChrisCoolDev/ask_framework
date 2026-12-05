module Main (main) where

import Ask
  ( askVersion
  , dbModuleName
  , httpModuleName
  , validationModuleName
  )
import Test.Hspec (describe, hspec, it, shouldBe)

main :: IO ()
main = hspec $ do
  describe "Ask" $ do
    it "re-exports core, validation, http, and db modules" $ do
      askVersion `shouldBe` "0.1.0.0"
      validationModuleName `shouldBe` "ask-validation"
      httpModuleName `shouldBe` "ask-http"
      dbModuleName `shouldBe` "ask-db"

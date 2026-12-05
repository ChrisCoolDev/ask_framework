module Main (main) where

import Ask.Validation (validationModuleName)
import Test.Hspec (describe, hspec, it, shouldBe)

main :: IO ()
main = hspec $ do
  describe "Ask.Validation" $ do
    it "exposes the module name" $ do
      validationModuleName `shouldBe` "ask-validation"

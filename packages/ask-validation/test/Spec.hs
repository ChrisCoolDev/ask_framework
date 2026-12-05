module Main (main) where

import Ask.Validation (validationModuleName)
import Ask.Validation.RulesSpec qualified as RulesSpec
import Ask.Validation.RunnerSpec qualified as RunnerSpec
import Ask.Validation.TypesSpec qualified as TypesSpec
import Test.Hspec (describe, hspec, it, shouldBe)

main :: IO ()
main = hspec $ do
  describe "Ask.Validation" $ do
    it "exposes the module name" $ do
      validationModuleName `shouldBe` "ask-validation"
  TypesSpec.spec
  RulesSpec.spec
  RunnerSpec.spec

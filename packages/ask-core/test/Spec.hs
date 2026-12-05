module Main (main) where

import Ask.Core (askVersion)
import Test.Hspec (describe, hspec, it, shouldBe)

main :: IO ()
main = hspec $ do
  describe "Ask.Core" $ do
    it "exposes the framework version" $ do
      askVersion `shouldBe` "0.1.0.0"

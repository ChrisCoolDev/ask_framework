module Main (main) where

import Ask.Cli (cliBanner)
import Test.Hspec (describe, hspec, it, shouldBe)

main :: IO ()
main = hspec $ do
  describe "Ask.Cli" $ do
    it "exposes the CLI banner" $ do
      cliBanner `shouldBe` "Ask CLI v0.1.0.0"

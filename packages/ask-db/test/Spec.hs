module Main (main) where

import Ask.Db (dbModuleName)
import Test.Hspec (describe, hspec, it, shouldBe)

main :: IO ()
main = hspec $ do
  describe "Ask.Db" $ do
    it "exposes the module name" $ do
      dbModuleName `shouldBe` "ask-db"

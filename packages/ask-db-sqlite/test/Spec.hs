module Main (main) where

import Ask.Db.Sqlite (sqliteDriverName)
import Test.Hspec (describe, hspec, it, shouldBe)

main :: IO ()
main = hspec $ do
  describe "Ask.Db.Sqlite" $ do
    it "exposes the driver name" $ do
      sqliteDriverName `shouldBe` "sqlite"

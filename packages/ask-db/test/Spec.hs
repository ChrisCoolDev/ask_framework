module Main (main) where

import Ask.Db (dbModuleName)
import Ask.Db.MigrationSpec qualified as MigrationSpec
import Ask.Db.QueryBuilderSpec qualified as QueryBuilderSpec
import Ask.Db.TypesSpec qualified as TypesSpec
import Test.Hspec (describe, hspec, it, shouldBe)

main :: IO ()
main = hspec $ do
  describe "Ask.Db" $ do
    it "exposes the module name" $ do
      dbModuleName `shouldBe` "ask-db"
  TypesSpec.spec
  QueryBuilderSpec.spec
  MigrationSpec.spec

module Ask.Db.MigrationSpec (spec) where

import Ask.Db.Migration (Migration (..), loadMigrationsFromDir, parseMigrationSql)
import Control.Exception (bracket)
import Data.Text.IO qualified as TIO
import System.Directory
  ( createDirectoryIfMissing
  , getTemporaryDirectory
  , removePathForcibly
  )
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, it, shouldBe)

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir action = do
  sysTmp <- getTemporaryDirectory
  let workDir = sysTmp </> "ask-db-migration-spec"
  bracket
    ( do
        removePathForcibly workDir
        createDirectoryIfMissing True workDir
        pure workDir
    )
    removePathForcibly
    action

spec :: Spec
spec = describe "Ask.Db.Migration" $ do
  it "parses -- +ask Up and -- +ask Down markers (case-insensitive)" $ do
    let sql =
          "-- comment header\n\
          \-- +ask up\n\
          \CREATE TABLE books (id INTEGER PRIMARY KEY);\n\
          \-- +ask DOWN\n\
          \DROP TABLE books;\n"
    parseMigrationSql "001_books" sql
      `shouldBe` Right
        Migration
          { version = "001_books"
          , upSql = "CREATE TABLE books (id INTEGER PRIMARY KEY);"
          , downSql = "DROP TABLE books;"
          }

  it "treats plain SQL without markers as upSql and rejects empty SQL" $ do
    parseMigrationSql "002_plain" "CREATE TABLE t (id INT);"
      `shouldBe` Right
        Migration
          { version = "002_plain"
          , upSql = "CREATE TABLE t (id INT);"
          , downSql = ""
          }
    case parseMigrationSql "003_empty" "-- +ask Up\n   \n-- +ask Down\nDROP TABLE x;" of
      Left _ -> pure ()
      Right m -> fail ("expected Left for empty upSql, got " <> show m)

  it "loads .sql files in sorted order and returns [] when directory is missing" $ do
    missing <- loadMigrationsFromDir "/tmp/definitely-missing-ask-migrations-dir"
    missing `shouldBe` []

    withTempDir $ \dir -> do
      TIO.writeFile (dir </> "002_second.sql") "-- +ask Up\nCREATE TABLE b (id INT);"
      TIO.writeFile (dir </> "001_first.sql") "-- +ask Up\nCREATE TABLE a (id INT);"
      TIO.writeFile (dir </> "README.txt") "ignore me"
      migs <- loadMigrationsFromDir dir
      map (.version) migs `shouldBe` ["001_first", "002_second"]

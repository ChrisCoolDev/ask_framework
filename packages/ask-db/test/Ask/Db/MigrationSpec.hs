module Ask.Db.MigrationSpec (spec) where

import Ask.Db.Connection (DbConnection (..), DbHandle (..))
import Ask.Db.Migration
  ( Migration (..)
  , loadMigrationsFromDir
  , parseMigrationSql
  , pgMigrationLockKey
  , rollbackLastMigration
  , runMigrations
  )
import Ask.Db.Types (SqlDialect (..), SqlValue (..), sqlRow)
import Control.Exception (bracket)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as T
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

  it "acquires Postgres advisory transaction lock during runMigrations and rollbackLastMigration" $ do
    logRef <- newIORef ([] :: [(Text, [SqlValue])])
    appliedRef <- newIORef ([] :: [Text])
    let record op params = modifyIORef' logRef (++ [(op, params)])
        mkConn =
          DbConnection
            { dialect = PostgresDialect
            , queryRaw = \sql params -> do
                record ("query:" <> sql) params
                if "pg_advisory_xact_lock" `T.isInfixOf` sql
                  then pure [sqlRow [SqlNull]]
                  else do
                    vers <- readIORef appliedRef
                    pure (map (\v -> sqlRow [SqlText v]) vers)
            , execRaw = \sql params -> do
                record ("exec:" <> sql) params
                case params of
                  [SqlText ver, _]
                    | "INSERT INTO \"ask_migrations\"" `T.isInfixOf` sql -> do
                        modifyIORef' appliedRef (++ [ver])
                        pure 1
                  [SqlText ver]
                    | "DELETE FROM \"ask_migrations\"" `T.isInfixOf` sql -> do
                        modifyIORef' appliedRef (filter (/= ver))
                        pure 1
                  _ -> pure 0
            , execBatch = \sql -> record ("batch:" <> sql) []
            }
        mockPgDb =
          DbHandle
            { dialect = PostgresDialect
            , withConnection = \act -> act mkConn
            , withTransaction = \act -> do
                record "BEGIN" []
                res <- act mkConn
                record "COMMIT" []
                pure res
            , closeDb = pure ()
            }
        migs =
          [ Migration "001_init" "CREATE TABLE a (id BIGSERIAL PRIMARY KEY);" "DROP TABLE a;"
          , Migration "002_next" "CREATE TABLE b (id BIGSERIAL PRIMARY KEY);" "DROP TABLE b;"
          ]

    applied <- runMigrations mockPgDb migs
    applied `shouldBe` ["001_init", "002_next"]

    rolledBack <- rollbackLastMigration mockPgDb migs
    rolledBack `shouldBe` Just "002_next"
    remaining <- readIORef appliedRef
    remaining `shouldBe` ["001_init"]

    events <- readIORef logRef
    let lockCalls = filter (\(op, _) -> "pg_advisory_xact_lock" `T.isInfixOf` op) events
    length lockCalls `shouldBe` 2
    all (\(_, ps) -> ps == [SqlInteger pgMigrationLockKey]) lockCalls `shouldBe` True
    length (filter (\(op, _) -> op == "BEGIN") events) `shouldBe` 2
    length (filter (\(op, _) -> op == "COMMIT") events) `shouldBe` 2

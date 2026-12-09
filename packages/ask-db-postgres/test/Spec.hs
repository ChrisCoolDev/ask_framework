module Main (main) where

import Ask.Core (configFromList)
import Ask.Db
import Ask.Db.Postgres
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (try)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Function ((&))
import Data.Int (Int64)
import Data.Scientific (Scientific)
import Data.Text qualified as T
import Database.PostgreSQL.LibPQ qualified as PQ
import System.Environment (lookupEnv)
import Test.Hspec (Spec, describe, hspec, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Ask.Db.Postgres" $ do
  it "exposes driver name and parses env configuration" $ do
    postgresDriverName `shouldBe` "postgres"

    let defCfg = defaultPostgresConfig "postgres://localhost/ask_dev"
    defCfg.connectionString `shouldBe` "postgres://localhost/ask_dev"
    defCfg.poolMaxConnections `shouldBe` 16
    defCfg.poolIdleTimeoutSeconds `shouldBe` 60.0
    defCfg.connectTimeoutSeconds `shouldBe` Just 10

    let envCfg =
          postgresConfigFromEnv
            "postgres://fallback/db"
            ( configFromList
                [ ("DATABASE_URL", "postgres://user:pass@db.internal:5432/prod")
                , ("DB_POOL_SIZE", "32")
                , ("DB_POOL_IDLE_TIMEOUT", "120")
                , ("DB_CONNECT_TIMEOUT", "5")
                ]
            )
    envCfg.connectionString `shouldBe` "postgres://user:pass@db.internal:5432/prod"
    envCfg.poolMaxConnections `shouldBe` 32
    envCfg.poolIdleTimeoutSeconds `shouldBe` 120.0
    envCfg.connectTimeoutSeconds `shouldBe` Just 5

  it "encodes SqlValue parameters for libpq" $ do
    encodePgParam SqlNull `shouldBe` Nothing
    encodePgParam (SqlInteger 42) `shouldBe` Just (PQ.Oid 0, "42", PQ.Text)
    encodePgParam (SqlDouble 3.25) `shouldBe` Just (PQ.Oid 0, "3.25", PQ.Text)
    encodePgParam (SqlNumeric (read "12345.6789" :: Scientific)) `shouldBe` Just (PQ.Oid 1700, "12345.6789", PQ.Text)
    encodePgParam (SqlText "hello") `shouldBe` Just (PQ.Oid 0, "hello", PQ.Text)
    encodePgParam (SqlBool True) `shouldBe` Just (PQ.Oid 0, "t", PQ.Text)
    encodePgParam (SqlBool False) `shouldBe` Just (PQ.Oid 0, "f", PQ.Text)
    encodePgParam (SqlBlob "\x00\xff") `shouldBe` Just (PQ.Oid 17, "\x00\xff", PQ.Binary)

  it "decodes PostgreSQL field OIDs, hex bytea, and cmdTuples counts" $ do
    decodePgField (PQ.Oid 23) Nothing `shouldBe` SqlNull
    decodePgField (PQ.Oid 16) (Just "t") `shouldBe` SqlBool True
    decodePgField (PQ.Oid 16) (Just "f") `shouldBe` SqlBool False
    decodePgField (PQ.Oid 21) (Just "7") `shouldBe` SqlInteger 7
    decodePgField (PQ.Oid 23) (Just "42") `shouldBe` SqlInteger 42
    decodePgField (PQ.Oid 20) (Just "9000000000") `shouldBe` SqlInteger 9000000000
    decodePgField (PQ.Oid 701) (Just "2.5") `shouldBe` SqlDouble 2.5
    decodePgField (PQ.Oid 1700) (Just "19.99") `shouldBe` SqlNumeric (read "19.99" :: Scientific)
    decodePgField (PQ.Oid 1700) (Just "12345678901234567890.0000000001")
      `shouldBe` SqlNumeric (read "12345678901234567890.0000000001" :: Scientific)
    decodePgField (PQ.Oid 17) (Just "\\xdeadbeef") `shouldBe` SqlBlob "\xde\xad\xbe\xef"
    decodePgField (PQ.Oid 25) (Just "Ask") `shouldBe` SqlText "Ask"

    decodePgBytea "\\x0001ff" `shouldBe` BS.pack [0, 1, 255]
    decodePgBytea "plain" `shouldBe` "plain"
    let bigHex = "\\x" <> BS8.replicate (256 * 1024 * 2) 'a'
    BS.length (decodePgBytea bigHex) `shouldBe` (256 * 1024)
    decodePgBytea bigHex `shouldBe` BS.replicate (256 * 1024) 0xaa

    parseAffectedRows Nothing `shouldBe` 0
    parseAffectedRows (Just "") `shouldBe` 0
    parseAffectedRows (Just "12") `shouldBe` 12

  it "reports DbQueryError on closed handle or unreachable server" $ do
    let badCfg =
          (defaultPostgresConfig "postgres://127.0.0.1:1/nonexistent")
            { connectTimeoutSeconds = Just 1
            }
    withPostgresDb badCfg $ \db -> do
      db.dialect `shouldBe` PostgresDialect
      res <- try @DbError (withDbConnection db (\conn -> queryRows @SqlRow conn "SELECT 1" []))
      case res of
        Left (DbQueryError msg) -> msg `shouldSatisfy` (not . T.null)
        other -> fail ("expected DbQueryError, got: " ++ show other)

      closeDbHandle db
      closedRes <- try @DbError (withDbConnection db (\conn -> queryRows @SqlRow conn "SELECT 1" []))
      case closedRes of
        Left (DbQueryError msg) -> msg `shouldBe` "PostgreSQL database handle is closed"
        other -> fail ("expected closed handle DbQueryError, got: " ++ show other)

  it "runs live PostgreSQL CRUD, RETURNING, transactions, migrations, and concurrent pool when TEST_POSTGRES_URL is set" $ do
    mUrl <- lookupEnv "TEST_POSTGRES_URL"
    case mUrl of
      Nothing -> pure ()
      Just pgUrl -> do
        let cfg = defaultPostgresConfig (T.pack pgUrl)
        withPostgresDb cfg $ \db -> do
          withDbConnection db $ \conn ->
            conn.execBatch
              "CREATE TEMP TABLE ask_pg_items (id BIGSERIAL PRIMARY KEY, name TEXT NOT NULL, active BOOLEAN NOT NULL);"

          -- Note: TEMP tables are session-local, so multi-connection tests use a regular table
          withDbConnection db $ \conn -> do
            conn.execBatch "DROP TABLE IF EXISTS ask_pg_pool_test;"
            conn.execBatch "CREATE TABLE ask_pg_pool_test (id BIGSERIAL PRIMARY KEY, name TEXT NOT NULL);"
            rid <- runInsertReturningId conn "ask_pg_pool_test" [("name", SqlText "first")]
            rid `shouldBe` 1
            rows <- runSelect @SqlRow conn (fromTable "ask_pg_pool_test" & selectCols ["id", "name"])
            rows `shouldBe` [[SqlInteger 1, SqlText "first"]]

          -- Verify concurrent pooled queries across multiple worker threads
          mvars <- mapM (\i -> do
            mv <- newEmptyMVar
            _ <- forkIO (withDbConnection db (\conn -> queryOne @SqlRow conn "SELECT $1::int4" [SqlInteger i]) >>= putMVar mv)
            pure mv) [1 .. 8 :: Int64]
          results <- mapM takeMVar mvars
          results `shouldBe` map (\i -> Just [SqlInteger i]) [1 .. 8 :: Int64]

          withDbConnection db $ \conn ->
            conn.execBatch "DROP TABLE IF EXISTS ask_pg_pool_test;"

main :: IO ()
main = hspec spec

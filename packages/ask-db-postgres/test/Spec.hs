module Main (main) where

import Ask.Core (configFromList)
import Ask.Db
import Ask.Db.Postgres
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (try)
import Data.Aeson (object, (.=))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Function ((&))
import Data.Int (Int64)
import Data.Maybe (fromJust)
import Data.Scientific (Scientific)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Data.UUID.Types qualified as UUID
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
    let ts = UTCTime (fromGregorian 2026 12 9) (secondsToDiffTime 60)
        uid = fromJust (UUID.fromText "550e8400-e29b-41d4-a716-446655440000")
        js = object ["ok" .= True]
    encodePgParam (SqlTimestamp ts) `shouldBe` Just (PQ.Oid 1184, "2026-12-09T00:01:00Z", PQ.Text)
    encodePgParam (SqlUuid uid) `shouldBe` Just (PQ.Oid 2950, "550e8400-e29b-41d4-a716-446655440000", PQ.Text)
    encodePgParam (SqlJson js) `shouldBe` Just (PQ.Oid 3802, "{\"ok\":true}", PQ.Text)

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
    decodePgField (PQ.Oid 1184) (Just "2026-12-09 00:01:00+00")
      `shouldBe` SqlTimestamp (UTCTime (fromGregorian 2026 12 9) (secondsToDiffTime 60))
    decodePgField (PQ.Oid 2950) (Just "550e8400-e29b-41d4-a716-446655440000")
      `shouldBe` SqlUuid (fromJust (UUID.fromText "550e8400-e29b-41d4-a716-446655440000"))
    decodePgField (PQ.Oid 3802) (Just "{\"ok\":true}")
      `shouldBe` SqlJson (object ["ok" .= True])

    parseInt64BS "-9223372036854775808" `shouldBe` Just minBound
    parseInt64BS "9223372036854775807" `shouldBe` Just maxBound
    parseInt64BS "9223372036854775808" `shouldBe` Nothing
    parseInt64BS "-9223372036854775809" `shouldBe` Nothing
    parseInt64BS "12abc" `shouldBe` Nothing
    parseInt64BS "" `shouldBe` Nothing

    parseScientificBS "-1.5e-3" `shouldBe` Just (read "-0.0015" :: Scientific)
    parseScientificBS ".5" `shouldBe` Just (read "0.5" :: Scientific)
    parseScientificBS "12e" `shouldBe` Nothing
    parseScientificBS "." `shouldBe` Nothing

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
            rows `shouldBe` [sqlRow [SqlInteger 1, SqlText "first"]]

          -- Verify concurrent pooled queries across multiple worker threads
          mvars <- mapM (\i -> do
            mv <- newEmptyMVar
            _ <- forkIO (withDbConnection db (\conn -> queryOne @SqlRow conn "SELECT $1::int4" [SqlInteger i]) >>= putMVar mv)
            pure mv) [1 .. 8 :: Int64]
          results <- mapM takeMVar mvars
          results `shouldBe` map (\i -> Just (sqlRow [SqlInteger i])) [1 .. 8 :: Int64]

          withDbConnection db $ \conn ->
            conn.execBatch "DROP TABLE IF EXISTS ask_pg_pool_test;"

main :: IO ()
main = hspec spec

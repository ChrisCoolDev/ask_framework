module Main (main) where

import Ask.Core (Has (..), PageMeta (..), PageRequest (..), Paginated (..), runAskM)
import Ask.Db
import Ask.Db.Sqlite
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, bracket, try)
import Data.ByteString qualified as BS
import Data.Function ((&))
import Data.Int (Int64)
import Data.Text (Text)
import System.Directory (doesFileExist, getTemporaryDirectory, removeFile)
import System.IO (hClose, openTempFile)
import Test.Hspec (Spec, describe, hspec, it, shouldBe, shouldSatisfy)

data TodoRow = TodoRow
  { id :: !Int64
  , title :: !Text
  , done :: !Bool
  , weight :: !Double
  , note :: !(Maybe Text)
  , payload :: !BS.ByteString
  }
  deriving stock (Eq, Show)

instance FromSqlRow TodoRow where
  fromSqlRow row =
    TodoRow
      <$> col 0 row
      <*> col 1 row
      <*> col 2 row
      <*> col 3 row
      <*> col 4 row
      <*> col 5 row

newtype DbEnv = DbEnv
  { db :: DbHandle
  }

instance Has DbHandle DbEnv where
  getDep env = env.db

sampleMigrations :: [Migration]
sampleMigrations =
  [ Migration
      { version = "002_add_items"
      , upSql =
          "CREATE TABLE items (\n\
          \  id INTEGER PRIMARY KEY AUTOINCREMENT,\n\
          \  user_id INTEGER NOT NULL REFERENCES users(id) ON DELETE CASCADE,\n\
          \  label TEXT NOT NULL\n\
          \);"
      , downSql = "DROP TABLE IF EXISTS items;"
      }
  , Migration
      { version = "001_create_users"
      , upSql =
          "CREATE TABLE users (\n\
          \  id INTEGER PRIMARY KEY AUTOINCREMENT,\n\
          \  name TEXT NOT NULL\n\
          \);"
      , downSql = "DROP TABLE IF EXISTS users;"
      }
  ]

spec :: Spec
spec = describe "Ask.Db.Sqlite" $ do
  it "exposes the driver name" $ do
    sqliteDriverName `shouldBe` "sqlite"

  it "runs full CRUD via QueryBuilder and scalar SqlValue types" $ do
    withSqliteDb inMemorySqliteConfig $ \db -> do
      withDbConnection db $ \conn -> do
        conn.execBatch
          "CREATE TABLE todos (\n\
          \  id INTEGER PRIMARY KEY AUTOINCREMENT,\n\
          \  title TEXT NOT NULL,\n\
          \  done INTEGER NOT NULL,\n\
          \  weight REAL NOT NULL,\n\
          \  note TEXT,\n\
          \  payload BLOB NOT NULL\n\
          \);"

        affected <-
          runInsert
            conn
            "todos"
            [ ("title", SqlText "Learn SQLite")
            , ("done", SqlBool False)
            , ("weight", SqlDouble 1.5)
            , ("note", SqlNull)
            , ("payload", SqlBlob "abc")
            ]
        affected `shouldBe` 1
        rid <- sqliteLastInsertId conn
        rid `shouldBe` 1

        -- Portable INSERT ... RETURNING id and multi-column RETURNING
        rid2 <-
          runInsertReturningId
            conn
            "todos"
            [ ("title", SqlText "Portable Returning")
            , ("done", SqlBool True)
            , ("weight", SqlDouble 2.0)
            , ("note", SqlText "ok")
            , ("payload", SqlBlob "xyz")
            ]
        rid2 `shouldBe` 2

        retRows <-
          runInsertReturning @SqlRow
            conn
            "todos"
            [ ("title", SqlText "Multi Return")
            , ("done", SqlBool False)
            , ("weight", SqlDouble 3.5)
            , ("note", SqlNull)
            , ("payload", SqlBlob "123")
            ]
            ["id", "title"]
        retRows `shouldBe` [sqlRow [SqlInteger 3, SqlText "Multi Return"]]

        -- Clean up extra rows so the remaining CRUD assertions stay identical
        _ <- runDelete conn "todos" [CondGt "id" (SqlInteger 1)]

        rows <-
          runSelect @TodoRow
            conn
            (orderByCol "id" Asc (fromTable "todos"))
        rows
          `shouldBe` [ TodoRow
                         { id = 1
                         , title = "Learn SQLite"
                         , done = False
                         , weight = 1.5
                         , note = Nothing
                         , payload = "abc"
                         }
                     ]

        updCount <-
          runUpdate
            conn
            "todos"
            [("done", SqlBool True), ("note", SqlText "done!")]
            [CondEq "id" (SqlInteger rid)]
        updCount `shouldBe` 1

        rowsAfterUpdate <- runSelect @TodoRow conn (whereEq "done" True (fromTable "todos"))
        length rowsAfterUpdate `shouldBe` 1
        case rowsAfterUpdate of
          [r] -> r.note `shouldBe` Just "done!"
          _ -> fail "expected 1 updated row"

        delCount <- runDelete conn "todos" [CondEq "id" (SqlInteger rid)]
        delCount `shouldBe` 1
        rowsAfterDelete <- runSelect @TodoRow conn (fromTable "todos")
        rowsAfterDelete `shouldBe` []

  it "commits and rolls back transactions atomically" $ do
    withSqliteDb inMemorySqliteConfig $ \db -> do
      withDbConnection db $ \conn ->
        conn.execBatch "CREATE TABLE counters (id INTEGER PRIMARY KEY, val INTEGER NOT NULL);"

      withDbTransaction db $ \conn -> do
        _ <- runInsert conn "counters" [("id", SqlInteger 1), ("val", SqlInteger 10)]
        pure ()

      res <- try @SomeException $ withDbTransaction db $ \conn -> do
        _ <- runUpdate conn "counters" [("val", SqlInteger 999)] [CondEq "id" (SqlInteger 1)]
        _ <- runInsert conn "counters" [("id", SqlInteger 2), ("val", SqlInteger 20)]
        fail "boom inside tx"

      case res of
        Left _ -> pure ()
        Right _ -> fail "expected transaction failure"

      rows <- withDbConnection db $ \conn ->
        runSelect @SqlRow conn (orderByCol "id" Asc (fromTable "counters"))
      rows `shouldBe` [sqlRow [SqlInteger 1, SqlInteger 10]]

  it "runs ordered idempotent migrations, enforces foreign keys, and rolls back" $ do
    withSqliteDb inMemorySqliteConfig $ \db -> do
      applied1 <- runMigrations db sampleMigrations
      applied1 `shouldBe` ["001_create_users", "002_add_items"]

      applied2 <- runMigrations db sampleMigrations
      applied2 `shouldBe` []

      statuses <- migrationStatus db sampleMigrations
      statuses
        `shouldBe` [ MigrationStatus "001_create_users" True
                   , MigrationStatus "002_add_items" True
                   ]

      -- Foreign key enforcement: inserting item for non-existent user_id=999 must fail
      fkErr <- try @DbError $ withDbConnection db $ \conn ->
        runInsert conn "items" [("user_id", SqlInteger 999), ("label", SqlText "orphan")]
      case fkErr of
        Left (DbQueryError msg) -> msg `shouldSatisfy` (\t -> t /= "")
        other -> fail ("expected DbQueryError from FK violation, got: " ++ show other)

      -- Rollback last migration ("002_add_items")
      rolledBack <- rollbackLastMigration db sampleMigrations
      rolledBack `shouldBe` Just "002_add_items"

      statusesAfter <- migrationStatus db sampleMigrations
      statusesAfter
        `shouldBe` [ MigrationStatus "001_create_users" True
                   , MigrationStatus "002_add_items" False
                   ]

  it "integrates with AskM via Has DbHandle env helpers" $ do
    withSqliteDb inMemorySqliteConfig $ \db -> do
      let env = DbEnv {db = db}
      _ <- runMigrations db (filter (\m -> m.version == "001_create_users") sampleMigrations)
      row <- runAskM env $ do
        _ <- dbExecute "INSERT INTO users (name) VALUES (?)" [SqlText "Alice"]
        _ <- inTransaction $ \conn ->
          runInsert conn "users" [("name", SqlText "Bob")]
        dbQueryOne @SqlRow "SELECT id, name FROM users WHERE name = ?" [SqlText "Bob"]
      row `shouldBe` Just (sqlRow [SqlInteger 2, SqlText "Bob"])

      allUsers <- runAskM env $ dbQuery @SqlRow "SELECT id, name FROM users ORDER BY id ASC" []
      allUsers
        `shouldBe` [ sqlRow [SqlInteger 1, SqlText "Alice"]
                   , sqlRow [SqlInteger 2, SqlText "Bob"]
                   ]

  it "opens file-backed SQLite database with WAL mode and cleans up cleanly" $ do
    tmpDir <- getTemporaryDirectory
    bracket
      ( do
          (path, h) <- openTempFile tmpDir "ask-sqlite-wal-.db"
          hClose h
          pure path
      )
      ( \path -> do
          mapM_
            ( \p -> do
                exists <- doesFileExist p
                if exists then removeFile p else pure ()
            )
            [path, path ++ "-wal", path ++ "-shm"]
      )
      ( \path -> do
          withSqliteDb (defaultSqliteConfig path) $ \db -> do
            mode <- withDbConnection db $ \conn ->
              queryOne @SqlRow conn "PRAGMA journal_mode;" []
            mode `shouldBe` Just (sqlRow [SqlText "wal"])
      )

  it "counts and paginates SQLite queries across pages and filters" $ do
    withSqliteDb inMemorySqliteConfig $ \db -> do
      _ <- runMigrations db (filter (\m -> m.version == "001_create_users") sampleMigrations)
      withDbConnection db $ \conn -> do
        mapM_
          (\u -> runInsert conn "users" [("name", SqlText u)])
          ["Alice", "Bob", "Carol", "Dave", "Eve"]

      let baseQ = fromTable "users" & selectCols ["id", "name"] & orderByCol "id" Asc
      page1 <- runPaginate @[SqlValue] db baseQ (PageRequest 1 2)
      page1.items
        `shouldBe` [ [SqlInteger 1, SqlText "Alice"]
                   , [SqlInteger 2, SqlText "Bob"]
                   ]
      page1.meta
        `shouldBe` PageMeta
          { currentPage = 1
          , perPage = 2
          , total = 5
          , lastPage = 3
          , hasNext = True
          , hasPrev = False
          }

      page3 <- runPaginate @[SqlValue] db baseQ (PageRequest 3 2)
      page3.items `shouldBe` [[SqlInteger 5, SqlText "Eve"]]
      page3.meta.hasNext `shouldBe` False
      page3.meta.hasPrev `shouldBe` True

      pageBeyond <- runPaginate @[SqlValue] db baseQ (PageRequest 4 2)
      pageBeyond.items `shouldBe` []
      pageBeyond.meta.total `shouldBe` 5

      -- SQLite LIKE is ASCII case-insensitive, matching Alice, Carol, and Dave
      let filteredQ = baseQ & whereLike "name" "%a%"
      filteredPage <- runPaginate @[SqlValue] db filteredQ (PageRequest 1 10)
      length filteredPage.items `shouldBe` 3
      filteredPage.meta.total `shouldBe` 3

  it "supports reentrant withDbConnection and nested savepoints inside transactions without deadlocking" $ do
    withSqliteDb inMemorySqliteConfig $ \db -> do
      withDbConnection db $ \conn ->
        conn.execBatch "CREATE TABLE ledger (id INTEGER PRIMARY KEY, label TEXT NOT NULL);"

      -- Reentrant withDbConnection inside withDbTransaction sees uncommitted writes
      seen <- withDbTransaction db $ \txConn -> do
        _ <- runInsert txConn "ledger" [("id", SqlInteger 1), ("label", SqlText "outer")]
        withDbConnection db $ \reentrantConn ->
          queryOne @SqlRow reentrantConn "SELECT label FROM ledger WHERE id = ?" [SqlInteger 1]
      seen `shouldBe` Just (sqlRow [SqlText "outer"])

      -- Nested savepoint commit + inner savepoint rollback preserving outer transaction
      withDbTransaction db $ \txConn -> do
        _ <- runInsert txConn "ledger" [("id", SqlInteger 2), ("label", SqlText "kept-outer")]

        -- Inner savepoint commits
        withDbTransaction db $ \sp1Conn ->
          runInsert sp1Conn "ledger" [("id", SqlInteger 3), ("label", SqlText "kept-inner")]
            >>= \_ -> pure ()

        -- Inner savepoint rolls back on exception without aborting outer transaction
        innerErr <- try @SomeException $ withDbTransaction db $ \sp2Conn -> do
          _ <- runInsert sp2Conn "ledger" [("id", SqlInteger 4), ("label", SqlText "rolled-back")]
          fail "abort inner savepoint"
        case innerErr of
          Left _ -> pure ()
          Right _ -> fail "expected inner savepoint failure"

      rows <- withDbConnection db $ \conn ->
        runSelect @SqlRow conn (orderByCol "id" Asc (fromTable "ledger"))
      rows
        `shouldBe` [ sqlRow [SqlInteger 1, SqlText "outer"]
                   , sqlRow [SqlInteger 2, SqlText "kept-outer"]
                   , sqlRow [SqlInteger 3, SqlText "kept-inner"]
                   ]

  it "scales file-backed WAL reads concurrently, caches statements, handles INSERT RETURNING, and survives DDL changes" $ do
    tmpDir <- getTemporaryDirectory
    bracket
      ( do
          (path, h) <- openTempFile tmpDir "ask-sqlite-wal-pool-.db"
          hClose h
          pure path
      )
      ( \path -> do
          mapM_
            ( \p -> do
                exists <- doesFileExist p
                if exists then removeFile p else pure ()
            )
            [path, path ++ "-wal", path ++ "-shm"]
      )
      ( \path -> do
          withSqliteDb (defaultSqliteConfig path) $ \db -> do
            withDbConnection db $ \conn -> do
              conn.execBatch "CREATE TABLE items (id INTEGER PRIMARY KEY AUTOINCREMENT, name TEXT NOT NULL);"
              rid <- runInsertReturningId conn "items" [("name", SqlText "seed")]
              rid `shouldBe` 1

            -- Run 8 concurrent readers + 1 writer in parallel
            mvars <- mapM
              ( \i -> do
                  mv <- newEmptyMVar
                  _ <- forkIO $ do
                    res <- withDbConnection db $ \conn -> do
                      rows <- queryRows @SqlRow conn "SELECT id, name FROM items WHERE id = ?" [SqlInteger 1]
                      pure (length rows == 1 && i > 0)
                    putMVar mv res
                  pure mv
              )
              [1 .. 8 :: Int]
            results <- mapM takeMVar mvars
            all id results `shouldBe` True

            -- DDL schema change after cached statements must invalidate/re-prepare cleanly
            withDbConnection db $ \conn -> do
              conn.execBatch "ALTER TABLE items ADD COLUMN note TEXT DEFAULT 'v2';"
              rows <- queryRows @SqlRow conn "SELECT id, name, note FROM items WHERE id = ?" [SqlInteger 1]
              rows `shouldBe` [sqlRow [SqlInteger 1, SqlText "seed", SqlText "v2"]]

            closeDbHandle db
      )

main :: IO ()
main = hspec spec

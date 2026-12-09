module Ask.Db.Sqlite
  ( sqliteDriverName
  , SqliteConfig (..)
  , defaultSqliteConfig
  , inMemorySqliteConfig
  , openSqliteDb
  , withSqliteDb
  , sqliteFromEnv
  , sqliteInMemory
  , sqliteLastInsertId
  ) where

import Ask.Core (Config, getTextOr)

import Ask.Db.Connection
  ( DbConnection (..)
  , DbHandle (..)
  , closeDbHandle
  , queryOne
  )
import Ask.Db.Types (DbError (..), SqlDialect (..), SqlRow, SqlValue (..), col)
import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Exception (SomeException, bracket, catch, displayException, onException, throwIO, try)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Int (Int64)
import Data.Scientific (FPFormat (Fixed), formatScientific)
import Data.Text qualified as T
import Database.SQLite3 qualified as SQL3

sqliteDriverName :: String
sqliteDriverName = "sqlite"

-- | Configuration for opening a SQLite database handle.
data SqliteConfig = SqliteConfig
  { databasePath :: !FilePath
  , enableWal :: !Bool
  , enableForeignKeys :: !Bool
  , busyTimeoutMs :: !Int
  }
  deriving stock (Eq, Show)

-- | File-backed SQLite defaults: WAL enabled, foreign keys ON, 5s busy timeout.
defaultSqliteConfig :: FilePath -> SqliteConfig
defaultSqliteConfig path =
  SqliteConfig
    { databasePath = path
    , enableWal = True
    , enableForeignKeys = True
    , busyTimeoutMs = 5000
    }

-- | In-memory SQLite configuration (great for fast deterministic tests).
inMemorySqliteConfig :: SqliteConfig
inMemorySqliteConfig =
  SqliteConfig
    { databasePath = ":memory:"
    , enableWal = False
    , enableForeignKeys = True
    , busyTimeoutMs = 5000
    }

wrapSqlite :: IO a -> IO a
wrapSqlite action =
  action `catch` \(err :: SQL3.SQLError) ->
    throwIO (DbQueryError (T.pack (displayException err)))

toSqliteParam :: SqlValue -> SQL3.SQLData
toSqliteParam val = case val of
  SqlNull -> SQL3.SQLNull
  SqlInteger n -> SQL3.SQLInteger n
  SqlDouble d -> SQL3.SQLFloat d
  SqlNumeric s -> SQL3.SQLText (T.pack (formatScientific Fixed Nothing s))
  SqlText t -> SQL3.SQLText t
  SqlBlob bs -> SQL3.SQLBlob bs
  SqlBool b -> SQL3.SQLInteger (if b then 1 else 0)

fromSqliteData :: SQL3.SQLData -> SqlValue
fromSqliteData dat = case dat of
  SQL3.SQLNull -> SqlNull
  SQL3.SQLInteger n -> SqlInteger n
  SQL3.SQLFloat d -> SqlDouble d
  SQL3.SQLText t -> SqlText t
  SQL3.SQLBlob bs -> SqlBlob bs

mkConn :: SQL3.Database -> DbConnection
mkConn db =
  DbConnection
    { dialect = SqliteDialect
    , queryRaw = \sql params -> wrapSqlite $
        bracket (SQL3.prepare db sql) SQL3.finalize $ \stmt -> do
          SQL3.bind stmt (map toSqliteParam params)
          collectRows stmt []
    , execRaw = \sql params -> wrapSqlite $
        bracket (SQL3.prepare db sql) SQL3.finalize $ \stmt -> do
          SQL3.bind stmt (map toSqliteParam params)
          _ <- SQL3.step stmt
          fromIntegral <$> SQL3.changes db
    , execBatch = \sql -> wrapSqlite (SQL3.exec db sql)
    }
  where
    collectRows :: SQL3.Statement -> [SqlRow] -> IO [SqlRow]
    collectRows stmt acc = do
      stepRes <- SQL3.step stmt
      case stepRes of
        SQL3.Done -> pure (reverse acc)
        SQL3.Row -> do
          cols <- SQL3.columns stmt
          collectRows stmt (map fromSqliteData cols : acc)

-- | Open a thread-safe SQLite 'DbHandle'.
openSqliteDb :: SqliteConfig -> IO DbHandle
openSqliteDb cfg = wrapSqlite $ do
  db <- SQL3.open (T.pack cfg.databasePath)
  ( do
      SQL3.exec db ("PRAGMA busy_timeout = " <> T.pack (show cfg.busyTimeoutMs) <> ";")
      if cfg.enableForeignKeys
        then SQL3.exec db "PRAGMA foreign_keys = ON;"
        else pure ()
      if cfg.enableWal && cfg.databasePath /= ":memory:"
        then SQL3.exec db "PRAGMA journal_mode = WAL;"
        else pure ()
    )
    `onException` SQL3.close db
  connVar <- newMVar db
  closedRef <- newIORef False
  let ensureOpen action =
        withMVar connVar $ \connDb -> do
          isClosed <- atomicModifyIORef' closedRef (\c -> (c, c))
          if isClosed
            then throwIO (DbQueryError "SQLite database handle is closed")
            else action connDb
  pure
    DbHandle
      { dialect = SqliteDialect
      , withConnection = \action -> ensureOpen (\connDb -> action (mkConn connDb))
      , withTransaction = \action -> ensureOpen $ \connDb -> do
          wrapSqlite (SQL3.exec connDb "BEGIN IMMEDIATE;")
          res <-
            action (mkConn connDb) `onException` do
              _ <- try @SomeException (SQL3.exec connDb "ROLLBACK;")
              pure ()
          wrapSqlite (SQL3.exec connDb "COMMIT;")
          pure res
      , closeDb =
          withMVar connVar $ \connDb -> do
            shouldClose <- atomicModifyIORef' closedRef $ \alreadyClosed ->
              if alreadyClosed
                then (True, False)
                else (True, True)
            if shouldClose
              then wrapSqlite (SQL3.close connDb)
              else pure ()
      }

-- | Open a SQLite 'DbHandle', run an action, and guarantee cleanup.
withSqliteDb :: SqliteConfig -> (DbHandle -> IO a) -> IO a
withSqliteDb cfg = bracket (openSqliteDb cfg) closeDbHandle

-- | Open a file-backed SQLite 'DbHandle' reading @DB_PATH@ from 'Config' (falling back to @defaultPath@).
sqliteFromEnv :: FilePath -> Config -> IO DbHandle
sqliteFromEnv defaultPath cfg =
  let dbPath = T.unpack (getTextOr "DB_PATH" (T.pack defaultPath) cfg)
   in openSqliteDb (defaultSqliteConfig dbPath)

-- | Open an in-memory SQLite 'DbHandle' (useful for tests with 'Ask.Application').
sqliteInMemory :: Config -> IO DbHandle
sqliteInMemory _ = openSqliteDb inMemorySqliteConfig

-- | Retrieve the rowid of the most recent @INSERT@ on the given connection.
sqliteLastInsertId :: DbConnection -> IO Int64
sqliteLastInsertId conn = do
  mRow <- queryOne @SqlRow conn "SELECT last_insert_rowid()" []
  case mRow of
    Nothing -> throwIO (DbQueryError "last_insert_rowid() returned no rows")
    Just row -> case col @Int64 0 row of
      Left err -> throwIO (DbDecodeError err)
      Right rid -> pure rid

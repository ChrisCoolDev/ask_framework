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
  , lookupActiveTx
  , newTxRegistry
  , queryOne
  , withActiveTx
  , withNestedSavepoint
  )
import Ask.Db.Types (DbError (..), SqlDialect (..), SqlRow, SqlValue (..), col)
import Control.Concurrent (myThreadId)
import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Exception (SomeException, bracket, catch, displayException, finally, onException, throwIO, try)
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as BSL
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Pool qualified as Pool
import Data.Scientific (FPFormat (Fixed), formatScientific)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (defaultTimeLocale, formatTime)
import Data.UUID.Types qualified as UUID
import Data.Vector qualified as V
import Database.SQLite3 qualified as SQL3

sqliteDriverName :: String
sqliteDriverName = "sqlite"

-- | Configuration for opening a SQLite database handle.
data SqliteConfig = SqliteConfig
  { databasePath :: !FilePath
  , enableWal :: !Bool
  , enableForeignKeys :: !Bool
  , busyTimeoutMs :: !Int
  , readerPoolSize :: !Int
  , statementCacheSize :: !Int
  }
  deriving stock (Eq, Show)

-- | File-backed SQLite defaults: WAL enabled, foreign keys ON, 5s busy timeout,
-- 8 concurrent WAL readers, and 64 cached prepared statements per connection.
defaultSqliteConfig :: FilePath -> SqliteConfig
defaultSqliteConfig path =
  SqliteConfig
    { databasePath = path
    , enableWal = True
    , enableForeignKeys = True
    , busyTimeoutMs = 5000
    , readerPoolSize = 8
    , statementCacheSize = 64
    }

-- | In-memory SQLite configuration (great for fast deterministic tests).
inMemorySqliteConfig :: SqliteConfig
inMemorySqliteConfig =
  SqliteConfig
    { databasePath = ":memory:"
    , enableWal = False
    , enableForeignKeys = True
    , busyTimeoutMs = 5000
    , readerPoolSize = 0
    , statementCacheSize = 64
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
  SqlTimestamp t -> SQL3.SQLText (T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" t))
  SqlUuid u -> SQL3.SQLText (UUID.toText u)
  SqlJson j -> SQL3.SQLText (TE.decodeUtf8 (BSL.toStrict (Aeson.encode j)))

fromSqliteData :: SQL3.SQLData -> SqlValue
fromSqliteData dat = case dat of
  SQL3.SQLNull -> SqlNull
  SQL3.SQLInteger n -> SqlInteger n
  SQL3.SQLFloat d -> SqlDouble d
  SQL3.SQLText t -> SqlText t
  SQL3.SQLBlob bs -> SqlBlob bs

data SqliteConnState = SqliteConnState
  { rawDb :: !SQL3.Database
  , stmtCache :: !(IORef (Map Text SQL3.Statement))
  , maxCachedStmts :: !Int
  }

newConnState :: SQL3.Database -> Int -> IO SqliteConnState
newConnState db maxStmts = do
  cacheRef <- newIORef Map.empty
  pure
    SqliteConnState
      { rawDb = db
      , stmtCache = cacheRef
      , maxCachedStmts = maxStmts
      }

clearStmtCache :: SqliteConnState -> IO ()
clearStmtCache st = do
  cache <- atomicModifyIORef' st.stmtCache (\m -> (Map.empty, m))
  mapM_ (try @SomeException . SQL3.finalize) (Map.elems cache)

closeConnState :: SqliteConnState -> IO ()
closeConnState st = do
  clearStmtCache st
  wrapSqlite (SQL3.close st.rawDb)

withCachedStmt :: SqliteConnState -> Text -> (SQL3.Statement -> IO a) -> IO a
withCachedStmt st sql action
  | st.maxCachedStmts <= 0 =
      wrapSqlite $
        bracket (SQL3.prepare st.rawDb sql) SQL3.finalize action
  | otherwise = do
      cache <- readIORef st.stmtCache
      case Map.lookup sql cache of
        Just stmt -> runCached stmt
        Nothing -> do
          stmt <- wrapSqlite (SQL3.prepare st.rawDb sql)
          if Map.size cache >= st.maxCachedStmts
            then clearStmtCache st
            else pure ()
          modifyIORef' st.stmtCache (Map.insert sql stmt)
          runCached stmt
  where
    evictAndFinalize stmt = do
      modifyIORef' st.stmtCache (Map.delete sql)
      _ <- try @SomeException (SQL3.finalize stmt)
      pure ()

    runCached stmt =
      wrapSqlite
        ( ( action stmt
              `finally` ( do
                            _ <- try @SomeException (SQL3.reset stmt)
                            _ <- try @SomeException (SQL3.clearBindings stmt)
                            pure ()
                        )
          )
            `onException` evictAndFinalize stmt
        )

collectRows :: SQL3.Statement -> [SqlRow] -> IO [SqlRow]
collectRows stmt acc = do
  stepRes <- SQL3.step stmt
  case stepRes of
    SQL3.Done -> pure (reverse acc)
    SQL3.Row -> do
      cols <- SQL3.columns stmt
      collectRows stmt (V.fromList (map fromSqliteData cols) : acc)

mkConn :: SqliteConnState -> DbConnection
mkConn st =
  DbConnection
    { dialect = SqliteDialect
    , queryRaw = \sql params ->
        withCachedStmt st sql $ \stmt -> do
          SQL3.bind stmt (map toSqliteParam params)
          collectRows stmt []
    , execRaw = \sql params ->
        withCachedStmt st sql $ \stmt -> do
          SQL3.bind stmt (map toSqliteParam params)
          _ <- SQL3.step stmt
          fromIntegral <$> SQL3.changes st.rawDb
    , execBatch = \sql -> do
        clearStmtCache st
        wrapSqlite (SQL3.exec st.rawDb sql)
    }

isReadOnlySelect :: Text -> Bool
isReadOnlySelect sql =
  let stripped = T.stripStart sql
      prefix7 = T.toUpper (T.take 7 stripped)
      bodyWithoutTrailingSemi = T.dropWhileEnd (\c -> c == ' ' || c == '\n' || c == '\r' || c == '\t' || c == ';') stripped
      hasInnerSemicolon = T.any (== ';') bodyWithoutTrailingSemi
      upperSql = T.toUpper stripped
   in (prefix7 == "SELECT " || prefix7 == "SELECT\n" || prefix7 == "SELECT\t")
        && not hasInnerSemicolon
        && not ("LAST_INSERT_ROWID" `T.isInfixOf` upperSql)
        && not ("CHANGES(" `T.isInfixOf` upperSql)

openReaderConn :: SqliteConfig -> IO SqliteConnState
openReaderConn cfg = wrapSqlite $ do
  db <- SQL3.open2 (T.pack cfg.databasePath) [SQL3.SQLOpenReadOnly, SQL3.SQLOpenNoMutex] SQL3.SQLVFSDefault
  ( do
      SQL3.exec db ("PRAGMA busy_timeout = " <> T.pack (show cfg.busyTimeoutMs) <> ";")
      SQL3.exec db "PRAGMA query_only = ON;"
    )
    `onException` SQL3.close db
  newConnState db cfg.statementCacheSize

-- | Open a thread-safe SQLite 'DbHandle' with prepared statement caching,
-- reentrant transaction context (savepoints), and an optional concurrent WAL reader pool.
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
  writerState <- newConnState db cfg.statementCacheSize
  connVar <- newMVar writerState
  closedRef <- newIORef False
  txReg <- newTxRegistry
  mReaderPool <-
    if cfg.enableWal && cfg.databasePath /= ":memory:" && cfg.readerPoolSize > 0
      then
        Just
          <$> Pool.newPool
            ( Pool.defaultPoolConfig
                (openReaderConn cfg)
                closeConnState
                60.0
                (max 1 cfg.readerPoolSize)
            )
      else pure Nothing

  let ensureOpenWriter action =
        withMVar connVar $ \st -> do
          isClosed <- readIORef closedRef
          if isClosed
            then throwIO (DbQueryError "SQLite database handle is closed")
            else action st

      runReaderQuery pool sql params = do
        isClosed <- readIORef closedRef
        if isClosed
          then throwIO (DbQueryError "SQLite database handle is closed")
          else Pool.withResource pool $ \readerSt ->
            (mkConn readerSt).queryRaw sql params

      routingConn pool =
        DbConnection
          { dialect = SqliteDialect
          , queryRaw = \sql params ->
              if isReadOnlySelect sql
                then runReaderQuery pool sql params
                else ensureOpenWriter (\st -> (mkConn st).queryRaw sql params)
          , execRaw = \sql params ->
              ensureOpenWriter (\st -> (mkConn st).execRaw sql params)
          , execBatch = \sql ->
              ensureOpenWriter (\st -> (mkConn st).execBatch sql)
          }

  pure
    DbHandle
      { dialect = SqliteDialect
      , withConnection = \action -> do
          mActive <- lookupActiveTx txReg
          case mActive of
            Just (txConn, _) -> action txConn
            Nothing -> case mReaderPool of
              Just pool -> action (routingConn pool)
              Nothing -> ensureOpenWriter (\st -> action (mkConn st))
      , withTransaction = \action -> do
          mNested <- withNestedSavepoint txReg action
          case mNested of
            Just res -> pure res
            Nothing -> ensureOpenWriter $ \st -> do
              wrapSqlite (SQL3.exec st.rawDb "BEGIN IMMEDIATE;")
              tid <- myThreadId
              let txConn = mkConn st
              res <-
                withActiveTx txReg tid txConn (action txConn) `onException` do
                  _ <- try @SomeException (SQL3.exec st.rawDb "ROLLBACK;")
                  pure ()
              wrapSqlite (SQL3.exec st.rawDb "COMMIT;")
              pure res
      , closeDb = do
          shouldClose <- atomicModifyIORef' closedRef $ \alreadyClosed ->
            if alreadyClosed
              then (True, False)
              else (True, True)
          if shouldClose
            then do
              maybe (pure ()) Pool.destroyAllResources mReaderPool
              withMVar connVar closeConnState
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

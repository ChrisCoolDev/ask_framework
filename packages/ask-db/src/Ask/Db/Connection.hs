module Ask.Db.Connection
  ( DbConnection (..)
  , DbHandle (..)
  , TxRegistry
  , newTxRegistry
  , lookupActiveTx
  , withActiveTx
  , withNestedSavepoint
  , withDbConnection
  , withDbTransaction
  , closeDbHandle
  , queryRows
  , queryOne
  , executeSql
  , withDb
  , inTransaction
  , dbQuery
  , dbQueryOne
  , dbExecute
  ) where

import Ask.Core (AskM, Has, inject, liftIO)
import Ask.Db.Types (DbError (..), FromSqlRow (..), SqlDialect, SqlRow, SqlValue)
import Control.Concurrent (ThreadId, myThreadId)
import Control.Exception (SomeException, bracket_, mask, onException, throwIO, try)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

-- | Active database connection passed to queries and repositories.
data DbConnection = DbConnection
  { dialect :: !SqlDialect
  , queryRaw :: Text -> [SqlValue] -> IO [SqlRow]
  , execRaw :: Text -> [SqlValue] -> IO Int64
  , execBatch :: Text -> IO ()
  }

-- | Thread-safe database handle (pool/mutex + transaction boundary) injected via 'Has'.
data DbHandle = DbHandle
  { dialect :: !SqlDialect
  , withConnection :: forall a. (DbConnection -> IO a) -> IO a
  , withTransaction :: forall a. (DbConnection -> IO a) -> IO a
  , closeDb :: IO ()
  }

-- | Per-thread registry of active transactions for reentrant connections and nested savepoints.
newtype TxRegistry = TxRegistry (IORef (Map ThreadId (DbConnection, Int)))

-- | Create an empty 'TxRegistry'.
newTxRegistry :: IO TxRegistry
newTxRegistry = TxRegistry <$> newIORef Map.empty

-- | Look up the active transaction connection and nesting depth on the current thread.
lookupActiveTx :: TxRegistry -> IO (Maybe (DbConnection, Int))
lookupActiveTx (TxRegistry ref) = do
  m <- readIORef ref
  if Map.null m
    then pure Nothing
    else do
      tid <- myThreadId
      pure (Map.lookup tid m)

-- | Register a top-level transaction connection for the given thread during @action@.
withActiveTx :: TxRegistry -> ThreadId -> DbConnection -> IO a -> IO a
withActiveTx (TxRegistry ref) tid txConn =
  bracket_
    (atomicModifyIORef' ref (\m -> (Map.insert tid (txConn, 1) m, ())))
    (atomicModifyIORef' ref (\m -> (Map.delete tid m, ())))

-- | Run a nested transaction using SQL @SAVEPOINT@ if the current thread already has
-- an active transaction in 'TxRegistry'; returns 'Nothing' when no transaction is active.
withNestedSavepoint :: TxRegistry -> (DbConnection -> IO a) -> IO (Maybe a)
withNestedSavepoint reg@(TxRegistry ref) action = do
  mActive <- lookupActiveTx reg
  case mActive of
    Nothing -> pure Nothing
    Just (txConn, depth) -> do
      tid <- myThreadId
      let spName = "ask_sp_" <> T.pack (show depth)
          spSql = "SAVEPOINT " <> spName <> ";"
          relSql = "RELEASE SAVEPOINT " <> spName <> ";"
          rbSql = "ROLLBACK TO SAVEPOINT " <> spName <> "; " <> relSql
      res <- mask $ \restore -> do
        txConn.execBatch spSql
        r <-
          bracket_
            (atomicModifyIORef' ref (\m -> (Map.insert tid (txConn, depth + 1) m, ())))
            (atomicModifyIORef' ref (\m -> (Map.insert tid (txConn, depth) m, ())))
            ( restore (action txConn) `onException` do
                _ <- try @SomeException (txConn.execBatch rbSql)
                pure ()
            )
        txConn.execBatch relSql
        pure r
      pure (Just res)

-- | Borrow a 'DbConnection' from a 'DbHandle'.
withDbConnection :: DbHandle -> (DbConnection -> IO a) -> IO a
withDbConnection DbHandle {withConnection = runConn} = runConn

-- | Execute an action inside an atomic database transaction.
withDbTransaction :: DbHandle -> (DbConnection -> IO a) -> IO a
withDbTransaction DbHandle {withTransaction = runTx} = runTx

-- | Close the underlying database handle and release resources.
closeDbHandle :: DbHandle -> IO ()
closeDbHandle DbHandle {closeDb = closeFn} = closeFn

-- | Query and decode all matching rows from a 'DbConnection'.
queryRows :: FromSqlRow a => DbConnection -> Text -> [SqlValue] -> IO [a]
queryRows conn sql params = do
  rawRows <- conn.queryRaw sql params
  case traverse fromSqlRow rawRows of
    Left err -> throwIO (DbDecodeError err)
    Right rows -> pure rows

-- | Query and decode at most one row from a 'DbConnection'.
queryOne :: FromSqlRow a => DbConnection -> Text -> [SqlValue] -> IO (Maybe a)
queryOne conn sql params = do
  rows <- queryRows conn sql params
  pure $ case rows of
    (r : _) -> Just r
    [] -> Nothing

-- | Execute a SQL statement and return the affected row count.
executeSql :: DbConnection -> Text -> [SqlValue] -> IO Int64
executeSql conn = conn.execRaw

-- | Borrow a 'DbConnection' inside 'AskM'.
withDb :: Has DbHandle env => (DbConnection -> IO a) -> AskM env a
withDb action = do
  db <- inject @DbHandle
  liftIO (withDbConnection db action)

-- | Run a database action inside an atomic transaction in 'AskM'.
inTransaction :: Has DbHandle env => (DbConnection -> IO a) -> AskM env a
inTransaction action = do
  db <- inject @DbHandle
  liftIO (withDbTransaction db action)

-- | Query and decode rows inside 'AskM'.
dbQuery :: forall a env. (Has DbHandle env, FromSqlRow a) => Text -> [SqlValue] -> AskM env [a]
dbQuery sql params = withDb (\conn -> queryRows conn sql params)

-- | Query and decode a single optional row inside 'AskM'.
dbQueryOne :: forall a env. (Has DbHandle env, FromSqlRow a) => Text -> [SqlValue] -> AskM env (Maybe a)
dbQueryOne sql params = withDb (\conn -> queryOne conn sql params)

-- | Execute a SQL statement inside 'AskM'.
dbExecute :: Has DbHandle env => Text -> [SqlValue] -> AskM env Int64
dbExecute sql params = withDb (\conn -> executeSql conn sql params)

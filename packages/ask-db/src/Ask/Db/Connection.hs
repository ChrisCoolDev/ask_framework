module Ask.Db.Connection
  ( DbConnection (..)
  , DbHandle (..)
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
import Control.Exception (throwIO)
import Data.Int (Int64)
import Data.Text (Text)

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

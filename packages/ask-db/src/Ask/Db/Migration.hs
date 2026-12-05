module Ask.Db.Migration
  ( Migration (..)
  , MigrationStatus (..)
  , ensureMigrationsTable
  , appliedVersions
  , migrationStatus
  , runMigrations
  , rollbackLastMigration
  ) where

import Ask.Db.Connection (DbConnection (..), DbHandle, queryRows, withDbConnection, withDbTransaction)
import Ask.Db.QueryBuilder
  ( Condition (..)
  , SortDirection (..)
  , fromTable
  , orderByCol
  , renderSelect
  , runDelete
  , runInsert
  , selectCols
  )
import Ask.Db.Types (DbError (..), SqlRow, SqlValue (..), col)
import Control.Exception (throwIO)
import Data.List (find, sortOn)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (defaultTimeLocale, formatTime, getCurrentTime)

-- | Versioned SQL migration with @up@ and @down@ scripts.
data Migration = Migration
  { version :: !Text
  , upSql :: !Text
  , downSql :: !Text
  }
  deriving stock (Eq, Show)

-- | Status entry indicating whether a 'Migration' has been applied.
data MigrationStatus = MigrationStatus
  { version :: !Text
  , applied :: !Bool
  }
  deriving stock (Eq, Show)

migrationsTable :: Text
migrationsTable = "ask_migrations"

-- | Create the @ask_migrations@ tracking table if it does not exist.
ensureMigrationsTable :: DbHandle -> IO ()
ensureMigrationsTable db =
  withDbConnection db $ \conn ->
    conn.execBatch
      "CREATE TABLE IF NOT EXISTS \"ask_migrations\" (\"version\" TEXT PRIMARY KEY, \"applied_at\" TEXT NOT NULL);"

-- | List applied migration versions in ascending lexicographical order.
appliedVersions :: DbHandle -> IO [Text]
appliedVersions db = do
  ensureMigrationsTable db
  withDbConnection db $ \conn -> do
    let q =
          orderByCol "version" Asc $
            selectCols ["version"] (fromTable migrationsTable)
        (sql, params) = renderSelect conn.dialect q
    rows <- queryRows @SqlRow conn sql params
    case traverse (col @Text 0) rows of
      Left err -> throwIO (DbMigrationError err)
      Right vers -> pure vers

-- | Inspect which migrations from the given list have been applied.
migrationStatus :: DbHandle -> [Migration] -> IO [MigrationStatus]
migrationStatus db migrations = do
  applied <- Set.fromList <$> appliedVersions db
  pure
    [ MigrationStatus
        { version = mig.version
        , applied = Set.member mig.version applied
        }
    | mig <- sortOn (.version) migrations
    ]

-- | Apply all pending migrations in ascending version order, each inside an
-- atomic transaction. Returns the newly applied version identifiers.
runMigrations :: DbHandle -> [Migration] -> IO [Text]
runMigrations db migrations = do
  ensureMigrationsTable db
  alreadyApplied <- Set.fromList <$> appliedVersions db
  let pending = filter (\m -> not (Set.member m.version alreadyApplied)) (sortOn (.version) migrations)
  mapM applyOne pending
  where
    applyOne :: Migration -> IO Text
    applyOne mig = do
      nowText <- T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" <$> getCurrentTime
      withDbTransaction db $ \conn -> do
        conn.execBatch mig.upSql
        _ <-
          runInsert
            conn
            migrationsTable
            [ ("version", SqlText mig.version)
            , ("applied_at", SqlText nowText)
            ]
        pure mig.version

-- | Roll back the most recently applied migration (highest version) inside an
-- atomic transaction.
rollbackLastMigration :: DbHandle -> [Migration] -> IO (Maybe Text)
rollbackLastMigration db migrations = do
  vers <- appliedVersions db
  case reverse vers of
    [] -> pure Nothing
    (latestVer : _) -> case find (\m -> m.version == latestVer) migrations of
      Nothing ->
        throwIO (DbMigrationError ("Missing migration definition for applied version: " <> latestVer))
      Just mig -> do
        withDbTransaction db $ \conn -> do
          conn.execBatch mig.downSql
          _ <- runDelete conn migrationsTable [CondEq "version" (SqlText latestVer)]
          pure ()
        pure (Just latestVer)

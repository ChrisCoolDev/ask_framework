module Ask.Db.Migration
  ( Migration (..)
  , MigrationStatus (..)
  , pgMigrationLockKey
  , parseMigrationSql
  , loadMigrationsFromDir
  , runMigrationsFromDir
  , ensureMigrationsTable
  , appliedVersions
  , migrationStatus
  , runMigrations
  , rollbackLastMigration
  ) where

import Ask.Db.Connection (DbConnection (..), DbHandle (..), queryOne, queryRows, withDbConnection, withDbTransaction)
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
import Ask.Db.Types (DbError (..), SqlDialect (..), SqlRow, SqlValue (..), col)
import Control.Exception (throwIO)
import Data.Int (Int64)
import Data.List (find, sort, sortOn)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (defaultTimeLocale, formatTime, getCurrentTime)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath (dropExtension, takeExtension, (</>))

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

-- | Advisory lock key used to serialize concurrent migrations on PostgreSQL.
pgMigrationLockKey :: Int64
pgMigrationLockKey = 7018573225951492467

-- | Parse a SQL migration file containing optional @-- +ask Up@ and @-- +ask Down@ sections.
parseMigrationSql :: Text -> Text -> Either Text Migration
parseMigrationSql ver rawContent =
  let ls = T.lines rawContent
      isUpMarker l = T.toLower (T.strip l) == "-- +ask up"
      isDownMarker l = T.toLower (T.strip l) == "-- +ask down"
      (upText, downText) =
        if any isUpMarker ls
          then
            let afterUp = drop 1 (dropWhile (not . isUpMarker) ls)
                (upLines, restAfterUp) = break isDownMarker afterUp
                downLines = case restAfterUp of
                  [] -> []
                  (_ : ds) -> ds
             in (T.strip (T.unlines upLines), T.strip (T.unlines downLines))
          else (T.strip rawContent, "")
   in if T.null upText
        then Left ("Migration '" <> ver <> "' contains empty Up SQL")
        else
          Right
            Migration
              { version = ver
              , upSql = upText
              , downSql = downText
              }

-- | Load and parse all @.sql@ migration files from a directory, sorted by filename.
-- Returns an empty list if the directory does not exist.
loadMigrationsFromDir :: FilePath -> IO [Migration]
loadMigrationsFromDir dir = do
  exists <- doesDirectoryExist dir
  if not exists
    then pure []
    else do
      entries <- sort <$> listDirectory dir
      let sqlFiles = filter (\f -> takeExtension f == ".sql") entries
      fmap concat $ mapM loadOne sqlFiles
  where
    loadOne :: FilePath -> IO [Migration]
    loadOne fileName = do
      let fullPath = dir </> fileName
      isFile <- doesFileExist fullPath
      if not isFile
        then pure []
        else do
          content <- TIO.readFile fullPath
          let ver = T.pack (dropExtension fileName)
          case parseMigrationSql ver content of
            Left err -> throwIO (DbMigrationError err)
            Right mig -> pure [mig]

-- | Load @.sql@ migrations from @dir@ and execute any pending ones.
runMigrationsFromDir :: DbHandle -> FilePath -> IO [Text]
runMigrationsFromDir db dir = do
  migrations <- loadMigrationsFromDir dir
  runMigrations db migrations

-- | Create the @ask_migrations@ tracking table on an existing connection.
ensureMigrationsTableOn :: DbConnection -> IO ()
ensureMigrationsTableOn conn =
  conn.execBatch
    "CREATE TABLE IF NOT EXISTS \"ask_migrations\" (\"version\" TEXT PRIMARY KEY, \"applied_at\" TEXT NOT NULL);"

-- | Create the @ask_migrations@ tracking table if it does not exist.
ensureMigrationsTable :: DbHandle -> IO ()
ensureMigrationsTable db =
  withDbConnection db ensureMigrationsTableOn

-- | List applied migration versions on an existing connection.
appliedVersionsOn :: DbConnection -> IO [Text]
appliedVersionsOn conn = do
  let q =
        orderByCol "version" Asc $
          selectCols ["version"] (fromTable migrationsTable)
      (sql, params) = renderSelect conn.dialect q
  rows <- queryRows @SqlRow conn sql params
  case traverse (col @Text 0) rows of
    Left err -> throwIO (DbMigrationError err)
    Right vers -> pure vers

-- | List applied migration versions in ascending lexicographical order.
appliedVersions :: DbHandle -> IO [Text]
appliedVersions db = do
  ensureMigrationsTable db
  withDbConnection db appliedVersionsOn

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

acquirePgMigrationLock :: DbConnection -> IO ()
acquirePgMigrationLock conn = do
  _ <- queryOne @SqlRow conn "SELECT pg_advisory_xact_lock($1)" [SqlInteger pgMigrationLockKey]
  pure ()

applyMigrationOn :: DbConnection -> Migration -> IO Text
applyMigrationOn conn mig = do
  nowText <- T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" <$> getCurrentTime
  conn.execBatch mig.upSql
  _ <-
    runInsert
      conn
      migrationsTable
      [ ("version", SqlText mig.version)
      , ("applied_at", SqlText nowText)
      ]
  pure mig.version

rollbackMigrationOn :: DbConnection -> Migration -> IO ()
rollbackMigrationOn conn mig = do
  conn.execBatch mig.downSql
  _ <- runDelete conn migrationsTable [CondEq "version" (SqlText mig.version)]
  pure ()

-- | Apply all pending migrations in ascending version order, each inside an
-- atomic transaction (serialized via advisory lock on PostgreSQL). Returns the
-- newly applied version identifiers.
runMigrations :: DbHandle -> [Migration] -> IO [Text]
runMigrations db migrations = case db.dialect of
  PostgresDialect ->
    withDbTransaction db $ \conn -> do
      acquirePgMigrationLock conn
      ensureMigrationsTableOn conn
      alreadyApplied <- Set.fromList <$> appliedVersionsOn conn
      let pending = filter (\m -> not (Set.member m.version alreadyApplied)) (sortOn (.version) migrations)
      mapM (applyMigrationOn conn) pending
  SqliteDialect -> do
    ensureMigrationsTable db
    alreadyApplied <- Set.fromList <$> appliedVersions db
    let pending = filter (\m -> not (Set.member m.version alreadyApplied)) (sortOn (.version) migrations)
    mapM (\mig -> withDbTransaction db (\conn -> applyMigrationOn conn mig)) pending

-- | Roll back the most recently applied migration (highest version) inside an
-- atomic transaction (serialized via advisory lock on PostgreSQL).
rollbackLastMigration :: DbHandle -> [Migration] -> IO (Maybe Text)
rollbackLastMigration db migrations = case db.dialect of
  PostgresDialect ->
    withDbTransaction db $ \conn -> do
      acquirePgMigrationLock conn
      ensureMigrationsTableOn conn
      vers <- appliedVersionsOn conn
      case reverse vers of
        [] -> pure Nothing
        (latestVer : _) -> case find (\m -> m.version == latestVer) migrations of
          Nothing ->
            throwIO (DbMigrationError ("Missing migration definition for applied version: " <> latestVer))
          Just mig -> do
            rollbackMigrationOn conn mig
            pure (Just latestVer)
  SqliteDialect -> do
    vers <- appliedVersions db
    case reverse vers of
      [] -> pure Nothing
      (latestVer : _) -> case find (\m -> m.version == latestVer) migrations of
        Nothing ->
          throwIO (DbMigrationError ("Missing migration definition for applied version: " <> latestVer))
        Just mig -> do
          withDbTransaction db (\conn -> rollbackMigrationOn conn mig)
          pure (Just latestVer)

module Ask.Db.Migration
  ( Migration (..)
  , MigrationStatus (..)
  , parseMigrationSql
  , loadMigrationsFromDir
  , runMigrationsFromDir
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

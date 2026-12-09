module Ask.Cli.Generator
  ( GeneratedFile (..)
  , GeneratorError (..)
  , writeGeneratedFiles
  , executeCommand
  ) where

import Ask.Cli.Command (BuildOptions (..), Command (..), MakeOptions (..), usageText)
import Ask.Cli.Naming (stripRoleSuffix, toKebabCase, toPascalCase, toSnakeCase)
import Ask.Cli.Templates
  ( renderController
  , renderDomain
  , renderMigrationSqlFor
  , renderNewProjectFilesFor
  , renderRepository
  , renderService
  )
import Ask.Cli.Wiring
  ( ProjectInfo (..)
  , detectProjectInfo
  , syncCabalExposedModules
  , wireResourceIntoProject
  )
import Ask.Core (askVersion)
import Control.Exception (Exception, throwIO)
import Control.Monad (forM_)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (defaultTimeLocale, formatTime, getCurrentTime)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.Process (CreateProcess (..), createProcess, proc, waitForProcess)

data GeneratedFile = GeneratedFile
  { path :: !FilePath
  , content :: !Text
  }
  deriving stock (Eq, Show)

newtype GeneratorError
  = FileAlreadyExists FilePath
  deriving stock (Eq, Show)

instance Exception GeneratorError

-- | Atomically pre-check target paths (unless @force == True@), create parent
-- directories, and write all generated files.
writeGeneratedFiles :: Bool -> [GeneratedFile] -> IO [FilePath]
writeGeneratedFiles forceOverwrite files = do
  if forceOverwrite
    then pure ()
    else
      forM_ files $ \gf -> do
        exists <- doesFileExist gf.path
        if exists
          then throwIO (FileAlreadyExists gf.path)
          else pure ()
  forM_ files $ \gf -> do
    createDirectoryIfMissing True (takeDirectory gf.path)
    TIO.writeFile gf.path gf.content
  pure (map (.path) files)

resolveNamespace :: MakeOptions -> IO Text
resolveNamespace opts = case opts.namespace of
  Just ns -> pure (toPascalCase ns)
  Nothing -> do
    mInfo <- detectProjectInfo opts.targetDir
    pure $ case mInfo of
      Just info -> info.namespace
      Nothing -> "App"

moduleFilePath :: FilePath -> Text -> String -> Text -> FilePath
moduleFilePath targetDir ns layerFolder fileStem =
  let nsDir = T.unpack (toPascalCase ns)
   in targetDir </> "src" </> nsDir </> layerFolder </> (T.unpack fileStem ++ ".hs")

mkControllerFile :: Text -> Text -> MakeOptions -> GeneratedFile
mkControllerFile ns rawName opts =
  let base = stripRoleSuffix "Controller" rawName
   in GeneratedFile
        { path = moduleFilePath opts.targetDir ns "Controllers" (base <> "Controller")
        , content = renderController ns base
        }

mkServiceFile :: Text -> Text -> MakeOptions -> GeneratedFile
mkServiceFile ns rawName opts =
  let base = stripRoleSuffix "Service" rawName
   in GeneratedFile
        { path = moduleFilePath opts.targetDir ns "Services" (base <> "Service")
        , content = renderService ns base
        }

mkRepositoryFile :: Text -> Text -> MakeOptions -> GeneratedFile
mkRepositoryFile ns rawName opts =
  let base = stripRoleSuffix "Repository" rawName
   in GeneratedFile
        { path = moduleFilePath opts.targetDir ns "Repositories" (base <> "Repository")
        , content = renderRepository ns base
        }

mkDomainFile :: Text -> Text -> MakeOptions -> GeneratedFile
mkDomainFile ns rawName opts =
  let base = toPascalCase rawName
   in GeneratedFile
        { path = moduleFilePath opts.targetDir ns "Domain" base
        , content = renderDomain ns base
        }

mkMigrationFile :: Text -> MakeOptions -> IO GeneratedFile
mkMigrationFile rawName opts = do
  now <- getCurrentTime
  let stamp = formatTime defaultTimeLocale "%Y%m%d%H%M%S" now
      slug = T.unpack (toSnakeCase rawName)
      filePath = opts.targetDir </> "migrations" </> (stamp ++ "_" ++ slug ++ ".sql")
  pure
    GeneratedFile
      { path = filePath
      , content = renderMigrationSqlFor opts.dialect rawName
      }

syncSummary :: FilePath -> IO [String]
syncSummary targetDir = do
  mCabal <- syncCabalExposedModules targetDir
  pure $ case mCabal of
    Nothing -> []
    Just cabalPath -> ["Synced " ++ cabalPath]

runCabalInDir :: FilePath -> [String] -> [String] -> IO [String]
runCabalInDir targetDir cabalFlags extraArgs = do
  _ <- syncCabalExposedModules targetDir
  mInfo <- detectProjectInfo targetDir
  let targetArg = case mInfo of
        Just info -> [T.unpack info.packageName]
        Nothing -> []
      runArgs = ["run"] ++ cabalFlags ++ targetArg ++ extraArgs
      cp = (proc "cabal" runArgs) {cwd = Just targetDir}
  (_, _, _, ph) <- createProcess cp
  code <- waitForProcess ph
  case code of
    ExitSuccess -> pure []
    ExitFailure c -> fail ("cabal " ++ unwords runArgs ++ " exited with code " ++ show c)

buildCabalInDir :: BuildOptions -> IO [String]
buildCabalInDir opts = do
  _ <- syncCabalExposedModules opts.targetDir
  mInfo <- detectProjectInfo opts.targetDir
  let targetArg = case mInfo of
        Just info -> [T.unpack info.packageName]
        Nothing -> []
      optFlags = ["-O2" | opts.release]
      buildArgs = ["build"] ++ optFlags ++ targetArg
      cp = (proc "cabal" buildArgs) {cwd = Just opts.targetDir}
  (_, _, _, ph) <- createProcess cp
  code <- waitForProcess ph
  case code of
    ExitSuccess ->
      pure ["Built " ++ (if opts.release then "release (-O2)" else "dev") ++ " target cleanly"]
    ExitFailure c -> fail ("cabal " ++ unwords buildArgs ++ " exited with code " ++ show c)

-- | Execute a parsed CLI 'Command' and return output lines for stdout.
executeCommand :: Command -> IO [String]
executeCommand cmd = case cmd of
  CmdVersion -> pure ["Ask CLI v" ++ askVersion]
  CmdHelp -> pure (lines usageText)
  CmdNew projectName baseDir forceFlag dialect -> do
    let projectRoot = baseDir </> T.unpack (toKebabCase projectName)
        files =
          [ GeneratedFile
              { path = projectRoot </> relPath
              , content = body
              }
          | (relPath, body) <- renderNewProjectFilesFor dialect projectName
          ]
    written <- writeGeneratedFiles forceFlag files
    pure (["Created Ask project in " ++ projectRoot] ++ map ("  created " ++) written)
  CmdMakeController rawName opts -> do
    ns <- resolveNamespace opts
    written <- writeGeneratedFiles opts.force [mkControllerFile ns rawName opts]
    synced <- syncSummary opts.targetDir
    pure (map ("Created " ++) written <> synced)
  CmdMakeService rawName opts -> do
    ns <- resolveNamespace opts
    written <- writeGeneratedFiles opts.force [mkServiceFile ns rawName opts]
    synced <- syncSummary opts.targetDir
    pure (map ("Created " ++) written <> synced)
  CmdMakeRepository rawName opts -> do
    ns <- resolveNamespace opts
    written <- writeGeneratedFiles opts.force [mkRepositoryFile ns rawName opts]
    synced <- syncSummary opts.targetDir
    pure (map ("Created " ++) written <> synced)
  CmdMakeMigration rawName opts -> do
    migFile <- mkMigrationFile rawName opts
    written <- writeGeneratedFiles opts.force [migFile]
    pure (map ("Created " ++) written)
  CmdMakeResource rawName opts -> do
    ns <- resolveNamespace opts
    let base = toPascalCase rawName
    migFile <- mkMigrationFile ("create_" <> toSnakeCase base <> "s_table") opts
    let files =
          [ mkDomainFile ns base opts
          , mkRepositoryFile ns base opts
          , mkServiceFile ns base opts
          , mkControllerFile ns base opts
          , migFile
          ]
    written <- writeGeneratedFiles opts.force files
    wired <- wireResourceIntoProject opts.targetDir ns base
    synced <- syncSummary opts.targetDir
    pure (map ("Created " ++) written <> map ("Wired " ++) wired <> synced)
  CmdSync targetDir -> do
    mCabal <- syncCabalExposedModules targetDir
    pure $ case mCabal of
      Nothing -> ["No .cabal file found in " ++ targetDir]
      Just cabalPath -> ["Synced " ++ cabalPath]
  CmdDev targetDir -> runCabalInDir targetDir ["-O0"] []
  CmdServe targetDir releaseFlag -> runCabalInDir targetDir ["-O2" | releaseFlag] []
  CmdBuild opts -> buildCabalInDir opts
  CmdRoutes targetDir -> runCabalInDir targetDir [] ["--", "--routes"]

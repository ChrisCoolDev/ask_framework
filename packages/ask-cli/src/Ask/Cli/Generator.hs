module Ask.Cli.Generator
  ( GeneratedFile (..)
  , GeneratorError (..)
  , writeGeneratedFiles
  , executeCommand
  ) where

import Ask.Cli.Command (Command (..), MakeOptions (..), usageText)
import Ask.Cli.Naming (stripRoleSuffix, toKebabCase, toPascalCase, toSnakeCase)
import Ask.Cli.Templates
  ( renderController
  , renderDomain
  , renderMigrationSql
  , renderNewProjectFiles
  , renderRepository
  , renderService
  )
import Ask.Core (askVersion)
import Control.Exception (Exception, throwIO)
import Control.Monad (forM_)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (defaultTimeLocale, formatTime, getCurrentTime)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (takeDirectory, (</>))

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

moduleFilePath :: MakeOptions -> String -> Text -> FilePath
moduleFilePath opts layerFolder fileStem =
  let nsDir = T.unpack (toPascalCase opts.namespace)
   in opts.targetDir </> "src" </> nsDir </> layerFolder </> (T.unpack fileStem ++ ".hs")

mkControllerFile :: Text -> MakeOptions -> GeneratedFile
mkControllerFile rawName opts =
  let base = stripRoleSuffix "Controller" rawName
   in GeneratedFile
        { path = moduleFilePath opts "Controllers" (base <> "Controller")
        , content = renderController opts.namespace base
        }

mkServiceFile :: Text -> MakeOptions -> GeneratedFile
mkServiceFile rawName opts =
  let base = stripRoleSuffix "Service" rawName
   in GeneratedFile
        { path = moduleFilePath opts "Services" (base <> "Service")
        , content = renderService opts.namespace base
        }

mkRepositoryFile :: Text -> MakeOptions -> GeneratedFile
mkRepositoryFile rawName opts =
  let base = stripRoleSuffix "Repository" rawName
   in GeneratedFile
        { path = moduleFilePath opts "Repositories" (base <> "Repository")
        , content = renderRepository opts.namespace base
        }

mkDomainFile :: Text -> MakeOptions -> GeneratedFile
mkDomainFile rawName opts =
  let base = toPascalCase rawName
   in GeneratedFile
        { path = moduleFilePath opts "Domain" base
        , content = renderDomain opts.namespace base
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
      , content = renderMigrationSql rawName
      }

-- | Execute a parsed CLI 'Command' and return output lines for stdout.
executeCommand :: Command -> IO [String]
executeCommand cmd = case cmd of
  CmdVersion -> pure ["Ask CLI v" ++ askVersion]
  CmdHelp -> pure (lines usageText)
  CmdNew projectName baseDir forceFlag -> do
    let projectRoot = baseDir </> T.unpack (toKebabCase projectName)
        files =
          [ GeneratedFile
              { path = projectRoot </> relPath
              , content = body
              }
          | (relPath, body) <- renderNewProjectFiles projectName
          ]
    written <- writeGeneratedFiles forceFlag files
    pure (["Created Ask project in " ++ projectRoot] ++ map ("  created " ++) written)
  CmdMakeController rawName opts -> do
    written <- writeGeneratedFiles opts.force [mkControllerFile rawName opts]
    pure (map ("Created " ++) written)
  CmdMakeService rawName opts -> do
    written <- writeGeneratedFiles opts.force [mkServiceFile rawName opts]
    pure (map ("Created " ++) written)
  CmdMakeRepository rawName opts -> do
    written <- writeGeneratedFiles opts.force [mkRepositoryFile rawName opts]
    pure (map ("Created " ++) written)
  CmdMakeMigration rawName opts -> do
    migFile <- mkMigrationFile rawName opts
    written <- writeGeneratedFiles opts.force [migFile]
    pure (map ("Created " ++) written)
  CmdMakeResource rawName opts -> do
    let base = toPascalCase rawName
    migFile <- mkMigrationFile ("create_" <> toSnakeCase base <> "s_table") opts
    let files =
          [ mkDomainFile base opts
          , mkRepositoryFile base opts
          , mkServiceFile base opts
          , mkControllerFile base opts
          , migFile
          ]
    written <- writeGeneratedFiles opts.force files
    pure (map ("Created " ++) written)

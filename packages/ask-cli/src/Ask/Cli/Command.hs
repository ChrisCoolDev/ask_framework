module Ask.Cli.Command
  ( ProjectDialect (..)
  , parseDialect
  , MakeOptions (..)
  , defaultMakeOptions
  , BuildOptions (..)
  , defaultBuildOptions
  , Command (..)
  , parseArgs
  , usageText
  ) where

import Ask.Cli.Naming (validateName)
import Ask.Core (askVersion)
import Data.Text (Text)
import Data.Text qualified as T

data ProjectDialect
  = DialectSqlite
  | DialectPostgres
  deriving stock (Eq, Show)

parseDialect :: Text -> Either Text ProjectDialect
parseDialect raw = case T.toLower (T.strip raw) of
  "sqlite" -> Right DialectSqlite
  "sqlite3" -> Right DialectSqlite
  "postgres" -> Right DialectPostgres
  "postgresql" -> Right DialectPostgres
  "pg" -> Right DialectPostgres
  _ -> Left ("Unknown dialect '" <> raw <> "' (expected: sqlite or postgres)")

data MakeOptions = MakeOptions
  { namespace :: !(Maybe Text)
  , targetDir :: !FilePath
  , force :: !Bool
  , dialect :: !ProjectDialect
  }
  deriving stock (Eq, Show)

defaultMakeOptions :: MakeOptions
defaultMakeOptions =
  MakeOptions
    { namespace = Nothing
    , targetDir = "."
    , force = False
    , dialect = DialectSqlite
    }

data BuildOptions = BuildOptions
  { targetDir :: !FilePath
  , release :: !Bool
  }
  deriving stock (Eq, Show)

defaultBuildOptions :: BuildOptions
defaultBuildOptions =
  BuildOptions
    { targetDir = "."
    , release = False
    }

data Command
  = CmdVersion
  | CmdHelp
  | CmdNew !Text !FilePath !Bool !ProjectDialect
  | CmdMakeController !Text !MakeOptions
  | CmdMakeService !Text !MakeOptions
  | CmdMakeRepository !Text !MakeOptions
  | CmdMakeMigration !Text !MakeOptions
  | CmdMakeResource !Text !MakeOptions
  | CmdSync !FilePath
  | CmdDev !FilePath
  | CmdServe !FilePath !Bool
  | CmdBuild !BuildOptions
  | CmdRoutes !FilePath
  deriving stock (Eq, Show)

usageText :: String
usageText =
  unlines
    [ "Ask CLI v" ++ askVersion
    , ""
    , "Usage: ask <command> [arguments] [options]"
    , ""
    , "Commands:"
    , "  new <name>                Scaffold a new Laravel-style Ask API project"
    , "  make:resource <name>      Generate Domain, Repo, Service, Controller, Migration & auto-wire"
    , "  make:controller <name>    Generate a Controller module & sync .cabal"
    , "  make:service <name>       Generate a Service module & sync .cabal"
    , "  make:repository <name>    Generate a Repository module & sync .cabal"
    , "  make:migration <name>     Generate a timestamped SQL migration file"
    , "  dev                       Sync .cabal modules and run fast dev server (-O0)"
    , "  serve                     Sync .cabal modules and run the server (add --release for -O2)"
    , "  build                     Sync .cabal modules and compile (add --release for -O2)"
    , "  routes                    Sync .cabal modules and print registered HTTP routes"
    , "  sync                      Sync exposed-modules in *.cabal from src/**/*.hs"
    , "  --version, -v             Print the Ask CLI version"
    , "  help                      Show this help message"
    , ""
    , "Options:"
    , "  --namespace, -n <Name>      Override auto-detected Haskell module namespace"
    , "  --dir, -d <path>            Target base directory (default: .)"
    , "  --dialect <sqlite|postgres> SQL dialect for new/migrations (default: sqlite)"
    , "  --force, -f                 Overwrite existing files if present"
    , "  --release, -r               Enable -O2 production optimization (for build / serve)"
    ]

-- | Parse CLI arguments into a typed 'Command'.
parseArgs :: [String] -> Either Text Command
parseArgs args = case args of
  [] -> Right CmdHelp
  ["help"] -> Right CmdHelp
  ["--help"] -> Right CmdHelp
  ["-h"] -> Right CmdHelp
  ["--version"] -> Right CmdVersion
  ["-v"] -> Right CmdVersion
  ("new" : rest) -> parseNew rest
  ("make:controller" : rest) -> parseMake CmdMakeController rest
  ("make:service" : rest) -> parseMake CmdMakeService rest
  ("make:repository" : rest) -> parseMake CmdMakeRepository rest
  ("make:migration" : rest) -> parseMake CmdMakeMigration rest
  ("make:resource" : rest) -> parseMake CmdMakeResource rest
  ("sync" : rest) -> parseDirCommand CmdSync rest
  ("dev" : rest) -> parseDirCommand CmdDev rest
  ("serve" : rest) -> do
    opts <- parseBuildFlags defaultBuildOptions rest
    pure (CmdServe opts.targetDir opts.release)
  ("build" : rest) -> CmdBuild <$> parseBuildFlags defaultBuildOptions rest
  ("routes" : rest) -> parseDirCommand CmdRoutes rest
  (cmd : _) -> Left ("Unknown command: " <> T.pack cmd)

parseNew :: [String] -> Either Text Command
parseNew rest = case rest of
  [] -> Left "Missing project name for 'new'"
  (rawName : flags) -> do
    validName <- validateName (T.pack rawName)
    (dir, forceFlag, dialect) <- parseNewFlags "." False DialectSqlite flags
    pure (CmdNew validName dir forceFlag dialect)

parseNewFlags :: FilePath -> Bool -> ProjectDialect -> [String] -> Either Text (FilePath, Bool, ProjectDialect)
parseNewFlags dir forceFlag dialect [] = Right (dir, forceFlag, dialect)
parseNewFlags _ forceFlag dialect ("--dir" : d : rest) = parseNewFlags d forceFlag dialect rest
parseNewFlags _ forceFlag dialect ("-d" : d : rest) = parseNewFlags d forceFlag dialect rest
parseNewFlags _ _ _ ["--dir"] = Left "Missing path after --dir"
parseNewFlags _ _ _ ["-d"] = Left "Missing path after -d"
parseNewFlags dir _ dialect ("--force" : rest) = parseNewFlags dir True dialect rest
parseNewFlags dir _ dialect ("-f" : rest) = parseNewFlags dir True dialect rest
parseNewFlags dir forceFlag _ ("--dialect" : rawD : rest) = do
  d <- parseDialect (T.pack rawD)
  parseNewFlags dir forceFlag d rest
parseNewFlags _ _ _ ["--dialect"] = Left "Missing dialect after --dialect"
parseNewFlags _ _ _ (flag : _) = Left ("Unknown option for 'new': " <> T.pack flag)

parseDirCommand :: (FilePath -> Command) -> [String] -> Either Text Command
parseDirCommand ctor flags = ctor <$> parseDirFlags "." flags

parseDirFlags :: FilePath -> [String] -> Either Text FilePath
parseDirFlags dir [] = Right dir
parseDirFlags _ ("--dir" : d : rest) = parseDirFlags d rest
parseDirFlags _ ("-d" : d : rest) = parseDirFlags d rest
parseDirFlags _ ["--dir"] = Left "Missing path after --dir"
parseDirFlags _ ["-d"] = Left "Missing path after -d"
parseDirFlags _ (flag : _) = Left ("Unknown option: " <> T.pack flag)

parseBuildFlags :: BuildOptions -> [String] -> Either Text BuildOptions
parseBuildFlags opts [] = Right opts
parseBuildFlags opts ("--dir" : d : rest) = parseBuildFlags (BuildOptions {targetDir = d, release = opts.release}) rest
parseBuildFlags opts ("-d" : d : rest) = parseBuildFlags (BuildOptions {targetDir = d, release = opts.release}) rest
parseBuildFlags _ ["--dir"] = Left "Missing path after --dir"
parseBuildFlags _ ["-d"] = Left "Missing path after -d"
parseBuildFlags opts ("--release" : rest) = parseBuildFlags (opts {release = True}) rest
parseBuildFlags opts ("-r" : rest) = parseBuildFlags (opts {release = True}) rest
parseBuildFlags _ (flag : _) = Left ("Unknown option: " <> T.pack flag)

parseMake :: (Text -> MakeOptions -> Command) -> [String] -> Either Text Command
parseMake ctor rest = case rest of
  [] -> Left "Missing name argument"
  (rawName : flags) -> do
    validName <- validateName (T.pack rawName)
    opts <- parseMakeFlags defaultMakeOptions flags
    pure (ctor validName opts)

parseMakeFlags :: MakeOptions -> [String] -> Either Text MakeOptions
parseMakeFlags opts [] = Right opts
parseMakeFlags opts ("--namespace" : ns : rest) = do
  validNs <- validateName (T.pack ns)
  parseMakeFlags (opts {namespace = Just validNs}) rest
parseMakeFlags opts ("-n" : ns : rest) = do
  validNs <- validateName (T.pack ns)
  parseMakeFlags (opts {namespace = Just validNs}) rest
parseMakeFlags _ ["--namespace"] = Left "Missing value after --namespace"
parseMakeFlags _ ["-n"] = Left "Missing value after -n"
parseMakeFlags opts ("--dir" : d : rest) =
  parseMakeFlags (MakeOptions {namespace = opts.namespace, targetDir = d, force = opts.force, dialect = opts.dialect}) rest
parseMakeFlags opts ("-d" : d : rest) =
  parseMakeFlags (MakeOptions {namespace = opts.namespace, targetDir = d, force = opts.force, dialect = opts.dialect}) rest
parseMakeFlags _ ["--dir"] = Left "Missing path after --dir"
parseMakeFlags _ ["-d"] = Left "Missing path after -d"
parseMakeFlags opts ("--dialect" : rawD : rest) = do
  d <- parseDialect (T.pack rawD)
  parseMakeFlags (opts {dialect = d}) rest
parseMakeFlags _ ["--dialect"] = Left "Missing dialect after --dialect"
parseMakeFlags opts ("--force" : rest) = parseMakeFlags (opts {force = True}) rest
parseMakeFlags opts ("-f" : rest) = parseMakeFlags (opts {force = True}) rest
parseMakeFlags _ (flag : _) = Left ("Unknown option: " <> T.pack flag)

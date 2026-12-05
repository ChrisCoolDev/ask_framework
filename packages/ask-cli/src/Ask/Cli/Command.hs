module Ask.Cli.Command
  ( MakeOptions (..)
  , defaultMakeOptions
  , Command (..)
  , parseArgs
  , usageText
  ) where

import Ask.Cli.Naming (validateName)
import Ask.Core (askVersion)
import Data.Text (Text)
import Data.Text qualified as T

data MakeOptions = MakeOptions
  { namespace :: !Text
  , targetDir :: !FilePath
  , force :: !Bool
  }
  deriving stock (Eq, Show)

defaultMakeOptions :: MakeOptions
defaultMakeOptions =
  MakeOptions
    { namespace = "App"
    , targetDir = "."
    , force = False
    }

data Command
  = CmdVersion
  | CmdHelp
  | CmdNew !Text !FilePath !Bool
  | CmdMakeController !Text !MakeOptions
  | CmdMakeService !Text !MakeOptions
  | CmdMakeRepository !Text !MakeOptions
  | CmdMakeMigration !Text !MakeOptions
  | CmdMakeResource !Text !MakeOptions
  deriving stock (Eq, Show)

usageText :: String
usageText =
  unlines
    [ "Ask CLI v" ++ askVersion
    , ""
    , "Usage: ask <command> [arguments] [options]"
    , ""
    , "Commands:"
    , "  new <name>                Scaffold a new Ask API project"
    , "  make:controller <name>    Generate a Controller module"
    , "  make:service <name>       Generate a Service Handle module"
    , "  make:repository <name>    Generate a Repository Handle module"
    , "  make:migration <name>     Generate a timestamped SQL migration file"
    , "  make:resource <name>      Generate Domain, Repository, Service, Controller, and Migration"
    , "  --version, -v             Print the Ask CLI version"
    , "  help                      Show this help message"
    , ""
    , "Options:"
    , "  --namespace, -n <Name>    Root Haskell module namespace (default: App)"
    , "  --dir, -d <path>          Target base directory (default: .)"
    , "  --force, -f               Overwrite existing files if present"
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
  (cmd : _) -> Left ("Unknown command: " <> T.pack cmd)

parseNew :: [String] -> Either Text Command
parseNew rest = case rest of
  [] -> Left "Missing project name for 'new'"
  (rawName : flags) -> do
    validName <- validateName (T.pack rawName)
    opts <- parseNewFlags "." False flags
    pure (CmdNew validName (fst opts) (snd opts))

parseNewFlags :: FilePath -> Bool -> [String] -> Either Text (FilePath, Bool)
parseNewFlags dir forceFlag [] = Right (dir, forceFlag)
parseNewFlags _ forceFlag ("--dir" : d : rest) = parseNewFlags d forceFlag rest
parseNewFlags _ forceFlag ("-d" : d : rest) = parseNewFlags d forceFlag rest
parseNewFlags _ _ ["--dir"] = Left "Missing path after --dir"
parseNewFlags _ _ ["-d"] = Left "Missing path after -d"
parseNewFlags dir _ ("--force" : rest) = parseNewFlags dir True rest
parseNewFlags dir _ ("-f" : rest) = parseNewFlags dir True rest
parseNewFlags _ _ (flag : _) = Left ("Unknown option for 'new': " <> T.pack flag)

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
  parseMakeFlags (opts {namespace = validNs}) rest
parseMakeFlags opts ("-n" : ns : rest) = do
  validNs <- validateName (T.pack ns)
  parseMakeFlags (opts {namespace = validNs}) rest
parseMakeFlags _ ["--namespace"] = Left "Missing value after --namespace"
parseMakeFlags _ ["-n"] = Left "Missing value after -n"
parseMakeFlags opts ("--dir" : d : rest) = parseMakeFlags (opts {targetDir = d}) rest
parseMakeFlags opts ("-d" : d : rest) = parseMakeFlags (opts {targetDir = d}) rest
parseMakeFlags _ ["--dir"] = Left "Missing path after --dir"
parseMakeFlags _ ["-d"] = Left "Missing path after -d"
parseMakeFlags opts ("--force" : rest) = parseMakeFlags (opts {force = True}) rest
parseMakeFlags opts ("-f" : rest) = parseMakeFlags (opts {force = True}) rest
parseMakeFlags _ (flag : _) = Left ("Unknown option: " <> T.pack flag)

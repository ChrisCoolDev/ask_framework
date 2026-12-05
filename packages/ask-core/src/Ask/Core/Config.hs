module Ask.Core.Config
  ( Config (..)
  , ConfigError (..)
  , emptyConfig
  , configFromMap
  , configFromList
  , parseDotEnv
  , loadConfigFromFile
  , loadConfig
  , lookupEnv
  , getText
  , getTextOr
  , getInt
  , getIntOr
  , getBool
  , getBoolOr
  , configRequired
  ) where

import Ask.Core.DI (Has, inject)
import Ask.Core.Monad (AskM, liftIO)
import Control.Exception (Exception, throwIO)
import Data.Bifunctor (bimap)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Directory (doesFileExist)
import System.Environment (getEnvironment)
import Text.Read (readMaybe)

-- | Immutable key-value configuration loaded from @.env@ and process environment.
newtype Config = Config
  { values :: Map Text Text
  }
  deriving stock (Eq, Show)

-- | Error raised when a required configuration key is missing or malformed.
data ConfigError
  = MissingKey Text
  | InvalidValue Text Text Text
  deriving stock (Eq, Show)

instance Exception ConfigError

-- | An empty 'Config'.
emptyConfig :: Config
emptyConfig = Config Map.empty

-- | Build a 'Config' from a strict 'Map'.
configFromMap :: Map Text Text -> Config
configFromMap = Config

-- | Build a 'Config' from key-value pairs (later keys override earlier ones).
configFromList :: [(Text, Text)] -> Config
configFromList = Config . Map.fromList

-- | Parse @.env@ text into a key-value map.
--
-- Supports blank lines, @#@ comments, optional @export @ prefixes,
-- single- and double-quoted values (preserving @#@ inside quotes),
-- and inline @#@ comments on unquoted values.
parseDotEnv :: Text -> Map Text Text
parseDotEnv = Map.fromList . mapMaybe parseLine . T.lines
  where
    parseLine :: Text -> Maybe (Text, Text)
    parseLine rawLine =
      let trimmed = T.strip rawLine
       in if T.null trimmed || "#" `T.isPrefixOf` trimmed
            then Nothing
            else
              let withoutExport = case T.stripPrefix "export " trimmed of
                    Just afterExport -> T.stripStart afterExport
                    Nothing -> trimmed
                  (rawKey, rest) = T.breakOn "=" withoutExport
               in case T.uncons rest of
                    Just ('=', rawVal) ->
                      let key = T.strip rawKey
                       in if T.null key
                            then Nothing
                            else Just (key, parseValue rawVal)
                    _ -> Nothing

    parseValue :: Text -> Text
    parseValue rawVal =
      let val = T.stripStart rawVal
       in case T.uncons val of
            Just ('"', afterOpen) ->
              case T.breakOn "\"" afterOpen of
                (inner, closeAndRest)
                  | "\"" `T.isPrefixOf` closeAndRest -> inner
                  | otherwise -> stripUnquotedComment val
            Just ('\'', afterOpen) ->
              case T.breakOn "'" afterOpen of
                (inner, closeAndRest)
                  | "'" `T.isPrefixOf` closeAndRest -> inner
                  | otherwise -> stripUnquotedComment val
            _ -> stripUnquotedComment val

    stripUnquotedComment :: Text -> Text
    stripUnquotedComment = T.strip . fst . T.breakOn "#"

-- | Load configuration from a @.env@ file (if present) merged with process
-- environment variables. Process environment variables take precedence.
loadConfigFromFile :: FilePath -> IO Config
loadConfigFromFile path = do
  exists <- doesFileExist path
  fileEnv <-
    if exists
      then parseDotEnv <$> TIO.readFile path
      else pure Map.empty
  procEnv <- Map.fromList . map (bimap T.pack T.pack) <$> getEnvironment
  pure (Config (Map.union procEnv fileEnv))

-- | Load configuration from @.env@ in the current working directory.
loadConfig :: IO Config
loadConfig = loadConfigFromFile ".env"

-- | Look up a raw configuration key.
lookupEnv :: Text -> Config -> Maybe Text
lookupEnv key cfg = Map.lookup key cfg.values

-- | Read a required text configuration key.
getText :: Text -> Config -> Either ConfigError Text
getText key cfg = case lookupEnv key cfg of
  Nothing -> Left (MissingKey key)
  Just val -> Right val

-- | Read a text configuration key or fall back to a default value.
getTextOr :: Text -> Text -> Config -> Text
getTextOr key def cfg = maybe def id (lookupEnv key cfg)

-- | Read a required integer configuration key.
getInt :: Text -> Config -> Either ConfigError Int
getInt key cfg = do
  raw <- getText key cfg
  case readMaybe (T.unpack (T.strip raw)) of
    Just n -> Right n
    Nothing -> Left (InvalidValue key raw "expected an Int")

-- | Read an optional integer configuration key; fails if present and invalid.
getIntOr :: Text -> Int -> Config -> Either ConfigError Int
getIntOr key def cfg = case lookupEnv key cfg of
  Nothing -> Right def
  Just _ -> getInt key cfg

-- | Read a required boolean configuration key.
getBool :: Text -> Config -> Either ConfigError Bool
getBool key cfg = do
  raw <- getText key cfg
  case T.toLower (T.strip raw) of
    "true" -> Right True
    "1" -> Right True
    "yes" -> Right True
    "on" -> Right True
    "false" -> Right False
    "0" -> Right False
    "no" -> Right False
    "off" -> Right False
    _ -> Left (InvalidValue key raw "expected a Bool (true/false/1/0/yes/no/on/off)")

-- | Read an optional boolean configuration key; fails if present and invalid.
getBoolOr :: Text -> Bool -> Config -> Either ConfigError Bool
getBoolOr key def cfg = case lookupEnv key cfg of
  Nothing -> Right def
  Just _ -> getBool key cfg

-- | Read a configuration value inside 'AskM', throwing 'ConfigError' on failure.
configRequired :: Has Config env => (Config -> Either ConfigError a) -> AskM env a
configRequired getter = do
  cfg <- inject @Config
  case getter cfg of
    Left err -> liftIO (throwIO err)
    Right val -> pure val

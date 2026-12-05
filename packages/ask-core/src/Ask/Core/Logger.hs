module Ask.Core.Logger
  ( LogLevel (..)
  , LogEntry (..)
  , Logger (..)
  , formatLogText
  , formatLogJson
  , mkStdoutLogger
  , mkJsonLogger
  , mkNoopLogger
  , mkMemoryLogger
  , writeLog
  , logWith
  , logDebug
  , logInfo
  , logWarn
  , logError
  , logDebugFields
  , logInfoFields
  , logWarnFields
  , logErrorFields
  ) where

import Ask.Core.DI (Has, inject)
import Ask.Core.Monad (AskM, liftIO)
import Data.Aeson (Value, object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.ByteString.Lazy qualified as BSL
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, defaultTimeLocale, formatTime, getCurrentTime)
import System.IO (hFlush, stdout)

-- | Minimum severity threshold for emitted log entries.
data LogLevel
  = Debug
  | Info
  | Warn
  | Error
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Structured log record passed to a 'Logger' handle.
data LogEntry = LogEntry
  { timestamp :: UTCTime
  , level :: LogLevel
  , message :: Text
  , fields :: [(Text, Value)]
  }
  deriving stock (Eq, Show)

-- | Handle-style logger interface.
data Logger = Logger
  { minLevel :: LogLevel
  , emit :: LogEntry -> IO ()
  }

levelLabel :: LogLevel -> Text
levelLabel lvl = case lvl of
  Debug -> "DEBUG"
  Info -> "INFO"
  Warn -> "WARN"
  Error -> "ERROR"

formatUtc :: UTCTime -> Text
formatUtc = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

encodeValueText :: Value -> Text
encodeValueText = TE.decodeUtf8 . BSL.toStrict . Aeson.encode

-- | Render a 'LogEntry' as human-readable text:
-- @[ISO8601] [LEVEL] message key=val ...@
formatLogText :: LogEntry -> Text
formatLogText entry =
  let base =
        "["
          <> formatUtc entry.timestamp
          <> "] ["
          <> levelLabel entry.level
          <> "] "
          <> entry.message
      renderedFields =
        map (\(k, v) -> k <> "=" <> encodeValueText v) entry.fields
   in case renderedFields of
        [] -> base
        fs -> base <> " " <> T.unwords fs

-- | Render a 'LogEntry' as a single-line JSON object.
formatLogJson :: LogEntry -> Text
formatLogJson entry =
  let basePairs =
        [ "timestamp" .= formatUtc entry.timestamp
        , "level" .= levelLabel entry.level
        , "message" .= entry.message
        ]
      extraPairs = map (\(k, v) -> Key.fromText k .= v) entry.fields
   in encodeValueText (object (basePairs <> extraPairs))

-- | Create a logger that prints human-readable lines to standard output.
mkStdoutLogger :: LogLevel -> Logger
mkStdoutLogger minLvl =
  Logger
    { minLevel = minLvl
    , emit = \entry -> do
        TIO.putStrLn (formatLogText entry)
        hFlush stdout
    }

-- | Create a logger that prints single-line JSON records to standard output.
mkJsonLogger :: LogLevel -> Logger
mkJsonLogger minLvl =
  Logger
    { minLevel = minLvl
    , emit = \entry -> do
        TIO.putStrLn (formatLogJson entry)
        hFlush stdout
    }

-- | Silent logger suitable for tests or disabled logging.
mkNoopLogger :: Logger
mkNoopLogger =
  Logger
    { minLevel = Error
    , emit = const (pure ())
    }

-- | Thread-safe in-memory logger returning a reader action in chronological order.
mkMemoryLogger :: LogLevel -> IO (Logger, IO [LogEntry])
mkMemoryLogger minLvl = do
  ref <- newIORef []
  let logger =
        Logger
          { minLevel = minLvl
          , emit = \entry -> atomicModifyIORef' ref (\acc -> (entry : acc, ()))
          }
      readLogs = reverse <$> readIORef ref
  pure (logger, readLogs)

-- | Emit a structured log entry directly through a 'Logger' handle in 'IO'.
writeLog :: Logger -> LogLevel -> Text -> [(Text, Value)] -> IO ()
writeLog logger lvl msg kvs
  | lvl < logger.minLevel = pure ()
  | otherwise = do
      now <- getCurrentTime
      logger.emit
        LogEntry
          { timestamp = now
          , level = lvl
          , message = msg
          , fields = kvs
          }

-- | Emit a structured log entry inside 'AskM' using the injected 'Logger'.
logWith :: Has Logger env => LogLevel -> Text -> [(Text, Value)] -> AskM env ()
logWith lvl msg kvs = do
  logger <- inject @Logger
  liftIO (writeLog logger lvl msg kvs)

logDebug :: Has Logger env => Text -> AskM env ()
logDebug msg = logWith Debug msg []

logInfo :: Has Logger env => Text -> AskM env ()
logInfo msg = logWith Info msg []

logWarn :: Has Logger env => Text -> AskM env ()
logWarn msg = logWith Warn msg []

logError :: Has Logger env => Text -> AskM env ()
logError msg = logWith Error msg []

logDebugFields :: Has Logger env => Text -> [(Text, Value)] -> AskM env ()
logDebugFields = logWith Debug

logInfoFields :: Has Logger env => Text -> [(Text, Value)] -> AskM env ()
logInfoFields = logWith Info

logWarnFields :: Has Logger env => Text -> [(Text, Value)] -> AskM env ()
logWarnFields = logWith Warn

logErrorFields :: Has Logger env => Text -> [(Text, Value)] -> AskM env ()
logErrorFields = logWith Error

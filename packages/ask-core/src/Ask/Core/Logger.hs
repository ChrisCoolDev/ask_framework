module Ask.Core.Logger
  ( LogLevel (..)
  , LogFormat (..)
  , LogEntry (..)
  , Logger (..)
  , mkLogger
  , newUtcTimeCache
  , parseLogFormat
  , parseLogLevel
  , formatLogText
  , formatLogJson
  , formatLogTextBuilder
  , formatLogJsonBuilder
  , mkStdoutLogger
  , mkJsonLogger
  , newFastLogger
  , withFastLogger
  , mkFastStdoutLogger
  , mkFastJsonLogger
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
import Control.AutoUpdate (defaultUpdateSettings, mkAutoUpdate, updateAction, updateFreq)
import Control.Exception (bracket)
import Data.Aeson (Value, object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Encoding qualified as AE
import Data.Aeson.Key qualified as Key
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as BSB
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as BSL
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, defaultTimeLocale, formatTime, getCurrentTime)
import System.IO (hFlush, stdout)
import System.Log.FastLogger qualified as FL

-- | Minimum severity threshold for emitted log entries.
data LogLevel
  = Debug
  | Info
  | Warn
  | Error
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Output encoding format for structured loggers.
data LogFormat
  = LogText
  | LogJson
  deriving stock (Eq, Show)

-- | Parse a textual log format (@"json"@ -> 'LogJson', anything else -> 'LogText').
parseLogFormat :: Text -> LogFormat
parseLogFormat raw = case T.toLower (T.strip raw) of
  "json" -> LogJson
  _ -> LogText

-- | Parse a textual log level (case-insensitive).
parseLogLevel :: Text -> Maybe LogLevel
parseLogLevel raw = case T.toLower (T.strip raw) of
  "debug" -> Just Debug
  "info" -> Just Info
  "warn" -> Just Warn
  "warning" -> Just Warn
  "error" -> Just Error
  _ -> Nothing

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
  { minLevel :: !LogLevel
  , emit :: !(LogEntry -> IO ())
  , emitFast :: !(Maybe (LogLevel -> Text -> [(Text, Value)] -> IO ()))
  }

-- | Construct a custom 'Logger' from a minimum level and entry sink.
mkLogger :: LogLevel -> (LogEntry -> IO ()) -> Logger
mkLogger minLvl emitFn =
  Logger
    { minLevel = minLvl
    , emit = emitFn
    , emitFast = Nothing
    }

levelLabel :: LogLevel -> Text
levelLabel lvl = case lvl of
  Debug -> "DEBUG"
  Info -> "INFO"
  Warn -> "WARN"
  Error -> "ERROR"

levelLabelBS :: LogLevel -> BS.ByteString
levelLabelBS lvl = case lvl of
  Debug -> "DEBUG"
  Info -> "INFO"
  Warn -> "WARN"
  Error -> "ERROR"

levelEncoding :: LogLevel -> Aeson.Encoding
levelEncoding lvl = case lvl of
  Debug -> AE.text "DEBUG"
  Info -> AE.text "INFO"
  Warn -> AE.text "WARN"
  Error -> AE.text "ERROR"

formatUtc :: UTCTime -> Text
formatUtc = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

formatUtcBS :: UTCTime -> BS.ByteString
formatUtcBS = BS8.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

-- | Create a thread-safe 1-second cached UTC ISO-8601 timestamp provider
-- returning both raw ASCII bytes and a pre-quoted Aeson 'Aeson.Encoding'.
newUtcTimeCache :: IO (IO (BS.ByteString, Aeson.Encoding))
newUtcTimeCache =
  mkAutoUpdate
    defaultUpdateSettings
      { updateFreq = 1000000
      , updateAction = do
          now <- getCurrentTime
          let tsBytes = formatUtcBS now
              tsEnc = AE.unsafeToEncoding (BSB.char7 '"' <> BSB.byteString tsBytes <> BSB.char7 '"')
          pure (tsBytes, tsEnc)
      }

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

-- | Zero-copy 'BSB.Builder' text formatter matching 'formatLogText'.
formatLogTextBuilder :: BS.ByteString -> LogLevel -> Text -> [(Text, Value)] -> BSB.Builder
formatLogTextBuilder tsBytes lvl msg kvs =
  BSB.char7 '['
    <> BSB.byteString tsBytes
    <> BSB.string7 "] ["
    <> BSB.byteString (levelLabelBS lvl)
    <> BSB.string7 "] "
    <> TE.encodeUtf8Builder msg
    <> renderFields kvs
  where
    renderFields [] = mempty
    renderFields ((k, v) : rest) =
      BSB.char7 ' '
        <> TE.encodeUtf8Builder k
        <> BSB.char7 '='
        <> Aeson.fromEncoding (Aeson.toEncoding v)
        <> renderFields rest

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

-- | Zero-copy 'BSB.Builder' JSON formatter matching 'formatLogJson'.
formatLogJsonBuilder :: Aeson.Encoding -> LogLevel -> Text -> [(Text, Value)] -> BSB.Builder
formatLogJsonBuilder tsEnc lvl msg kvs =
  Aeson.fromEncoding $
    AE.pairs
      ( AE.pair "timestamp" tsEnc
          <> AE.pair "level" (levelEncoding lvl)
          <> AE.pair "message" (AE.text msg)
          <> foldMap (\(k, v) -> Key.fromText k .= v) kvs
      )

-- | Create a logger that prints human-readable lines to standard output.
mkStdoutLogger :: LogLevel -> Logger
mkStdoutLogger minLvl =
  mkLogger minLvl $ \entry -> do
    TIO.putStrLn (formatLogText entry)
    hFlush stdout

-- | Create a logger that prints single-line JSON records to standard output.
mkJsonLogger :: LogLevel -> Logger
mkJsonLogger minLvl =
  mkLogger minLvl $ \entry -> do
    TIO.putStrLn (formatLogJson entry)
    hFlush stdout

-- | Create a buffered, non-blocking stdout 'Logger' backed by @fast-logger@
-- with a 1-second UTC timestamp cache and zero-copy 'BSB.Builder' formatting,
-- returning the 'Logger' and a cleanup/flush action.
newFastLogger :: LogFormat -> LogLevel -> IO (Logger, IO ())
newFastLogger fmt minLvl = do
  loggerSet <- FL.newStdoutLoggerSet FL.defaultBufSize
  getTime <- newUtcTimeCache
  let fmtBuilder tsBs tsEnc lvl msg kvs = case fmt of
        LogText -> formatLogTextBuilder tsBs lvl msg kvs
        LogJson -> formatLogJsonBuilder tsEnc lvl msg kvs
      emitEntry entry =
        let tsBs = formatUtcBS entry.timestamp
            tsEnc = AE.unsafeToEncoding (BSB.char7 '"' <> BSB.byteString tsBs <> BSB.char7 '"')
         in FL.pushLogStrLn loggerSet (FL.toLogStr (fmtBuilder tsBs tsEnc entry.level entry.message entry.fields))
      emitDirect lvl msg kvs = do
        (tsBs, tsEnc) <- getTime
        FL.pushLogStrLn loggerSet (FL.toLogStr (fmtBuilder tsBs tsEnc lvl msg kvs))
      logger =
        Logger
          { minLevel = minLvl
          , emit = emitEntry
          , emitFast = Just emitDirect
          }
  pure (logger, FL.rmLoggerSet loggerSet)

-- | Run an action with a non-blocking @fast-logger@ stdout 'Logger', flushing
-- and releasing its buffers on exit.
withFastLogger :: LogFormat -> LogLevel -> (Logger -> IO a) -> IO a
withFastLogger fmt minLvl action =
  bracket (newFastLogger fmt minLvl) snd (action . fst)

-- | Create a non-blocking text stdout logger and its cleanup action.
mkFastStdoutLogger :: LogLevel -> IO (Logger, IO ())
mkFastStdoutLogger = newFastLogger LogText

-- | Create a non-blocking JSON stdout logger and its cleanup action.
mkFastJsonLogger :: LogLevel -> IO (Logger, IO ())
mkFastJsonLogger = newFastLogger LogJson

-- | Silent logger suitable for tests or disabled logging.
mkNoopLogger :: Logger
mkNoopLogger =
  mkLogger Error (const (pure ()))

-- | Thread-safe in-memory logger returning a reader action in chronological order.
mkMemoryLogger :: LogLevel -> IO (Logger, IO [LogEntry])
mkMemoryLogger minLvl = do
  ref <- newIORef []
  let logger =
        mkLogger minLvl $ \entry ->
          atomicModifyIORef' ref (\acc -> (entry : acc, ()))
      readLogs = reverse <$> readIORef ref
  pure (logger, readLogs)

-- | Emit a structured log entry directly through a 'Logger' handle in 'IO'.
writeLog :: Logger -> LogLevel -> Text -> [(Text, Value)] -> IO ()
writeLog logger lvl msg kvs
  | lvl < logger.minLevel = pure ()
  | otherwise = case logger.emitFast of
      Just fastEmit -> fastEmit lvl msg kvs
      Nothing -> do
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

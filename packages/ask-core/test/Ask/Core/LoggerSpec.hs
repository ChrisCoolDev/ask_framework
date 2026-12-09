module Ask.Core.LoggerSpec (spec) where

import Ask.Core.Logger
import Ask.Core.Monad (runAskM)
import Data.Aeson (Object, Value (..), decode, (.=))
import Data.Aeson.Encoding qualified as AE
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Builder qualified as BSB
import Data.ByteString.Lazy qualified as BSL
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), diffUTCTime, fromGregorian, getCurrentTime, parseTimeM, defaultTimeLocale, secondsToDiffTime)
import Data.ByteString.Char8 qualified as BS8
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Ask.Core.Logger" $ do
  it "filters entries below minLevel and preserves chronological order" $ do
    (logger, readEntries) <- mkMemoryLogger Info
    runAskM logger $ do
      logDebug "ignored debug"
      logInfo "server starting"
      logWarnFields "slow query" [("ms", Number 120)]
      logError "fatal error"
    entries <- readEntries
    map (.level) entries `shouldBe` [Info, Warn, Error]
    map (.message) entries `shouldBe` ["server starting", "slow query", "fatal error"]
    case entries of
      [_, warnEntry, _] -> warnEntry.fields `shouldBe` [("ms", Number 120)]
      _ -> fail "expected exactly 3 log entries"

  it "formats text and valid single-line JSON entries" $ do
    let ts = UTCTime (fromGregorian 2026 12 5) (secondsToDiffTime 3600)
        entry =
          LogEntry
            { timestamp = ts
            , level = Info
            , message = "request handled"
            , fields = [("status", Number 200), ("path", String "/todos")]
            }
    formatLogText entry
      `shouldBe` "[2026-12-05T01:00:00Z] [INFO] request handled status=200 path=\"/todos\""

    let jsonText = formatLogJson entry
        decoded = decode @Object (BSL.fromStrict (TE.encodeUtf8 jsonText))
    decoded
      `shouldBe` Just
        ( KM.fromList
            [ "timestamp" .= ("2026-12-05T01:00:00Z" :: Text)
            , "level" .= ("INFO" :: Text)
            , "message" .= ("request handled" :: Text)
            , "status" .= (200 :: Int)
            , "path" .= ("/todos" :: Text)
            ]
        )

  it "parses log formats/levels and runs withFastLogger cleanly" $ do
    parseLogFormat "json" `shouldBe` LogJson
    parseLogFormat " JSON " `shouldBe` LogJson
    parseLogFormat "text" `shouldBe` LogText
    parseLogFormat "other" `shouldBe` LogText

    parseLogLevel "debug" `shouldBe` Just Debug
    parseLogLevel "INFO" `shouldBe` Just Info
    parseLogLevel "warning" `shouldBe` Just Warn
    parseLogLevel "error" `shouldBe` Just Error
    parseLogLevel "nope" `shouldBe` Nothing

    withFastLogger LogJson Info $ \logger -> do
      writeLog logger Debug "suppressed" []
      writeLog logger Info "fast-logger test" [("ok", Bool True)]

  it "formats identical text/json via zero-copy Builders and caches UTC timestamps" $ do
    let ts = UTCTime (fromGregorian 2026 12 5) (secondsToDiffTime 3600)
        tsBs = "2026-12-05T01:00:00Z"
        tsEnc = AE.text "2026-12-05T01:00:00Z"
        kvs = [("status", Number 200), ("path", String "/todos")]
        entry =
          LogEntry
            { timestamp = ts
            , level = Info
            , message = "request handled"
            , fields = kvs
            }
        builtText = TE.decodeUtf8 (BSL.toStrict (BSB.toLazyByteString (formatLogTextBuilder tsBs Info "request handled" kvs)))
    builtText `shouldBe` formatLogText entry

    let builtJson = BSL.toStrict (BSB.toLazyByteString (formatLogJsonBuilder tsEnc Info "request handled" kvs))
    decode @Object (BSL.fromStrict builtJson)
      `shouldBe` decode @Object (BSL.fromStrict (TE.encodeUtf8 (formatLogJson entry)))

    getTime <- newUtcTimeCache
    (cachedBs, _) <- getTime
    now <- getCurrentTime
    case parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" (BS8.unpack cachedBs) of
      Nothing -> fail ("Invalid UTC timestamp from newUtcTimeCache: " <> BS8.unpack cachedBs)
      Just parsedUtc -> abs (diffUTCTime now parsedUtc) `shouldSatisfy` (<= 2)

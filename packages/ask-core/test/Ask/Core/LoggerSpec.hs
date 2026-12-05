module Ask.Core.LoggerSpec (spec) where

import Ask.Core.Logger
import Ask.Core.Monad (runAskM)
import Data.Aeson (Object, Value (..), decode, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as BSL
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Test.Hspec (Spec, describe, it, shouldBe)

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

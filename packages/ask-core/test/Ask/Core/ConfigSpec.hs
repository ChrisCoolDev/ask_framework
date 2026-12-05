module Ask.Core.ConfigSpec (spec) where

import Ask.Core.Config
import Ask.Core.Monad (runAskM)
import Control.Exception (bracket, try)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import System.Directory (getTemporaryDirectory, removeFile)
import System.Environment (setEnv, unsetEnv)
import System.IO (hClose, openTempFile)
import Test.Hspec (Spec, describe, it, shouldBe, shouldThrow)

spec :: Spec
spec = describe "Ask.Core.Config" $ do
  it "parses .env content with comments, exports, quotes, and '=' in values" $ do
    let raw =
          T.unlines
            [ "# Full line comment"
            , ""
            , "  APP_NAME = ask-api # inline comment"
            , "export PORT=8080"
            , "DB_DSN=\"sqlite://foo.db?a=1&b=2#anchor\""
            , "SECRET='my # secret = value'"
            , "MALFORMED_LINE_WITHOUT_EQUALS"
            , "  # Indented comment"
            ]
        parsed = parseDotEnv raw
    parsed
      `shouldBe` Map.fromList
        [ ("APP_NAME", "ask-api")
        , ("PORT", "8080")
        , ("DB_DSN", "sqlite://foo.db?a=1&b=2#anchor")
        , ("SECRET", "my # secret = value")
        ]

  it "loads .env file and gives process environment precedence" $ do
    let envKeyOverride = "ASK_TEST_OVERRIDE_VAR"
        envKeyFileOnly = "ASK_TEST_FILE_ONLY_VAR"
    tmpDir <- getTemporaryDirectory
    bracket
      ( do
          (path, h) <- openTempFile tmpDir "ask-dotenv-.env"
          hClose h
          writeFile path $
            unlines
              [ envKeyOverride ++ "=from_file"
              , envKeyFileOnly ++ "=only_in_file"
              ]
          setEnv envKeyOverride "from_process"
          pure path
      )
      ( \path -> do
          unsetEnv envKeyOverride
          removeFile path
      )
      ( \path -> do
          cfg <- loadConfigFromFile path
          lookupEnv (T.pack envKeyOverride) cfg `shouldBe` Just "from_process"
          lookupEnv (T.pack envKeyFileOnly) cfg `shouldBe` Just "only_in_file"
      )

  it "falls back to process env cleanly when .env file does not exist" $ do
    let envKey = "ASK_TEST_MISSING_FILE_VAR"
    bracket
      (setEnv envKey "present")
      (\_ -> unsetEnv envKey)
      ( \_ -> do
          cfg <- loadConfigFromFile "/tmp/definitely-missing-ask-dotenv-file-12345"
          lookupEnv (T.pack envKey) cfg `shouldBe` Just "present"
      )

  it "reads typed values and distinguishes missing vs invalid defaults" $ do
    let cfg =
          configFromList
            [ ("HOST", "localhost")
            , ("PORT", "9000")
            , ("BAD_PORT", "abc")
            , ("DEBUG_TRUE", "YES")
            , ("DEBUG_FALSE", "off")
            , ("BAD_BOOL", "maybe")
            ]
    getText "HOST" cfg `shouldBe` Right "localhost"
    getText "MISSING" cfg `shouldBe` Left (MissingKey "MISSING")
    getTextOr "MISSING" "0.0.0.0" cfg `shouldBe` "0.0.0.0"

    getInt "PORT" cfg `shouldBe` Right 9000
    getIntOr "MISSING_PORT" 8080 cfg `shouldBe` Right 8080
    getIntOr "BAD_PORT" 8080 cfg `shouldBe` Left (InvalidValue "BAD_PORT" "abc" "expected an Int")

    getBool "DEBUG_TRUE" cfg `shouldBe` Right True
    getBool "DEBUG_FALSE" cfg `shouldBe` Right False
    getBoolOr "MISSING_BOOL" True cfg `shouldBe` Right True
    getBool "BAD_BOOL" cfg
      `shouldBe` Left (InvalidValue "BAD_BOOL" "maybe" "expected a Bool (true/false/1/0/yes/no/on/off)")

  it "throws ConfigError from configRequired when a required key is missing" $ do
    val <- runAskM (configFromList [("PORT", "3000")]) (configRequired (getInt "PORT"))
    val `shouldBe` 3000

    runAskM emptyConfig (configRequired (getText "APP_KEY"))
      `shouldThrow` (== MissingKey "APP_KEY")

    res <- try @ConfigError (runAskM (configFromList [("PORT", "nope")]) (configRequired (getInt "PORT")))
    res `shouldBe` Left (InvalidValue "PORT" "nope" "expected an Int")

module Ask.Db.TypesSpec (spec) where

import Ask.Db.Types
import Data.ByteString qualified as BS
import Data.Int (Int64)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Test.Hspec (Spec, describe, it, shouldBe)

data SampleUser = SampleUser
  { id :: !Int64
  , name :: !Text
  , active :: !Bool
  }
  deriving stock (Eq, Show)

instance FromSqlRow SampleUser where
  fromSqlRow row =
    SampleUser
      <$> col 0 row
      <*> col 1 row
      <*> col 2 row

spec :: Spec
spec = describe "Ask.Db.Types" $ do
  it "round-trips scalar SqlValue conversions including Maybe and Bool" $ do
    fromSqlValue @Int (toSqlValue (42 :: Int)) `shouldBe` Right 42
    fromSqlValue @Int64 (toSqlValue (99 :: Int64)) `shouldBe` Right 99
    fromSqlValue @Double (toSqlValue (3.5 :: Double)) `shouldBe` Right 3.5
    fromSqlValue @Scientific (toSqlValue (read "12345678901234567890.0000000001" :: Scientific))
      `shouldBe` Right (read "12345678901234567890.0000000001" :: Scientific)
    fromSqlValue @Double (SqlNumeric (read "19.99" :: Scientific)) `shouldBe` Right 19.99
    fromSqlValue @Text (toSqlValue ("ask" :: Text)) `shouldBe` Right "ask"
    fromSqlValue @String (toSqlValue ("ask" :: String)) `shouldBe` Right "ask"
    fromSqlValue @BS.ByteString (toSqlValue ("bin" :: BS.ByteString)) `shouldBe` Right "bin"

    fromSqlValue @Bool (SqlBool True) `shouldBe` Right True
    fromSqlValue @Bool (SqlInteger 1) `shouldBe` Right True
    fromSqlValue @Bool (SqlInteger 0) `shouldBe` Right False
    fromSqlValue @Bool (SqlText "yes") `shouldBe` Left "expected SqlBool or 0/1 for Bool, got: SqlText \"yes\""

    fromSqlValue @(Maybe Text) (toSqlValue (Nothing :: Maybe Text)) `shouldBe` Right Nothing
    fromSqlValue @(Maybe Text) (toSqlValue (Just ("hi" :: Text))) `shouldBe` Right (Just "hi")

  it "decodes typed rows via col with bounds checking" $ do
    let row = [SqlInteger 7, SqlText "Chris", SqlInteger 1]
    fromSqlRow @SampleUser row
      `shouldBe` Right (SampleUser {id = 7, name = "Chris", active = True})

    col @Text 5 row
      `shouldBe` Left "column index 5 out of bounds for row of length 3"
    col @Text (-1) row
      `shouldBe` Left "negative column index: -1"

module Ask.Validation.RunnerSpec (spec) where

import Ask.Core (HttpError (..), runAskM, tryHttpError)
import Ask.Validation.Rules
import Ask.Validation.Runner
import Ask.Validation.Types
import Data.Aeson (object, (.=))
import Data.Text (Text)
import Test.Hspec (Spec, describe, it, shouldBe)

data Address = Address
  { city :: Text
  , country :: Text
  }
  deriving stock (Eq, Show)

data CreateOrder = CreateOrder
  { customerEmail :: Text
  , quantity :: Int
  , note :: Maybe Text
  , address :: Address
  }
  deriving stock (Eq, Show)

validateAddress :: Address -> Validation ValidationErrors Address
validateAddress addr =
  Address
    <$> field "city" [notBlank] addr.city
    <*> field "country" [lengthBetween 2 2] addr.country

spec :: Spec
spec = describe "Ask.Validation.Runner" $ do
  it "validates multi-field DTOs with requiredField, optionalField, and nested" $ do
    let validateOrder rawEmail mQty mNote addr =
          CreateOrder
            <$> field "email" [notBlank, email] rawEmail
            <*> requiredField "quantity" [positive] mQty
            <*> optionalField "note" [maxLength 10] mNote
            <*> nested "address" (validateAddress addr)

    let okRes =
          validateOrder
            "chris@example.com"
            (Just 3)
            Nothing
            (Address {city = "Antananarivo", country = "MG"})
    okRes
      `shouldBe` Success
        ( CreateOrder
            { customerEmail = "chris@example.com"
            , quantity = 3
            , note = Nothing
            , address = Address {city = "Antananarivo", country = "MG"}
            }
        )

    let badRes =
          validateOrder
            "not-an-email"
            Nothing
            (Just "way too long note")
            (Address {city = "", country = "Madagascar"})
    case badRes of
      Success _ -> fail "expected Failure"
      Failure errs -> do
        errorsFor "email" errs `shouldBe` ["must be a valid email address"]
        errorsFor "quantity" errs `shouldBe` ["is required"]
        errorsFor "note" errs `shouldBe` ["must be at most 10 characters"]
        errorsFor "address.city" errs `shouldBe` ["must not be blank"]
        errorsFor "address.country" errs `shouldBe` ["must be at most 2 characters"]

  it "aborts with HTTP 422 JSON details in validateOrAbort" $ do
    let invalid =
          (,)
            <$> field "title" [notBlank] ""
            <*> field "priority" [between (1 :: Int) 5] 10
    res <- runAskM () (tryHttpError (validateOrAbort invalid))
    res
      `shouldBe` Left
        ( HttpError
            422
            "UNPROCESSABLE_ENTITY"
            "Validation failed"
            ( Just
                ( object
                    [ "title" .= (["must not be blank"] :: [Text])
                    , "priority" .= (["must be at most 5"] :: [Text])
                    ]
                )
            )
        )

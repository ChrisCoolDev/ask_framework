module Ask.Validation.TypesSpec (spec) where

import Ask.Validation.Types
import Data.Aeson (Value (..), decode, encode, object, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Ask.Validation.Types" $ do
  it "accumulates multiple field errors via Applicative and Semigroup" $ do
    let v1 :: Validation ValidationErrors Int
        v1 = Failure (fieldError "name" "too short")
        v2 :: Validation ValidationErrors Int
        v2 = Failure (fieldError "name" "invalid chars" <> fieldError "email" "bad email")
        combined = (,) <$> v1 <*> v2

    combined
      `shouldBe` Failure
        ( ValidationErrors
            ( Map.fromList
                [ ("name", ["too short", "invalid chars"])
                , ("email", ["bad email"])
                ]
            )
        )

    let merged = fieldError "title" "e1" <> mempty <> fieldErrorsList "empty" []
    hasErrors merged `shouldBe` True
    errorsFor "title" merged `shouldBe` ["e1"]
    errorsFor "missing" merged `shouldBe` []

  it "serializes ValidationErrors to JSON and prefixes nested errors" $ do
    let errs = prefixErrors "address" (fieldError "city" "required" <> fieldError "zip" "invalid")
    decode @Value (encode errs)
      `shouldBe` Just
        ( object
            [ "address.city" .= (["required"] :: [Text])
            , "address.zip" .= (["invalid"] :: [Text])
            ]
        )

  it "converts between Validation and Either and maps values/errors" $ do
    let okV :: Validation ValidationErrors Int
        okV = Success 10
        errV :: Validation ValidationErrors Int
        errV = Failure (fieldError "x" "bad")

    isSuccess okV `shouldBe` True
    isFailure okV `shouldBe` False
    isFailure errV `shouldBe` True

    validationToEither okV `shouldBe` Right 10
    eitherToValidation (Right (10 :: Int)) `shouldBe` okV
    bimapValidation hasErrors (+ 1) okV `shouldBe` Success 11
    bimapValidation hasErrors (+ 1) errV `shouldBe` Failure True

module Ask.Core.ErrorSpec (spec) where

import Ask.Core.Error
import Ask.Core.Monad (runAskM)
import Data.Aeson (Value (..), decode, encode, object, (.=))
import Data.Text (Text)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Ask.Core.Error" $ do
  it "aborts with default code and captures HttpError via tryHttpError" $ do
    res <- runAskM () $ tryHttpError @() @Int (abortNotFound "Todo missing")
    res
      `shouldBe` Left
        (mkHttpError 404 "NOT_FOUND" "Todo missing" Nothing)

  it "serializes HttpError to JSON omitting Nothing details and keeping Just details" $ do
    let errNoDetails = mkHttpError 404 "NOT_FOUND" "Missing" Nothing
        errWithDetails =
          mkHttpError
            422
            "UNPROCESSABLE_ENTITY"
            "Validation failed"
            (Just (object ["title" .= ("required" :: Text)]))
    decode @Value (encode errNoDetails)
      `shouldBe` Just
        ( object
            [ "status" .= (404 :: Int)
            , "code" .= ("NOT_FOUND" :: Text)
            , "message" .= ("Missing" :: Text)
            ]
        )
    decode @Value (encode errWithDetails)
      `shouldBe` Just
        ( object
            [ "status" .= (422 :: Int)
            , "code" .= ("UNPROCESSABLE_ENTITY" :: Text)
            , "message" .= ("Validation failed" :: Text)
            , "details" .= object ["title" .= ("required" :: Text)]
            ]
        )

  it "supports abortUnprocessable and catchHttpError" $ do
    let detailsVal = object ["email" .= ["invalid format" :: Text]]
    res <- runAskM () $
      catchHttpError
        (abortUnprocessable "Invalid input" detailsVal)
        (\err -> pure (err.status, err.code, err.details))
    res `shouldBe` (422, "UNPROCESSABLE_ENTITY", Just detailsVal)

  it "unwraps Maybe and Either with orAbort, orAbortNotFound, and eitherAbort" $ do
    ok1 <- runAskM () (orAbort 400 "bad" (Just (7 :: Int)))
    ok1 `shouldBe` 7

    err1 <- runAskM () $ tryHttpError (orAbortNotFound @Int "Not here" Nothing)
    err1 `shouldBe` Left (mkHttpError 404 "NOT_FOUND" "Not here" Nothing)

    err2 <-
      runAskM () $
        tryHttpError
          ( eitherAbort
              (\msg -> mkHttpError 409 "CONFLICT" msg Nothing)
              (Left ("duplicate" :: Text) :: Either Text Int)
          )
    err2 `shouldBe` Left (mkHttpError 409 "CONFLICT" "duplicate" Nothing)

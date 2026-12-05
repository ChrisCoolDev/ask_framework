module Ask.Validation.RulesSpec (spec) where

import Ask.Validation.Rules
import Ask.Validation.Types (Rule (..))
import Data.Text (Text)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Ask.Validation.Rules" $ do
  it "validates text rules (notBlank, lengths, prefixes/suffixes, custom, withMessage)" $ do
    notBlank.runRule "   " `shouldBe` ["must not be blank"]
    notBlank.runRule "ok" `shouldBe` []

    (minLength 3).runRule "ab" `shouldBe` ["must be at least 3 characters"]
    (maxLength 3).runRule "abcd" `shouldBe` ["must be at most 3 characters"]
    (lengthBetween 2 4).runRule "a" `shouldBe` ["must be at least 2 characters"]
    (lengthBetween 2 4).runRule "abc" `shouldBe` []

    (startsWith "ask_").runRule "foo" `shouldBe` ["must start with \"ask_\""]
    (endsWith ".hs").runRule "Main.hs" `shouldBe` []

    let evenRule = custom even "must be even"
    evenRule.runRule (3 :: Int) `shouldBe` ["must be even"]
    evenRule.runRule (4 :: Int) `shouldBe` []

    let customMsg = withMessage "friendly error" (notBlank <> minLength 5)
    customMsg.runRule " " `shouldBe` ["friendly error"]
    customMsg.runRule "valid text" `shouldBe` []

  it "validates email addresses including edge cases" $ do
    email.runRule "chris@example.com" `shouldBe` []
    email.runRule "a.b+tag@sub.domain.org" `shouldBe` []

    email.runRule "bad" `shouldBe` ["must be a valid email address"]
    email.runRule "a b@example.com" `shouldBe` ["must be a valid email address"]
    email.runRule "@example.com" `shouldBe` ["must be a valid email address"]
    email.runRule "chris@localhost" `shouldBe` ["must be a valid email address"]
    email.runRule "chris@example.c" `shouldBe` ["must be a valid email address"]
    email.runRule "chris@example..com" `shouldBe` ["must be a valid email address"]
    email.runRule "chris@.example.com" `shouldBe` ["must be a valid email address"]

  it "validates numeric, membership, and list rules" $ do
    (minValue (10 :: Int)).runRule 9 `shouldBe` ["must be at least 10"]
    (maxValue (10 :: Int)).runRule 11 `shouldBe` ["must be at most 10"]
    (between (1 :: Int) 5).runRule 3 `shouldBe` []

    (positive @Int).runRule 0 `shouldBe` ["must be greater than 0"]
    (nonNegative @Int).runRule 0 `shouldBe` []
    (nonNegative @Int).runRule (-1) `shouldBe` ["must be at least 0"]

    (oneOf (["draft", "published"] :: [Text])).runRule "archived"
      `shouldBe` ["must be one of: \"draft\", \"published\""]
    (oneOf (["draft", "published"] :: [Text])).runRule "draft" `shouldBe` []

    (nonEmptyList @Int).runRule [] `shouldBe` ["must not be empty"]
    (minItems @Int 2).runRule [1] `shouldBe` ["must contain at least 2 items"]
    (maxItems @Int 2).runRule [1, 2, 3] `shouldBe` ["must contain at most 2 items"]
    (minItems @Int 1 <> maxItems 3).runRule [1, 2] `shouldBe` []

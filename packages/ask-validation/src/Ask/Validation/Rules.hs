module Ask.Validation.Rules
  ( custom
  , withMessage
  , notBlank
  , minLength
  , maxLength
  , lengthBetween
  , email
  , startsWith
  , endsWith
  , minValue
  , maxValue
  , between
  , positive
  , nonNegative
  , oneOf
  , nonEmptyList
  , minItems
  , maxItems
  ) where

import Ask.Validation.Types (Rule (..))
import Data.Char (isSpace)
import Data.List (intercalate)
import Data.Text (Text)
import Data.Text qualified as T

-- | Build a 'Rule' from a predicate and failure message.
custom :: (a -> Bool) -> Text -> Rule a
custom predicate errMsg =
  Rule (\val -> if predicate val then [] else [errMsg])

-- | Override the error message produced when a 'Rule' fails.
withMessage :: Text -> Rule a -> Rule a
withMessage msg (Rule run) =
  Rule (\val -> case run val of [] -> []; _ -> [msg])

-- | Require non-empty text after trimming whitespace.
notBlank :: Rule Text
notBlank = custom (not . T.null . T.strip) "must not be blank"

-- | Require text to have at least @n@ characters.
minLength :: Int -> Rule Text
minLength n =
  custom
    (\txt -> T.length txt >= n)
    ("must be at least " <> T.pack (show n) <> " characters")

-- | Require text to have at most @n@ characters.
maxLength :: Int -> Rule Text
maxLength n =
  custom
    (\txt -> T.length txt <= n)
    ("must be at most " <> T.pack (show n) <> " characters")

-- | Require text length to be between @lo@ and @hi@ (inclusive).
lengthBetween :: Int -> Int -> Rule Text
lengthBetween lo hi = minLength lo <> maxLength hi

-- | Basic pragmatic email address validation.
email :: Rule Text
email = custom isValidEmail "must be a valid email address"
  where
    isValidEmail :: Text -> Bool
    isValidEmail txt
      | T.any isSpace txt = False
      | otherwise = case T.splitOn "@" txt of
          [localPart, domainPart] ->
            hasValidSegment localPart
              && hasValidDomain domainPart
          _ -> False

    hasValidSegment :: Text -> Bool
    hasValidSegment seg =
      not (T.null seg)
        && not ("." `T.isPrefixOf` seg)
        && not ("." `T.isSuffixOf` seg)
        && not (".." `T.isInfixOf` seg)

    hasValidDomain :: Text -> Bool
    hasValidDomain dom =
      hasValidSegment dom
        && "." `T.isInfixOf` dom
        && case reverse (T.splitOn "." dom) of
          (tld : _) -> T.length tld >= 2
          [] -> False

-- | Require text to start with the given prefix.
startsWith :: Text -> Rule Text
startsWith prefix =
  custom
    (prefix `T.isPrefixOf`)
    ("must start with \"" <> prefix <> "\"")

-- | Require text to end with the given suffix.
endsWith :: Text -> Rule Text
endsWith suffix =
  custom
    (suffix `T.isSuffixOf`)
    ("must end with \"" <> suffix <> "\"")

-- | Require a value to be @>= lo@.
minValue :: (Ord a, Show a) => a -> Rule a
minValue lo =
  custom
    (>= lo)
    ("must be at least " <> T.pack (show lo))

-- | Require a value to be @<= hi@.
maxValue :: (Ord a, Show a) => a -> Rule a
maxValue hi =
  custom
    (<= hi)
    ("must be at most " <> T.pack (show hi))

-- | Require a value to be within @[lo, hi]@ (inclusive).
between :: (Ord a, Show a) => a -> a -> Rule a
between lo hi = minValue lo <> maxValue hi

-- | Require a numeric value strictly greater than 0.
positive :: (Ord a, Num a) => Rule a
positive = custom (> 0) "must be greater than 0"

-- | Require a numeric value greater than or equal to 0.
nonNegative :: (Ord a, Num a) => Rule a
nonNegative = custom (>= 0) "must be at least 0"

-- | Require a value to belong to a list of allowed values.
oneOf :: (Eq a, Show a) => [a] -> Rule a
oneOf allowed =
  custom
    (`elem` allowed)
    ("must be one of: " <> T.pack (intercalate ", " (map show allowed)))

-- | Require a list to contain at least one item.
nonEmptyList :: Rule [a]
nonEmptyList = custom (not . null) "must not be empty"

-- | Require a list to contain at least @n@ items.
minItems :: Int -> Rule [a]
minItems n =
  custom
    (\xs -> length xs >= n)
    ("must contain at least " <> T.pack (show n) <> " items")

-- | Require a list to contain at most @n@ items.
maxItems :: Int -> Rule [a]
maxItems n =
  custom
    (\xs -> length xs <= n)
    ("must contain at most " <> T.pack (show n) <> " items")

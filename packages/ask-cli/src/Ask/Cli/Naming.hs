module Ask.Cli.Naming
  ( validateName
  , splitWords
  , toPascalCase
  , toCamelCase
  , toSnakeCase
  , toKebabCase
  , stripRoleSuffix
  ) where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit, toLower, toUpper)
import Data.Text (Text)
import Data.Text qualified as T

isAsciiAlpha :: Char -> Bool
isAsciiAlpha c = isAsciiLower c || isAsciiUpper c

isAllowedChar :: Char -> Bool
isAllowedChar c = isAsciiAlpha c || isDigit c || c == '_' || c == '-'

-- | Validate an identifier passed to CLI generators (no path traversal or invalid chars).
validateName :: Text -> Either Text Text
validateName raw =
  let trimmed = T.strip raw
   in case T.uncons trimmed of
        Nothing -> Left "Name must not be empty"
        Just (firstChar, _)
          | "/" `T.isInfixOf` trimmed
              || "\\" `T.isInfixOf` trimmed
              || ".." `T.isInfixOf` trimmed ->
              Left "Name must not contain path separators or '..'"
          | not (isAsciiAlpha firstChar) ->
              Left "Name must start with an ASCII letter"
          | not (T.all isAllowedChar trimmed) ->
              Left "Name may only contain ASCII letters, digits, '_' or '-'"
          | otherwise -> Right trimmed

-- | Split snake_case, kebab-case, or CamelCase text into non-empty words.
splitWords :: Text -> [Text]
splitWords = concatMap splitCamel . filter (not . T.null) . T.split (\c -> c == '_' || c == '-')
  where
    splitCamel :: Text -> [Text]
    splitCamel txt = case T.unpack txt of
      [] -> []
      chars -> map T.pack (go [] Nothing chars)

    go :: String -> Maybe Char -> String -> [String]
    go acc _ [] = if null acc then [] else [reverse acc]
    go acc prev (c : cs) = case (prev, cs) of
      (Just p, _)
        | isAsciiUpper c && (isAsciiLower p || isDigit p) ->
            reverse acc : go [c] (Just c) cs
      (Just p, nextC : _)
        | isAsciiUpper p && isAsciiUpper c && isAsciiLower nextC ->
            reverse acc : go [c] (Just c) cs
      _ -> go (c : acc) (Just c) cs

capitalizeWord :: Text -> Text
capitalizeWord w = case T.uncons (T.toLower w) of
  Nothing -> ""
  Just (c, rest) -> T.cons (toUpper c) rest

lowercaseWord :: Text -> Text
lowercaseWord = T.toLower

-- | Convert a name to @PascalCase@.
toPascalCase :: Text -> Text
toPascalCase = T.concat . map capitalizeWord . splitWords

-- | Convert a name to @camelCase@.
toCamelCase :: Text -> Text
toCamelCase txt = case splitWords txt of
  [] -> ""
  (w : ws) -> T.concat (lowercaseWord w : map capitalizeWord ws)

-- | Convert a name to @snake_case@.
toSnakeCase :: Text -> Text
toSnakeCase = T.intercalate "_" . map (T.map toLower) . splitWords

-- | Convert a name to @kebab-case@.
toKebabCase :: Text -> Text
toKebabCase = T.intercalate "-" . map (T.map toLower) . splitWords

-- | Normalize to PascalCase and strip an optional role suffix such as @"Controller"@.
stripRoleSuffix :: Text -> Text -> Text
stripRoleSuffix suffix rawName =
  let pascal = toPascalCase rawName
   in case T.stripSuffix suffix pascal of
        Just base | not (T.null base) -> base
        _ -> pascal

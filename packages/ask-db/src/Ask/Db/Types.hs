module Ask.Db.Types
  ( SqlDialect (..)
  , SqlValue (..)
  , SqlRow
  , DbError (..)
  , ToSqlValue (..)
  , FromSqlValue (..)
  , FromSqlRow (..)
  , col
  ) where

import Control.Exception (Exception)
import Data.ByteString qualified as BS
import Data.Int (Int64)
import Data.Scientific (Scientific, fromFloatDigits, toRealFloat)
import Data.Text (Text)
import Data.Text qualified as T
import Text.Read (readMaybe)

-- | Target SQL dialect for placeholder and query rendering.
data SqlDialect
  = SqliteDialect
  | PostgresDialect
  deriving stock (Eq, Show)

-- | Backend-agnostic SQL scalar value.
data SqlValue
  = SqlNull
  | SqlInteger !Int64
  | SqlDouble !Double
  | SqlNumeric !Scientific
  | SqlText !Text
  | SqlBlob !BS.ByteString
  | SqlBool !Bool
  deriving stock (Eq, Show)

-- | A single raw row returned by a database driver.
type SqlRow = [SqlValue]

-- | Exception type thrown by database operations and migrations.
data DbError
  = DbQueryError !Text
  | DbDecodeError !Text
  | DbMigrationError !Text
  deriving stock (Eq, Show)

instance Exception DbError

-- | Convert a Haskell value to a driver-agnostic 'SqlValue'.
class ToSqlValue a where
  toSqlValue :: a -> SqlValue

instance ToSqlValue SqlValue where
  toSqlValue = id

instance ToSqlValue Int where
  toSqlValue = SqlInteger . fromIntegral

instance ToSqlValue Int64 where
  toSqlValue = SqlInteger

instance ToSqlValue Double where
  toSqlValue = SqlDouble

instance ToSqlValue Scientific where
  toSqlValue = SqlNumeric

instance ToSqlValue Text where
  toSqlValue = SqlText

instance ToSqlValue String where
  toSqlValue = SqlText . T.pack

instance ToSqlValue Bool where
  toSqlValue = SqlBool

instance ToSqlValue BS.ByteString where
  toSqlValue = SqlBlob

instance ToSqlValue a => ToSqlValue (Maybe a) where
  toSqlValue = maybe SqlNull toSqlValue

-- | Decode a Haskell value from a 'SqlValue'.
class FromSqlValue a where
  fromSqlValue :: SqlValue -> Either Text a

instance FromSqlValue SqlValue where
  fromSqlValue = Right

instance FromSqlValue Int where
  fromSqlValue v = case v of
    SqlInteger n -> Right (fromIntegral n)
    other -> Left ("expected SqlInteger for Int, got: " <> T.pack (show other))

instance FromSqlValue Int64 where
  fromSqlValue v = case v of
    SqlInteger n -> Right n
    other -> Left ("expected SqlInteger for Int64, got: " <> T.pack (show other))

instance FromSqlValue Double where
  fromSqlValue v = case v of
    SqlDouble d -> Right d
    SqlNumeric s -> Right (toRealFloat s)
    SqlInteger n -> Right (fromIntegral n)
    other -> Left ("expected SqlDouble for Double, got: " <> T.pack (show other))

instance FromSqlValue Scientific where
  fromSqlValue v = case v of
    SqlNumeric s -> Right s
    SqlInteger n -> Right (fromIntegral n)
    SqlDouble d -> Right (fromFloatDigits d)
    SqlText t -> case readMaybe (T.unpack (T.strip t)) of
      Just s -> Right s
      Nothing -> Left ("expected valid numeric text for Scientific, got: " <> t)
    other -> Left ("expected SqlNumeric for Scientific, got: " <> T.pack (show other))

instance FromSqlValue Text where
  fromSqlValue v = case v of
    SqlText t -> Right t
    other -> Left ("expected SqlText for Text, got: " <> T.pack (show other))

instance FromSqlValue String where
  fromSqlValue v = case v of
    SqlText t -> Right (T.unpack t)
    other -> Left ("expected SqlText for String, got: " <> T.pack (show other))

instance FromSqlValue Bool where
  fromSqlValue v = case v of
    SqlBool b -> Right b
    SqlInteger 0 -> Right False
    SqlInteger 1 -> Right True
    other -> Left ("expected SqlBool or 0/1 for Bool, got: " <> T.pack (show other))

instance FromSqlValue BS.ByteString where
  fromSqlValue v = case v of
    SqlBlob bs -> Right bs
    other -> Left ("expected SqlBlob for ByteString, got: " <> T.pack (show other))

instance FromSqlValue a => FromSqlValue (Maybe a) where
  fromSqlValue v = case v of
    SqlNull -> Right Nothing
    other -> Just <$> fromSqlValue other

-- | Decode a typed record from a raw 'SqlRow'.
class FromSqlRow a where
  fromSqlRow :: SqlRow -> Either Text a

instance FromSqlRow SqlRow where
  fromSqlRow = Right

-- | Bounds-checked column decoder for implementing 'FromSqlRow'.
col :: FromSqlValue a => Int -> SqlRow -> Either Text a
col idx row
  | idx < 0 = Left ("negative column index: " <> T.pack (show idx))
  | otherwise = case drop idx row of
      (val : _) -> fromSqlValue val
      [] ->
        Left
          ( "column index "
              <> T.pack (show idx)
              <> " out of bounds for row of length "
              <> T.pack (show (length row))
          )

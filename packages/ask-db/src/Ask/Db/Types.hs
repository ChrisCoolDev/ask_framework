module Ask.Db.Types
  ( SqlDialect (..)
  , SqlValue (..)
  , SqlRow
  , sqlRow
  , DbError (..)
  , ToSqlValue (..)
  , FromSqlValue (..)
  , FromSqlRow (..)
  , col
  ) where

import Control.Exception (Exception)
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.Int (Int64)
import Data.Scientific (Scientific, fromFloatDigits, toRealFloat)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime, defaultTimeLocale, parseTimeM)
import Data.UUID.Types (UUID)
import Data.UUID.Types qualified as UUID
import Data.Vector (Vector)
import Data.Vector qualified as V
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
  | SqlTimestamp !UTCTime
  | SqlUuid !UUID
  | SqlJson !Aeson.Value
  deriving stock (Eq, Show)

-- | A single raw row returned by a database driver, backed by an O(1)-indexed 'Vector'.
type SqlRow = Vector SqlValue

-- | Construct a 'SqlRow' from a list of 'SqlValue's.
sqlRow :: [SqlValue] -> SqlRow
sqlRow = V.fromList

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

instance ToSqlValue UTCTime where
  toSqlValue = SqlTimestamp

instance ToSqlValue UUID where
  toSqlValue = SqlUuid

instance ToSqlValue Aeson.Value where
  toSqlValue = SqlJson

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

parseTimestampText :: Text -> Maybe UTCTime
parseTimestampText raw =
  let stripped = T.unpack (T.strip raw)
      s = case reverse stripped of
        (d2 : d1 : sign : _)
          | (sign == '+' || sign == '-')
              && d1 >= '0' && d1 <= '9'
              && d2 >= '0' && d2 <= '9' -> stripped ++ "00"
        _ -> stripped
      fmts =
        [ "%Y-%m-%dT%H:%M:%S%QZ"
        , "%Y-%m-%dT%H:%M:%S%Q%z"
        , "%Y-%m-%d %H:%M:%S%Q%z"
        , "%Y-%m-%d %H:%M:%S%Q"
        , "%Y-%m-%d %H:%M:%S"
        ]
   in foldr (\fmt acc -> case acc of Just _ -> acc; Nothing -> parseTimeM True defaultTimeLocale fmt s) Nothing fmts

instance FromSqlValue UTCTime where
  fromSqlValue v = case v of
    SqlTimestamp t -> Right t
    SqlText txt -> case parseTimestampText txt of
      Just t -> Right t
      Nothing -> Left ("expected ISO-8601 timestamp for UTCTime, got: " <> txt)
    other -> Left ("expected SqlTimestamp for UTCTime, got: " <> T.pack (show other))

instance FromSqlValue UUID where
  fromSqlValue v = case v of
    SqlUuid u -> Right u
    SqlText txt -> case UUID.fromText (T.strip txt) of
      Just u -> Right u
      Nothing -> Left ("expected valid UUID text, got: " <> txt)
    other -> Left ("expected SqlUuid for UUID, got: " <> T.pack (show other))

instance FromSqlValue Aeson.Value where
  fromSqlValue v = case v of
    SqlJson j -> Right j
    SqlText txt -> case Aeson.eitherDecodeStrict' (TE.encodeUtf8 txt) of
      Right j -> Right j
      Left err -> Left ("expected valid JSON text, got: " <> T.pack err)
    other -> Left ("expected SqlJson for Aeson.Value, got: " <> T.pack (show other))

instance FromSqlValue a => FromSqlValue (Maybe a) where
  fromSqlValue v = case v of
    SqlNull -> Right Nothing
    other -> Just <$> fromSqlValue other

-- | Decode a typed record from a raw 'SqlRow'.
class FromSqlRow a where
  fromSqlRow :: SqlRow -> Either Text a

instance FromSqlRow SqlRow where
  fromSqlRow = Right

instance FromSqlRow [SqlValue] where
  fromSqlRow = Right . V.toList

-- | O(1) bounds-checked column decoder for implementing 'FromSqlRow'.
col :: FromSqlValue a => Int -> SqlRow -> Either Text a
col idx row
  | idx < 0 = Left ("negative column index: " <> T.pack (show idx))
  | otherwise = case row V.!? idx of
      Just val -> fromSqlValue val
      Nothing ->
        Left
          ( "column index "
              <> T.pack (show idx)
              <> " out of bounds for row of length "
              <> T.pack (show (V.length row))
          )

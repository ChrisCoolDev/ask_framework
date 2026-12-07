module Ask.Http.Request
  ( HttpMethod (..)
  , methodFromByteString
  , methodToText
  , methodToByteString
  , Request (..)
  , splitPathSegments
  , emptyRequest
  , FromParam (..)
  , routeParam
  , param
  , requireParam
  , queryParam
  , queryParamAs
  , pageRequestWith
  , pageRequest
  , header
  , jsonBody
  , validatedJsonBody
  ) where

import Ask.Core
  ( AskM
  , PageRequest
  , PaginationConfig
  , abortBadRequest
  , defaultPaginationConfig
  , mkPageRequest
  )
import Ask.Validation (Validation, ValidationErrors, validateOrAbort)
import Data.Aeson (FromJSON)
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Data.CaseInsensitive (CI)
import Data.CaseInsensitive qualified as CI
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Text.Read (readMaybe)

-- | Supported HTTP methods in Ask routing.
data HttpMethod
  = GET
  | POST
  | PUT
  | PATCH
  | DELETE
  | OPTIONS
  | HEAD
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded)

-- | Parse an HTTP method from raw bytes.
methodFromByteString :: BS.ByteString -> Maybe HttpMethod
methodFromByteString raw = case CI.mk raw of
  "GET" -> Just GET
  "POST" -> Just POST
  "PUT" -> Just PUT
  "PATCH" -> Just PATCH
  "DELETE" -> Just DELETE
  "OPTIONS" -> Just OPTIONS
  "HEAD" -> Just HEAD
  _ -> Nothing

-- | Render an 'HttpMethod' as 'Text'.
methodToText :: HttpMethod -> Text
methodToText m = case m of
  GET -> "GET"
  POST -> "POST"
  PUT -> "PUT"
  PATCH -> "PATCH"
  DELETE -> "DELETE"
  OPTIONS -> "OPTIONS"
  HEAD -> "HEAD"

-- | Render an 'HttpMethod' as ASCII 'BS.ByteString'.
methodToByteString :: HttpMethod -> BS.ByteString
methodToByteString = TE.encodeUtf8 . methodToText

-- | Normalized HTTP request passed through Ask middlewares and handlers.
data Request = Request
  { method :: !HttpMethod
  , rawMethod :: !BS.ByteString
  , path :: !Text
  , pathSegments :: ![Text]
  , headers :: ![(CI BS.ByteString, BS.ByteString)]
  , queryParams :: !(Map Text (Maybe Text))
  , routeParams :: !(Map Text Text)
  , body :: !BSL.ByteString
  }
  deriving stock (Eq, Show)

-- | Split a URL path into normalized non-empty segments.
splitPathSegments :: Text -> [Text]
splitPathSegments = filter (not . T.null) . T.splitOn "/"

-- | Construct a minimal 'Request' (useful for unit tests).
emptyRequest :: HttpMethod -> Text -> Request
emptyRequest m rawPath =
  let segs = splitPathSegments rawPath
      normalizedPath = "/" <> T.intercalate "/" segs
   in Request
        { method = m
        , rawMethod = methodToByteString m
        , path = normalizedPath
        , pathSegments = segs
        , headers = []
        , queryParams = Map.empty
        , routeParams = Map.empty
        , body = BSL.empty
        }

-- | Typeclass for parsing route/query parameters from 'Text'.
class FromParam a where
  parseParam :: Text -> Either Text a

instance FromParam Text where
  parseParam = Right

instance FromParam String where
  parseParam = Right . T.unpack

instance FromParam Int where
  parseParam raw = case readMaybe (T.unpack raw) of
    Just n -> Right n
    Nothing -> Left ("expected an integer, got: " <> raw)

instance FromParam Int64 where
  parseParam raw = case readMaybe (T.unpack raw) of
    Just n -> Right n
    Nothing -> Left ("expected an integer, got: " <> raw)

instance FromParam Integer where
  parseParam raw = case readMaybe (T.unpack raw) of
    Just n -> Right n
    Nothing -> Left ("expected an integer, got: " <> raw)

instance FromParam Bool where
  parseParam raw = case T.toLower (T.strip raw) of
    "true" -> Right True
    "1" -> Right True
    "false" -> Right False
    "0" -> Right False
    _ -> Left ("expected a boolean (true/false/1/0), got: " <> raw)

-- | Look up a raw route parameter captured by the router.
routeParam :: Text -> Request -> Maybe Text
routeParam name req = Map.lookup name req.routeParams

-- | Look up and parse a route parameter.
param :: FromParam a => Text -> Request -> Either Text a
param name req = case routeParam name req of
  Nothing -> Left ("missing route parameter: " <> name)
  Just raw -> parseParam raw

-- | Look up and parse a route parameter inside 'AskM', aborting with 400 on failure.
requireParam :: FromParam a => Text -> Request -> AskM env a
requireParam name req = case param name req of
  Left errMsg -> abortBadRequest errMsg
  Right val -> pure val

-- | Look up a query parameter; valueless flags like @?active@ return @Just ""@.
queryParam :: Text -> Request -> Maybe Text
queryParam name req = case Map.lookup name req.queryParams of
  Nothing -> Nothing
  Just Nothing -> Just ""
  Just (Just val) -> Just val

-- | Look up and parse an optional query parameter.
queryParamAs :: FromParam a => Text -> Request -> Either Text (Maybe a)
queryParamAs name req = case queryParam name req of
  Nothing -> Right Nothing
  Just raw -> Just <$> parseParam raw

-- | Parse and validate @?page=@ and @?per_page=@ query parameters with custom bounds.
pageRequestWith :: PaginationConfig -> Request -> AskM env PageRequest
pageRequestWith cfg req = do
  mPage <- case queryParamAs @Int "page" req of
    Left errMsg -> abortBadRequest ("Invalid 'page' parameter: " <> errMsg)
    Right val -> pure val
  mPerPage <- case queryParamAs @Int "per_page" req of
    Left errMsg -> abortBadRequest ("Invalid 'per_page' parameter: " <> errMsg)
    Right val -> pure val
  case mkPageRequest cfg mPage mPerPage of
    Left errMsg -> abortBadRequest errMsg
    Right pageReq -> pure pageReq

-- | Parse and validate @?page=@ and @?per_page=@ query parameters using 'defaultPaginationConfig'.
pageRequest :: Request -> AskM env PageRequest
pageRequest = pageRequestWith defaultPaginationConfig

-- | Look up a case-insensitive HTTP request header.
header :: CI BS.ByteString -> Request -> Maybe Text
header name req = TE.decodeUtf8Lenient <$> lookup name req.headers

-- | Decode the request body as JSON inside 'AskM', aborting with 400 if invalid.
jsonBody :: FromJSON a => Request -> AskM env a
jsonBody req = case Aeson.eitherDecode req.body of
  Left err -> abortBadRequest ("Invalid JSON body: " <> T.pack err)
  Right val -> pure val

-- | Decode the request body as JSON and validate it, aborting with HTTP 422
-- and all field errors on failure.
validatedJsonBody ::
  FromJSON raw =>
  (raw -> Validation ValidationErrors valid) ->
  Request ->
  AskM env valid
validatedJsonBody validator req = jsonBody req >>= validateOrAbort . validator

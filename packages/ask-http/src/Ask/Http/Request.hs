{-# LANGUAGE AllowAmbiguousTypes #-}

module Ask.Http.Request
  ( HttpMethod (..)
  , methodFromByteString
  , methodToText
  , methodToByteString
  , RequestAttributes
  , emptyAttributes
  , insertAttribute
  , BodyStream (..)
  , Request (..)
  , splitPathSegments
  , emptyRequest
  , withAttribute
  , attribute
  , requireAttribute
  , deleteAttribute
  , bearerToken
  , readBodyBounded
  , readBody
  , readBodyWithLimit
  , streamBody
  , streamBodyWithLimit
  , saveBodyToFile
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
  , HttpError (..)
  , PageRequest
  , PaginationConfig
  , abortBadRequest
  , abortUnauthorized
  , abortWith
  , defaultPaginationConfig
  , liftIO
  , mkHttpError
  , mkPageRequest
  , withRunInIO
  )
import Ask.Validation (Validation, ValidationErrors, validateOrAbort)
import Data.Aeson (FromJSON)
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Data.CaseInsensitive (CI)
import Data.CaseInsensitive qualified as CI
import Data.Dynamic (Dynamic, fromDynamic, toDyn)
import Data.IORef (IORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Typeable (TypeRep, Typeable, typeRep)
import System.IO (IOMode (WriteMode), withBinaryFile)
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

-- | Parse an HTTP method from raw bytes (fast-path for standard uppercase verbs).
methodFromByteString :: BS.ByteString -> Maybe HttpMethod
methodFromByteString raw = case raw of
  "GET" -> Just GET
  "POST" -> Just POST
  "PUT" -> Just PUT
  "PATCH" -> Just PATCH
  "DELETE" -> Just DELETE
  "OPTIONS" -> Just OPTIONS
  "HEAD" -> Just HEAD
  _ -> case CI.mk raw of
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

-- | Type-indexed per-request attribute vault (for auth users, request IDs, etc.).
newtype RequestAttributes = RequestAttributes (Map TypeRep Dynamic)

instance Show RequestAttributes where
  show (RequestAttributes m) = "RequestAttributes " ++ show (Map.keys m)

-- | Empty 'RequestAttributes' vault.
emptyAttributes :: RequestAttributes
emptyAttributes = RequestAttributes Map.empty

-- | Lazy/streaming WAI body reader paired with a default size limit and cache.
data BodyStream = BodyStream
  { nextChunk :: !(IO BS.ByteString)
  , maxBytes :: !Int
  , consumedRef :: !(IORef (Maybe BSL.ByteString))
  }

instance Show BodyStream where
  show s = "BodyStream {maxBytes = " ++ show s.maxBytes ++ "}"

-- | Normalized HTTP request passed through Ask middlewares and handlers.
data Request = Request
  { method :: !HttpMethod
  , rawMethod :: !BS.ByteString
  , path :: Text
  , pathSegments :: ![Text]
  , headers :: ![(CI BS.ByteString, BS.ByteString)]
  , queryParams :: Map Text (Maybe Text)
  , routeParams :: !(Map Text Text)
  , body :: !BSL.ByteString
  , bodySource :: !(Maybe BodyStream)
  , attributes :: !RequestAttributes
  }

instance Show Request where
  show req =
    "Request {method = "
      ++ show req.method
      ++ ", path = "
      ++ show req.path
      ++ ", headers = "
      ++ show req.headers
      ++ ", queryParams = "
      ++ show req.queryParams
      ++ ", routeParams = "
      ++ show req.routeParams
      ++ ", body = "
      ++ show req.body
      ++ ", bodySource = "
      ++ show req.bodySource
      ++ ", attributes = "
      ++ show req.attributes
      ++ "}"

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
        , bodySource = Nothing
        , attributes = emptyAttributes
        }

-- | Insert (or replace) a typed value in a 'RequestAttributes' vault.
insertAttribute :: forall a. Typeable a => a -> RequestAttributes -> RequestAttributes
insertAttribute val (RequestAttributes m) =
  RequestAttributes (Map.insert (typeRep (Proxy @a)) (toDyn val) m)

-- | Attach (or replace) a typed attribute on a 'Request'.
withAttribute :: forall a. Typeable a => a -> Request -> Request
withAttribute val req = req {attributes = insertAttribute val req.attributes}

-- | Look up a typed attribute stored on a 'Request'.
attribute :: forall a. Typeable a => Request -> Maybe a
attribute req =
  let RequestAttributes m = req.attributes
   in Map.lookup (typeRep (Proxy @a)) m >>= fromDynamic

-- | Look up a required typed attribute inside 'AskM', aborting with 401 if missing.
requireAttribute :: forall a env. Typeable a => Request -> AskM env a
requireAttribute req = case attribute @a req of
  Just val -> pure val
  Nothing ->
    abortUnauthorized
      ("Missing authenticated context: " <> T.pack (show (typeRep (Proxy @a))))

-- | Remove a typed attribute from a 'Request'.
deleteAttribute :: forall a. Typeable a => Request -> Request
deleteAttribute req =
  let RequestAttributes m = req.attributes
   in req {attributes = RequestAttributes (Map.delete (typeRep (Proxy @a)) m)}

-- | Extract a Bearer token from the @Authorization@ header, if present and non-empty.
bearerToken :: Request -> Maybe Text
bearerToken req = do
  rawAuth <- header "Authorization" req
  let stripped = T.strip rawAuth
  if T.toLower (T.take 7 stripped) == "bearer "
    then
      let tok = T.strip (T.drop 7 stripped)
       in if T.null tok then Nothing else Just tok
    else Nothing

payloadTooLargeError :: HttpError
payloadTooLargeError =
  mkHttpError
    413
    "PAYLOAD_TOO_LARGE"
    "Request body exceeds maximum allowed size"
    Nothing

-- | Read chunks from an 'IO BS.ByteString' source up to @limit@ bytes.
readBodyBounded :: Int -> IO BS.ByteString -> IO (Either HttpError BSL.ByteString)
readBodyBounded limit nextChunkFn = go 0 []
  where
    go total chunks = do
      chunk <- nextChunkFn
      if BS.null chunk
        then pure (Right (BSL.fromChunks (reverse chunks)))
        else
          let newTotal = total + BS.length chunk
           in if newTotal > limit
                then pure (Left payloadTooLargeError)
                else go newTotal (chunk : chunks)

-- | Materialize the request body lazily (buffering at most the configured limit),
-- caching the result so repeated calls in middlewares/handlers succeed.
readBody :: Request -> AskM env BSL.ByteString
readBody req = case req.bodySource of
  Nothing -> pure req.body
  Just stream -> readBodyWithLimit stream.maxBytes req

-- | Materialize the request body with an explicit per-route byte limit.
readBodyWithLimit :: Int -> Request -> AskM env BSL.ByteString
readBodyWithLimit limit req = case req.bodySource of
  Nothing ->
    if BSL.length req.body > fromIntegral limit
      then abortWith payloadTooLargeError
      else pure req.body
  Just stream -> do
    mCached <- liftIO (readIORef stream.consumedRef)
    case mCached of
      Just cached ->
        if BSL.length cached > fromIntegral limit
          then abortWith payloadTooLargeError
          else pure cached
      Nothing -> do
        res <- liftIO (readBodyBounded limit stream.nextChunk)
        case res of
          Left err -> abortWith err
          Right bs -> do
            liftIO (writeIORef stream.consumedRef (Just bs))
            pure bs

-- | Stream the request body in O(1) memory, enforcing the server's configured
-- 'maxBodyBytes' limit when backed by a lazy WAI stream.
streamBody :: Request -> (BS.ByteString -> IO ()) -> AskM env Int64
streamBody req sink = case req.bodySource of
  Nothing -> streamBodyWithLimit Nothing req sink
  Just stream -> streamBodyWithLimit (Just (fromIntegral stream.maxBytes)) req sink

-- | Stream the request body chunk-by-chunk in O(1) memory with an optional byte limit
-- ('Nothing' allows arbitrarily large uploads without buffering in RAM).
streamBodyWithLimit :: Maybe Int64 -> Request -> (BS.ByteString -> IO ()) -> AskM env Int64
streamBodyWithLimit mLimit req sink = case req.bodySource of
  Nothing -> streamPureChunks (BSL.toChunks req.body)
  Just stream -> do
    mCached <- liftIO (readIORef stream.consumedRef)
    case mCached of
      Just cached -> streamPureChunks (BSL.toChunks cached)
      Nothing -> do
        res <- liftIO (goStream 0 stream.nextChunk)
        case res of
          Left err -> abortWith err
          Right total -> pure total
  where
    exceeds total = case mLimit of
      Nothing -> False
      Just limit -> total > limit

    streamPureChunks chunks = do
      res <- liftIO (goList 0 chunks)
      case res of
        Left err -> abortWith err
        Right total -> pure total

    goList total [] = pure (Right total)
    goList total (c : cs)
      | BS.null c = goList total cs
      | otherwise =
          let nextTotal = total + fromIntegral (BS.length c)
           in if exceeds nextTotal
                then pure (Left payloadTooLargeError)
                else sink c >> goList nextTotal cs

    goStream total nextChunkFn = do
      chunk <- nextChunkFn
      if BS.null chunk
        then pure (Right total)
        else
          let nextTotal = total + fromIntegral (BS.length chunk)
           in if exceeds nextTotal
                then pure (Left payloadTooLargeError)
                else sink chunk >> goStream nextTotal nextChunkFn

-- | Stream the request body directly to a file in constant memory, returning bytes written.
saveBodyToFile :: Maybe Int64 -> FilePath -> Request -> AskM env Int64
saveBodyToFile mLimit destPath req =
  withRunInIO $ \runInIO ->
    withBinaryFile destPath WriteMode $ \h ->
      runInIO (streamBodyWithLimit mLimit req (BS.hPut h))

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
jsonBody req = do
  rawBody <- readBody req
  case Aeson.eitherDecode rawBody of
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

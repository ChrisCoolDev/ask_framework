module Ask.Http.Response
  ( ResponseStreamBody (..)
  , Response (..)
  , emptyResponse
  , noContentResponse
  , jsonResponse
  , textResponse
  , streamResponse
  , sseResponse
  , fileResponse
  , fileRangeResponse
  , json
  , ok
  , created
  , text
  , noContent
  , stream
  , sse
  , sendFile
  , withHeader
  , withStatus
  , withContentType
  ) where

import Ask.Core (AskM)
import Data.Aeson (ToJSON)
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as BSB
import Data.ByteString.Lazy qualified as BSL
import Data.CaseInsensitive (CI)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Network.Wai qualified as Wai

-- | Streaming, builder-backed, or zero-copy file response payload.
data ResponseStreamBody
  = StreamChunks !((BS.ByteString -> IO ()) -> IO () -> IO ())
  | StreamFile !FilePath !(Maybe Wai.FilePart)
  | StreamBuilder !BSB.Builder

instance Show ResponseStreamBody where
  show (StreamChunks _) = "StreamChunks <writer>"
  show (StreamFile path mPart) = "StreamFile " ++ show path ++ " " ++ show mPart
  show (StreamBuilder _) = "StreamBuilder <builder>"

instance Eq ResponseStreamBody where
  StreamFile p1 m1 == StreamFile p2 m2 =
    p1 == p2 && eqMaybeFilePart m1 m2
  StreamBuilder _ == StreamBuilder _ = True
  _ == _ = False

eqMaybeFilePart :: Maybe Wai.FilePart -> Maybe Wai.FilePart -> Bool
eqMaybeFilePart Nothing Nothing = True
eqMaybeFilePart (Just a) (Just b) =
  Wai.filePartOffset a == Wai.filePartOffset b
    && Wai.filePartByteCount a == Wai.filePartByteCount b
    && Wai.filePartFileSize a == Wai.filePartFileSize b
eqMaybeFilePart _ _ = False

-- | HTTP response produced by Ask handlers and middlewares.
data Response = Response
  { status :: !Int
  , headers :: ![(CI BS.ByteString, BS.ByteString)]
  , body :: BSL.ByteString
  , streamBody :: !(Maybe ResponseStreamBody)
  }
  deriving stock (Eq, Show)

-- | Build an empty response with the given HTTP status code.
emptyResponse :: Int -> Response
emptyResponse code =
  Response
    { status = code
    , headers = []
    , body = BSL.empty
    , streamBody = Nothing
    }

-- | Build a 204 No Content response.
noContentResponse :: Response
noContentResponse = emptyResponse 204

-- | Build a JSON response with @Content-Type: application/json; charset=utf-8@.
jsonResponse :: ToJSON a => Int -> a -> Response
jsonResponse code payload =
  let enc = Aeson.fromEncoding (Aeson.toEncoding payload)
   in Response
        { status = code
        , headers = [("Content-Type", "application/json; charset=utf-8")]
        , body = BSB.toLazyByteString enc
        , streamBody = Just (StreamBuilder enc)
        }

-- | Build a plain text response with @Content-Type: text/plain; charset=utf-8@.
textResponse :: Int -> Text -> Response
textResponse code content =
  let b = TE.encodeUtf8Builder content
   in Response
        { status = code
        , headers = [("Content-Type", "text/plain; charset=utf-8")]
        , body = BSB.toLazyByteString b
        , streamBody = Just (StreamBuilder b)
        }

-- | Build a chunked streaming response backed by WAI @responseStream@.
streamResponse ::
  Int ->
  BS.ByteString ->
  ((BS.ByteString -> IO ()) -> IO () -> IO ()) ->
  Response
streamResponse code contentType writer =
  Response
    { status = code
    , headers = [("Content-Type", contentType)]
    , body = BSL.empty
    , streamBody = Just (StreamChunks writer)
    }

-- | Build a Server-Sent Events (SSE) streaming response.
sseResponse :: ((Text -> IO ()) -> IO () -> IO ()) -> Response
sseResponse writer =
  Response
    { status = 200
    , headers =
        [ ("Content-Type", "text/event-stream; charset=utf-8")
        , ("Cache-Control", "no-cache")
        , ("Connection", "keep-alive")
        ]
    , body = BSL.empty
    , streamBody =
        Just
          ( StreamChunks $ \writeChunk flush ->
              writer (\txt -> writeChunk (TE.encodeUtf8 txt) >> flush) flush
          )
    }

-- | Build a zero-copy file response backed by WAI @responseFile@.
fileResponse :: Int -> BS.ByteString -> FilePath -> Response
fileResponse code contentType path =
  Response
    { status = code
    , headers = [("Content-Type", contentType)]
    , body = BSL.empty
    , streamBody = Just (StreamFile path Nothing)
    }

-- | Build a partial/ranged file response backed by WAI @responseFile@.
fileRangeResponse :: Int -> BS.ByteString -> FilePath -> Wai.FilePart -> Response
fileRangeResponse code contentType path part =
  Response
    { status = code
    , headers = [("Content-Type", contentType)]
    , body = BSL.empty
    , streamBody = Just (StreamFile path (Just part))
    }

-- | Return a JSON response inside 'AskM'.
json :: ToJSON a => Int -> a -> AskM env Response
json code payload = pure (jsonResponse code payload)

-- | Return a 200 OK JSON response inside 'AskM'.
ok :: ToJSON a => a -> AskM env Response
ok = json 200

-- | Return a 201 Created JSON response inside 'AskM'.
created :: ToJSON a => a -> AskM env Response
created = json 201

-- | Return a plain text response inside 'AskM'.
text :: Int -> Text -> AskM env Response
text code content = pure (textResponse code content)

-- | Return a 204 No Content response inside 'AskM'.
noContent :: AskM env Response
noContent = pure noContentResponse

-- | Return a chunked streaming response inside 'AskM'.
stream ::
  Int ->
  BS.ByteString ->
  ((BS.ByteString -> IO ()) -> IO () -> IO ()) ->
  AskM env Response
stream code contentType writer = pure (streamResponse code contentType writer)

-- | Return an SSE streaming response inside 'AskM'.
sse :: ((Text -> IO ()) -> IO () -> IO ()) -> AskM env Response
sse writer = pure (sseResponse writer)

-- | Return a 200 OK file response inside 'AskM'.
sendFile :: BS.ByteString -> FilePath -> AskM env Response
sendFile contentType path = pure (fileResponse 200 contentType path)

-- | Set or replace a case-insensitive header on a 'Response'.
withHeader :: CI BS.ByteString -> BS.ByteString -> Response -> Response
withHeader name val res =
  let filtered = filter (\(k, _) -> k /= name) res.headers
   in res {headers = (name, val) : filtered}

-- | Update the HTTP status code on a 'Response'.
withStatus :: Int -> Response -> Response
withStatus code res = res {status = code}

-- | Set or replace the @Content-Type@ header on a 'Response'.
withContentType :: BS.ByteString -> Response -> Response
withContentType = withHeader "Content-Type"

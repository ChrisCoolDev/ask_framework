module Ask.Http.Response
  ( Response (..)
  , emptyResponse
  , noContentResponse
  , jsonResponse
  , textResponse
  , json
  , ok
  , created
  , text
  , noContent
  , withHeader
  , withStatus
  , withContentType
  ) where

import Ask.Core (AskM)
import Data.Aeson (ToJSON)
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Data.CaseInsensitive (CI)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE

-- | HTTP response produced by Ask handlers and middlewares.
data Response = Response
  { status :: !Int
  , headers :: ![(CI BS.ByteString, BS.ByteString)]
  , body :: !BSL.ByteString
  }
  deriving stock (Eq, Show)

-- | Build an empty response with the given HTTP status code.
emptyResponse :: Int -> Response
emptyResponse code =
  Response
    { status = code
    , headers = []
    , body = BSL.empty
    }

-- | Build a 204 No Content response.
noContentResponse :: Response
noContentResponse = emptyResponse 204

-- | Build a JSON response with @Content-Type: application/json; charset=utf-8@.
jsonResponse :: ToJSON a => Int -> a -> Response
jsonResponse code payload =
  Response
    { status = code
    , headers = [("Content-Type", "application/json; charset=utf-8")]
    , body = Aeson.encode payload
    }

-- | Build a plain text response with @Content-Type: text/plain; charset=utf-8@.
textResponse :: Int -> Text -> Response
textResponse code content =
  Response
    { status = code
    , headers = [("Content-Type", "text/plain; charset=utf-8")]
    , body = BSL.fromStrict (TE.encodeUtf8 content)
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

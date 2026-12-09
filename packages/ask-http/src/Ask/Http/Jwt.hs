module Ask.Http.Jwt
  ( JwtConfig (..)
  , defaultJwtConfig
  , JwtClaims (..)
  , signJwtHs256
  , verifyJwtHs256
  , jwtAuthMiddleware
  ) where

import Ask.Core (liftIO)
import Ask.Http.Middleware (Middleware, bearerAuthMiddleware)
import Control.Monad ((<=<))
import Crypto.Hash (SHA256)
import Crypto.MAC.HMAC (HMAC, hmac)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), object, withObject, (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Base64.URL qualified as B64Url
import Data.ByteString.Lazy qualified as BSL
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)

-- | Configuration for HS256 JWT verification.
data JwtConfig = JwtConfig
  { secret :: !BS.ByteString
  , issuer :: !(Maybe Text)
  , leewaySeconds :: !Int
  }
  deriving stock (Eq, Show)

-- | Default HS256 JWT configuration with 30 seconds of clock skew leeway.
defaultJwtConfig :: BS.ByteString -> JwtConfig
defaultJwtConfig jwtSecret =
  JwtConfig
    { secret = jwtSecret
    , issuer = Nothing
    , leewaySeconds = 30
    }

-- | Standard + custom JWT claims payload.
data JwtClaims = JwtClaims
  { subject :: !Text
  , issuedAt :: !Int64
  , expiresAt :: !Int64
  , issuer :: !(Maybe Text)
  , custom :: !(Map Text Value)
  }
  deriving stock (Eq, Show)

instance ToJSON JwtClaims where
  toJSON claims =
    let customPairs =
          [ Key.fromText k .= v
          | (k, v) <- Map.toList claims.custom
          , k `notElem` ["sub", "iat", "exp", "iss"]
          ]
        stdPairs =
          [ "sub" .= claims.subject
          , "iat" .= claims.issuedAt
          , "exp" .= claims.expiresAt
          ]
            <> maybe [] (\iss -> ["iss" .= iss]) claims.issuer
     in object (customPairs <> stdPairs)

instance FromJSON JwtClaims where
  parseJSON = withObject "JwtClaims" $ \o -> do
    sub <- o .: "sub"
    iat <- o .: "iat"
    expAt <- o .: "exp"
    iss <- o .:? "iss"
    let extra =
          Map.fromList
            [ (Key.toText k, v)
            | (k, v) <- KM.toList o
            , Key.toText k `notElem` ["sub", "iat", "exp", "iss"]
            ]
    pure
      JwtClaims
        { subject = sub
        , issuedAt = iat
        , expiresAt = expAt
        , issuer = iss
        , custom = extra
        }

-- | Sign a 'JwtClaims' payload using HMAC-SHA256 (HS256) and base64url without padding.
signJwtHs256 :: BS.ByteString -> JwtClaims -> Text
signJwtHs256 jwtSecret claims =
  let headerBytes = BSL.toStrict (Aeson.encode (object ["alg" .= ("HS256" :: Text), "typ" .= ("JWT" :: Text)]))
      payloadBytes = BSL.toStrict (Aeson.encode claims)
      signingInput = B64Url.encodeUnpadded headerBytes <> "." <> B64Url.encodeUnpadded payloadBytes
      mac = hmac jwtSecret signingInput :: HMAC SHA256
      sig = B64Url.encodeUnpadded (BA.convert mac :: BS.ByteString)
   in TE.decodeUtf8 (signingInput <> "." <> sig)

newtype JwtHeader = JwtHeader {alg :: Text}

instance FromJSON JwtHeader where
  parseJSON = withObject "JwtHeader" $ \o -> JwtHeader <$> o .: "alg"

decodeB64Text :: Text -> Either Text BS.ByteString
decodeB64Text txt = case B64Url.decodeUnpadded (TE.encodeUtf8 txt) of
  Left err -> Left ("Invalid base64url segment: " <> T.pack err)
  Right bs -> Right bs

decodeJsonBs :: FromJSON a => BS.ByteString -> Either Text a
decodeJsonBs bs = case Aeson.eitherDecodeStrict' bs of
  Left err -> Left ("Invalid JWT JSON: " <> T.pack err)
  Right v -> Right v

-- | Verify an HS256 JWT token at the given timestamp using constant-time MAC comparison.
verifyJwtHs256 :: JwtConfig -> UTCTime -> Text -> Either Text JwtClaims
verifyJwtHs256 cfg now token = case T.splitOn "." (T.strip token) of
  [hdrTxt, payTxt, sigTxt] -> do
    hdrBytes <- decodeB64Text hdrTxt
    hdr <- decodeJsonBs @JwtHeader hdrBytes
    if hdr.alg /= "HS256"
      then Left ("Unsupported JWT algorithm: " <> hdr.alg)
      else pure ()
    sigBytes <- decodeB64Text sigTxt
    let signingInput = TE.encodeUtf8 (hdrTxt <> "." <> payTxt)
        expectedSig = BA.convert (hmac cfg.secret signingInput :: HMAC SHA256) :: BS.ByteString
    if BA.constEq sigBytes expectedSig
      then pure ()
      else Left "Invalid JWT signature"
    claims <- (decodeJsonBs <=< decodeB64Text) payTxt
    let nowSec = floor (utcTimeToPOSIXSeconds now) :: Int64
        maxAllowedNow = claims.expiresAt + fromIntegral (max 0 cfg.leewaySeconds)
    if nowSec > maxAllowedNow
      then Left "JWT token has expired"
      else pure ()
    case cfg.issuer of
      Nothing -> pure ()
      Just expectedIss ->
        if claims.issuer == Just expectedIss
          then pure ()
          else Left "Invalid JWT issuer"
    pure claims
  _ -> Left "Malformed JWT token"

-- | Authenticate @Authorization: Bearer <jwt>@ requests via 'verifyJwtHs256'
-- and attach the decoded 'JwtClaims' to 'Request' attributes.
jwtAuthMiddleware :: JwtConfig -> Middleware env
jwtAuthMiddleware cfg =
  bearerAuthMiddleware $ \tok -> do
    now <- liftIO getCurrentTime
    pure $ case verifyJwtHs256 cfg now tok of
      Left _ -> Nothing
      Right claims -> Just claims

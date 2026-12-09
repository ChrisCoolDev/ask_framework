module Ask.Http.JwtSpec (spec) where

import Ask.Core (HttpError (..), runAskM, tryHttpError)
import Ask.Http.Jwt
import Ask.Http.Request (HttpMethod (..), emptyRequest, requireAttribute)
import Ask.Http.Request qualified as Req
import Ask.Http.Response (Response (..), text)
import Data.Aeson (Value (..))
import Data.Map.Strict qualified as Map
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime, addUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Ask.Http.Jwt" $ do
  it "signs and verifies HS256 JWTs with custom claims, issuer, and expiration leeway" $ do
    let secret = "super-secret-hs256-key-32-bytes!!"
        issued = posixSecondsToUTCTime 1_700_000_000
        claims =
          JwtClaims
            { subject = "user-42"
            , issuedAt = 1_700_000_000
            , expiresAt = 1_700_003_600
            , issuer = Just "ask-auth"
            , custom = Map.fromList [("role", String "admin")]
            }
        token = signJwtHs256 secret claims
        cfg = JwtConfig {secret = secret, issuer = Just "ask-auth", leewaySeconds = 10}

    verifyJwtHs256 cfg issued token `shouldBe` Right claims

    -- Tampered token fails signature check
    verifyJwtHs256 cfg issued (token <> "x") `shouldBe` Left "Invalid JWT signature"

    -- Wrong secret fails
    verifyJwtHs256 (defaultJwtConfig "wrong-secret") issued token `shouldBe` Left "Invalid JWT signature"

    -- Wrong issuer fails
    verifyJwtHs256 (JwtConfig {secret = secret, issuer = Just "other-iss", leewaySeconds = 10}) issued token
      `shouldBe` Left "Invalid JWT issuer"

    -- Expired beyond leeway fails, within leeway succeeds
    let withinLeeway = posixSecondsToUTCTime 1_700_003_605
        pastLeeway = posixSecondsToUTCTime 1_700_003_611
    verifyJwtHs256 cfg withinLeeway token `shouldBe` Right claims
    verifyJwtHs256 cfg pastLeeway token `shouldBe` Left "JWT token has expired"

  it "authenticates Bearer JWT via jwtAuthMiddleware and attaches JwtClaims" $ do
    now <- getCurrentTime
    let nowSec = floor (utcTimeToPOSIXSeconds (now :: UTCTime))
        futureSec = floor (utcTimeToPOSIXSeconds (addUTCTime 3600 now))
        secret = "middleware-test-secret"
        claims =
          JwtClaims
            { subject = "alice"
            , issuedAt = nowSec
            , expiresAt = futureSec
            , issuer = Nothing
            , custom = Map.empty
            }
        token = signJwtHs256 secret claims
        mw = jwtAuthMiddleware (defaultJwtConfig secret) (\req -> requireAttribute @JwtClaims req >>= \c -> text 200 c.subject)

    resOk <- runAskM () (mw ((emptyRequest GET "/me") {Req.headers = [("Authorization", "Bearer " <> TE.encodeUtf8 token)]}))
    resOk.status `shouldBe` 200
    resOk.body `shouldBe` "alice"

    resBad <- runAskM () (tryHttpError (mw ((emptyRequest GET "/me") {Req.headers = [("Authorization", "Bearer bad.tok.en")]})))
    either (.status) (const 0) resBad `shouldBe` 401

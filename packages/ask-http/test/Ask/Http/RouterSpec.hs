module Ask.Http.RouterSpec (spec) where

import Ask.Core (runAskM)
import Ask.Http.Middleware (Middleware)
import Ask.Http.Request (HttpMethod (..), Request (..), emptyRequest, routeParam, splitPathSegments)
import Ask.Http.Response (Response (..), emptyResponse, text, withHeader)
import Ask.Http.Router
import Data.ByteString.Lazy qualified as BSL
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Test.Hspec (Spec, describe, it, shouldBe)

runMatched :: Router () -> HttpMethod -> Text -> IO (Either String (Map.Map Text Text, Text, Response))
runMatched router m pathStr = do
  let req = emptyRequest m pathStr
  case matchRoute router m (splitPathSegments pathStr) of
    RouteNotFound -> pure (Left "404")
    MethodNotAllowed allowed -> pure (Left ("405:" <> show allowed))
    RouteFound params handler -> do
      res <- runAskM () (handler (req {routeParams = params}))
      pure (Right (params, TE.decodeUtf8Lenient (BSL.toStrict res.body), res))

tagMiddleware :: Text -> Middleware ()
tagMiddleware tag next req = do
  res <- next req
  let existing = maybe "" (\v -> TE.decodeUtf8Lenient v <> ",") (lookup "X-Trace" res.headers)
  pure (withHeader "X-Trace" (TE.encodeUtf8 (existing <> tag)) res)

spec :: Spec
spec = describe "Ask.Http.Router" $ do
  it "matches static, parameterized, and wildcard routes with precedence and backtracking" $ do
    let router = buildRouter $ do
          get "/" (\_ -> text 200 "home")
          get "/users/me/settings" (\_ -> text 200 "me-settings")
          get "/users/:userId/posts/:postId" $ \req -> do
            let uid = maybe "" id (routeParam "userId" req)
                pid = maybe "" id (routeParam "postId" req)
            text 200 (uid <> ":" <> pid)
          get "/files/*filepath" $ \req -> do
            let fp = maybe "" id (routeParam "filepath" req)
            text 200 ("file:" <> fp)

    rHome <- runMatched router GET "/"
    fmap (\(p, b, _) -> (p, b)) rHome `shouldBe` Right (Map.empty, "home")

    -- Trailing slash normalization
    rSettings <- runMatched router GET "/users/me/settings/"
    fmap (\(p, b, _) -> (p, b)) rSettings `shouldBe` Right (Map.empty, "me-settings")

    -- Backtracking: `/users/me/posts/99` starts with static `"me"` prefix for `/users/me/settings`
    -- but must backtrack to `/users/:userId/posts/:postId`
    rBacktrack <- runMatched router GET "/users/me/posts/99"
    fmap (\(p, b, _) -> (p, b)) rBacktrack
      `shouldBe` Right (Map.fromList [("userId", "me"), ("postId", "99")], "me:99")

    -- Wildcard capture
    rFile <- runMatched router GET "/files/assets/css/app.css"
    fmap (\(p, b, _) -> (p, b)) rFile
      `shouldBe` Right (Map.fromList [("filepath", "assets/css/app.css")], "file:assets/css/app.css")

  it "distinguishes RouteNotFound (404) from MethodNotAllowed (405)" $ do
    let router = buildRouter $ do
          get "/todos" (\_ -> text 200 "list")
          post "/todos" (\_ -> text 201 "created")

    r404 <- runMatched router GET "/unknown"
    r404 `shouldBe` Left "404"

    r405 <- runMatched router DELETE "/todos"
    r405 `shouldBe` Left "405:[GET,POST]"

  it "scopes group prefixes and middlewares without leaking outside the group" $ do
    let router = buildRouter $ do
          get "/health" (\_ -> text 200 "ok")
          group "/api/v1" $ do
            useMiddleware (tagMiddleware "api")
            get "/ping" (\_ -> text 200 "pong")
            withMiddlewares [tagMiddleware "admin"] $ do
              get "/secret" (\_ -> text 200 "secret")
            get "/public" (\_ -> text 200 "public")
          get "/after" (\_ -> text 200 "after")

    Right (_, _, resHealth) <- runMatched router GET "/health"
    lookup "X-Trace" resHealth.headers `shouldBe` Nothing

    Right (_, _, resPing) <- runMatched router GET "/api/v1/ping"
    lookup "X-Trace" resPing.headers `shouldBe` Just "api"

    Right (_, _, resSecret) <- runMatched router GET "/api/v1/secret"
    lookup "X-Trace" resSecret.headers `shouldBe` Just "admin,api"

    Right (_, _, resPublic) <- runMatched router GET "/api/v1/public"
    lookup "X-Trace" resPublic.headers `shouldBe` Just "api"

    Right (_, _, resAfter) <- runMatched router GET "/after"
    lookup "X-Trace" resAfter.headers `shouldBe` Nothing

    listRoutes router
      `shouldBe` [ RouteInfo GET "/after"
                 , RouteInfo GET "/api/v1/ping"
                 , RouteInfo GET "/api/v1/public"
                 , RouteInfo GET "/api/v1/secret"
                 , RouteInfo GET "/health"
                 ]

  it "registers RESTful routes with apiResource and skips Nothing handlers" $ do
    let fullCtrl =
          emptyResource
            { index = Just (\_ -> text 200 "index")
            , store = Just (\_ -> text 201 "store")
            , show = Just (\_ -> text 200 "show")
            , update = Just (\_ -> text 200 "update")
            , destroy = Just (\_ -> text 204 "")
            }
        readOnlyCtrl =
          emptyResource
            { index = Just (\_ -> text 200 "ro-index")
            }
        router = buildRouter $ do
          apiResource "/books" fullCtrl
          apiResource "/authors" readOnlyCtrl

    listRoutes router
      `shouldBe` [ RouteInfo GET "/authors"
                 , RouteInfo GET "/books"
                 , RouteInfo GET "/books/:id"
                 , RouteInfo POST "/books"
                 , RouteInfo PUT "/books/:id"
                 , RouteInfo PATCH "/books/:id"
                 , RouteInfo DELETE "/books/:id"
                 ]

  it "preserves distinct param names at shared depth and supports HEAD fallback/explicit head_" $ do
    let router = buildRouter $ do
          get "/users/:userId/posts" $ \req -> do
            uid <- maybe (pure "missing") pure (routeParam "userId" req)
            res <- text 200 ("posts:" <> uid)
            pure (withHeader "X-Handler" "posts" res)
          get "/users/:id/profile" $ \req -> do
            pid <- maybe (pure "missing") pure (routeParam "id" req)
            text 200 ("profile:" <> pid)
          head_ "/ping" (\_ -> pure (withHeader "X-Ping" "1" (emptyResponse 200)))

    rPosts <- runMatched router GET "/users/42/posts"
    fmap (\(p, b, _) -> (p, b)) rPosts `shouldBe` Right (Map.fromList [("userId", "42")], "posts:42")

    rProfile <- runMatched router GET "/users/99/profile"
    fmap (\(p, b, _) -> (p, b)) rProfile `shouldBe` Right (Map.fromList [("id", "99")], "profile:99")

    rHeadFallback <- runMatched router HEAD "/users/42/posts"
    case rHeadFallback of
      Right (p, b, res) -> do
        p `shouldBe` Map.fromList [("userId", "42")]
        b `shouldBe` ""
        lookup "X-Handler" res.headers `shouldBe` Just "posts"
      Left err -> fail ("expected HEAD fallback to match GET route, got: " <> err)

    rExplicitHead <- runMatched router HEAD "/ping"
    case rExplicitHead of
      Right (_, b, res) -> do
        b `shouldBe` ""
        lookup "X-Ping" res.headers `shouldBe` Just "1"
      Left err -> fail ("expected explicit head_ route to match, got: " <> err)

    listRoutes router
      `shouldBe` [ RouteInfo GET "/users/:id/profile"
                 , RouteInfo GET "/users/:userId/posts"
                 , RouteInfo HEAD "/ping"
                 ]

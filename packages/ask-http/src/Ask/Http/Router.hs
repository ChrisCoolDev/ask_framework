module Ask.Http.Router
  ( Router
  , RouteMatch (..)
  , RouteInfo (..)
  , RouteBuilder
  , ResourceController (..)
  , emptyResource
  , apiResource
  , AppHandler
  , AppMiddleware
  , AppRouter
  , AppRoutes
  , AppResource
  , emptyRouter
  , buildRouter
  , route
  , get
  , post
  , put
  , patch
  , delete
  , options
  , head_
  , group
  , useMiddleware
  , withMiddlewares
  , matchRoute
  , listRoutes
  ) where

import Ask.Core (Container)
import Ask.Http.Middleware (Handler, Middleware, applyMiddlewares)
import Ask.Http.Request (HttpMethod (..), splitPathSegments)
import Ask.Http.Response (Response (..))
import Data.ByteString.Lazy qualified as BSL
import Data.List (nub, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T

data RouteLeaf env = RouteLeaf
  { paramNames :: ![Text]
  , routePath :: !Text
  , handler :: !(Handler env)
  }

data RouteNode env = RouteNode
  { handlers :: !(Map HttpMethod (RouteLeaf env))
  , staticChildren :: !(Map Text (RouteNode env))
  , paramChild :: !(Maybe (RouteNode env))
  , wildcardChild :: !(Maybe (RouteNode env))
  }

emptyNode :: RouteNode env
emptyNode =
  RouteNode
    { handlers = Map.empty
    , staticChildren = Map.empty
    , paramChild = Nothing
    , wildcardChild = Nothing
    }

-- | Segment Trie / Radix router mapping HTTP methods and URL segments to handlers.
newtype Router env = Router
  { root :: RouteNode env
  }

-- | Empty 'Router' containing no routes.
emptyRouter :: Router env
emptyRouter = Router emptyNode

-- | Result of matching an incoming request against a 'Router'.
data RouteMatch env
  = RouteFound !(Map Text Text) !(Handler env)
  | MethodNotAllowed ![HttpMethod]
  | RouteNotFound

-- | Summary entry returned by 'listRoutes'.
data RouteInfo = RouteInfo
  { method :: !HttpMethod
  , path :: !Text
  }
  deriving stock (Eq, Ord, Show)

data RouteSpec env = RouteSpec
  { method :: !HttpMethod
  , segments :: ![Text]
  , handler :: !(Handler env)
  }

data BuilderState env = BuilderState
  { prefix :: ![Text]
  , middlewares :: ![Middleware env]
  , routes :: ![RouteSpec env]
  }

-- | Declarative Laravel-style DSL for constructing a 'Router'.
newtype RouteBuilder env a
  = RouteBuilder (BuilderState env -> (a, BuilderState env))

instance Functor (RouteBuilder env) where
  fmap f (RouteBuilder g) = RouteBuilder $ \st ->
    let (a, st') = g st
     in (f a, st')

instance Applicative (RouteBuilder env) where
  pure a = RouteBuilder $ \st -> (a, st)
  RouteBuilder ff <*> RouteBuilder fa = RouteBuilder $ \st ->
    let (f, st1) = ff st
        (a, st2) = fa st1
     in (f a, st2)

instance Monad (RouteBuilder env) where
  RouteBuilder fa >>= k = RouteBuilder $ \st ->
    let (a, st1) = fa st
        RouteBuilder fb = k a
     in fb st1

getState :: RouteBuilder env (BuilderState env)
getState = RouteBuilder $ \st -> (st, st)

putState :: BuilderState env -> RouteBuilder env ()
putState st = RouteBuilder $ \_ -> ((), st)

-- | Compile a 'RouteBuilder' definition into an immutable 'Router'.
buildRouter :: RouteBuilder env () -> Router env
buildRouter (RouteBuilder runB) =
  let initState =
        BuilderState
          { prefix = []
          , middlewares = []
          , routes = []
          }
      (_, finalState) = runB initState
      orderedRoutes = reverse finalState.routes
   in Router (foldl' insertSpec emptyNode orderedRoutes)

insertSpec :: RouteNode env -> RouteSpec env -> RouteNode env
insertSpec node spec =
  let routePath = "/" <> T.intercalate "/" spec.segments
   in insertSegs node spec.segments [] routePath spec.method spec.handler

insertSegs ::
  RouteNode env ->
  [Text] ->
  [Text] ->
  Text ->
  HttpMethod ->
  Handler env ->
  RouteNode env
insertSegs node [] revParamNames rPath m h =
  let leaf =
        RouteLeaf
          { paramNames = reverse revParamNames
          , routePath = rPath
          , handler = h
          }
   in node {handlers = Map.insert m leaf node.handlers}
insertSegs node (seg : rest) revParamNames rPath m h = case T.uncons seg of
  Just (':', paramName) ->
    let existing = fromMaybe emptyNode node.paramChild
        updated = insertSegs existing rest (paramName : revParamNames) rPath m h
     in node {paramChild = Just updated}
  Just ('*', wildcardName) ->
    let existing = fromMaybe emptyNode node.wildcardChild
        updated = insertSegs existing [] (wildcardName : revParamNames) rPath m h
     in node {wildcardChild = Just updated}
  _ ->
    let existing = Map.findWithDefault emptyNode seg node.staticChildren
        updated = insertSegs existing rest revParamNames rPath m h
     in node {staticChildren = Map.insert seg updated node.staticChildren}

-- | Register a route for an arbitrary 'HttpMethod'.
route :: HttpMethod -> Text -> Handler env -> RouteBuilder env ()
route m pathPattern handler = do
  st <- getState
  let segs = st.prefix <> splitPathSegments pathPattern
      wrapped = applyMiddlewares st.middlewares handler
      spec = RouteSpec {method = m, segments = segs, handler = wrapped}
  putState st {routes = spec : st.routes}

get, post, put, patch, delete, options, head_ :: Text -> Handler env -> RouteBuilder env ()
get = route GET
post = route POST
put = route PUT
patch = route PATCH
delete = route DELETE
options = route OPTIONS
head_ = route HEAD

-- | Group nested routes under a shared URL prefix, restoring prefix and
-- middleware scope when exiting the block.
group :: Text -> RouteBuilder env () -> RouteBuilder env ()
group prefixPath inner = do
  saved <- getState
  putState saved {prefix = saved.prefix <> splitPathSegments prefixPath}
  inner
  afterInner <- getState
  putState
    afterInner
      { prefix = saved.prefix
      , middlewares = saved.middlewares
      }

-- | Append a middleware to the current route group scope.
useMiddleware :: Middleware env -> RouteBuilder env ()
useMiddleware mw = do
  st <- getState
  putState st {middlewares = st.middlewares <> [mw]}

-- | Apply a list of middlewares to all routes registered inside the block.
withMiddlewares :: [Middleware env] -> RouteBuilder env () -> RouteBuilder env ()
withMiddlewares mws inner = do
  saved <- getState
  putState saved {middlewares = saved.middlewares <> mws}
  inner
  afterInner <- getState
  putState afterInner {middlewares = saved.middlewares}

-- | Laravel-style RESTful resource controller handlers.
data ResourceController env = ResourceController
  { index :: !(Maybe (Handler env))
  , store :: !(Maybe (Handler env))
  , show :: !(Maybe (Handler env))
  , update :: !(Maybe (Handler env))
  , destroy :: !(Maybe (Handler env))
  }

-- | Empty 'ResourceController' with all actions disabled.
emptyResource :: ResourceController env
emptyResource =
  ResourceController
    { index = Nothing
    , store = Nothing
    , show = Nothing
    , update = Nothing
    , destroy = Nothing
    }

-- | Register standard RESTful API routes under @prefixPath@ for every defined handler.
apiResource :: Text -> ResourceController env -> RouteBuilder env ()
apiResource prefixPath ctrl = group prefixPath $ do
  mapM_ (get "/") ctrl.index
  mapM_ (post "/") ctrl.store
  mapM_ (get "/:id") ctrl.show
  mapM_ (\h -> put "/:id" h >> patch "/:id" h) ctrl.update
  mapM_ (delete "/:id") ctrl.destroy

-- | Handler running against Ask's built-in 'Container'.
type AppHandler = Handler Container

-- | Middleware running against Ask's built-in 'Container'.
type AppMiddleware = Middleware Container

-- | Compiled router bound to Ask's built-in 'Container'.
type AppRouter = Router Container

-- | Route builder DSL bound to Ask's built-in 'Container'.
type AppRoutes = RouteBuilder Container ()

-- | RESTful resource controller bound to Ask's built-in 'Container'.
type AppResource = ResourceController Container

combineMatch :: RouteMatch env -> RouteMatch env -> RouteMatch env
combineMatch primary fallback = case primary of
  RouteFound _ _ -> primary
  MethodNotAllowed ms1 -> case fallback of
    RouteFound _ _ -> fallback
    MethodNotAllowed ms2 -> MethodNotAllowed (nub (ms1 <> ms2))
    RouteNotFound -> MethodNotAllowed ms1
  RouteNotFound -> fallback

-- | Match an HTTP method and normalized path segments against the 'Router'.
--
-- Precedence at each level: static segment > @:param@ > @*wildcard@,
-- with backtracking when a static prefix does not match deeper segments.
-- Requests using @HEAD@ automatically fall back to @GET@ handlers (stripping
-- the response body) when no explicit @HEAD@ route is registered.
matchRoute :: Router env -> HttpMethod -> [Text] -> RouteMatch env
matchRoute router m segs = matchNode router.root m segs []

buildLeafParams :: RouteLeaf env -> [Text] -> Map Text Text
buildLeafParams leaf revCaptured =
  if null leaf.paramNames
    then Map.empty
    else Map.fromList (zip leaf.paramNames (reverse revCaptured))

matchNode :: RouteNode env -> HttpMethod -> [Text] -> [Text] -> RouteMatch env
matchNode node m [] revCaptured = case Map.lookup m node.handlers of
  Just leaf -> RouteFound (buildLeafParams leaf revCaptured) leaf.handler
  Nothing
    | m == HEAD, Just getLeaf <- Map.lookup GET node.handlers ->
        let headHandler req = (\res -> res {body = BSL.empty, streamBody = Nothing}) <$> getLeaf.handler req
         in RouteFound (buildLeafParams getLeaf revCaptured) headHandler
    | Map.null node.handlers -> RouteNotFound
    | otherwise -> MethodNotAllowed (Map.keys node.handlers)
matchNode node m (seg : rest) revCaptured =
  let staticResult = case Map.lookup seg node.staticChildren of
        Nothing -> RouteNotFound
        Just child -> matchNode child m rest revCaptured
      paramResult = case node.paramChild of
        Nothing -> RouteNotFound
        Just child -> matchNode child m rest (seg : revCaptured)
      wildcardResult = case node.wildcardChild of
        Nothing -> RouteNotFound
        Just child ->
          let captured = T.intercalate "/" (seg : rest)
           in matchNode child m [] (captured : revCaptured)
   in combineMatch staticResult (combineMatch paramResult wildcardResult)

-- | List all registered routes in sorted order.
listRoutes :: Router env -> [RouteInfo]
listRoutes router = sort (collectNode router.root)

collectNode :: RouteNode env -> [RouteInfo]
collectNode node =
  let here =
        [ RouteInfo {method = m, path = leaf.routePath}
        | (m, leaf) <- Map.toList node.handlers
        ]
      fromStatic = concatMap collectNode (Map.elems node.staticChildren)
      fromParam = maybe [] collectNode node.paramChild
      fromWildcard = maybe [] collectNode node.wildcardChild
   in here <> fromStatic <> fromParam <> fromWildcard

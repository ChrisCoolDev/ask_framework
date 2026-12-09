{-# LANGUAGE AllowAmbiguousTypes #-}

module Ask.Application
  ( ServiceProvider (..)
  , emptyProvider
  , AskApp (..)
  , BootedApp (..)
  , AppBuilder
  , defaultAskApp
  , configureApp
  , useAppName
  , useDefaultPort
  , useServerConfig
  , useHost
  , useMaxBodyBytes
  , useRequestTimeout
  , useGracefulShutdownTimeout
  , useExceptionHandler
  , useLogFormat
  , useLogLevel
  , useMiddlewares
  , addMiddleware
  , useDatabase
  , useMigrationsDir
  , disableAutoMigrations
  , register
  , registerProvider
  , registerProviders
  , requireDependency
  , useRoutes
  , useRoutesWith
  , compiledRouter
  , formatRoutesTable
  , printRoutes
  , withBootedAppWith
  , withBootedApp
  , runApp
  ) where

import Ask.Core
  ( Config
  , Container
  , ContainerBuilder
  , DependencyCheck
  , LogFormat (..)
  , LogLevel (..)
  , Logger
  , buildContainer
  , emptyContainer
  , getBoolOr
  , getIntOr
  , getTextOr
  , loadConfig
  , lookupEnv
  , parseLogFormat
  , parseLogLevel
  , registerValue
  , requireDep
  , resolveDepIO
  , validateContainerIO
  , withFastLogger
  , writeLog
  )
import Ask.Db (DbHandle, closeDbHandle, runMigrationsFromDir)
import Ask.Http
  ( ExceptionHandler
  , Middleware
  , RouteBuilder
  , RouteInfo (..)
  , Router
  , ServerConfig (..)
  , buildRouter
  , defaultMiddlewares
  , defaultServerConfig
  , listRoutes
  , methodToText
  , runServerWith
  , toWaiApplicationWith
  )
import Control.Exception (bracket, throwIO)
import Control.Monad (void)
import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Typeable (Typeable)
import Network.Wai qualified as Wai
import System.Environment (getArgs)

-- | Modular service + route registration unit (Laravel-style ServiceProvider).
data ServiceProvider = ServiceProvider
  { name :: !Text
  , register :: !(ContainerBuilder ())
  , routes :: !(RouteBuilder Container ())
  }

-- | Create an empty named 'ServiceProvider'.
emptyProvider :: Text -> ServiceProvider
emptyProvider providerName =
  ServiceProvider
    { name = providerName
    , register = pure ()
    , routes = pure ()
    }

-- | Declarative specification of an Ask application.
data AskApp = AskApp
  { appName :: !Text
  , defaultPort :: !Int
  , serverConfigModifier :: !(ServerConfig -> ServerConfig)
  , logFormat :: !(Maybe LogFormat)
  , logLevel :: !(Maybe LogLevel)
  , middlewares :: ![Middleware Container]
  , providers :: ![ServiceProvider]
  , requiredDeps :: ![DependencyCheck]
  , appRoutes :: !(RouteBuilder Container ())
  , routeFactories :: ![Container -> IO (RouteBuilder Container ())]
  , migrationsDir :: !(Maybe FilePath)
  , dbOpener :: !(Maybe (Config -> IO DbHandle))
  }

-- | Live booted resources produced by 'withBootedAppWith' / 'withBootedApp'.
data BootedApp = BootedApp
  { serverConfig :: !ServerConfig
  , container :: !Container
  , router :: !(Router Container)
  , waiApp :: !Wai.Application
  }

-- | Builder DSL for configuring an 'AskApp'.
newtype AppBuilder a = AppBuilder
  { runAppBuilder :: AskApp -> (a, AskApp)
  }

instance Functor AppBuilder where
  fmap f (AppBuilder g) = AppBuilder $ \app ->
    let (a, app') = g app
     in (f a, app')

instance Applicative AppBuilder where
  pure a = AppBuilder $ \app -> (a, app)
  AppBuilder ff <*> AppBuilder fa = AppBuilder $ \app ->
    let (f, app1) = ff app
        (a, app2) = fa app1
     in (f a, app2)

instance Monad AppBuilder where
  AppBuilder fa >>= k = AppBuilder $ \app ->
    let (a, app1) = fa app
     in (k a).runAppBuilder app1

modifyApp :: (AskApp -> AskApp) -> AppBuilder ()
modifyApp f = AppBuilder $ \app -> ((), f app)

-- | Sensible default 'AskApp' configuration.
defaultAskApp :: AskApp
defaultAskApp =
  AskApp
    { appName = "Ask"
    , defaultPort = 8080
    , serverConfigModifier = id
    , logFormat = Nothing
    , logLevel = Nothing
    , middlewares = defaultMiddlewares
    , providers = []
    , requiredDeps = []
    , appRoutes = pure ()
    , routeFactories = []
    , migrationsDir = Just "migrations"
    , dbOpener = Nothing
    }

-- | Build an 'AskApp' starting from 'defaultAskApp'.
configureApp :: AppBuilder () -> AskApp
configureApp builder = snd (builder.runAppBuilder defaultAskApp)

useAppName :: Text -> AppBuilder ()
useAppName n = modifyApp $ \app -> app {appName = n}

useDefaultPort :: Int -> AppBuilder ()
useDefaultPort p = modifyApp $ \app -> app {defaultPort = p}

-- | Customize 'ServerConfig' directly (port, body limits, timeouts, exception handler).
useServerConfig :: (ServerConfig -> ServerConfig) -> AppBuilder ()
useServerConfig f = modifyApp $ \app -> app {serverConfigModifier = f . app.serverConfigModifier}

useHost :: String -> AppBuilder ()
useHost h = useServerConfig $ \cfg -> cfg {host = h}

useMaxBodyBytes :: Int -> AppBuilder ()
useMaxBodyBytes n = useServerConfig $ \cfg -> cfg {maxBodyBytes = n}

useRequestTimeout :: Int -> AppBuilder ()
useRequestTimeout secs = useServerConfig $ \cfg -> cfg {requestTimeoutSeconds = secs}

useGracefulShutdownTimeout :: Int -> AppBuilder ()
useGracefulShutdownTimeout secs = useServerConfig $ \cfg -> cfg {gracefulShutdownTimeout = secs}

useExceptionHandler :: ExceptionHandler -> AppBuilder ()
useExceptionHandler h = useServerConfig $ \cfg -> cfg {exceptionHandler = Just h}

useLogFormat :: LogFormat -> AppBuilder ()
useLogFormat fmt = modifyApp $ \app -> app {logFormat = Just fmt}

useLogLevel :: LogLevel -> AppBuilder ()
useLogLevel lvl = modifyApp $ \app -> app {logLevel = Just lvl}

useMiddlewares :: [Middleware Container] -> AppBuilder ()
useMiddlewares mws = modifyApp $ \app -> app {middlewares = mws}

addMiddleware :: Middleware Container -> AppBuilder ()
addMiddleware mw = modifyApp $ \app -> app {middlewares = app.middlewares <> [mw]}

useDatabase :: (Config -> IO DbHandle) -> AppBuilder ()
useDatabase opener = modifyApp $ \app -> app {dbOpener = Just opener}

useMigrationsDir :: FilePath -> AppBuilder ()
useMigrationsDir dir = modifyApp $ \app -> app {migrationsDir = Just dir}

disableAutoMigrations :: AppBuilder ()
disableAutoMigrations = modifyApp $ \app -> app {migrationsDir = Nothing}

register :: ContainerBuilder () -> AppBuilder ()
register builder =
  registerProvider (emptyProvider "app") {register = builder}

registerProvider :: ServiceProvider -> AppBuilder ()
registerProvider provider =
  modifyApp $ \app -> app {providers = app.providers <> [provider]}

registerProviders :: [ServiceProvider] -> AppBuilder ()
registerProviders = mapM_ registerProvider

-- | Declare a dependency type @a@ that must be present in the 'Container' at boot time.
requireDependency :: forall a. Typeable a => AppBuilder ()
requireDependency =
  modifyApp $ \app -> app {requiredDeps = app.requiredDeps <> [requireDep @a]}

useRoutes :: RouteBuilder Container () -> AppBuilder ()
useRoutes r = modifyApp $ \app -> app {appRoutes = app.appRoutes >> r}

-- | Register routes constructed once at boot from the resolved 'Container',
-- enabling zero-lookup controller factories that fail fast on missing services.
useRoutesWith :: (Container -> IO (RouteBuilder Container ())) -> AppBuilder ()
useRoutesWith factory =
  modifyApp $ \app -> app {routeFactories = app.routeFactories <> [factory]}

-- | Compile all provider routes and application routes into a single 'Router'.
compiledRouter :: AskApp -> Router Container
compiledRouter app = buildRouter $ do
  mapM_ (.routes) app.providers
  app.appRoutes

-- | Format all registered routes as an aligned text table (like @php artisan route:list@).
formatRoutesTable :: AskApp -> Text
formatRoutesTable app =
  let routesList = sortOn (\r -> (r.path, r.method)) (listRoutes (compiledRouter app))
      renderRow r =
        let verb = T.justifyLeft 7 ' ' (methodToText r.method)
         in verb <> " " <> r.path
   in if null routesList
        then "(no routes registered)"
        else T.unlines (map renderRow routesList)

-- | Print the compiled route table to stdout.
printRoutes :: AskApp -> IO ()
printRoutes = TIO.putStr . formatRoutesTable

-- | Boot an 'AskApp' using explicit 'Config' and 'Logger' handles, guaranteeing DB cleanup.
withBootedAppWith :: AskApp -> Config -> Logger -> (BootedApp -> IO a) -> IO a
withBootedAppWith app cfg logger action = do
  let configured = app.serverConfigModifier (defaultServerConfig {port = app.defaultPort})
      appHost = T.unpack (getTextOr "APP_HOST" (T.pack configured.host) cfg)
  appPort <- either throwIO pure (getIntOr "APP_PORT" configured.port cfg)
  debugEnabled <- either throwIO pure (getBoolOr "APP_DEBUG" configured.debugMode cfg)
  maxBody <- either throwIO pure (getIntOr "MAX_BODY_BYTES" configured.maxBodyBytes cfg)
  reqTimeout <- either throwIO pure (getIntOr "REQUEST_TIMEOUT_SECONDS" configured.requestTimeoutSeconds cfg)
  shutdownTimeout <- either throwIO pure (getIntOr "GRACEFUL_SHUTDOWN_TIMEOUT" configured.gracefulShutdownTimeout cfg)
  let srvCfg =
        configured
          { host = appHost
          , port = appPort
          , debugMode = debugEnabled
          , maxBodyBytes = maxBody
          , requestTimeoutSeconds = reqTimeout
          , gracefulShutdownTimeout = shutdownTimeout
          }
      baseSeed = registerValue cfg (registerValue logger emptyContainer)
      bootWithSeed seed = do
        container <- buildContainer seed (mapM_ (.register) app.providers)
        validateContainerIO app.requiredDeps container
        factoryBuilders <- mapM ($ container) app.routeFactories
        let router = buildRouter $ do
              mapM_ (.routes) app.providers
              app.appRoutes
              sequence_ factoryBuilders
            waiApp = toWaiApplicationWith srvCfg container app.middlewares router
        action
          BootedApp
            { serverConfig = srvCfg
            , container = container
            , router = router
            , waiApp = waiApp
            }
  case app.dbOpener of
    Nothing -> bootWithSeed baseSeed
    Just openDb ->
      bracket (openDb cfg) closeDbHandle $ \db -> do
        case app.migrationsDir of
          Nothing -> pure ()
          Just dir -> void (runMigrationsFromDir db dir)
        bootWithSeed (registerValue db baseSeed)

-- | Boot an 'AskApp' by loading @.env@ / process environment and creating a
-- non-blocking @fast-logger@ stdout 'Logger' (flushed cleanly on exit).
withBootedApp :: AskApp -> (BootedApp -> IO a) -> IO a
withBootedApp app action = do
  cfg <- loadConfig
  let baseDebug = (app.serverConfigModifier defaultServerConfig).debugMode
  debugEnabled <- either throwIO pure (getBoolOr "APP_DEBUG" baseDebug cfg)
  let resolvedFormat = maybe (fromMaybe LogText app.logFormat) parseLogFormat (lookupEnv "LOG_FORMAT" cfg)
      fallbackLevel = fromMaybe (if debugEnabled then Debug else Info) app.logLevel
      resolvedLevel = fromMaybe fallbackLevel (lookupEnv "LOG_LEVEL" cfg >>= parseLogLevel)
  withFastLogger resolvedFormat resolvedLevel $ \logger ->
    withBootedAppWith app cfg logger action

-- | Standard application entrypoint: supports @--routes@ inspection or runs Warp.
runApp :: AskApp -> IO ()
runApp app = do
  args <- getArgs
  if "--routes" `elem` args
    then printRoutes app
    else withBootedApp app $ \booted -> do
      logger <- resolveDepIO @Logger booted.container
      let routeCount = length (listRoutes booted.router)
          banner =
            "Ask ("
              <> app.appName
              <> ") listening on http://localhost:"
              <> T.pack (show booted.serverConfig.port)
              <> " ("
              <> T.pack (show routeCount)
              <> " routes)"
      writeLog logger Info banner []
      runServerWith booted.serverConfig booted.container app.middlewares booted.router

module Ask.Cli.Templates
  ( renderDomain
  , renderRepository
  , renderService
  , renderController
  , renderMigrationSql
  , renderNewProjectFiles
  ) where

import Ask.Cli.Naming (toKebabCase, toPascalCase, toSnakeCase)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T

-- | Render a domain model module with JSON & SQL row decoding + validator stub.
renderDomain :: Text -> Text -> Text
renderDomain nsRaw baseRaw =
  let ns = toPascalCase nsRaw
      entity = toPascalCase baseRaw
   in T.unlines
        [ "module " <> ns <> ".Domain." <> entity
        , "  ( " <> entity <> " (..)"
        , "  , Create" <> entity <> "Input (..)"
        , "  , validateCreate" <> entity
        , "  ) where"
        , ""
        , "import Ask"
        , "import Data.Aeson (FromJSON, ToJSON (..), defaultOptions, genericToEncoding)"
        , "import Data.Int (Int64)"
        , "import Data.Text (Text)"
        , "import GHC.Generics (Generic)"
        , ""
        , "data " <> entity <> " = " <> entity
        , "  { id :: !Int64"
        , "  , name :: !Text"
        , "  }"
        , "  deriving stock (Eq, Show, Generic)"
        , "  deriving anyclass (FromJSON)"
        , ""
        , "instance ToJSON " <> entity <> " where"
        , "  toEncoding = genericToEncoding defaultOptions"
        , ""
        , "instance FromSqlRow " <> entity <> " where"
        , "  fromSqlRow row ="
        , "    " <> entity
        , "      <$> col 0 row"
        , "      <*> col 1 row"
        , ""
        , "newtype Create" <> entity <> "Input = Create" <> entity <> "Input"
        , "  { name :: Text"
        , "  }"
        , "  deriving stock (Eq, Show, Generic)"
        , "  deriving anyclass (FromJSON)"
        , ""
        , "instance ToJSON Create" <> entity <> "Input where"
        , "  toEncoding = genericToEncoding defaultOptions"
        , ""
        , "validateCreate" <> entity <> " :: Create" <> entity <> "Input -> Validation ValidationErrors Create" <> entity <> "Input"
        , "validateCreate" <> entity <> " raw ="
        , "  Create" <> entity <> "Input"
        , "    <$> field \"name\" [notBlank, minLength 2] raw.name"
        ]

-- | Render a Repository Handle module with SQLite and in-memory implementations.
renderRepository :: Text -> Text -> Text
renderRepository nsRaw baseRaw =
  let ns = toPascalCase nsRaw
      entity = toPascalCase baseRaw
      tbl = toSnakeCase baseRaw <> "s"
   in T.unlines
        [ "module " <> ns <> ".Repositories." <> entity <> "Repository"
        , "  ( " <> entity <> "Repository (..)"
        , "  , mkSql" <> entity <> "Repository"
        , "  , mkSqlite" <> entity <> "Repository"
        , "  , mkInMemory" <> entity <> "Repository"
        , "  ) where"
        , ""
        , "import Ask"
        , "import Data.Function ((&))"
        , "import Data.IORef (atomicModifyIORef', newIORef, readIORef)"
        , "import Data.Int (Int64)"
        , "import Data.Map.Strict qualified as Map"
        , "import Data.Text (Text)"
        , "import " <> ns <> ".Domain." <> entity <> " (" <> entity <> " (..))"
        , ""
        , "data " <> entity <> "Repository = " <> entity <> "Repository"
        , "  { listAll :: IO [" <> entity <> "]"
        , "  , findById :: Int64 -> IO (Maybe " <> entity <> ")"
        , "  , create :: Text -> IO " <> entity
        , "  , deleteById :: Int64 -> IO Bool"
        , "  }"
        , ""
        , "mkSql" <> entity <> "Repository :: DbHandle -> " <> entity <> "Repository"
        , "mkSql" <> entity <> "Repository db ="
        , "  " <> entity <> "Repository"
        , "    { listAll = withDbConnection db $ \\conn ->"
        , "        runSelect conn (fromTable \"" <> tbl <> "\" & selectCols [\"id\", \"name\"] & orderByCol \"id\" Asc)"
        , "    , findById = \\itemId -> withDbConnection db $ \\conn -> do"
        , "        rows <- runSelect conn (fromTable \"" <> tbl <> "\" & selectCols [\"id\", \"name\"] & whereEq \"id\" itemId & limitRows 1)"
        , "        pure $ case rows of"
        , "          (x : _) -> Just x"
        , "          [] -> Nothing"
        , "    , create = \\itemName -> withDbTransaction db $ \\conn -> do"
        , "        newId <- runInsertReturningId conn \"" <> tbl <> "\" [(\"name\", SqlText itemName)]"
        , "        pure " <> entity <> " {id = newId, name = itemName}"
        , "    , deleteById = \\itemId -> withDbConnection db $ \\conn -> do"
        , "        n <- runDelete conn \"" <> tbl <> "\" [CondEq \"id\" (SqlInteger itemId)]"
        , "        pure (n > 0)"
        , "    }"
        , ""
        , "mkSqlite" <> entity <> "Repository :: DbHandle -> " <> entity <> "Repository"
        , "mkSqlite" <> entity <> "Repository = mkSql" <> entity <> "Repository"
        , ""
        , "mkInMemory" <> entity <> "Repository :: IO " <> entity <> "Repository"
        , "mkInMemory" <> entity <> "Repository = do"
        , "  ref <- newIORef Map.empty"
        , "  pure"
        , "    " <> entity <> "Repository"
        , "      { listAll = Map.elems <$> readIORef ref"
        , "      , findById = \\itemId -> Map.lookup itemId <$> readIORef ref"
        , "      , create = \\itemName -> atomicModifyIORef' ref $ \\m ->"
        , "          let nextId = maybe 1 ((+ 1) . fst) (Map.lookupMax m)"
        , "              item = " <> entity <> " {id = nextId, name = itemName}"
        , "           in (Map.insert nextId item m, item)"
        , "      , deleteById = \\itemId -> atomicModifyIORef' ref $ \\m ->"
        , "          if Map.member itemId m then (Map.delete itemId m, True) else (m, False)"
        , "      }"
        ]

-- | Render a Service Handle module with a 'ContainerBuilder' registrar.
renderService :: Text -> Text -> Text
renderService nsRaw baseRaw =
  let ns = toPascalCase nsRaw
      entity = toPascalCase baseRaw
   in T.unlines
        [ "module " <> ns <> ".Services." <> entity <> "Service"
        , "  ( " <> entity <> "Service (..)"
        , "  , mk" <> entity <> "Service"
        , "  , register" <> entity <> "Service"
        , "  ) where"
        , ""
        , "import Ask (ContainerBuilder, DbHandle, LogLevel (..), Logger, resolveIn, singleton, writeLog)"
        , "import Data.Aeson (Value (..))"
        , "import Data.Int (Int64)"
        , "import Data.Text qualified as T"
        , "import " <> ns <> ".Domain." <> entity <> " (Create" <> entity <> "Input (..), " <> entity <> " (..))"
        , "import " <> ns <> ".Repositories." <> entity <> "Repository (" <> entity <> "Repository (..), mkSql" <> entity <> "Repository)"
        , ""
        , "data " <> entity <> "Service = " <> entity <> "Service"
        , "  { listItems :: IO [" <> entity <> "]"
        , "  , getItem :: Int64 -> IO (Maybe " <> entity <> ")"
        , "  , createItem :: Create" <> entity <> "Input -> IO " <> entity
        , "  , deleteItem :: Int64 -> IO Bool"
        , "  }"
        , ""
        , "mk" <> entity <> "Service :: Logger -> " <> entity <> "Repository -> " <> entity <> "Service"
        , "mk" <> entity <> "Service logger repo ="
        , "  " <> entity <> "Service"
        , "    { listItems = repo.listAll"
        , "    , getItem = repo.findById"
        , "    , createItem = \\input -> do"
        , "        item <- repo.create (T.strip input.name)"
        , "        writeLog logger Info \"" <> entity <> " created\" [(\"id\", Number (fromIntegral item.id))]"
        , "        pure item"
        , "    , deleteItem = repo.deleteById"
        , "    }"
        , ""
        , "register" <> entity <> "Service :: ContainerBuilder ()"
        , "register" <> entity <> "Service = do"
        , "  db <- resolveIn @DbHandle"
        , "  logger <- resolveIn @Logger"
        , "  let repo = mkSql" <> entity <> "Repository db"
        , "      svc  = mk" <> entity <> "Service logger repo"
        , "  singleton repo"
        , "  singleton svc"
        ]

-- | Render a Laravel-style Controller module using 'AppHandler', 'resolve', and 'apiResource'.
renderController :: Text -> Text -> Text
renderController nsRaw baseRaw =
  let ns = toPascalCase nsRaw
      entity = toPascalCase baseRaw
   in T.unlines
        [ "module " <> ns <> ".Controllers." <> entity <> "Controller"
        , "  ( index"
        , "  , showItem"
        , "  , store"
        , "  , update"
        , "  , destroy"
        , "  , resource"
        , "  ) where"
        , ""
        , "import Ask"
        , "import Data.Int (Int64)"
        , "import " <> ns <> ".Domain." <> entity <> " (validateCreate" <> entity <> ")"
        , "import " <> ns <> ".Services." <> entity <> "Service (" <> entity <> "Service (..))"
        , ""
        , "index :: AppHandler"
        , "index _ = do"
        , "  svc <- resolve @" <> entity <> "Service"
        , "  items <- liftIO svc.listItems"
        , "  ok items"
        , ""
        , "showItem :: AppHandler"
        , "showItem req = do"
        , "  itemId <- requireParam @Int64 \"id\" req"
        , "  svc <- resolve @" <> entity <> "Service"
        , "  mItem <- liftIO (svc.getItem itemId)"
        , "  item <- orAbortNotFound \"" <> entity <> " not found\" mItem"
        , "  ok item"
        , ""
        , "store :: AppHandler"
        , "store req = do"
        , "  payload <- validatedJsonBody validateCreate" <> entity <> " req"
        , "  svc <- resolve @" <> entity <> "Service"
        , "  item <- liftIO (svc.createItem payload)"
        , "  created item"
        , ""
        , "update :: AppHandler"
        , "update _ = abort 501 \"Not implemented\""
        , ""
        , "destroy :: AppHandler"
        , "destroy req = do"
        , "  itemId <- requireParam @Int64 \"id\" req"
        , "  svc <- resolve @" <> entity <> "Service"
        , "  deleted <- liftIO (svc.deleteItem itemId)"
        , "  if deleted"
        , "    then noContent"
        , "    else abortNotFound \"" <> entity <> " not found\""
        , ""
        , "resource :: AppResource"
        , "resource ="
        , "  emptyResource"
        , "    { index = Just index"
        , "    , show = Just showItem"
        , "    , store = Just store"
        , "    , update = Just update"
        , "    , destroy = Just destroy"
        , "    }"
        ]

deriveTableName :: Text -> Text
deriveTableName raw =
  let snake = toSnakeCase raw
      withoutPrefix = fromMaybe snake (T.stripPrefix "create_" snake)
      withoutSuffix = fromMaybe withoutPrefix (T.stripSuffix "_table" withoutPrefix)
   in if T.null withoutSuffix then snake else withoutSuffix

-- | Render a SQL migration skeleton with Up and Down sections.
renderMigrationSql :: Text -> Text
renderMigrationSql migName =
  let tbl = deriveTableName migName
   in T.unlines
        [ "-- Migration: " <> toSnakeCase migName
        , ""
        , "-- +ask Up"
        , "CREATE TABLE IF NOT EXISTS \"" <> tbl <> "\" ("
        , "  id INTEGER PRIMARY KEY AUTOINCREMENT,"
        , "  name TEXT NOT NULL,"
        , "  created_at TEXT NOT NULL DEFAULT CURRENT_TIMESTAMP"
        , ");"
        , ""
        , "-- +ask Down"
        , "DROP TABLE IF EXISTS \"" <> tbl <> "\";"
        ]

-- | Render all initial files for @ask new <projectName>@ (paths relative to project root).
renderNewProjectFiles :: Text -> [(FilePath, Text)]
renderNewProjectFiles projectName =
  let pkgName = toKebabCase projectName
      pkgStr = T.unpack pkgName
      ns = toPascalCase projectName
      nsStr = T.unpack ns
   in [ ( pkgStr <> ".cabal"
        , T.unlines
            [ "cabal-version: 3.0"
            , "name:          " <> pkgName
            , "version:       0.1.0.0"
            , "license:       MIT"
            , "build-type:    Simple"
            , ""
            , "common warnings"
            , "  default-language:   GHC2021"
            , "  default-extensions:"
            , "    DeriveAnyClass"
            , "    DerivingStrategies"
            , "    DuplicateRecordFields"
            , "    NoFieldSelectors"
            , "    OverloadedRecordDot"
            , "    OverloadedStrings"
            , "  ghc-options:        -Wall -Wcompat"
            , ""
            , "library"
            , "  import:          warnings"
            , "  hs-source-dirs:  src"
            , "  exposed-modules:"
            , "    " <> ns <> ".App"
            , "    " <> ns <> ".Controllers.HealthController"
            , "    " <> ns <> ".Providers.AppServiceProvider"
            , "    " <> ns <> ".Routes.Api"
            , "  build-depends:"
            , "    , aeson"
            , "    , ask"
            , "    , ask-db-sqlite"
            , "    , base           >=4.18 && <5"
            , "    , containers"
            , "    , text"
            , "    , wai"
            , ""
            , "executable " <> pkgName
            , "  import:         warnings"
            , "  hs-source-dirs: app"
            , "  main-is:        Main.hs"
            , "  ghc-options:    -threaded -rtsopts \"-with-rtsopts=-N -qg\""
            , "  build-depends:"
            , "    , " <> pkgName
            , "    , ask"
            , "    , base           >=4.18 && <5"
            ]
        )
      , ( "cabal.project"
        , T.unlines
            [ "packages: ."
            , ""
            , "source-repository-package"
            , "  type: git"
            , "  location: https://github.com/ChrisCoolDev/ask_framework.git"
            , "  tag: v0.1.0"
            , "  subdir:"
            , "    packages/ask-core"
            , "    packages/ask-validation"
            , "    packages/ask-http"
            , "    packages/ask-db"
            , "    packages/ask-db-sqlite"
            , "    packages/ask-db-postgres"
            , "    packages/ask"
            ]
        )
      , ( ".gitignore"
        , T.unlines
            [ "dist-newstyle/"
            , "cabal.project.local*"
            , ".cabal/"
            , "*.hi"
            , "*.o"
            , "*.dyn_hi"
            , "*.dyn_o"
            , "*.sqlite"
            , "*.sqlite3"
            , "*.sqlite*-*"
            , "*.db"
            , "*.db-*"
            , ".env"
            , ".env.local"
            , ".DS_Store"
            ]
        )
      , ( ".env.example"
        , T.unlines
            [ "APP_PORT=8080"
            , "APP_DEBUG=true"
            , "LOG_FORMAT=text"
            , "DB_PATH=" <> pkgName <> ".sqlite3"
            ]
        )
      , ( "README.md"
        , T.unlines
            [ "# " <> ns
            , ""
            , "Generated with Ask CLI."
            , ""
            , "```sh"
            , "ask make:resource Book"
            , "ask routes"
            , "ask dev"
            , "ask build --release"
            , "ask serve --release"
            , "```"
            ]
        )
      , ( "migrations/.gitkeep"
        , ""
        )
      , ( "app/Main.hs"
        , T.unlines
            [ "module Main (main) where"
            , ""
            , "import Ask (runApp)"
            , "import " <> ns <> ".App (app)"
            , ""
            , "main :: IO ()"
            , "main = runApp app"
            ]
        )
      , ( "src/" <> nsStr <> "/App.hs"
        , T.unlines
            [ "module " <> ns <> ".App (app) where"
            , ""
            , "import Ask"
            , "import Ask.Db.Sqlite (sqliteFromEnv)"
            , "import " <> ns <> ".Providers.AppServiceProvider (appProviders)"
            , "import " <> ns <> ".Routes.Api (apiRoutes)"
            , ""
            , "app :: AskApp"
            , "app = configureApp $ do"
            , "  useAppName \"" <> ns <> "\""
            , "  useDatabase (sqliteFromEnv \"" <> pkgName <> ".sqlite3\")"
            , "  register appProviders"
            , "  useRoutes apiRoutes"
            ]
        )
      , ( "src/" <> nsStr <> "/Providers/AppServiceProvider.hs"
        , T.unlines
            [ "module " <> ns <> ".Providers.AppServiceProvider (appProviders) where"
            , ""
            , "import Ask (ContainerBuilder)"
            , "-- [ask:provider-imports]"
            , ""
            , "appProviders :: ContainerBuilder ()"
            , "appProviders = do"
            , "  -- [ask:providers]"
            , "  pure ()"
            ]
        )
      , ( "src/" <> nsStr <> "/Routes/Api.hs"
        , T.unlines
            [ "module " <> ns <> ".Routes.Api (apiRoutes) where"
            , ""
            , "import Ask"
            , "import " <> ns <> ".Controllers.HealthController qualified as HealthController"
            , "-- [ask:route-imports]"
            , ""
            , "apiRoutes :: AppRoutes"
            , "apiRoutes = group \"/api/v1\" $ do"
            , "  get \"/health\" HealthController.index"
            , "  -- [ask:routes]"
            ]
        )
      , ( "src/" <> nsStr <> "/Controllers/HealthController.hs"
        , T.unlines
            [ "module " <> ns <> ".Controllers.HealthController (index) where"
            , ""
            , "import Ask (AppHandler, askVersion, ok)"
            , "import Data.Aeson (object, (.=))"
            , "import Data.Text (Text)"
            , ""
            , "index :: AppHandler"
            , "index _ ="
            , "  ok (object [\"status\" .= (\"ok\" :: Text), \"version\" .= askVersion])"
            ]
        )
      ]

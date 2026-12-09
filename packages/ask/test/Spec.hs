{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}

module Main (main) where

import Ask
import Ask.Db.Sqlite (sqliteInMemory, sqliteLastInsertId)
import Control.Exception (bracket, try)
import Data.Aeson (FromJSON, ToJSON, decode, encode)
import Data.Function ((&))
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import GHC.Generics (Generic)
import Network.HTTP.Types qualified as HT
import Network.Wai qualified as Wai
import Network.Wai.Test (SRequest (..), SResponse (..), defaultRequest, runSession, setPath, srequest)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removePathForcibly)
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, hspec, it, shouldBe)

data Author = Author
  { id :: !Int64
  , name :: !Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

instance FromSqlRow Author where
  fromSqlRow row = Author <$> col 0 row <*> col 1 row

data Book = Book
  { id :: !Int64
  , title :: !Text
  , authorId :: !Int64
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

instance FromSqlRow Book where
  fromSqlRow row = Book <$> col 0 row <*> col 1 row <*> col 2 row

newtype AuthorInput = AuthorInput {name :: Text}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data BookInput = BookInput {title :: Text, authorId :: Int64}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

newtype AuthorService = AuthorService
  { findOrFail :: Int64 -> IO (Maybe Author)
  }

data BookService = BookService
  { listBooks :: IO [Book]
  , createBook :: BookInput -> IO (Either Text Book)
  }

registerAuthorService :: ContainerBuilder ()
registerAuthorService = do
  db <- resolveIn @DbHandle
  singleton $
    AuthorService
      { findOrFail = \aid -> withDbConnection db $ \conn -> do
          rows <- runSelect conn (fromTable "authors" & selectCols ["id", "name"] & whereEq "id" aid & limitRows 1)
          pure $ case rows of
            (x : _) -> Just x
            [] -> Nothing
      }

registerBookService :: ContainerBuilder ()
registerBookService = do
  db <- resolveIn @DbHandle
  authorSvc <- resolveIn @AuthorService
  singleton $
    BookService
      { listBooks = withDbConnection db $ \conn ->
          runSelect conn (fromTable "books" & selectCols ["id", "title", "author_id"] & orderByCol "id" Asc)
      , createBook = \inp -> do
          mAuthor <- authorSvc.findOrFail inp.authorId
          case mAuthor of
            Nothing -> pure (Left "Author does not exist")
            Just _ -> withDbTransaction db $ \conn -> do
              _ <- runInsert conn "books" [("title", SqlText inp.title), ("author_id", SqlInteger inp.authorId)]
              newId <- sqliteLastInsertId conn
              pure (Right Book {id = newId, title = inp.title, authorId = inp.authorId})
      }

authorsIndex :: AppHandler
authorsIndex req = do
  pageReq <- pageRequest req
  db <- resolve @DbHandle
  let q = fromTable "authors" & selectCols ["id", "name"] & orderByCol "id" Asc
  paged <- liftIO (runPaginate @Author db q pageReq)
  ok paged

authorsStore :: AppHandler
authorsStore req = do
  inp <- validatedJsonBody (\(raw :: AuthorInput) -> AuthorInput <$> field "name" [notBlank, minLength 2] raw.name) req
  db <- resolve @DbHandle
  author <- liftIO $ withDbTransaction db $ \conn -> do
    _ <- runInsert conn "authors" [("name", SqlText (T.strip inp.name))]
    newId <- sqliteLastInsertId conn
    pure Author {id = newId, name = T.strip inp.name}
  created author

booksIndex :: AppHandler
booksIndex _ = do
  svc <- resolve @BookService
  liftIO svc.listBooks >>= ok

booksStore :: AppHandler
booksStore req = do
  inp <-
    validatedJsonBody
      ( \(raw :: BookInput) ->
          BookInput
            <$> field "title" [notBlank, minLength 2] raw.title
            <*> pure raw.authorId
      )
      req
  svc <- resolve @BookService
  res <- liftIO (svc.createBook inp)
  case res of
    Left err -> abortNotFound err
    Right book -> created book

withTempMigrationsDir :: (FilePath -> IO a) -> IO a
withTempMigrationsDir action = do
  sysTmp <- getTemporaryDirectory
  let dir = sysTmp </> "ask-application-e2e-migrations"
  bracket
    ( do
        removePathForcibly dir
        createDirectoryIfMissing True dir
        pure dir
    )
    removePathForcibly
    action

appSpec :: Spec
appSpec = describe "Ask.Application (Laravel-style multi-service & multi-controller)" $ do
  it "configures ServerConfig and LogFormat via AppBuilder and env overrides" $ do
    let configured = configureApp $ do
          useAppName "ProdApi"
          useDefaultPort 9000
          useHost "127.0.0.1"
          useMaxBodyBytes (4 * 1024 * 1024)
          useRequestTimeout 45
          useGracefulShutdownTimeout 20
          useLogFormat LogJson
          useLogLevel Warn
    configured.logFormat `shouldBe` Just LogJson
    configured.logLevel `shouldBe` Just Warn
    (logger, _) <- mkMemoryLogger Debug
    let envCfg =
          configFromList
            [ ("APP_HOST", "0.0.0.0")
            , ("APP_PORT", "9090")
            , ("MAX_BODY_BYTES", "2048")
            , ("REQUEST_TIMEOUT_SECONDS", "60")
            , ("GRACEFUL_SHUTDOWN_TIMEOUT", "30")
            ]
    withBootedAppWith configured envCfg logger $ \booted -> do
      booted.serverConfig.host `shouldBe` "0.0.0.0"
      booted.serverConfig.port `shouldBe` 9090
      booted.serverConfig.maxBodyBytes `shouldBe` 2048
      booted.serverConfig.requestTimeoutSeconds `shouldBe` 60
      booted.serverConfig.gracefulShutdownTimeout `shouldBe` 30

    -- Verify AppBuilder values when env overrides are absent
    withBootedAppWith configured emptyConfig logger $ \booted -> do
      booted.serverConfig.host `shouldBe` "127.0.0.1"
      booted.serverConfig.port `shouldBe` 9000
      booted.serverConfig.maxBodyBytes `shouldBe` (4 * 1024 * 1024)
      booted.serverConfig.requestTimeoutSeconds `shouldBe` 45
      booted.serverConfig.gracefulShutdownTimeout `shouldBe` 20

  it "boots multi-service container, auto-loads SQL migrations, formats routes, and sets CORS on errors" $
    withTempMigrationsDir $ \migDir -> do
      TIO.writeFile
        (migDir </> "001_init.sql")
        "-- +ask Up\n\
        \CREATE TABLE authors (id INTEGER PRIMARY KEY AUTOINCREMENT, name TEXT NOT NULL);\n\
        \CREATE TABLE books (id INTEGER PRIMARY KEY AUTOINCREMENT, title TEXT NOT NULL, author_id INTEGER NOT NULL);\n\
        \-- +ask Down\n\
        \DROP TABLE books;\n\
        \DROP TABLE authors;\n"

      let app = configureApp $ do
            useAppName "LibraryApi"
            useDatabase sqliteInMemory
            useMigrationsDir migDir
            register $ do
              registerAuthorService
              registerBookService
            useRoutes $ group "/api/v1" $ do
              apiResource "/authors" emptyResource {index = Just authorsIndex, store = Just authorsStore}
              apiResource "/books" emptyResource {index = Just booksIndex, store = Just booksStore}

      let routeTable = formatRoutesTable app
      T.isInfixOf "GET     /api/v1/authors" routeTable `shouldBe` True
      T.isInfixOf "POST    /api/v1/books" routeTable `shouldBe` True

      (logger, _) <- mkMemoryLogger Debug
      withBootedAppWith app emptyConfig logger $ \booted -> do
        let postReq p body =
              SRequest
                ((setPath defaultRequest p) {Wai.requestMethod = "POST", Wai.requestHeaders = [("Origin", "http://localhost:5173")]})
                body
        runSession
          ( do
              -- Validation 422 must include CORS header
              res422 <- srequest (postReq "/api/v1/authors" (encode (AuthorInput {name = ""})))
              liftIO $ HT.statusCode (simpleStatus res422) `shouldBe` 422
              liftIO $ lookup "Access-Control-Allow-Origin" (simpleHeaders res422) `shouldBe` Just "*"

              -- Create Author 1 -> 201
              resAuthor <- srequest (postReq "/api/v1/authors" (encode (AuthorInput {name = "Martin Fowler"})))
              liftIO $ HT.statusCode (simpleStatus resAuthor) `shouldBe` 201
              liftIO $ decode (simpleBody resAuthor) `shouldBe` Just (Author 1 "Martin Fowler")

              -- Create Author 2 -> 201 and test paginated GET /api/v1/authors?page=2&per_page=1
              resAuthor2 <- srequest (postReq "/api/v1/authors" (encode (AuthorInput {name = "Kent Beck"})))
              liftIO $ HT.statusCode (simpleStatus resAuthor2) `shouldBe` 201

              resPage2 <- srequest (SRequest (setPath defaultRequest "/api/v1/authors?page=2&per_page=1") "")
              liftIO $ HT.statusCode (simpleStatus resPage2) `shouldBe` 200
              liftIO $
                decode @(Paginated Author) (simpleBody resPage2)
                  `shouldBe` Just
                    Paginated
                      { items = [Author 2 "Kent Beck"]
                      , meta =
                          PageMeta
                            { currentPage = 2
                            , perPage = 1
                            , total = 2
                            , lastPage = 2
                            , hasNext = False
                            , hasPrev = True
                            }
                      }

              resBadPage <- srequest (SRequest (setPath defaultRequest "/api/v1/authors?page=0") "")
              liftIO $ HT.statusCode (simpleStatus resBadPage) `shouldBe` 400

              -- Create Book with missing author -> 404 with CORS header
              resBook404 <- srequest (postReq "/api/v1/books" (encode (BookInput {title = "Refactoring", authorId = 999})))
              liftIO $ HT.statusCode (simpleStatus resBook404) `shouldBe` 404
              liftIO $ lookup "Access-Control-Allow-Origin" (simpleHeaders resBook404) `shouldBe` Just "*"

              -- Create Book with valid author resolved across services -> 201
              resBook201 <- srequest (postReq "/api/v1/books" (encode (BookInput {title = "Refactoring", authorId = 1})))
              liftIO $ HT.statusCode (simpleStatus resBook201) `shouldBe` 201
              liftIO $ decode (simpleBody resBook201) `shouldBe` Just (Book 1 "Refactoring" 1)

              -- List books -> 200
              resList <- srequest (SRequest (setPath defaultRequest "/api/v1/books") "")
              liftIO $ HT.statusCode (simpleStatus resList) `shouldBe` 200
              liftIO $ decode (simpleBody resList) `shouldBe` Just [Book 1 "Refactoring" 1]
          )
          booted.waiApp

  it "fails fast at boot on requireDependency and supports zero-lookup useRoutesWith factories" $
    withTempMigrationsDir $ \migDir -> do
      TIO.writeFile
        (migDir </> "001_init.sql")
        "CREATE TABLE authors (id INTEGER PRIMARY KEY AUTOINCREMENT, name TEXT NOT NULL);\n\
        \CREATE TABLE books (id INTEGER PRIMARY KEY AUTOINCREMENT, title TEXT NOT NULL, author_id INTEGER NOT NULL);\n"
      (logger, _) <- mkMemoryLogger Debug
      let brokenApp = configureApp $ do
            disableAutoMigrations
            requireDependency @BookService
      bootRes <- try @ContainerError (withBootedAppWith brokenApp emptyConfig logger (\_ -> pure ()))
      bootRes `shouldBe` Left (MissingDependency "BookService")

      let factoryApp = configureApp $ do
            useDatabase sqliteInMemory
            useMigrationsDir migDir
            register $ do
              registerAuthorService
              registerBookService
            requireDependency @BookService
            useRoutesWith $ \c -> do
              bookSvc <- resolveDepIO @BookService c
              pure $
                get "/fast/books" $ \_ ->
                  liftIO bookSvc.listBooks >>= ok
      withBootedAppWith factoryApp emptyConfig logger $ \booted ->
        runSession
          ( do
              res <- srequest (SRequest (setPath defaultRequest "/fast/books") "")
              liftIO $ HT.statusCode (simpleStatus res) `shouldBe` 200
              liftIO $ decode @[Book] (simpleBody res) `shouldBe` Just []
          )
          booted.waiApp

main :: IO ()
main = hspec $ do
  describe "Ask" $ do
    it "re-exports core, validation, http, and db modules" $ do
      askVersion `shouldBe` "0.1.0.0"
      validationModuleName `shouldBe` "ask-validation"
      httpModuleName `shouldBe` "ask-http"
      dbModuleName `shouldBe` "ask-db"
  appSpec

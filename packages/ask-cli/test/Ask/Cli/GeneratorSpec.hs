module Ask.Cli.GeneratorSpec (spec) where

import Ask.Cli.Command (Command (..), MakeOptions (..), ProjectDialect (..), defaultMakeOptions)
import Ask.Cli.Generator (GeneratorError (..), executeCommand)
import Control.Exception (bracket, try)
import Data.List (isSuffixOf)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , getTemporaryDirectory
  , listDirectory
  , removePathForcibly
  )
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy)

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir action = do
  sysTmp <- getTemporaryDirectory
  let workDir = sysTmp </> "ask-cli-test-workspace"
  bracket
    ( do
        removePathForcibly workDir
        createDirectoryIfMissing True workDir
        pure workDir
    )
    removePathForcibly
    action

spec :: Spec
spec = describe "Ask.Cli.Generator" $ do
  it "generates a controller without duplicating the Controller suffix and respects --force" $
    withTempDir $ \tmpDir -> do
      let opts = MakeOptions {namespace = Just "BlogApi", targetDir = tmpDir, force = False, dialect = DialectSqlite}
      out <- executeCommand (CmdMakeController "UserController" opts)
      let expectedPath = tmpDir </> "src/BlogApi/Controllers/UserController.hs"
      out `shouldBe` ["Created " ++ expectedPath]
      doesFileExist expectedPath `shouldReturn` True
      content <- TIO.readFile expectedPath
      T.isInfixOf "module BlogApi.Controllers.UserController" content `shouldBe` True

      -- Second run without --force must fail with FileAlreadyExists
      res <- try @GeneratorError (executeCommand (CmdMakeController "UserController" opts))
      res `shouldBe` Left (FileAlreadyExists expectedPath)

      -- With --force it succeeds
      outForced <- executeCommand (CmdMakeController "UserController" (opts {force = True}))
      outForced `shouldBe` ["Created " ++ expectedPath]

  it "generates a complete resource (Domain, Repository, Service, Controller, Migration)" $
    withTempDir $ \tmpDir -> do
      let opts = MakeOptions {namespace = Just "BlogApi", targetDir = tmpDir, force = False, dialect = DialectSqlite}
      _ <- executeCommand (CmdMakeResource "Post" opts)

      doesFileExist (tmpDir </> "src/BlogApi/Domain/Post.hs") `shouldReturn` True
      domainTxt <- TIO.readFile (tmpDir </> "src/BlogApi/Domain/Post.hs")
      T.isInfixOf "genericToEncoding defaultOptions" domainTxt `shouldBe` True
      doesFileExist (tmpDir </> "src/BlogApi/Repositories/PostRepository.hs") `shouldReturn` True
      repoTxt <- TIO.readFile (tmpDir </> "src/BlogApi/Repositories/PostRepository.hs")
      T.isInfixOf "runInsertReturningId" repoTxt `shouldBe` True
      T.isInfixOf "sqliteLastInsertId" repoTxt `shouldBe` False
      doesFileExist (tmpDir </> "src/BlogApi/Services/PostService.hs") `shouldReturn` True
      doesFileExist (tmpDir </> "src/BlogApi/Controllers/PostController.hs") `shouldReturn` True

      migFiles <- listDirectory (tmpDir </> "migrations")
      length migFiles `shouldBe` 1
      migFiles `shouldSatisfy` all ("_create_posts_table.sql" `isSuffixOf`)

  it "scaffolds a full new project with ask new" $
    withTempDir $ \tmpDir -> do
      _ <- executeCommand (CmdNew "my-blog" tmpDir False DialectSqlite)
      let root = tmpDir </> "my-blog"
      doesFileExist (root </> "my-blog.cabal") `shouldReturn` True
      cabalTxt <- TIO.readFile (root </> "my-blog.cabal")
      T.isInfixOf "ask            >=0.1 && <0.2" cabalTxt `shouldBe` True
      T.isInfixOf "ask-db-sqlite  >=0.1 && <0.2" cabalTxt `shouldBe` True
      doesFileExist (root </> "cabal.project") `shouldReturn` True
      cabalProj <- TIO.readFile (root </> "cabal.project")
      T.isInfixOf "packages: ." cabalProj `shouldBe` True
      T.isInfixOf "source-repository-package" cabalProj `shouldBe` False
      doesFileExist (root </> ".gitignore") `shouldReturn` True
      gitignoreTxt <- TIO.readFile (root </> ".gitignore")
      T.isInfixOf "dist-newstyle/" gitignoreTxt `shouldBe` True
      T.isInfixOf "*.sqlite3" gitignoreTxt `shouldBe` True
      T.isInfixOf ".env" gitignoreTxt `shouldBe` True
      doesFileExist (root </> ".env.example") `shouldReturn` True
      doesFileExist (root </> "README.md") `shouldReturn` True
      doesFileExist (root </> "app/Main.hs") `shouldReturn` True
      doesFileExist (root </> "src/MyBlog/App.hs") `shouldReturn` True
      doesFileExist (root </> "src/MyBlog/Providers/AppServiceProvider.hs") `shouldReturn` True
      doesFileExist (root </> "src/MyBlog/Routes/Api.hs") `shouldReturn` True
      doesFileExist (root </> "src/MyBlog/Controllers/HealthController.hs") `shouldReturn` True
      doesFileExist (root </> "migrations/.gitkeep") `shouldReturn` True
      doesFileExist (root </> "src/MyBlog/Database/Migrations.hs") `shouldReturn` False

  it "scaffolds PostgreSQL projects and migrations when DialectPostgres is selected" $
    withTempDir $ \tmpDir -> do
      _ <- executeCommand (CmdNew "pg-shop" tmpDir False DialectPostgres)
      let root = tmpDir </> "pg-shop"
      cabalTxt <- TIO.readFile (root </> "pg-shop.cabal")
      T.isInfixOf "ask-db-postgres >=0.1 && <0.2" cabalTxt `shouldBe` True
      T.isInfixOf "ask-db-sqlite" cabalTxt `shouldBe` False

      appTxt <- TIO.readFile (root </> "src/PgShop/App.hs")
      T.isInfixOf "postgresFromEnv" appTxt `shouldBe` True

      envTxt <- TIO.readFile (root </> ".env.example")
      T.isInfixOf "DATABASE_URL=postgres://" envTxt `shouldBe` True

      _ <- executeCommand (CmdMakeResource "Order" (defaultMakeOptions {targetDir = root, dialect = DialectPostgres}))
      migFiles <- listDirectory (root </> "migrations")
      let sqlFiles = filter ("_create_orders_table.sql" `isSuffixOf`) migFiles
      case sqlFiles of
        [f] -> do
          sqlTxt <- TIO.readFile (root </> "migrations" </> f)
          T.isInfixOf "BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY" sqlTxt `shouldBe` True
          T.isInfixOf "TIMESTAMPTZ NOT NULL DEFAULT NOW()" sqlTxt `shouldBe` True
        other -> fail ("expected 1 order migration file, got: " <> show other)

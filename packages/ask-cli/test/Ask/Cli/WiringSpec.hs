module Ask.Cli.WiringSpec (spec) where

import Ask.Cli.Command (Command (..), MakeOptions (..), ProjectDialect (..), defaultMakeOptions)
import Ask.Cli.Generator (executeCommand)
import Ask.Cli.Wiring (ProjectInfo (..), detectProjectInfo, discoverSourceModules)
import Control.Exception (bracket)
import Data.List (find, isSuffixOf)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Directory
  ( createDirectoryIfMissing
  , getTemporaryDirectory
  , listDirectory
  , removePathForcibly
  )
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir action = do
  sysTmp <- getTemporaryDirectory
  let workDir = sysTmp </> "ask-cli-wiring-workspace"
  bracket
    ( do
        removePathForcibly workDir
        createDirectoryIfMissing True workDir
        pure workDir
    )
    removePathForcibly
    action

spec :: Spec
spec = describe "Ask.Cli.Wiring" $ do
  it "auto-detects namespace, wires AppServiceProvider + Routes/Api, syncs .cabal, and sets clean table name" $
    withTempDir $ \tmpDir -> do
      _ <- executeCommand (CmdNew "my-blog" tmpDir False DialectSqlite)
      let root = tmpDir </> "my-blog"

      info <- detectProjectInfo root
      info
        `shouldBe` Just
          ProjectInfo
            { cabalFile = root </> "my-blog.cabal"
            , packageName = "my-blog"
            , namespace = "MyBlog"
            }

      -- Run make:resource WITHOUT --namespace
      _ <- executeCommand (CmdMakeResource "Author" (defaultMakeOptions {targetDir = root}))

      mods <- discoverSourceModules root
      mods `shouldSatisfy` elem "MyBlog.Domain.Author"
      mods `shouldSatisfy` elem "MyBlog.Repositories.AuthorRepository"
      mods `shouldSatisfy` elem "MyBlog.Services.AuthorService"
      mods `shouldSatisfy` elem "MyBlog.Controllers.AuthorController"

      cabalTxt <- TIO.readFile (root </> "my-blog.cabal")
      T.isInfixOf "MyBlog.Controllers.AuthorController" cabalTxt `shouldBe` True
      T.isInfixOf "MyBlog.Services.AuthorService" cabalTxt `shouldBe` True

      providerTxt <- TIO.readFile (root </> "src/MyBlog/Providers/AppServiceProvider.hs")
      T.isInfixOf "import MyBlog.Services.AuthorService (registerAuthorService)" providerTxt `shouldBe` True
      T.isInfixOf "registerAuthorService" providerTxt `shouldBe` True

      routesTxt <- TIO.readFile (root </> "src/MyBlog/Routes/Api.hs")
      T.isInfixOf "import MyBlog.Controllers.AuthorController qualified as AuthorController" routesTxt `shouldBe` True
      T.isInfixOf "apiResource \"/authors\" AuthorController.resource" routesTxt `shouldBe` True

      migFiles <- listDirectory (root </> "migrations")
      let mSqlFile = find ("_create_authors_table.sql" `isSuffixOf`) migFiles
      case mSqlFile of
        Nothing -> fail ("Expected *_create_authors_table.sql, found: " <> show migFiles)
        Just sqlName -> do
          sqlTxt <- TIO.readFile (root </> "migrations" </> sqlName)
          T.isInfixOf "CREATE TABLE IF NOT EXISTS \"authors\"" sqlTxt `shouldBe` True

      -- Idempotency: running sync again keeps everything intact
      _ <- executeCommand (CmdSync root)
      cabalTxt2 <- TIO.readFile (root </> "my-blog.cabal")
      cabalTxt2 `shouldBe` cabalTxt

module Ask.Cli.CommandSpec (spec) where

import Ask.Cli.Command
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Ask.Cli.Command" $ do
  it "parses help and version flags" $ do
    parseArgs [] `shouldBe` Right CmdHelp
    parseArgs ["help"] `shouldBe` Right CmdHelp
    parseArgs ["--help"] `shouldBe` Right CmdHelp
    parseArgs ["--version"] `shouldBe` Right CmdVersion
    parseArgs ["-v"] `shouldBe` Right CmdVersion

  it "parses new and make:* commands with options" $ do
    parseArgs ["new", "my-blog", "--dir", "/tmp/work", "--force"]
      `shouldBe` Right (CmdNew "my-blog" "/tmp/work" True DialectSqlite)

    parseArgs ["new", "my-pg-api", "--dialect", "postgres"]
      `shouldBe` Right (CmdNew "my-pg-api" "." False DialectPostgres)

    parseArgs ["make:controller", "UserController", "--namespace", "BlogApi", "-d", "/tmp/proj"]
      `shouldBe` Right
        ( CmdMakeController
            "UserController"
            (MakeOptions {namespace = Just "BlogApi", targetDir = "/tmp/proj", force = False, dialect = DialectSqlite})
        )

    parseArgs ["make:service", "Post", "-n", "BlogApi", "-f"]
      `shouldBe` Right
        ( CmdMakeService
            "Post"
            (MakeOptions {namespace = Just "BlogApi", targetDir = ".", force = True, dialect = DialectSqlite})
        )

    parseArgs ["make:repository", "Post"] `shouldBe` Right (CmdMakeRepository "Post" defaultMakeOptions)
    parseArgs ["make:migration", "create_posts"] `shouldBe` Right (CmdMakeMigration "create_posts" defaultMakeOptions)
    parseArgs ["make:migration", "create_posts", "--dialect", "postgres"]
      `shouldBe` Right (CmdMakeMigration "create_posts" (defaultMakeOptions {dialect = DialectPostgres}))
    parseArgs ["make:resource", "Post"] `shouldBe` Right (CmdMakeResource "Post" defaultMakeOptions)
    parseArgs ["sync", "--dir", "/tmp/proj"] `shouldBe` Right (CmdSync "/tmp/proj")
    parseArgs ["dev", "-d", "/tmp/proj"] `shouldBe` Right (CmdDev "/tmp/proj")
    parseArgs ["serve"] `shouldBe` Right (CmdServe "." False)
    parseArgs ["serve", "--release", "-d", "/tmp/proj"] `shouldBe` Right (CmdServe "/tmp/proj" True)
    parseArgs ["build"] `shouldBe` Right (CmdBuild defaultBuildOptions)
    parseArgs ["build", "-r", "--dir", "/tmp/proj"]
      `shouldBe` Right (CmdBuild (BuildOptions {targetDir = "/tmp/proj", release = True}))
    parseArgs ["routes"] `shouldBe` Right (CmdRoutes ".")

  it "reports errors for missing arguments, unknown commands, and unknown flags" $ do
    parseArgs ["new"] `shouldBe` Left "Missing project name for 'new'"
    parseArgs ["make:controller"] `shouldBe` Left "Missing name argument"
    parseArgs ["make:service", "Post", "--bogus"] `shouldBe` Left "Unknown option: --bogus"
    parseArgs ["new", "app", "--dialect", "mysql"] `shouldBe` Left "Unknown dialect 'mysql' (expected: sqlite or postgres)"
    parseArgs ["unknown:cmd"] `shouldBe` Left "Unknown command: unknown:cmd"

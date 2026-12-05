module Ask.Cli.NamingSpec (spec) where

import Ask.Cli.Naming
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Ask.Cli.Naming" $ do
  it "validates identifiers and rejects path traversal or invalid characters" $ do
    validateName "UserProfile" `shouldBe` Right "UserProfile"
    validateName "my-blog_v2" `shouldBe` Right "my-blog_v2"
    validateName "  " `shouldBe` Left "Name must not be empty"
    validateName "../evil" `shouldBe` Left "Name must not contain path separators or '..'"
    validateName "a/b" `shouldBe` Left "Name must not contain path separators or '..'"
    validateName "123abc" `shouldBe` Left "Name must start with an ASCII letter"
    validateName "bad$name" `shouldBe` Left "Name may only contain ASCII letters, digits, '_' or '-'"

  it "converts between PascalCase, camelCase, snake_case, and kebab-case" $ do
    toPascalCase "todo_item" `shouldBe` "TodoItem"
    toPascalCase "my-blog-api" `shouldBe` "MyBlogApi"
    toCamelCase "todo_item" `shouldBe` "todoItem"
    toSnakeCase "TodoItem" `shouldBe` "todo_item"
    toSnakeCase "HTTPServer" `shouldBe` "http_server"
    toKebabCase "TodoItem" `shouldBe` "todo-item"

  it "strips role suffixes cleanly without emptying exact matches" $ do
    stripRoleSuffix "Controller" "UserController" `shouldBe` "User"
    stripRoleSuffix "Controller" "User" `shouldBe` "User"
    stripRoleSuffix "Service" "todo_service" `shouldBe` "Todo"
    stripRoleSuffix "Controller" "Controller" `shouldBe` "Controller"

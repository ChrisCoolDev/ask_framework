module Ask.Db.QueryBuilderSpec (spec) where

import Ask.Db.QueryBuilder
import Ask.Db.Types (SqlDialect (..), SqlValue (..))
import Data.Function ((&))
import Data.Text (Text)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Ask.Db.QueryBuilder" $ do
  it "renders SELECT queries for both SqliteDialect and PostgresDialect" $ do
    let q =
          fromTable "todos"
            & selectCols ["id", "title"]
            & whereEq "done" False
            & whereLike "title" "%ask%"
            & whereNull "deleted_at"
            & orderByCol "created_at" Desc
            & orderByCol "id" Asc
            & limitRows 5
            & offsetRows 10

    renderSelect SqliteDialect q
      `shouldBe` ( "SELECT \"id\", \"title\" FROM \"todos\" WHERE \"done\" = ? AND \"title\" LIKE ? AND \"deleted_at\" IS NULL ORDER BY \"created_at\" DESC, \"id\" ASC LIMIT 5 OFFSET 10"
                 , [SqlBool False, SqlText "%ask%"]
                 )

    renderSelect PostgresDialect q
      `shouldBe` ( "SELECT \"id\", \"title\" FROM \"todos\" WHERE \"done\" = $1 AND \"title\" LIKE $2 AND \"deleted_at\" IS NULL ORDER BY \"created_at\" DESC, \"id\" ASC LIMIT 5 OFFSET 10"
                 , [SqlBool False, SqlText "%ask%"]
                 )

  it "quotes reserved identifiers safely" $ do
    let q = whereEq "user" ("chris" :: Text) (fromTable "order")
    renderSelect SqliteDialect q
      `shouldBe` ( "SELECT * FROM \"order\" WHERE \"user\" = ?"
                 , [SqlText "chris"]
                 )
    quoteIdent "a\"b" `shouldBe` "\"a\"\"b\""

  it "renders INSERT, UPDATE (continuous $N numbering), and DELETE" $ do
    let insCols = [("title", SqlText "Write docs"), ("done", SqlBool False)]
    renderInsert SqliteDialect "todos" insCols
      `shouldBe` ( "INSERT INTO \"todos\" (\"title\", \"done\") VALUES (?, ?)"
                 , [SqlText "Write docs", SqlBool False]
                 )
    renderInsert PostgresDialect "todos" insCols
      `shouldBe` ( "INSERT INTO \"todos\" (\"title\", \"done\") VALUES ($1, $2)"
                 , [SqlText "Write docs", SqlBool False]
                 )

    let updAssigns = [("title", SqlText "Updated"), ("done", SqlBool True)]
        updConds = [CondEq "id" (SqlInteger 42), CondIsNotNull "created_at"]
    renderUpdate SqliteDialect "todos" updAssigns updConds
      `shouldBe` ( "UPDATE \"todos\" SET \"title\" = ?, \"done\" = ? WHERE \"id\" = ? AND \"created_at\" IS NOT NULL"
                 , [SqlText "Updated", SqlBool True, SqlInteger 42]
                 )
    renderUpdate PostgresDialect "todos" updAssigns updConds
      `shouldBe` ( "UPDATE \"todos\" SET \"title\" = $1, \"done\" = $2 WHERE \"id\" = $3 AND \"created_at\" IS NOT NULL"
                 , [SqlText "Updated", SqlBool True, SqlInteger 42]
                 )

    renderDelete PostgresDialect "todos" [CondGte "priority" (SqlInteger 3)]
      `shouldBe` ( "DELETE FROM \"todos\" WHERE \"priority\" >= $1"
                 , [SqlInteger 3]
                 )

  it "renders SELECT COUNT(*) reusing WHERE while stripping ORDER BY, LIMIT, and OFFSET" $ do
    let q =
          fromTable "books"
            & selectCols ["id", "name"]
            & whereEq "published" True
            & orderByCol "id" Desc
            & limitRows 10
            & offsetRows 20

    renderCount SqliteDialect q
      `shouldBe` ("SELECT COUNT(*) FROM \"books\" WHERE \"published\" = ?", [SqlBool True])
    renderCount PostgresDialect q
      `shouldBe` ("SELECT COUNT(*) FROM \"books\" WHERE \"published\" = $1", [SqlBool True])

  it "renders INSERT ... RETURNING for both SqliteDialect and PostgresDialect" $ do
    let insCols = [("title", SqlText "Ask")]
    renderInsertReturning SqliteDialect "books" insCols ["id"]
      `shouldBe` ("INSERT INTO \"books\" (\"title\") VALUES (?) RETURNING \"id\"", [SqlText "Ask"])
    renderInsertReturning PostgresDialect "books" insCols ["id", "title"]
      `shouldBe` ("INSERT INTO \"books\" (\"title\") VALUES ($1) RETURNING \"id\", \"title\"", [SqlText "Ask"])
    renderInsertReturning PostgresDialect "books" insCols []
      `shouldBe` ("INSERT INTO \"books\" (\"title\") VALUES ($1)", [SqlText "Ask"])

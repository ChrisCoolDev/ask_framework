module TodoApi.Database.Migrations
  ( todoMigrations
  ) where

import Ask (Migration (..))

todoMigrations :: [Migration]
todoMigrations =
  [ Migration
      { version = "001_create_todos_table"
      , upSql =
          "CREATE TABLE IF NOT EXISTS todos (\n\
          \  id INTEGER PRIMARY KEY AUTOINCREMENT,\n\
          \  title TEXT NOT NULL,\n\
          \  description TEXT,\n\
          \  completed INTEGER NOT NULL DEFAULT 0\n\
          \);"
      , downSql = "DROP TABLE IF EXISTS todos;"
      }
  ]

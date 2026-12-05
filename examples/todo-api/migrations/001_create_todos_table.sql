-- Migration: create_todos_table

-- +ask Up
CREATE TABLE IF NOT EXISTS "todos" (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  title TEXT NOT NULL,
  description TEXT,
  completed INTEGER NOT NULL DEFAULT 0
);

-- +ask Down
DROP TABLE IF EXISTS "todos";

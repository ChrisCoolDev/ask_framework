# Revision history for ask-db-sqlite

## 0.1.0.0 -- 2026-12-07

* Initial release.
* Thread-safe SQLite backend built on `direct-sqlite` with WAL mode, foreign key enforcement, and busy timeout configuration.
* Atomic `BEGIN IMMEDIATE` transactions, `openSqliteDb`, `withSqliteDb`, `sqliteFromEnv`, and `sqliteInMemory`.

# Revision history for ask-db-sqlite

## 0.1.0.0 -- 2026-12-09

* Initial release.
* Thread-safe SQLite backend built on `direct-sqlite` with WAL mode, foreign key enforcement, busy timeout configuration, parallel read-only WAL connection pool (`readerPoolSize`), and per-connection prepared statement caching (`statementCacheSize`).
* Atomic `BEGIN IMMEDIATE` transactions with nested `SAVEPOINT` support (`TxRegistry`), `Vector`-backed `SqlRow` results, `SqlNumeric`/`SqlTimestamp`/`SqlUuid`/`SqlJson` encoding/decoding, `openSqliteDb`, `withSqliteDb`, `sqliteFromEnv`, and `sqliteInMemory`.

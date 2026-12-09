# Revision history for ask-db

## 0.1.0.0 -- 2026-12-09

* Initial release.
* Backend-agnostic `DbHandle` / `DbConnection` abstractions and `AskM` helpers (`withDb`, `inTransaction`, `dbQuery`, `dbQueryOne`, `dbExecute`) with re-entrant transaction registry and nested savepoints (`TxRegistry`, `withNestedSavepoint`).
* `Vector`-backed `SqlRow` (`O(1)` `col`, `sqlRow`), typed `SqlValue` / `FromSqlRow` decoding, and support for `SqlNumeric`, `SqlTimestamp`, `SqlUuid`, and `SqlJson`.
* Multi-dialect `Text.Lazy.Builder` SQL `QueryBuilder` (SQLite and PostgreSQL) including `INSERT ... RETURNING` (`renderInsertReturning`, `runInsertReturning`, `runInsertReturningId`), `CondIn`/`whereIn`, `escapeLikePattern`, `whereContains`, and `paginate` / `runPaginate`.
* Versioned `.sql` migration runner (`-- +ask Up` / `-- +ask Down`) with PostgreSQL transactional advisory locking (`pg_advisory_xact_lock`).

# Revision history for ask-db

## 0.1.0.0 -- 2026-12-07

* Initial release.
* Backend-agnostic `DbHandle` / `DbConnection` abstractions and `AskM` helpers (`withDb`, `inTransaction`, `dbQuery`, `dbQueryOne`, `dbExecute`).
* Typed `SqlValue` / `FromSqlRow` / `col` decoding.
* Multi-dialect SQL `QueryBuilder` (SQLite and PostgreSQL) including `INSERT ... RETURNING` (`renderInsertReturning`, `runInsertReturning`, `runInsertReturningId`) and `paginate` / `runPaginate`.
* Versioned `.sql` migration runner (`-- +ask Up` / `-- +ask Down`) with PostgreSQL transactional advisory locking (`pg_advisory_xact_lock`).

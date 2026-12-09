# Revision history for ask-db-postgres

## 0.1.0.0 -- 2026-12-09

* Initial release.
* Striped multi-core PostgreSQL connection pool built on `postgresql-libpq` and `resource-pool`.
* Connection health checks, atomic transactions with nested `SAVEPOINT` support and rollback handling, fast `ByteString` codec (`int64Dec`/`doubleDec`, `O(n)` `bytea` decoding, `Vector` row extraction), PostgreSQL OIDs for `SqlNumeric` (1700), `SqlTimestamp` (1114/1184), `SqlUuid` (2950), and `SqlJson` (114/3802), and environment configuration (`postgresFromEnv`, `postgresConfigFromEnv`).

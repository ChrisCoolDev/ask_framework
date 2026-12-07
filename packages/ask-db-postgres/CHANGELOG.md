# Revision history for ask-db-postgres

## 0.1.0.0 -- 2026-12-07

* Initial release.
* Striped multi-core PostgreSQL connection pool built on `postgresql-libpq` and `resource-pool`.
* Connection health checks, atomic transactions with rollback handling, typed parameter/field encoding (`SqlValue`), and environment configuration (`postgresFromEnv`, `postgresConfigFromEnv`).

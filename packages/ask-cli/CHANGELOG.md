# Revision history for ask-cli

## 0.1.0.0 -- 2026-12-07

* Initial release.
* Artisan-style CLI (`ask`) for scaffolding projects (`new`), generating resources (`make:resource`, `make:controller`, `make:service`, `make:repository`, `make:migration`), auto-wiring providers/routes, and syncing `.cabal` modules (`sync`).
* Development and production build/run commands (`dev` with `-O0`, `build [--release]`, `serve [--release]`, `routes`).
* Portable generated repositories using `runInsertReturningId` and `genericToEncoding` JSON serialization.

# Revision history for ask-cli

## 0.1.0.0 -- 2026-12-09

* Initial release.
* Artisan-style CLI (`ask`) for scaffolding Hackage-ready projects (`new`, `ask >=0.1 && <0.2`) and generating Controllers, Services, Repositories, Domains, and SQL migrations (`make:resource`, `make:controller`, `make:service`, `make:repository`, `make:migration`), auto-wiring providers/routes, and syncing `.cabal` modules (`sync`).
* Multi-dialect scaffolding via `--dialect <sqlite|postgres>` on `new`, `make:migration`, and `make:resource`.
* Development and production build/run commands (`dev` with `-O0`, `build [--release]`, `serve [--release]`, `routes`).
* Portable generated repositories using `runInsertReturningId` and `genericToEncoding` JSON serialization.

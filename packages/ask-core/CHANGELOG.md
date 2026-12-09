# Revision history for ask-core

## 0.1.0.0 -- 2026-12-09

* Initial release.
* `AskM` (`ReaderT env IO` + `MonadUnliftIO`), compile-time `Has` dependency injection, and runtime Laravel-style IoC `Container` / `ContainerBuilder` with boot-time dependency validation (`DependencyCheck`, `requireDep`, `validateContainer`, `validateContainerIO`).
* `.env` and process environment configuration (`Config`, `loadConfig`, typed getters).
* Typed `HttpError` exceptions and `abort*` / `orAbort*` helpers.
* Pagination primitives (`PageRequest`, `PageMeta`, `Paginated`).
* Structured text and JSON logging (`Logger`, `mkMemoryLogger`, non-blocking `fast-logger` via `withFastLogger`, 1-second UTC cache `newUtcTimeCache`, and `Builder`-based `formatLogTextBuilder`, `formatLogJsonBuilder`, and `emitFast`).

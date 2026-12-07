# Revision history for ask-http

## 0.1.0.0 -- 2026-12-07

* Initial release.
* Segment Trie / Radix router with Laravel-style DSL (`get`, `post`, `group`, `apiResource`) and 404/405 handling.
* Onion middleware pipeline (`requestLoggerMiddleware` with monotonic timing and 500 error logging, `corsMiddleware`, `bearerAuthMiddleware`).
* Typed per-request `RequestAttributes` vault (`withAttribute`, `attribute`, `requireAttribute`, `deleteAttribute`).
* Lazy request body reading (`fromWaiRequestLazy`), O(1)-RAM streaming uploads (`streamBodyWithLimit`, `saveBodyToFile`), and streaming / SSE / zero-copy file responses (`streamResponse`, `sseResponse`, `fileResponse`).
* WAI/Warp adapter (`ServerConfig`, `warpSettingsFromConfig`) with request timeouts and `SIGTERM`/`SIGINT` graceful shutdown.

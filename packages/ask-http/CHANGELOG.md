# Revision history for ask-http

## 0.1.0.0 -- 2026-12-09

* Initial release.
* Segment Trie / Radix router with Laravel-style DSL (`get`, `post`, `head_`, automatic `HEAD -> GET` fallback, `group`, `apiResource`), per-leaf `:param` names, and 404/405 handling.
* Onion middleware pipeline (`requestLoggerMiddleware` with monotonic timing and 500 error logging, `corsMiddleware` with `allowCredentials`/`exposedHeaders` and custom `ExceptionHandler` propagation on 500s, `exceptionHandlerMiddleware`, `bearerAuthMiddleware`).
* Production HTTP middleware and API tooling: `Ask.Http.Security` (`securityHeadersMiddleware`, STM sliding-window `newRateLimitMiddleware`, `compressionMiddleware`), `Ask.Http.Jwt` (`signJwtHs256`, `verifyJwtHs256`, `jwtAuthMiddleware`), and `Ask.Http.OpenApi` (`generateOpenApiSpec`, `openApiJsonHandler`, `swaggerUiHandler`).
* Typed per-request `RequestAttributes` vault (`withAttribute`, `attribute`, `requireAttribute`, `deleteAttribute`).
* Lazy request body reading (`fromWaiRequestLazy`), `StreamBuilder` (`Wai.responseBuilder`), hoisted middleware pipeline, O(1)-RAM streaming uploads (`streamBodyWithLimit`, `saveBodyToFile`), and streaming / SSE / zero-copy file responses (`streamResponse`, `sseResponse`, `fileResponse`).
* WAI/Warp adapter (`ServerConfig`, `warpSettingsFromConfig`) with request timeouts and `SIGTERM`/`SIGINT` graceful shutdown.

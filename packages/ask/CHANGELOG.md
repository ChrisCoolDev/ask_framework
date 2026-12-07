# Revision history for ask

## 0.1.0.0 -- 2026-12-07

* Initial release.
* Umbrella facade module `Ask` re-exporting `Ask.Core`, `Ask.Validation`, `Ask.Http`, `Ask.Db`, and `Ask.Application`.
* Declarative `Ask.Application` builder (`configureApp`, `ServiceProvider`, `runApp`, `withBootedApp`) with server/logging configuration (`useHost`, `useMaxBodyBytes`, `useRequestTimeout`, `useGracefulShutdownTimeout`, `useLogFormat`, `useLogLevel`) and automatic SQL migration loading.

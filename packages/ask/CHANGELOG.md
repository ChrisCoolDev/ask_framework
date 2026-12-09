# Revision history for ask

## 0.1.0.0 -- 2026-12-09

* Initial release.
* Umbrella facade module `Ask` re-exporting `Ask.Core`, `Ask.Validation`, `Ask.Http`, `Ask.Db`, and `Ask.Application`.
* Declarative `Ask.Application` builder (`configureApp`, `ServiceProvider`, `requireDependency`, `useRoutesWith` zero-lookup route factories, `runApp`, `withBootedApp`) with server/logging configuration (`useHost`, `useMaxBodyBytes`, `useRequestTimeout`, `useGracefulShutdownTimeout`, `useLogFormat`, `useLogLevel`) and automatic SQL migration loading.

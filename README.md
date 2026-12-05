# Ask

An API-first, Laravel-inspired Haskell web framework built on `ReaderT` + Handles and WAI/Warp.

## Monorepo Packages

- `packages/ask-core`: `AskM` (`ReaderT env IO`), dependency injection (`Has` / Handles), configuration, structured logging, and HTTP exceptions (`abort`).
- `packages/ask-validation`: Declarative `Applicative` validation collecting field errors for HTTP 422 responses.
- `packages/ask-http`: Request/Response types, Radix Tree router, middleware pipeline, exception handler, and WAI/Warp adapter.
- `packages/ask-db`: Database backend abstractions, connection pools, transactions, migrations, and repository helpers.
- `packages/ask-db-sqlite`: SQLite driver implementation.
- `packages/ask`: Umbrella facade package re-exporting `Ask.Core`, `Ask.Validation`, `Ask.Http`, and `Ask.Db`.
- `packages/ask-cli`: `ask` CLI (`--version`, generators, migrations).
- `examples/todo-api`: Reference CRUD API built with Ask.

## Quickstart (Docker)

Requires Docker and Docker Compose.

```sh
# 1. Build the GHC 9.10 development image
make build-image

# 2. Populate the Hackage package index
make update

# 3. Compile all packages and test suites
make build

# 4. Run all test suites
make test

# 5. Open an interactive shell inside the container
make shell
```

## Running the Reference Example (`todo-api`)

```sh
# Print registered routes
docker compose run --rm dev cabal run -v0 todo-api -- --routes

# Start the HTTP server on port 8080 (with SQLite migrations)
make run-example
```

## Ask CLI (`ask`)

```sh
# Show CLI help
make cli ARGS="help"

# Scaffold a full resource (Domain, Repository, Service, Controller, Migration)
make cli ARGS="make:resource Post --namespace MyApp"

# Scaffold a new Ask project
make cli ARGS="new my-api"
```

## Installing & Using Ask

### Install the `ask` CLI locally

```sh
git clone https://github.com/ChrisCoolDev/ask_framework.git
cd ask_framework
cabal install exe:ask
```

### Use Ask in an external Haskell project

Projects generated with `ask new my-api` automatically include a `cabal.project` pointing at Ask's packages:

```cabal
packages: .

source-repository-package
  type: git
  location: https://github.com/ChrisCoolDev/ask_framework.git
  tag: v0.1.0
  subdir:
    packages/ask-core
    packages/ask-validation
    packages/ask-http
    packages/ask-db
    packages/ask-db-sqlite
    packages/ask
```

## Contributing

Contributions are welcome! Please read [CONTRIBUTING.md](CONTRIBUTING.md) for the Docker setup, branching workflow, and code standards.


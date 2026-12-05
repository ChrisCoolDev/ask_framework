# Contributing to Ask

Thank you for your interest in contributing to **Ask**!

## Development Setup (Docker)

You do not need GHC or Cabal installed locally — everything runs inside the Dockerized toolchain (`GHC 9.10.3`).

```sh
# 1. Build the development image
make build-image

# 2. Populate the Hackage index (cached in a Docker volume)
make update

# 3. Build all packages and test suites
make build

# 4. Run all test suites
make test

# 5. Open an interactive shell inside the container
make shell
```

## Branching & Pull Request Workflow

1. **`main` stays green**: `main` must always compile with zero warnings and pass all tests.
2. **Fork & branch**: fork the repository, then create a short-lived branch from `main` using a descriptive prefix:
   - `feat/<name>` for new features
   - `fix/<name>` for bug fixes
   - `chore/<name>` for tooling, CI, or maintenance
   - `docs/<name>` for documentation updates
3. **Commit messages**: follow [Conventional Commits](https://www.conventionalcommits.org/) (`feat:`, `fix:`, `chore:`, `docs:`, `test:`, `refactor:`).
4. **Test before opening a PR**:
   - Ensure `make build` succeeds with zero GHC warnings (`-Werror` is enforced in CI).
   - Ensure `make test` passes all Hspec suites, and add tests for any new behavior.
5. **Open a Pull Request** targeting `main` and fill out the PR template.

## Code Standards

- **Language & extensions**: `GHC2021` with `OverloadedStrings`, `OverloadedRecordDot`, `DuplicateRecordFields`, and `NoFieldSelectors`.
- **Warnings**: all packages compile with `-Wall` and CI enforces `--ghc-options="-Werror"`.
- **Acyclic dependencies**: keep package boundaries clean (`ask-core` → `ask-validation` / `ask-db` → `ask-http` / `ask-db-sqlite` → `ask`).
- **Tests**: write clear Hspec specs under each package's `test/` directory.

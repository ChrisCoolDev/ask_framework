.PHONY: build-image update build test cli run-example repl shell clean

build-image:
	docker compose build

update:
	docker compose run --rm dev cabal update

build:
	docker compose run --rm dev cabal build all

test:
	docker compose run --rm dev cabal test all --test-show-details=direct

cli:
	docker compose run --rm dev cabal run exe:ask -- $(ARGS)

run-example:
	docker compose run --rm --service-ports dev cabal run todo-api

repl:
	docker compose run --rm dev cabal repl $(or $(PKG),ask-core)

shell:
	docker compose run --rm dev bash

clean:
	docker compose run --rm dev cabal clean

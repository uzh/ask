.PHONY: build test test-unit test-mariadb test-postgres format format-check doc lint-opam deps clean help

OPAM_EXEC := opam exec --

# veins is not on opam-repository yet, so `deps` pins it. CI and postCreate.sh use `make deps`,
# which keeps this the only place that names the version.
VEINS_PIN ?= git+https://github.com/uzh/veins.git#0.3.1

## Build the libraries and tests (warnings are errors in the dev profile)
build:
	$(OPAM_EXEC) dune build @all

## Run all tests (set MARIADB_URL / POSTGRES_URL, or use the devcontainer's `make`)
test:
	$(OPAM_EXEC) dune test

## Run the tests that need no database: unit tests and compile-fail typing cases
test-unit:
	$(OPAM_EXEC) dune build @test/unit/runtest @test/typing/runtest

## Run ask's and the integrator's suites on MariaDB (needs MARIADB_URL)
test-mariadb:
	$(OPAM_EXEC) dune build @test/mariadb/runtest

## Run ask's and the integrator's suites on PostgreSQL (needs POSTGRES_URL)
test-postgres:
	$(OPAM_EXEC) dune build @test/postgresql/runtest

## Format all source files in place
format:
	$(OPAM_EXEC) dune fmt

## Check formatting without modifying files (mirrors CI)
format-check:
	$(OPAM_EXEC) dune build @fmt

## Build the odoc documentation
doc:
	$(OPAM_EXEC) dune build @doc
	@echo "Docs at _build/default/_doc/_html/index.html"

## Validate the .opam files (mirrors CI)
lint-opam:
	$(OPAM_EXEC) opam lint *.opam

## Pin veins and install the dependencies (including test and doc dependencies)
deps:
	opam pin add --no-action --yes veins "$(VEINS_PIN)"
	opam install . --deps-only --with-test --with-doc --yes

## Remove build artefacts
clean:
	$(OPAM_EXEC) dune clean

## List the targets
help:
	@awk '/^## / { d = substr($$0, 4); next } /^[a-z-]+:/ && d { sub(/:.*/, ""); printf "  %-14s %s\n", $$0, d } { d = "" }' Makefile

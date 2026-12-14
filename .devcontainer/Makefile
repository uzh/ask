# Devcontainer Makefile: delegates to the workspace root Makefile with the database URLs
# pre-set to match the docker-compose service hostnames.
#
#   make -f .devcontainer/Makefile test      (postCreate.sh aliases `make` to this)
#
# Every URL points at the dedicated `ask_test` database (created by init-*/01.sql): the test
# setup drops every table of the database it is given.

ROOT := $(dir $(abspath $(lastword $(MAKEFILE_LIST))))..

# The owner: the test setup drops and re-creates the schema with it.
MARIADB_URL  ?= mariadb://admin:password@database-mariadb/ask_test
POSTGRES_URL ?= postgresql://root:root@database-postgres/ask_test

# One database user per role (created by init-*/01.sql). The writer has row grants only, like
# QLU's production user, so a statement QLU could not run fails here too. Unset, every role
# connects as the owner above.
MARIADB_READER_URL   ?= mariadb://ask_reader:reader@database-mariadb/ask_test
MARIADB_WRITER_URL   ?= mariadb://ask_writer:writer@database-mariadb/ask_test
MARIADB_MIGRATOR_URL ?= mariadb://ask_migrator:migrator@database-mariadb/ask_test
POSTGRES_READER_URL   ?= postgresql://ask_reader:reader@database-postgres/ask_test
POSTGRES_WRITER_URL   ?= postgresql://ask_writer:writer@database-postgres/ask_test
POSTGRES_MIGRATOR_URL ?= postgresql://ask_migrator:migrator@database-postgres/ask_test

export MARIADB_URL POSTGRES_URL
export MARIADB_READER_URL MARIADB_WRITER_URL MARIADB_MIGRATOR_URL
export POSTGRES_READER_URL POSTGRES_WRITER_URL POSTGRES_MIGRATOR_URL

# Forward the goals to the root Makefile (no goal: test, against both database containers).
# They are phony here, so a goal named like a path runs too.
GOALS := $(or $(MAKECMDGOALS),test)
.PHONY: $(GOALS)
$(GOALS):
	$(MAKE) -C $(ROOT) $@

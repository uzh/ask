# Runs the root Makefile with the database URLs of the docker-compose services.
#
#   make -f .devcontainer/Makefile test      (postCreate.sh aliases `make` to this)
#
# Every URL names `ask_test` (from init-*/01.sql): the test setup drops all its tables.

ROOT := $(dir $(abspath $(lastword $(MAKEFILE_LIST))))..

# The owner: the test setup drops and re-creates the schema with it.
MARIADB_URL  ?= mariadb://admin:password@database-mariadb/ask_test
POSTGRES_URL ?= postgresql://root:root@database-postgres/ask_test

# One user per role (from init-*/01.sql). The writer has row grants only, like a production
# user, so statements that would fail in production fail here too. Unset roles connect as the owner.
MARIADB_READER_URL   ?= mariadb://ask_reader:reader@database-mariadb/ask_test
MARIADB_WRITER_URL   ?= mariadb://ask_writer:writer@database-mariadb/ask_test
MARIADB_MIGRATOR_URL ?= mariadb://ask_migrator:migrator@database-mariadb/ask_test
POSTGRES_READER_URL   ?= postgresql://ask_reader:reader@database-postgres/ask_test
POSTGRES_WRITER_URL   ?= postgresql://ask_writer:writer@database-postgres/ask_test
POSTGRES_MIGRATOR_URL ?= postgresql://ask_migrator:migrator@database-postgres/ask_test

export MARIADB_URL POSTGRES_URL
export MARIADB_READER_URL MARIADB_WRITER_URL MARIADB_MIGRATOR_URL
export POSTGRES_READER_URL POSTGRES_WRITER_URL POSTGRES_MIGRATOR_URL

# Forward the goals to the root Makefile (default: test). Phony, so a goal named like a path
# still runs.
GOALS := $(or $(MAKECMDGOALS),test)
.PHONY: $(GOALS)
$(GOALS):
	$(MAKE) -C $(ROOT) $@

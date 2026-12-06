REBAR ?= rebar3
DOCKER ?= docker

# Images are pinned to exact versions and multi-arch index digests (verified on
# Docker Hub); override any of them on the command line to try other versions.
# Erlang/OTP image used by the docker-* targets (no local Erlang required); it
# bundles rebar3 3.27.0, while CI installs rebar3 3.28.0.
OTP_IMAGE ?= erlang:29.1.3.0@sha256:f495329a673a3d1a29b34f086afc71eb0188d32d0b4603af735a734206039616
# Disposable test databases. Defaults are the versions exercised in CI.
IMAGE_POSTGRES ?= postgres:19.0-alpine@sha256:cac45fb483caee3668946088a1c0532db89d5285c28dbfeac889b4068296e06f
IMAGE_MYSQL ?= mysql:8.4.13@sha256:dda33f32f0a2dce4cdbf3ffc3ea4db2a99d8f3fa4f22ad41986995f5b9fa46e5

CONTAINER_POSTGRES ?= postgres-migration-test-container
CONTAINER_MYSQL ?= mysql-migration-test-container
CONTAINER_BUILD ?= pure-migrations-build-container
# Test databases are published on the loopback interface only.
DB_BIND ?= 127.0.0.1
DB_WAIT_SECONDS ?= 120

REBAR_BASE_DIR ?= _build
export REBAR_BASE_DIR

# Targets have order-dependent side effects (clean/compile/test/cover share
# _build, db-down/db-up share containers): never run them in parallel.
.NOTPARALLEL:

.PHONY: all ci local docker-local docker-all clean compile code-checks dialyzer lint \
	test cover hex-build postgres-up postgres-wait postgres-down mysql-up mysql-wait \
	mysql-down db-up db-bounce db-down

all: clean code-checks test cover

# Entry point for CI: the workflow starts the databases with `make db-up` first.
ci: all

# Full local cycle with Erlang/OTP and rebar3 installed on the host.
# Databases are removed afterwards even if startup or the build fails;
# the exit status is that of the first failing step.
local:
	$(MAKE) db-bounce && $(MAKE) all; status=$$?; $(MAKE) db-down; exit $$status

# Same cycle with only Docker installed: runs `make all` inside $(OTP_IMAGE).
docker-local:
	$(MAKE) db-bounce && $(MAKE) docker-all; status=$$?; $(MAKE) db-down; exit $$status

# Shares the network namespace of the PostgreSQL container, so the build sees
# both databases on localhost exactly like CI and the host-based `local` target.
# Build output and the rebar3/Hex cache stay under _build, one directory per image.
DOCKER_BUILD_DIR = /src/_build/docker-$(subst :,-,$(firstword $(subst @, ,$(OTP_IMAGE))))
docker-all:
	$(DOCKER) run --rm --name $(CONTAINER_BUILD) \
	--network container:$(CONTAINER_POSTGRES) \
	--user "$$(id -u):$$(id -g)" -e HOME=/tmp \
	-v "$(CURDIR)":/src -w /src \
	-e REBAR_BASE_DIR=$(DOCKER_BUILD_DIR) \
	-e REBAR_CACHE_DIR=$(DOCKER_BUILD_DIR)-cache \
	$(OTP_IMAGE) make all

clean:
	$(REBAR) clean
	rm -rf $(REBAR_BASE_DIR)/default/lib/pure_migrations
	rm -rf $(REBAR_BASE_DIR)/test/lib/pure_migrations

compile:
	$(REBAR) compile

code-checks: dialyzer lint

dialyzer: compile
	$(REBAR) dialyzer

lint:
	$(REBAR) lint

test: compile
	$(REBAR) as test do ct -v

cover:
	$(REBAR) as test cover --min_coverage=100 -v

# Builds the Hex package tarball locally (never publishes); the tarball is
# written to $(REBAR_BASE_DIR)/default/lib/pure_migrations/hex/.
hex-build:
	$(REBAR) hex build package

# PostgreSQL also publishes the MySQL port: the MySQL container joins its
# network namespace (see mysql-up), so both databases share one localhost.
# --auth-host makes loopback TCP clients authenticate with SCRAM-SHA-256 (the
# PostgreSQL default password method) instead of the image's loopback trust.
postgres-up:
	$(DOCKER) run --name $(CONTAINER_POSTGRES) \
	-p $(DB_BIND):5432:5432 \
	-p $(DB_BIND):3306:3306 \
	-e POSTGRES_PASSWORD=puremigration \
	-e POSTGRES_USER=puremigration \
	-e POSTGRES_DB=puremigration \
	-e POSTGRES_INITDB_ARGS=--auth-host=scram-sha-256 \
	-d $(IMAGE_POSTGRES)

# Polls a readiness probe inside a database container; gives up (printing the
# container log tail) after $(DB_WAIT_SECONDS) attempts or once it stopped.
# $(call db_wait,<container>,<probe command>)
db_wait = i=0; until $(DOCKER) exec $(1) $(2); do \
	  i=$$((i+1)); \
	  if [ $$i -ge $(DB_WAIT_SECONDS) ] || \
	     [ "$$($(DOCKER) inspect -f '{{.State.Running}}' $(1) 2>/dev/null)" != true ]; then \
	    echo "$(1) is not ready, last log lines:"; $(DOCKER) logs --tail 50 $(1); exit 1; \
	  fi; \
	  echo "$(1) starting, waiting 1 second..."; sleep 1; \
	done

# TCP probe on 127.0.0.1: the image's init-time server listens on the unix socket only.
postgres-wait:
	@$(call db_wait,$(CONTAINER_POSTGRES),pg_isready -q -h 127.0.0.1 -U puremigration -d puremigration)

# -v also removes the image's anonymous data volume.
postgres-down:
	-$(DOCKER) rm -fv $(CONTAINER_POSTGRES)

mysql-up:
	$(DOCKER) run --name $(CONTAINER_MYSQL) \
	--network container:$(CONTAINER_POSTGRES) \
	-e MYSQL_ALLOW_EMPTY_PASSWORD=true \
	-e MYSQL_USER=puremigration \
	-e MYSQL_PASSWORD=puremigration \
	-e MYSQL_DATABASE=puremigration \
	-d $(IMAGE_MYSQL)

# TCP probe on 127.0.0.1: the image's init-time server runs with networking disabled.
mysql-wait:
	@$(call db_wait,$(CONTAINER_MYSQL),mysqladmin ping -h 127.0.0.1 -upuremigration -ppuremigration --silent 2>/dev/null)

mysql-down:
	-$(DOCKER) rm -fv $(CONTAINER_MYSQL)

db-up: postgres-up mysql-up postgres-wait mysql-wait

db-bounce: db-down db-up

db-down: mysql-down postgres-down

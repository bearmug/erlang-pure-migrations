# Erlang ❤ pure database migrations
![](./logo.png)
> PostgreSQL | MySQL version control engine. Applies effects deliberately.

[![CI](https://github.com/bearmug/erlang-pure-migrations/actions/workflows/ci.yml/badge.svg?branch=master)](https://github.com/bearmug/erlang-pure-migrations/actions/workflows/ci.yml)
[![Hex.pm](https://img.shields.io/hexpm/v/pure_migrations.svg)](https://hex.pm/packages/pure_migrations)

Migrate your PostgreSQL or MySQL database from Erlang code with no effort.
This amazing toolkit has [one and only](https://en.wikipedia.org/wiki/Unix_philosophy)
purpose - consistently upgrade database schema, using Erlang stack and
plain SQL. Feel free to run it with any PostgreSQL/MySQL Erlang library (and see
several ready-to-use examples below). As an extra - do this in
"no side-effects" mode.

# Table of contents
- [Current limitations](#current-limitations)
- [Quick start](#quick-start)
  * [Compatibility table](#compatibility-table)
  * [Concurrent migrations](#concurrent-migrations)
  * [FAQ](#faq)
    + [Is it possible to have integration against custom version of PostgreSQL or MySQL?](#is-it-possible-to-have-integration-against-custom-version-of-postgresql-or-mysql)
    + [Why there are no integrations in production code?](#why-there-are-no-integrations-in-production-code)
    + [What is the idea behind strict migration scripts numbering?](#what-is-the-idea-behind-strict-migration-scripts-numbering)
  * [Live integrations](#live-integrations)
    + [PostgreSQL and epgsql/epgsql](#postgresql-and-epgsqlepgsql)
      - [Onboarding comments](#onboarding-comments)
      - [Code sample](#code-sample)
    + [PostgreSQL and processone/p1_pgsql](#postgresql-and-processonep1_pgsql)
      - [Onboarding comments](#onboarding-comments-1)
      - [Code sample](#code-sample-1)
    + [MySQL and mysql-otp/mysql-otp](#mysql-and-mysql-otpmysql-otp)
      - [Onboarding comments](#onboarding-comments-2)
      - [Code sample](#code-sample-2)
    + [PostgreSQL and semiocast/pgsql (no longer validated)](#postgresql-and-semiocastpgsql-no-longer-validated)
- [Development](#development)
- ["No-effects" approach and tools used to achieve it](#no-effects-approach-and-tools-used-to-achieve-it)
  * [Tool #1: effects externalization](#tool-1-effects-externalization)
  * [Tool #2: make effects explicit](#tool-2-make-effects-explicit)
- [Functional programming abstractions used](#functional-programming-abstractions-used)
  * [Functions composition](#functions-composition)
  * [Functor applications](#functor-applications)
  * [Partial function applications](#partial-function-applications)
- [License](#license) 

# Current limitations
 * **up** migrations only, no **downgrade** calls available. With a
    transactional `FTx` on PostgreSQL either the whole **up** migration
    completes OK or it fails and is rolled back to the state before migration.
 * MySQL has no transactional DDL: DDL statements cause an
    [**implicit commit**](https://dev.mysql.com/doc/refman/8.4/en/implicit-commit.html),
    so a failed MySQL run keeps every script applied before the failing one
    (and their history records). Wrapping the run in `mysql:transaction/2` does
    not help: mysql-otp raises `{implicit_commit, Query}` after the first DDL
    script, which leaves that script applied but **not recorded** in the history
    table. Use the non-transactional `FTx` shown [below](#mysql-and-mysql-otpmysql-otp).
 * migrations engine **deliberately isolated from any specific
    database library**. This way engine user is free to choose from variety
    of frameworks (see tested combinations [here](#compatibility-table)) 
    and so on.
 * the history table is created (`CREATE TABLE IF NOT EXISTS`) when
    `pure_migrations:migrate/3` is called, outside of `FTx`; everything else
    runs inside `FTx` when the returned function is called.

# Quick start
Just call `pure_migrations:migrate/3` (see specification [here](src/pure_migrations.erl#L9)), providing:
 * `Path` to migration scripts folder (strictly and incrementally enumerated).
 * `FTx` transaction handler
 * `FQuery` database queries execution handler

Migration logic is idempotent and could be executed multiple times
against the same database with the same migration scripts set: scripts are
applied in numeric order and already applied ones are skipped. Concurrent
runs are a different story, see [Concurrent migrations](#concurrent-migrations).
Please see verified integrations and live code snippets below.

## Compatibility table
The library itself depends on `kernel` and `stdlib` only. Integrations below
are exercised by the [CI workflow](.github/workflows/ci.yml) on Erlang/OTP
27.3.4.20, 28.5.0.9 and 29.1.3 against PostgreSQL 19.0 and MySQL 8.4.13, plus
OTP 29.1.3 against PostgreSQL 15.20 and MySQL 9.7.4.

| Database dialect | Library | Example |
| -------------- | ------ | ------- |
| postgres  | [epgsql/epgsql:4.8.0](https://hex.pm/packages/epgsql/4.8.0) | [epgsql test](test/epgsql_migrations_SUITE.erl)
| postgres  | [processone/p1_pgsql:1.1.41](https://hex.pm/packages/p1_pgsql/1.1.41) | [p1_pgsql test](test/p1_pgsql_migrations_SUITE.erl)
| mysql     | [mysql-otp/mysql-otp:1.9.1](https://hex.pm/packages/mysql/1.9.1) | [otp_mysql test](test/otp_mysql_migrations_SUITE.erl)
| any       | any library with basic sql functional | [generic test](test/pure_migrations_SUITE.erl)

## Concurrent migrations
The engine takes no locks by itself. When several nodes may migrate the same
database at once, serialize the runs inside `FTx`:
 * PostgreSQL: take a transaction-scoped advisory lock first, e.g.
   `epgsql:squery(Conn, "SELECT pg_advisory_xact_lock(4242)")` inside
   `epgsql:with_transaction/2`. The first run applies the scripts, the others
   then see them in the history table and return `ok` without changes.
   Without such a lock overlapping runs stay consistent thanks to transactional
   DDL, but only one of them succeeds: the others fail (e.g. `unique_violation`)
   and are rolled back.
 * MySQL: take a named lock (`SELECT GET_LOCK('pure_migrations', 30)`) before
   calling the migration function and release it (`RELEASE_LOCK`) afterwards.
   Without such a lock concurrent MySQL runs are **not** safe (no transactional
   DDL, see [Current limitations](#current-limitations)).

The [epgsql](test/epgsql_migrations_SUITE.erl) and
[otp_mysql](test/otp_mysql_migrations_SUITE.erl) suites force two runs to
overlap and cover both lock patterns as well as the unlocked PostgreSQL case;
the unlocked MySQL case is not tested. The history table creation, done when
`migrate/3` is called, happens outside `FTx` and therefore outside such a lock;
it is not exercised concurrently by the tests. On a fresh database prefer
calling `migrate/3` from one node first, or retry that call if it fails.

## FAQ
### Is it possible to have integration against custom version of PostgreSQL or MySQL?
Sure! Please follow these simple steps below:
* for **local build** override the `IMAGE_POSTGRES` and/or `IMAGE_MYSQL`
  [Makefile](./Makefile) variables, e.g.
  `make docker-local IMAGE_POSTGRES=postgres:17-alpine IMAGE_MYSQL=mysql:9.7`
  (see [Development](#development)).
* for CI experiments extend the database matrix of the
  [GitHub Actions workflow](.github/workflows/ci.yml): it passes the same
  variables to the same Make targets.
### Why there are no integrations in production code?
Library production code has no third-party dependencies at all. 
Code becomes extremely lightweight and decoupled from particular
library bottlenecks. User absolutely free to choose any 
implementation (maybe one of [validated ones](#live-integrations)) 
and it's version as well.
### What is the idea behind strict migration scripts numbering?
The approach could be expressed as 2 rules:
1. Each script name has a number prefix
2. Numbers should start from 0 and increment strictly by 1

This model gives much more clarity for migrations sequence. And there
is no chance to interlace migrations accidentally. Which is the case
if multiple migrations are being developed and merged to default branch
simultaneously.

## Live integrations
### PostgreSQL and [epgsql/epgsql](https://github.com/epgsql/epgsql)
#### Onboarding comments
+ most popular out of onboarded postgres integrations
+ transactions with proper stack trace available out of the box
+ reasonably structured query responses, provided with data and its schema
- although binary strings could be very reasonable, sometimes code too
  verbose because of this
#### Code sample
<details>
  <summary>Click to expand</summary>

  ```erlang
  -include_lib("epgsql/include/epgsql.hrl").
  ...
  Conn = ?config(conn, Opts),
  MigrationCall =
    pure_migrations:migrate(
      "scripts/folder/path",
      fun(F) -> epgsql:with_transaction(Conn, fun(_) -> F() end) end,
      fun(Q) ->
        case epgsql:squery(Conn, Q) of
          {ok, [#column{name = <<"version">>}, #column{name = <<"filename">>}], Data} ->
              [{binary_to_integer(BinV), binary_to_list(BinF)} || {BinV, BinF} <- Data];
          {ok, [#column{name = <<"max">>}], [{null}]} -> -1;
          {ok, [#column{name = <<"max">>}], [{N}]} -> binary_to_integer(N);
          [{ok, _, _}, {ok, _}] -> ok;
          {ok, _, _} -> ok;
          {ok, _} -> ok;
          Default -> Default
        end
      end),
  ...
  %% more preparation steps if needed
  ...
  %% migration call
  ok = MigrationCall(),

  ```
Also see examples from live epgsql integration tests
[here](test/epgsql_migrations_SUITE.erl)
</details>

### PostgreSQL and [processone/p1_pgsql](https://github.com/processone/p1_pgsql)
#### Onboarding comments
+ least popular lib,but at the same time - most succinct in terms of
  integration code (see below)
+ decent types balance gives opportunity to keep code clean
- no transactions out of the box
- older releases reported errors differently for postgres 9.4/9.6
#### Code sample
<details>
  <summary>Click to expand</summary>

  ```erlang
  Conn = ?config(conn, Opts),
  MigrationCall =
    pure_migrations:migrate(
      "scripts/folder/path",
      fun(F) ->
        pgsql:squery(Conn, "BEGIN"),
        try F() of
          Res ->
            pgsql:squery(Conn, "COMMIT"),
            Res
        catch
           _:Problem ->
             pgsql:squery(Conn, "ROLLBACK"),
             {rollback, Problem}
        end
      end,
      fun(Q) ->
        case pgsql:squery(Conn, Q) of
          {ok, [{error, Details}]} -> {error, Details};
          {ok, [{_, [
                     {"version", text, _, _, _, _, _},
                     {"filename", text, _, _, _, _, _}], Data}]} ->
              [{list_to_integer(V), F} || [V, F] <- Data];
          {ok, [{"SELECT 1", [{"max", text, _, _, _, _, _}], [[null]]}]} -> -1;
          {ok, [{"SELECT 1", [{"max", text, _, _, _, _, _}], [[N]]}]} ->
              list_to_integer(N);
          {ok, _} -> ok
        end
      end),
  ...
  %% more preparation steps if needed
  ...
  %% migration call
  ok = MigrationCall(),

  ```
Also see examples from live p1_pgsql integration tests
[here](test/p1_pgsql_migrations_SUITE.erl)
</details>

### MySQL and [mysql-otp/mysql-otp](https://github.com/mysql-otp/mysql-otp)
#### Onboarding comments
+ almost no result-set parsing required
- [implicit commit](https://dev.mysql.com/doc/refman/8.4/en/implicit-commit.html)
  specifics a kind an obstacle for simple and safe migration: a failed run
  keeps the scripts applied before the failing one
- do not wrap the run into `mysql:transaction/2`: after a DDL statement it raises
  `{implicit_commit, Query}` and the applied script is left unrecorded
- mysql docker tooling should be operated carefully and ensured for 
  proper startup before any use
#### Code sample
<details>
  <summary>Click to expand</summary>

  ```erlang
  Conn = ?config(conn, Opts),
  MigrationCall =
    pure_migrations:migrate(
      "scripts/folder/path",
      fun(F) ->
        %% MySQL DDL commits implicitly, nothing can be rolled back here;
        %% do not use mysql:transaction/2 (see "Current limitations")
        try F() of
          Res -> Res
        catch
          _:Problem -> {rollback_unavailable, Problem}
        end
      end,
      fun(Q) ->
        case mysql:query(Conn, Q) of
          {error, Details} -> {error, Details};
          {ok,[<<"version">>,<<"filename">>],[]} -> [];
          {ok,[<<"version">>,<<"filename">>], Data} ->
              [{V, binary_to_list(F)} || [V, F] <- Data];
          {ok,[<<"max(version)">>],[[null]]} -> -1;
          {ok,[<<"max(version)">>],[[V]]} -> V;
          {ok, _} -> ok;
          ok -> ok
        end
      end),
  ...
  %% more preparation steps if needed
  ...
  %% migration call
  ok = MigrationCall(),

  ```
Also see examples from live mysql-otp integration tests
[here](test/otp_mysql_migrations_SUITE.erl)
</details>

### PostgreSQL and [semiocast/pgsql](https://github.com/semiocast/pgsql) (no longer validated)
This integration was validated up to version 1.3.0 of this library and is no
longer part of the test suite: semiocast/pgsql has had no release since
v26.0.2 (2018) and supports only cleartext and MD5 password authentication,
so it cannot log in to a PostgreSQL server using SCRAM-SHA-256, the default
password method since PostgreSQL 14. Its former integration code is available in
the [1.3.0 sources](https://github.com/bearmug/erlang-pure-migrations/blob/1.3.0/test/spgsql_migrations_SUITE.erl).

# Development
The library is built with [rebar3](https://rebar3.org) and tested against
disposable Docker databases. All targets live in the [Makefile](./Makefile):

| Command | What it does |
| ------- | ------------ |
| `make docker-local` | needs Docker only: starts PostgreSQL and MySQL, runs `make all` inside the official `erlang` image (`OTP_IMAGE`), removes the databases |
| `make local` | same cycle with Erlang/OTP and `rebar3` installed locally |
| `make all` | clean, dialyzer, lint, Common Test suites, 100% coverage gate (databases must be running, e.g. `make db-up`) |
| `make db-up` / `make db-down` | start / remove the test databases (`IMAGE_POSTGRES`, `IMAGE_MYSQL`), published on `127.0.0.1:5432` and `127.0.0.1:3306` |
| `make hex-build` | build the Hex package tarball locally, nothing is published |

The test databases are throwaway containers with fixed test credentials
(see [test/config/test.config](test/config/test.config)); PostgreSQL requires
SCRAM-SHA-256 authentication for TCP clients like a default server installation.
Targets are not meant to run in parallel (`make -j` is ignored).

Pinned toolchain: the Makefile image defaults (`erlang:29.1.3.0`, which bundles
rebar3 3.27.0, `postgres:19.0-alpine`, `mysql:8.4.13`) carry their Docker Hub
digests; CI installs exact Erlang/OTP patch releases and rebar3 3.28.0 with
[setup-beam](https://github.com/erlef/setup-beam). Test-only dependencies,
their transitive dependencies and the `pc` plugin are pinned to exact Hex
versions in [rebar.config](rebar.config), since rebar3 does not lock profile
dependencies in `rebar.lock`. Transitive dependencies of the development plugins
(`rebar3_hex`, `rebar3_lint`) follow their own version requirements.

Supported versions: Erlang/OTP 27, 28 and 29 (the release lines currently
maintained by the OTP team), as exercised by CI. Older OTP releases may still
work but are not tested.

# "No-effects" approach and tools used to achieve it
Oh, **there is more!** Library implemented in the [way](https://en.wikipedia.org/wiki/Pure_function),
that all side-effects either externalized or deferred explicitly. Reasons
are quite common:
 * bring side-effects as close to program edges as possible. Which may
 mean enhanced code reasoning, better bugs reproduceability, etc...
 * simplify module contracts testing
 * library users empowered to re-run idempotent code safely. Well, if
 tx/query handlers are real ones - execution is still idempotent (at
 application level) and formally pure. But purity maintained inside
 library code only. One call is to be issued anyway - migrations
 table creation, if this one does not exists.

## Tool #1: effects externalization
There are 2 externalized kind of effects:
 * transaction management handler
 * database queries handler
Although, those two can`t be pure in real application, it is fairly
simple to replace them with their pure versions if we would like to
(for debug purposes, or testing, or something else).

## Tool #2: make effects explicit
Other effects (like file operations) are deferred in bulk with outcome
like:
 * pure referentially-transparent program actions composed only. Impact
 or any communication with external world postponed until later stages
 * library users decide when they ready to apply migration changes.
 Maybe for some reason they would like to prepare execution ->
 prepare migrations folder content -> run migrations.

# Functional programming abstractions used
## Functions composition
This trick is quite useful if someone would like to compose two functions
without their actual execution (or without their application,
alternatively speaking). This pretty standard routine may look like below
(Scala or Kotlin+Arrow):
```scala
val divideByTwo = (number : Int) => number / 2;
val addThree = (number: Int) => number + 3;
val composed = addThree compose divideByTwo
```
Simplistic Erlang version:
```erlang
compose(F1, F2) -> fun() -> F2(F1()) end.
```

## Functor applications
There area few places in library with clear need to compose function **A**
and another function **B** inside deferred execution context. Specifics is
that **A** supplies list of objects, and **B** should be applied to each of
them. Sounds like some functor **B** to be applied to **A** output, when
this output is being wrapped into future execution context. Two cases
of this appeared in library:
 * have functor running and produce nested list of contexts:
```erlang
%% Map/1 call here produces new context (defferred function call)
map(Generate, Map) -> fun() -> [Map(R) || R <- Generate()] end.
```
 * flatten (or fold) contexts (or function calls) list to a single one:
```erlang
flatten(Generate) -> fun() -> [ok = R() || R <- Generate()], ok end.
```
## Partial function applications
Partial application is very useful, in case if not all function arguments
known yet. Or maybe there is deliberate decision to pass some of arguments
later on. Again, in Scala it may look like:
```scala
val add = (a: Int, b: Int) => a + b
val partiallyApplied = add(3, _)
```
Library code has very simplistic partial application, done for exact
arguments number (although it is easy to generalize it for arguments,
represented as list):
```erlang
Partial = fun(V_F) -> do_migration(Path, FQuery, V_F) end,
```

# License
MIT, see [LICENSE](./LICENSE) for more details.
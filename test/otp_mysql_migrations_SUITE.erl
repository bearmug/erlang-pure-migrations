-module(otp_mysql_migrations_SUITE).

-include_lib("common_test/include/ct.hrl").
-include_lib("eunit/include/eunit.hrl").

-compile(export_all).

all() -> [ migrate_one_script_test
         , migrate_few_scripts_test
         , incremental_migration_test
         , wrong_initial_version_test
         , migration_gap_test
         , transactional_migration_unavailable_for_mysql_test
         , implicit_commit_inside_mysql_transaction_test
         , idempotent_migration_test
         , concurrent_migration_with_named_lock_test
         ].

migrate_one_script_test(Opts) ->
    Conn = ?config(conn, Opts),
    PreparedCall = pure_migrations:migrate(
                     filename:join([?config(data_dir, Opts), "00-single-script-test"]),
                     otp_mysql_tx_fun(Conn),
                     otp_mysql_query_fun(Conn)
                    ),
    ?assertEqual(ok, PreparedCall()),
    ?assertMatch(
       {ok,[<<"max(version)">>],[[0]]},
       mysql:query(Conn, "select max(version) from database_migrations_history")).

migrate_few_scripts_test(Opts) ->
    Conn = ?config(conn, Opts),
    PreparedCall = pure_migrations:migrate(
                     filename:join([?config(data_dir, Opts), "01-two-scripts-test"]),
                     otp_mysql_tx_fun(Conn),
                     otp_mysql_query_fun(Conn)
                    ),
    ?assertEqual(ok, PreparedCall()),
    ?assertMatch(
       {ok,[<<"max(version)">>],[[1]]},
       mysql:query(Conn, "select max(version) from database_migrations_history")),
    ?assertMatch(
       {ok,[<<"count(*)">>],[[1]]},
       mysql:query(Conn, "select count(*) from fruit where color = 'yellow'")).

incremental_migration_test(Opts) ->
    Conn = ?config(conn, Opts),
    MigrationStep1 = pure_migrations:migrate(
                       filename:join([?config(data_dir, Opts), "00-single-script-test"]),
                       otp_mysql_tx_fun(Conn), otp_mysql_query_fun(Conn)
                      ),
    MigrationStep2 = pure_migrations:migrate(
                       filename:join([?config(data_dir, Opts), "01-two-scripts-test"]),
                       otp_mysql_tx_fun(Conn), otp_mysql_query_fun(Conn)
                      ),

    %% assert migrations table created and nothing done
    ?assertMatch(
       {ok,[<<"max(version)">>],[[null]]},
       mysql:query(Conn, "select max(version) from database_migrations_history")),
    ?assertMatch(
       {error, {1146, <<"42S02">>, <<"Table 'puremigration.fruit' doesn't exist">>}},
       mysql:query(Conn, "select count(*) from fruit")),

    %% assert step 1 migration
    ok = MigrationStep1(),
    ?assertMatch(
       {ok,[<<"max(version)">>],[[0]]},
       mysql:query(Conn, "select max(version) from database_migrations_history")),

    %% assert step 2 migration
    ok =MigrationStep2(),
    ?assertMatch(
       {ok,[<<"max(version)">>],[[1]]},
       mysql:query(Conn, "select max(version) from database_migrations_history")),
    ?assertMatch(
       {ok,[<<"count(*)">>],[[1]]},
       mysql:query(Conn, "select count(*) from fruit where color = 'yellow'")).

wrong_initial_version_test(Opts) ->
    Conn = ?config(conn, Opts),
    PreparedCall = pure_migrations:migrate(
                     filename:join([?config(data_dir, Opts), "02-wrong-initial-version"]),
                     otp_mysql_tx_fun(Conn),
                     otp_mysql_query_fun(Conn)
                    ),
    ?assertEqual(
       {rollback_unavailable, {badmatch, {error, unexpected_version, {expected, 0, supplied, 20}}}},
       PreparedCall()).

migration_gap_test(Opts) ->
    Conn = ?config(conn, Opts),
    MigrationStep1 = pure_migrations:migrate(
                       filename:join([?config(data_dir, Opts), "00-single-script-test"]),
                       otp_mysql_tx_fun(Conn), otp_mysql_query_fun(Conn)
                      ),
    MigrationStep2 = pure_migrations:migrate(
                       filename:join([?config(data_dir, Opts), "03-migration-gap"]),
                       otp_mysql_tx_fun(Conn), otp_mysql_query_fun(Conn)
                      ),

    %% assert step 1 migration
    ok = MigrationStep1(),
    ?assertMatch(
       {ok,[<<"max(version)">>],[[0]]},
       mysql:query(Conn, "select max(version) from database_migrations_history")),

    %% assert step 2 failed migration
    ?assertEqual(
       {rollback_unavailable, {badmatch, {error, unexpected_version, {expected, 1, supplied, 2}}}},
       MigrationStep2()),
    ?assertMatch(
       {ok,[<<"max(version)">>],[[0]]},
       mysql:query(Conn, "select max(version) from database_migrations_history")),
    ?assertMatch(
       {error, {1054, <<"42S22">>, <<"Unknown column 'color' in 'where clause'">>}},
       mysql:query(Conn, "select count(*) from fruit where color = 'yellow'")).

transactional_migration_unavailable_for_mysql_test(Opts) ->
    Conn = ?config(conn, Opts),
    PreparedCall = pure_migrations:migrate(
                     filename:join([?config(data_dir, Opts), "04-last-migration-fail"]),
                     otp_mysql_tx_fun(Conn),
                     otp_mysql_query_fun(Conn)
                    ),
    ?assertMatch(
       {rollback_unavailable, {badmatch, {error, {_, _, _}}}},
       PreparedCall()),
    %% MySQL DDL commits implicitly: the successful first script stays applied
    %% and recorded, only the faulty second one is missing
    ?assertMatch(
       {ok,[<<"max(version)">>],[[0]]},
       mysql:query(Conn, "select max(version) from database_migrations_history")),
    ?assertMatch(
       {ok,[<<"count(*)">>],[[1]]},
       mysql:query(Conn, "select count(*) from fruit")).

%% mysql:transaction/2 cannot wrap DDL migrations: the DDL implicitly commits
%% (https://dev.mysql.com/doc/refman/8.4/en/implicit-commit.html), mysql-otp then
%% raises {implicit_commit, Query} out of the transaction, and the script's effects
%% stay committed while its history row was never written. Unlike PostgreSQL there
%% is nothing to roll back, hence the README's recommended MySQL FTx without
%% mysql:transaction/2.
implicit_commit_inside_mysql_transaction_test(Opts) ->
    Conn = ?config(conn, Opts),
    PreparedCall = pure_migrations:migrate(
                     filename:join([?config(data_dir, Opts), "04-last-migration-fail"]),
                     fun(F) -> mysql:transaction(Conn, F) end,
                     otp_mysql_query_fun(Conn)
                    ),
    ?assertError({implicit_commit, <<"CREATE TABLE fruit", _/binary>>}, PreparedCall()),
    ?assertMatch(
       {ok,[<<"max(version)">>],[[null]]},
       mysql:query(Conn, "select max(version) from database_migrations_history")),
    ?assertMatch(
       {ok,[<<"count(*)">>],[[1]]},
       mysql:query(Conn, "select count(*) from fruit")).

%% Re-running an already applied migration set is a no-op returning ok.
idempotent_migration_test(Opts) ->
    Conn = ?config(conn, Opts),
    PreparedCall = pure_migrations:migrate(
                     filename:join([?config(data_dir, Opts), "01-two-scripts-test"]),
                     otp_mysql_tx_fun(Conn),
                     otp_mysql_query_fun(Conn)
                    ),
    ?assertEqual(ok, PreparedCall()),
    ?assertEqual(ok, PreparedCall()),
    ?assertEqual(ok, (pure_migrations:migrate(
                        filename:join([?config(data_dir, Opts), "01-two-scripts-test"]),
                        otp_mysql_tx_fun(Conn),
                        otp_mysql_query_fun(Conn)))()),
    ?assertMatch(
       {ok, _, [[0, <<"00_initial_version.sql">>], [1, <<"01_next_version.sql">>]]},
       mysql:query(Conn, "select version, filename from database_migrations_history "
                         "order by version")),
    ?assertMatch(
       {ok,[<<"count(*)">>],[[2]]},
       mysql:query(Conn, "select count(*) from fruit")).

%% Concurrent runs serialized by a MySQL named lock (GET_LOCK) taken in FTx:
%% the first run applies everything, the second one finds nothing left to do.
%% The overlap is forced: run A holds the lock with its scripts applied until
%% run B is observed waiting for the same lock. Without such a lock concurrent
%% MySQL runs are not safe (no transactional DDL); that case is not tested.
concurrent_migration_with_named_lock_test(Opts) ->
    Conn = ?config(conn, Opts),
    Path = filename:join([?config(data_dir, Opts), "01-two-scripts-test"]),
    Parent = self(),
    ConnA = connect(),
    ConnB = connect(),
    {ok, _, [[ConnIdB]]} = mysql:query(ConnB, "SELECT CONNECTION_ID()"),
    LockedTx = fun(C, AfterApply) ->
                       fun(F) ->
                               {ok, _, [[1]]} =
                                   mysql:query(C, "SELECT GET_LOCK('pure_migrations', 30)"),
                               try
                                   Res = F(),
                                   AfterApply(),
                                   Res
                               after
                                   {ok, _, [[1]]} =
                                       mysql:query(C, "SELECT RELEASE_LOCK('pure_migrations')")
                               end
                       end
               end,
    HoldUntilRelease = fun() ->
                               Parent ! {a_applied, self()},
                               receive release -> ok end
                       end,
    RunA = pure_migrations:migrate(Path, LockedTx(ConnA, HoldUntilRelease),
                                   otp_mysql_query_fun(ConnA)),
    RunB = pure_migrations:migrate(Path, LockedTx(ConnB, fun() -> ok end),
                                   otp_mysql_query_fun(ConnB)),
    PidA = spawn_link(fun() -> Parent ! {a, RunA()} end),
    receive {a_applied, PidA} -> ok after 30000 -> ct:fail(a_not_applied) end,
    spawn_link(fun() -> Parent ! {b, RunB()} end),
    ok = wait_for_lock_wait(Conn, ConnIdB, 300),
    PidA ! release,
    ?assertEqual(ok, receive {a, ResA} -> ResA after 30000 -> timeout end),
    ?assertEqual(ok, receive {b, ResB} -> ResB after 30000 -> timeout end),
    [ok = mysql:stop(C) || C <- [ConnA, ConnB]],
    ?assertMatch(
       {ok, _, [[0], [1]]},
       mysql:query(Conn, "select version from database_migrations_history order by version")),
    ?assertMatch(
       {ok,[<<"count(*)">>],[[1]]},
       mysql:query(Conn, "select count(*) from fruit where color = 'yellow'")).

wait_for_lock_wait(_Conn, _ConnId, 0) ->
    {error, no_lock_wait_observed};
wait_for_lock_wait(Conn, ConnId, Attempts) ->
    case mysql:query(Conn, "SELECT COUNT(*) FROM performance_schema.processlist "
                           "WHERE ID = ? AND STATE LIKE '%lock%'", [ConnId]) of
        {ok, _, [[1]]} -> ok;
        {ok, _, [[0]]} -> timer:sleep(100), wait_for_lock_wait(Conn, ConnId, Attempts - 1)
    end.

otp_mysql_query_fun(Conn) ->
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
    end.

otp_mysql_tx_fun(_Conn) ->
    fun(F) ->
            try F() of
                Res -> Res
            catch
                _:Problem -> {rollback_unavailable, Problem}
            end
    end.

connect() ->
    {ok, [{host, Host},
          {port, Port},
          {database, Database},
          {username, Username},
          {secret, Secret},
          {timeout, _Timeout}]} = application:get_env(mysql, config),
    {ok, Conn} = mysql:start_link([ {host, Host}
                                  , {port, Port}
                                  , {user, Username}
                                  , {password, Secret}
                                  , {database, Database}]),
    Conn.

init_per_testcase(_TestCase, Opts) ->
    Conn = connect(),
    ok = mysql:query(Conn, "DROP TABLE IF EXISTS database_migrations_history, fruit"),
    [{conn, Conn}|Opts].

end_per_testcase(_TestCase, Opts) ->
    exit(?config(conn, Opts), normal).

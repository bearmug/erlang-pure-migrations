-module(epgsql_migrations_SUITE).

-include_lib("epgsql/include/epgsql.hrl").
-include_lib("common_test/include/ct.hrl").
-include_lib("eunit/include/eunit.hrl").

-compile(export_all).

all() -> [ migrate_one_script_test
         , migrate_few_scripts_test
         , incremental_migration_test
         , wrong_initial_version_test
         , migration_gap_test
         , transactional_migration_test
         , idempotent_migration_test
         , concurrent_migration_with_advisory_lock_test
         , concurrent_migration_without_lock_test
         ].

migrate_one_script_test(Opts) ->
    Conn = ?config(conn, Opts),
    PreparedCall = pure_migrations:migrate(
                     filename:join([?config(data_dir, Opts), "00-single-script-test"]),
                     fun(F) ->
                             epgsql:with_transaction(Conn, fun(_) -> F() end)
                     end,
                     epgsql_query_fun(Conn)
                    ),
    ?assertEqual(ok, PreparedCall()),
    ?assertMatch(
       {ok, _,[{<<"0">>}]},
       epgsql:squery(Conn, "select max(version) from database_migrations_history")).

migrate_few_scripts_test(Opts) ->
    Conn = ?config(conn, Opts),
    PreparedCall = pure_migrations:migrate(
                     filename:join([?config(data_dir, Opts), "01-two-scripts-test"]),
                     fun(F) ->
                             epgsql:with_transaction(Conn, fun(_) -> F() end)
                     end,
                     epgsql_query_fun(Conn)
                    ),
    ?assertEqual(ok, PreparedCall()),
    ?assertMatch(
       {ok, _,[{<<"1">>}]},
       epgsql:squery(Conn, "select max(version) from database_migrations_history")),
    ?assertMatch(
       {ok, _,[{<<"1">>}]},
       epgsql:squery(Conn, "select count(*) from fruit where color = 'yellow'")).

incremental_migration_test(Opts) ->
    Conn = ?config(conn, Opts),
    TxFun =
        fun(F) ->
                epgsql:with_transaction(Conn, fun(_) -> F() end)
        end,
    MigrationStep1 = pure_migrations:migrate(
                       filename:join([?config(data_dir, Opts), "00-single-script-test"]),
                       TxFun, epgsql_query_fun(Conn)
                      ),
    MigrationStep2 = pure_migrations:migrate(
                       filename:join([?config(data_dir, Opts), "01-two-scripts-test"]),
                       TxFun, epgsql_query_fun(Conn)
                      ),

    %% assert migrations table created and nothing done
    ?assertMatch(
       {ok, _,[{null}]},
       epgsql:squery(Conn, "select max(version) from database_migrations_history")),
    ?assertMatch(
       {error,{error, _, _, undefined_table, <<"relation \"fruit\" does not exist">>, _}},
       epgsql:squery(Conn, "select count(*) from fruit")),

    %% assert step 1 migration
    ok = MigrationStep1(),
    ?assertMatch(
       {ok, _, [{<<"0">>}]},
       epgsql:squery(Conn, "select max(version) from database_migrations_history")),

    %% assert step 2 migration
    ok =MigrationStep2(),
    ?assertMatch(
       {ok, _, [{<<"1">>}]},
       epgsql:squery(Conn, "select max(version) from database_migrations_history")),
    ?assertMatch(
       {ok, _, [{<<"1">>}]},
       epgsql:squery(Conn, "select count(*) from fruit where color = 'yellow'")).

wrong_initial_version_test(Opts) ->
    Conn = ?config(conn, Opts),
    PreparedCall = pure_migrations:migrate(
                     filename:join([?config(data_dir, Opts), "02-wrong-initial-version"]),
                     fun(F) ->
                             epgsql:with_transaction(Conn, fun(_) -> F() end)
                     end,
                     epgsql_query_fun(Conn)
                    ),
    ?assertEqual(
       {rollback, {badmatch, {error, unexpected_version, {expected, 0, supplied, 20}}}},
       PreparedCall()).

migration_gap_test(Opts) ->
    Conn = ?config(conn, Opts),
    TxFun =
        fun(F) ->
                epgsql:with_transaction(Conn, fun(_) -> F() end)
        end,
    MigrationStep1 = pure_migrations:migrate(
                       filename:join([?config(data_dir, Opts), "00-single-script-test"]),
                       TxFun, epgsql_query_fun(Conn)
                      ),
    MigrationStep2 = pure_migrations:migrate(
                       filename:join([?config(data_dir, Opts), "03-migration-gap"]),
                       TxFun, epgsql_query_fun(Conn)
                      ),

    %% assert step 1 migration
    ok = MigrationStep1(),
    ?assertMatch(
       {ok, _, [{<<"0">>}]},
       epgsql:squery(Conn, "select max(version) from database_migrations_history")),

    %% assert step 2 failed migration
    ?assertEqual(
       {rollback, {badmatch, {error, unexpected_version, {expected, 1, supplied, 2}}}},
       MigrationStep2()),
    ?assertMatch(
       {ok, _, [{<<"0">>}]},
       epgsql:squery(Conn, "select max(version) from database_migrations_history")),
    ?assertMatch(
       {error, {error, error, _, undefined_column, <<"column \"color\" does not exist">>, _}},
       epgsql:squery(Conn, "select count(*) from fruit where color = 'yellow'")).

transactional_migration_test(Opts) ->
    Conn = ?config(conn, Opts),
    PreparedCall = pure_migrations:migrate(
                     filename:join([?config(data_dir, Opts), "04-last-migration-fail"]),
                     fun(F) ->
                             epgsql:with_transaction(Conn, fun(_) -> F() end)
                     end,
                     epgsql_query_fun(Conn)
                    ),
    ?assertMatch(
       {rollback, {badmatch, {error, {error, error, _, syntax_error, _, _}}}},
       PreparedCall()),
    ?assertMatch(
       {ok, _, [{null}]},
       epgsql:squery(Conn, "select max(version) from database_migrations_history")),
    ?assertMatch(
       {error, {error, _, _, undefined_table, <<"relation \"fruit\" does not exist">>, _}},
       epgsql:squery(Conn, "select count(*) from fruit")).

%% Re-running an already applied migration set is a no-op returning ok.
idempotent_migration_test(Opts) ->
    Conn = ?config(conn, Opts),
    PreparedCall = pure_migrations:migrate(
                     filename:join([?config(data_dir, Opts), "01-two-scripts-test"]),
                     epgsql_tx_fun(Conn),
                     epgsql_query_fun(Conn)
                    ),
    ?assertEqual(ok, PreparedCall()),
    ?assertEqual(ok, PreparedCall()),
    ?assertEqual(ok, (pure_migrations:migrate(
                        filename:join([?config(data_dir, Opts), "01-two-scripts-test"]),
                        epgsql_tx_fun(Conn),
                        epgsql_query_fun(Conn)))()),
    ?assertMatch(
       {ok, _, [{<<"0">>, <<"00_initial_version.sql">>},
                {<<"1">>, <<"01_next_version.sql">>}]},
       epgsql:squery(Conn, "select version, filename from database_migrations_history "
                           "order by version")),
    ?assertMatch(
       {ok, _, [{<<"2">>}]},
       epgsql:squery(Conn, "select count(*) from fruit")).

%% Concurrent runs serialized by a transaction-scoped advisory lock taken in FTx:
%% the first run applies everything, the second one finds nothing left to do.
%% The overlap is forced: run A holds the lock with its scripts applied but not
%% committed until run B is observed waiting for the same lock.
concurrent_migration_with_advisory_lock_test(Opts) ->
    Conn = ?config(conn, Opts),
    Path = filename:join([?config(data_dir, Opts), "01-two-scripts-test"]),
    Parent = self(),
    ConnA = connect(),
    ConnB = connect(),
    {ok, _, [{BinPidB}]} = epgsql:squery(ConnB, "SELECT pg_backend_pid()"),
    LockedTx = fun(C, AfterApply) ->
                       fun(F) ->
                               epgsql:with_transaction(
                                 C,
                                 fun(_) ->
                                         {ok, _, _} = epgsql:squery(
                                                        C, "SELECT pg_advisory_xact_lock(4242)"),
                                         Res = F(),
                                         AfterApply(),
                                         Res
                                 end)
                       end
               end,
    HoldUntilCommit = fun() ->
                              Parent ! {a_applied, self()},
                              receive commit -> ok end
                      end,
    RunA = pure_migrations:migrate(Path, LockedTx(ConnA, HoldUntilCommit),
                                   epgsql_query_fun(ConnA)),
    RunB = pure_migrations:migrate(Path, LockedTx(ConnB, fun() -> ok end),
                                   epgsql_query_fun(ConnB)),
    PidA = spawn_link(fun() -> Parent ! {a, RunA()} end),
    receive {a_applied, PidA} -> ok after 30000 -> ct:fail(a_not_applied) end,
    spawn_link(fun() -> Parent ! {b, RunB()} end),
    ok = wait_for_lock_wait(Conn, BinPidB, 300),
    PidA ! commit,
    ?assertEqual(ok, receive {a, ResA} -> ResA after 30000 -> timeout end),
    ?assertEqual(ok, receive {b, ResB} -> ResB after 30000 -> timeout end),
    [ok = epgsql:close(C) || C <- [ConnA, ConnB]],
    ?assertMatch(
       {ok, _, [{<<"0">>}, {<<"1">>}]},
       epgsql:squery(Conn, "select version from database_migrations_history order by version")),
    ?assertMatch(
       {ok, _, [{<<"1">>}]},
       epgsql:squery(Conn, "select count(*) from fruit where color = 'yellow'")).

%% Without serialization in FTx, overlapping runs are not both successful:
%% the loser blocks on the winner's uncommitted DDL, then fails and rolls back.
%% The interleaving is forced: run A keeps its transaction open until run B
%% is observed waiting on a lock.
concurrent_migration_without_lock_test(Opts) ->
    Conn = ?config(conn, Opts),
    Path = filename:join([?config(data_dir, Opts), "01-two-scripts-test"]),
    Parent = self(),
    ConnA = connect(),
    ConnB = connect(),
    {ok, _, [{BinPidB}]} = epgsql:squery(ConnB, "SELECT pg_backend_pid()"),
    TxA = fun(F) ->
                  epgsql:with_transaction(
                    ConnA,
                    fun(_) ->
                            Res = F(),
                            Parent ! {a_applied, self()},
                            receive commit -> Res end
                    end)
          end,
    RunA = pure_migrations:migrate(Path, TxA, epgsql_query_fun(ConnA)),
    RunB = pure_migrations:migrate(Path, epgsql_tx_fun(ConnB), epgsql_query_fun(ConnB)),
    PidA = spawn_link(fun() -> Parent ! {a, RunA()} end),
    receive {a_applied, PidA} -> ok after 30000 -> ct:fail(a_not_applied) end,
    spawn_link(fun() -> Parent ! {b, RunB()} end),
    ok = wait_for_lock_wait(Conn, BinPidB, 300),
    PidA ! commit,
    ?assertEqual(ok, receive {a, ResA} -> ResA after 30000 -> timeout end),
    ResB = receive {b, RB} -> RB after 30000 -> timeout end,
    ?assertMatch({rollback, {badmatch, {error, {error, error, _, _, _, _}}}}, ResB),
    {rollback, {badmatch, {error, {error, error, _, Code, _, _}}}} = ResB,
    ?assert(lists:member(Code, [unique_violation, duplicate_table])),
    [ok = epgsql:close(C) || C <- [ConnA, ConnB]],
    ?assertMatch(
       {ok, _, [{<<"0">>}, {<<"1">>}]},
       epgsql:squery(Conn, "select version from database_migrations_history order by version")),
    ?assertMatch(
       {ok, _, [{<<"2">>}]},
       epgsql:squery(Conn, "select count(*) from fruit")).

wait_for_lock_wait(_Conn, _BinPid, 0) ->
    {error, no_lock_wait_observed};
wait_for_lock_wait(Conn, BinPid, Attempts) ->
    case epgsql:squery(Conn, "SELECT wait_event_type FROM pg_stat_activity WHERE pid = "
                       ++ binary_to_list(BinPid)) of
        {ok, _, [{<<"Lock">>}]} -> ok;
        {ok, _, _} -> timer:sleep(100), wait_for_lock_wait(Conn, BinPid, Attempts - 1)
    end.

epgsql_tx_fun(Conn) ->
    fun(F) ->
            epgsql:with_transaction(Conn, fun(_) -> F() end)
    end.

epgsql_query_fun(Conn) ->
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
    end.

connect() ->
    {ok, [{host, Host},
          {port, Port},
          {database, Database},
          {username, Username},
          {secret, Secret},
          {timeout, Timeout}]} = application:get_env(postgres, config),
    {ok, C} = epgsql:connect(Host, Username, Secret,
                             #{
                               port => Port,
                               database => Database,
                               timeout => Timeout
                              }),
    C.

init_per_testcase(_TestCase, Opts) ->
    C = connect(),
    {ok, _, _} = epgsql:squery(C, "DROP TABLE IF EXISTS database_migrations_history, fruit"),
    [{conn, C}|Opts].

end_per_testcase(_TestCase, Opts) ->
    ok = epgsql:close(?config(conn, Opts)).

-module(pure_migrations_SUITE).

-include_lib("common_test/include/ct.hrl").
-include_lib("eunit/include/eunit.hrl").

-compile(export_all).

all() -> [ invalid_location_test
         , no_number_filename_test
         , invalid_format_filename_test
         , regular_upgrade_test
         , rewrite_version_test
         , faulty_script_test
         , start_not_from_zero_test
         , versions_gap_test
         , negative_version_test
         , numeric_order_and_idempotence_test
         ].

invalid_location_test(_Opts) ->
    PreparedCall = pure_migrations:migrate(
                     "\\invalid\location",
                     fun(F) -> F() end,
                     query_fun([], ok)
                    ),
    ?assertError(
       {badfun, {error,invalid_folder, {
                                        folder_supplied, "\\invalidlocation",
                                        error, {error, enoent}}}},
       PreparedCall()).

no_number_filename_test(Opts) ->
    PreparedCall = pure_migrations:migrate(
                     filename:join([?config(data_dir, Opts), "01-no-number-script-name"]),
                     fun(F) -> F() end,
                     query_fun([], ok)
                    ),
    ?assertError(
       {badfun, {error, invalid_filename, {
                                           expected, "<number>_<description>.sql",
                                           supplied, "wrong_migration_script_name.sql"}}},
       PreparedCall()).

invalid_format_filename_test(Opts) ->
    PreparedCall = pure_migrations:migrate(
                     filename:join([?config(data_dir, Opts), "01-invalid-format-script-name"]),
                     fun(F) -> F() end,
                     query_fun([], ok)
                    ),
    ?assertError(
       {badfun, {error, invalid_filename, {
                                           expected, "<number>_<description>.sql",
                                           supplied, "1V_wrong_migration_script_name.sql"}}},
       PreparedCall()).

regular_upgrade_test(Opts) ->
    PreparedCall = pure_migrations:migrate(
                     filename:join([?config(data_dir, Opts), "02-regular-upgrade"]),
                     fun(F) -> F() end,
                     query_fun([], ok)
                    ),
    ?assertEqual(ok, PreparedCall()).

rewrite_version_test(Opts) ->
    PreparedCall = pure_migrations:migrate(
                     filename:join([?config(data_dir, Opts), "03-rewrite-version"]),
                     fun(F) -> F() end,
                     query_fun([{0, "00_very_first_script.sql"}], ok)
                    ),
    ?assertError(
       {badmatch, {error,unexpected_version, {expected, 1, supplied, 0}}},
       PreparedCall()).

faulty_script_test(Opts) ->
    PreparedCall = pure_migrations:migrate(
                     filename:join([?config(data_dir, Opts), "00-default"]),
                     fun(F) -> F() end,
                     query_fun([], {error, system_fault, "Please check database connectivity"})
                    ),
    ?assertError({badmatch, {
                             error, system_fault, "Please check database connectivity"
                            }}, PreparedCall()).

start_not_from_zero_test(Opts) ->
    PreparedCall = pure_migrations:migrate(
                     filename:join([?config(data_dir, Opts), "04-invalid-start-version"]),
                     fun(F) -> F() end,
                     query_fun([], ok)
                    ),
    ?assertError(
       {badmatch, {error,unexpected_version, {expected, 0, supplied, 2}}},
       PreparedCall()).

versions_gap_test(Opts) ->
    PreparedCall = pure_migrations:migrate(
                     filename:join([?config(data_dir, Opts), "04-invalid-start-version"]),
                     fun(F) -> F() end,
                     query_fun([{0, "00_very_first_script.sql"}], ok)
                    ),
    ?assertError(
       {badmatch, {error,unexpected_version, {expected, 1, supplied, 2}}},
       PreparedCall()).

negative_version_test(Opts) ->
    PreparedCall = pure_migrations:migrate(
                     filename:join([?config(data_dir, Opts), "05-negative-version"]),
                     fun(F) -> F() end,
                     query_fun([], ok)
                    ),
    ?assertError(
       {badmatch, {error,unexpected_version, {expected, 0, supplied, -1}}},
       PreparedCall()).

%% Scripts are applied in numeric (not lexical: "10_" < "2_") order, each one
%% exactly once; re-running applies only scripts added since the last run.
numeric_order_and_idempotence_test(Opts) ->
    Dir = filename:join(?config(priv_dir, Opts), "numeric-order"),
    ok = filelib:ensure_dir(filename:join(Dir, "x")),
    WriteScript = fun(N) ->
                          ok = file:write_file(filename:join(Dir, script_name(N)), script_body(N))
                  end,
    lists:foreach(WriteScript, [7, 0, 11, 3, 10, 1, 5, 2, 9, 4, 8, 6]),
    Db = fake_db(),
    PreparedCall = pure_migrations:migrate(Dir, fun(F) -> F() end, fake_db_query_fun(Db)),
    ?assertEqual(ok, PreparedCall()),
    ?assertEqual([script_body(N) || N <- lists:seq(0, 11)], fake_db_executed(Db)),
    ?assertEqual([{N, script_name(N)} || N <- lists:seq(0, 11)], fake_db_history(Db)),

    %% same prepared call and a freshly prepared one: nothing left to apply
    ?assertEqual(ok, PreparedCall()),
    ?assertEqual(ok, (pure_migrations:migrate(
                        Dir, fun(F) -> F() end, fake_db_query_fun(Db)))()),
    ?assertEqual(12, length(fake_db_executed(Db))),

    %% a new script is picked up on the next run, alone
    WriteScript(12),
    ?assertEqual(ok, PreparedCall()),
    ?assertEqual([script_body(N) || N <- lists:seq(0, 12)], fake_db_executed(Db)),
    ?assertEqual([{N, script_name(N)} || N <- lists:seq(0, 12)], fake_db_history(Db)).

script_name(N) -> integer_to_list(N) ++ "_step.sql".
script_body(N) -> iolist_to_binary(["SELECT ", integer_to_list(N), ";"]).

%% Minimal stateful stand-in for a database: keeps the migrations history and
%% the script bodies executed, in execution order.
fake_db() ->
    spawn_link(fun() -> fake_db_loop([], []) end).

fake_db_loop(History, Executed) ->
    receive
        {From, history} ->
            From ! {self(), lists:sort(History)},
            fake_db_loop(History, Executed);
        {From, executed} ->
            From ! {self(), lists:reverse(Executed)},
            fake_db_loop(History, Executed);
        {From, {query, Q}} ->
            {Reply, History1, Executed1} = fake_db_query(Q, History, Executed),
            From ! {self(), Reply},
            fake_db_loop(History1, Executed1)
    end.

fake_db_query("CREATE" ++ _, History, Executed) ->
    {ok, History, Executed};
fake_db_query("SELECT version" ++ _, History, Executed) ->
    {History, History, Executed};
fake_db_query("SELECT max" ++ _, History, Executed) ->
    {lists:max([-1 | [V || {V, _} <- History]]), History, Executed};
fake_db_query("INSERT" ++ _ = Q, History, Executed) ->
    {match, [V, F]} = re:run(Q, "VALUES \\((-?[0-9]+), '(.*)'\\)$",
                             [{capture, all_but_first, list}]),
    {ok, [{list_to_integer(V), F} | History], Executed};
fake_db_query(Script, History, Executed) when is_binary(Script) ->
    {ok, History, [Script | Executed]}.

fake_db_call(Db, Msg) ->
    Db ! {self(), Msg},
    receive {Db, Reply} -> Reply end.

fake_db_query_fun(Db) -> fun(Q) -> fake_db_call(Db, {query, Q}) end.
fake_db_history(Db) -> fake_db_call(Db, history).
fake_db_executed(Db) -> fake_db_call(Db, executed).

query_fun(ExistingVersions, MigrationResponse) ->
    fun(Q) ->
            case Q of
                "CREATE" ++ _Tail -> ok;
                "SELECT version" ++ _Tail -> ExistingVersions;
                "SELECT max" ++ _Tail -> length(ExistingVersions) - 1;
                "INSERT" ++ _Tail -> ok;
                <<"CREATE TABLE fruit (\n name TEXT\n);">> -> MigrationResponse;
                _ -> throw("Unknown calls not expected")
            end
    end.

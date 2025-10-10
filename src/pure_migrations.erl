-module(pure_migrations).

-export([migrate/3]).

-type version() :: non_neg_integer().
-type migration() :: {version(), Filename :: nonempty_string()}.
-type error() :: {error, Type :: atom(), Details :: any()}.

-spec migrate(
        Path :: nonempty_string(),
        FTx :: fun((F) -> ok | error()),
        FQuery :: fun((nonempty_string()) -> ok | [migration()] | version() | error())) -> R
                                                                                               when
      F :: fun(() -> ok | error()),
      R :: fun(() -> ok | error()).
migrate(Path, FTx, FQuery) ->
    ok = FQuery(db_dialect:init()),
    fun() ->
            FTx(flatten(map(
                          find_migrations(Path, FQuery),
                          fun(V_F) -> do_migration(Path, FQuery, V_F) end)))
    end.

do_migration(Path, FQuery, {V, F}) ->
    ScriptPath = filename:join(Path, F),
    compose(
      fun() -> file:read_file(ScriptPath) end,
      fun({ok, ScriptBody}) ->
              LatestVersion = FQuery(db_dialect:latest_existing_version()),
              % Debug output to understand the issue
              io:format("LatestVersion: ~p, Type: ~p~n", [LatestVersion, erlang:is_integer(LatestVersion)]),
              ExpectedVersion = case LatestVersion of
                  -1 -> 0;  % Initial case, expect version to start from 0
                  Val when erlang:is_integer(Val) -> Val + 1;  % Normal case, increment version
                  _ ->
                      io:format("Unexpected LatestVersion value: ~p~n", [LatestVersion]),
                      error(badarith)
              end,
              case V of
                  ExpectedVersion when ExpectedVersion > -1  ->
                      ok = FQuery(ScriptBody),
                      ok = FQuery(db_dialect:save_migration(V, F));
                  _ -> {
                        error,
                        unexpected_version,
                        {expected, ExpectedVersion, supplied, V}}
              end
      end);
do_migration(_Path, _FQuery, Error) -> Error.

find_migrations(ScriptsLocation, FQuery) ->
    compose(
      fun() -> filelib:wildcard("*.sql", ScriptsLocation) end,
      fun(Files) -> filter_script_files(Files, ScriptsLocation, FQuery) end).

filter_script_files([], Folder, _FQuery) ->
    [{error, invalid_folder, {folder_supplied, Folder, error, ""}}];
filter_script_files(Files, _Folder, FQuery) when is_list(Files) ->
    MigrationsDone = sets:from_list(FQuery(db_dialect:migrations_done())),
    lists:filter(
      fun(N) -> not sets:is_element(N, MigrationsDone) end,
      lists:keysort(1, [version_and_filename(F) || F <- Files])).

version_and_filename(F) ->
    case string:to_integer(F) of
        {Value, "_" ++ _} -> {Value, F};
        _ -> {error, invalid_filename, {expected, "<number>_<description>.sql", supplied, F}}
    end.

compose(F1, F2) -> fun() -> F2(F1()) end.
map(Generate, Map) -> fun() -> [Map(R) || R <- Generate()] end.
flatten(Generate) -> fun() -> [ok = R() || R <- Generate()], ok end.

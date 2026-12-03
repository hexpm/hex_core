%% Runs the cases of Changeling, the Hex registry conformance server
%% (https://github.com/hexpm/changeling), against hex_core.
%%
%% The suite needs a running server and its URL in CHANGELING_URL, and is
%% skipped without one:
%%
%%     CHANGELING_URL=http://localhost:4000 rebar3 ct --suite test/hex_registry_conformance_SUITE
-module(hex_registry_conformance_SUITE).

-compile([export_all]).

-include_lib("eunit/include/eunit.hrl").
-include_lib("common_test/include/ct.hrl").

-define(FEATURES, [<<"freshness">>]).

all() ->
    case server() of
        {ok, Url} -> [{group, Name} || Name <- maps:keys(cases(Url))];
        {skip, _Reason} = Skip -> Skip
    end.

groups() ->
    case server() of
        {ok, Url} -> [{Name, [], [conformance]} || Name <- maps:keys(cases(Url))];
        {skip, _Reason} -> []
    end.

init_per_suite(Config) ->
    case server() of
        {ok, Url} -> [{url, Url}, {cases, cases(Url)} | Config];
        {skip, _Reason} = Skip -> Skip
    end.

end_per_suite(_Config) ->
    ok.

init_per_group(Name, Config) ->
    #{Name := Case} = ?config(cases, Config),
    [{conformance_case, Case} | Config].

end_per_group(_Name, _Config) ->
    ok.

conformance(Config) ->
    #{<<"name">> := Name, <<"requires">> := Requires} = ?config(conformance_case, Config),
    case Requires -- ?FEATURES of
        [] ->
            Results = run(?config(url, Config), Name),
            Failed = [Result || {_Step, Expected, Actual} = Result <- Results, Expected =/= Actual],
            ?assertEqual([], Failed);
        Missing ->
            {skip, lists:flatten(io_lib:format("hex_core has no ~s", [lists:join(", ", Missing)]))}
    end.

server() ->
    case {os:getenv("CHANGELING_URL"), code:ensure_loaded(json)} of
        {false, _} -> {skip, "CHANGELING_URL isn't set"};
        {_, {error, _}} -> {skip, "needs the json module"};
        {Url, {module, json}} -> {ok, string:trim(Url, trailing, "/")}
    end.

%% `rebar3 ct --group' reads a group name as an Erlang term, so the name of a
%% group has no hyphens.
cases(Url) ->
    {ok, _} = application:ensure_all_started(inets),
    {200, #{<<"cases">> := [_ | _] = Cases}} = request(get, Url ++ "/cases"),
    maps:from_list([
        {binary_to_atom(binary:replace(Name, <<"-">>, <<"_">>, [global]), utf8), Case}
     || #{<<"name">> := Name} = Case <- Cases
    ]).

run(Url, Name) ->
    {201, Run} = request(post, Url ++ "/runs?case=" ++ binary_to_list(Name)),
    #{
        <<"repository">> := Repository,
        <<"repository_url">> := RepositoryUrl,
        <<"advance_url">> := AdvanceUrl,
        <<"case">> := #{
            <<"root_keys">> := RootKeys,
            <<"root_threshold">> := RootThreshold,
            <<"min_version">> := MinVersion,
            <<"steps">> := Steps
        }
    } = Run,
    Config = maps:merge(hex_core:default_config(), #{
        repo_name => Repository,
        repo_url => RepositoryUrl,
        repo_root_keys => RootKeys,
        repo_root_threshold => RootThreshold,
        repo_min_key_list_version => MinVersion
    }),
    Numbered = lists:zip(lists:seq(1, length(Steps)), Steps),
    run_steps(Numbered, binary_to_list(AdvanceUrl), Config).

run_steps([], _AdvanceUrl, _Config) ->
    [];
run_steps([{Number, Step} | Steps], AdvanceUrl, Config0) ->
    Number > 1 andalso ({200, _} = request(post, AdvanceUrl)),
    <<"fetch">> = maps:get(<<"action">>, Step),
    {Result, Warnings, Config} = command(Config0, maps:get(<<"path">>, Step)),
    [{Number, expected(Step), {Result, Warnings}} | run_steps(Steps, AdvanceUrl, Config)].

expected(#{<<"result">> := <<"ok">>, <<"warnings">> := Warnings}) ->
    {ok, Warnings};
expected(#{<<"error">> := Error, <<"warnings">> := Warnings}) ->
    {{error, Error}, Warnings}.

%% The specification allows a key list update at the start of every command.
command(Config, Path) ->
    case hex_repo:update_key_lists(Config) of
        {ok, KeyLists, #{root_keys_retiring := Retiring}} ->
            Warnings = [<<"root_keys_retiring">> || Retiring],
            Config1 = Config#{repo_key_lists => KeyLists},
            {fetch(Config1, Path), Warnings, Config1};
        {error, Error} ->
            case maps:get(repo_key_lists, Config) of
                undefined -> {{error, name(Error)}, [], Config};
                _Stored -> {fetch(Config, Path), [name(Error)], Config}
            end
    end.

fetch(Config, Path) ->
    Result =
        case Path of
            <<"names">> -> hex_repo:get_names(Config);
            <<"versions">> -> hex_repo:get_versions(Config);
            <<"packages/", Name/binary>> -> hex_repo:get_package(Config, Name);
            <<"policies/", Name/binary>> -> hex_repo:get_policy(Config, Name)
        end,
    case Result of
        {ok, {200, _Headers, _Decoded}} -> ok;
        {error, Error} -> {error, name(Error)}
    end.

name({Name, _ExpiresAt}) -> atom_to_binary(Name, utf8);
name(Name) -> atom_to_binary(Name, utf8).

request(Method, Url) ->
    Request =
        case Method of
            get -> {Url, []};
            post -> {Url, [], "application/json", <<>>}
        end,
    {ok, {{_, Status, _}, Headers, Body}} =
        httpc:request(Method, Request, [], [{body_format, binary}]),
    case proplists:get_value("content-type", Headers, "") of
        "application/json" ++ _ -> {Status, erlang:apply(json, decode, [Body])};
        _ -> {Status, Body}
    end.

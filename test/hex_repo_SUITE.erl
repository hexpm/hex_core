-module(hex_repo_SUITE).

-compile([export_all]).

-include_lib("eunit/include/eunit.hrl").
-include_lib("public_key/include/public_key.hrl").
-include_lib("common_test/include/ct.hrl").

-define(DEFAULT_HTTP_ADAPTER_CONFIG, #{profile => default}).

-define(CONFIG, (hex_core:default_config())#{
    http_adapter => {hex_http_test, ?DEFAULT_HTTP_ADAPTER_CONFIG},
    http_user_agent_fragment => <<"(test)">>,
    repo_url => <<"https://repo.test">>,
    repo_public_key => ct:get_config({ssl_certs, test_pub}),
    repo_root_keys => undefined,
    repo_root_threshold => 1,
    repo_min_key_list_version => 0
}).
% -define(CONFIG, hex_core:default_config()).

suite() ->
    [{require, {ssl_certs, test_pub}}].

all() ->
    [
        get_names_test,
        get_versions_test,
        get_package_test,
        get_policy_test,
        get_policy_without_org_test,
        get_registry_too_big_test,
        get_registry_without_limit_config_test,
        get_tarball_test,
        get_tarball_to_file_test,
        get_docs_test,
        get_docs_to_file_test,
        get_hex_installs_test,
        get_public_key_test,
        update_key_lists_test,
        root_keys_test,
        root_keys_organization_test,
        root_keys_p384_test,
        p384_keys_test,
        default_root_keys_test,
        freshness_test,
        repo_org_not_set,
        fingerprint_test,
        fingerprint_equal_test,
        path_encoding_test
    ].

get_names_test(_Config) ->
    {ok, {200, _, #{repository := <<"hexpm">>, packages := Packages}}} = hex_repo:get_names(
        ?CONFIG
    ),
    [#{name := <<"ecto">>}] =
        lists:filter(fun(#{name := Name}) -> Name == <<"ecto">> end, Packages),
    ok.

get_versions_test(_Config) ->
    {ok, {200, _, #{repository := <<"hexpm">>, packages := Packages}}} = hex_repo:get_versions(
        ?CONFIG
    ),
    [#{name := <<"ecto">>, versions := _}] =
        lists:filter(fun(#{name := Name}) -> Name == <<"ecto">> end, Packages),
    ok.

get_package_test(_Config) ->
    {ok, {200, _, #{repository := <<"hexpm">>, releases := Releases}}} = hex_repo:get_package(
        ?CONFIG, <<"ecto">>
    ),
    [#{version := <<"1.0.0">>}] =
        lists:filter(fun(#{version := Version}) -> Version == <<"1.0.0">> end, Releases),

    {ok, {403, _, _}} = hex_repo:get_package(?CONFIG, <<"nonexisting">>),
    ok.

get_registry_too_big_test(_Config) ->
    Config = maps:put(registry_max_uncompressed_size, 10, ?CONFIG),
    {error, {too_big_uncompressed, 10}} = hex_repo:get_names(Config),
    {error, {too_big_uncompressed, 10}} = hex_repo:get_versions(Config),
    {error, {too_big_uncompressed, 10}} = hex_repo:get_package(Config, <<"ecto">>),
    {error, {too_big_uncompressed, 10}} = hex_repo:get_policy(
        maps:put(repo_organization, <<"myorg">>, Config), <<"strict-prod">>
    ),
    ok.

get_registry_without_limit_config_test(_Config) ->
    Config = maps:remove(registry_max_uncompressed_size, ?CONFIG),
    {ok, {200, _, #{packages := [_ | _]}}} = hex_repo:get_names(Config),
    {ok, {200, _, #{releases := [_ | _]}}} = hex_repo:get_package(Config, <<"ecto">>),
    ok.

get_policy_test(_Config) ->
    Config = maps:put(repo_organization, <<"myorg">>, ?CONFIG),

    {ok,
        {200, _, #{
            repository := <<"myorg">>,
            name := <<"strict-prod">>,
            visibility := 'VISIBILITY_PUBLIC',
            repositories := [
                #{
                    repository := <<"hexpm">>,
                    restriction := #{
                        advisory_min_severity := 'SEVERITY_HIGH',
                        retirement_reasons := ['RETIRED_INVALID', 'RETIRED_SECURITY'],
                        cooldown := <<"14d">>
                    },
                    overrides := [
                        #{
                            action := 'OVERRIDE_ACTION_ALLOW',
                            ref := #{package := <<"phoenix">>, requirement := <<"1.7.18">>},
                            comment := <<"Approved release">>
                        },
                        #{action := 'OVERRIDE_ACTION_DENY', ref := #{package := <<"foo">>}},
                        #{
                            action := 'OVERRIDE_ACTION_ADVISORY',
                            ref := #{package := <<"phoenix">>, requirement := <<"~> 1.7">>},
                            advisory_id := <<"CVE-2026-0001">>
                        },
                        #{
                            action := 'OVERRIDE_ACTION_RETIREMENT',
                            ref := #{package := <<"legacy">>},
                            retirement_reason := 'RETIRED_DEPRECATED'
                        },
                        #{
                            action := 'OVERRIDE_ACTION_COOLDOWN',
                            ref := #{package := <<"hotfix">>, requirement := <<"== 2.0.1">>}
                        }
                    ]
                },
                #{
                    repository := <<"myorg">>,
                    overrides := []
                }
            ]
        }}} = hex_repo:get_policy(Config, <<"strict-prod">>),

    {ok, {403, _, _}} = hex_repo:get_policy(Config, <<"nonexisting">>),
    ok.

% Clients that bake the /repos/<org> segment into repo_url (e.g. Hex) reach
% the same resource with repo_organization unset.
get_policy_without_org_test(_Config) ->
    Config = ?CONFIG#{
        repo_url => <<"https://repo.test/repos/myorg">>,
        repo_name => <<"myorg">>
    },

    {ok, {200, _, #{name := <<"strict-prod">>}}} = hex_repo:get_policy(Config, <<"strict-prod">>),
    ok.

get_tarball_test(_Config) ->
    {ok, {200, #{<<"etag">> := ETag}, Tarball}} = hex_repo:get_tarball(
        ?CONFIG, <<"ecto">>, <<"1.0.0">>
    ),
    {ok, _} = hex_tarball:unpack(Tarball, memory),

    {ok, {304, _, _}} = hex_repo:get_tarball(
        maps:put(http_etag, ETag, ?CONFIG), <<"ecto">>, <<"1.0.0">>
    ),

    {ok, {403, _, _}} = hex_repo:get_tarball(?CONFIG, <<"ecto">>, <<"9.9.9">>),
    ok.

get_tarball_to_file_test(Config) ->
    PrivDir = proplists:get_value(priv_dir, Config),
    Filename = filename:join(PrivDir, "ecto-1.0.0.tar"),
    {ok, {200, #{<<"etag">> := _}}} = hex_repo:get_tarball_to_file(
        ?CONFIG, <<"ecto">>, <<"1.0.0">>, Filename
    ),
    {ok, Tarball} = file:read_file(Filename),
    {ok, _} = hex_tarball:unpack(Tarball, memory),

    {ok, {403, _}} = hex_repo:get_tarball_to_file(?CONFIG, <<"ecto">>, <<"9.9.9">>, Filename),
    ok.

get_docs_test(_Config) ->
    {ok, {200, #{<<"etag">> := ETag}, Docs}} = hex_repo:get_docs(?CONFIG, <<"ecto">>, <<"1.0.0">>),
    {ok, _} = hex_tarball:unpack_docs(Docs, memory),

    {ok, {304, _, _}} = hex_repo:get_docs(
        maps:put(http_etag, ETag, ?CONFIG), <<"ecto">>, <<"1.0.0">>
    ),

    {ok, {403, _, _}} = hex_repo:get_docs(?CONFIG, <<"ecto">>, <<"9.9.9">>),
    ok.

get_docs_to_file_test(Config) ->
    PrivDir = proplists:get_value(priv_dir, Config),
    Filename = filename:join(PrivDir, "ecto-1.0.0-docs.tar.gz"),
    {ok, {200, #{<<"etag">> := _}}} = hex_repo:get_docs_to_file(
        ?CONFIG, <<"ecto">>, <<"1.0.0">>, Filename
    ),
    {ok, Docs} = file:read_file(Filename),
    {ok, _} = hex_tarball:unpack_docs(Docs, memory),

    {ok, {403, _}} = hex_repo:get_docs_to_file(?CONFIG, <<"ecto">>, <<"9.9.9">>, Filename),
    ok.

get_hex_installs_test(_Config) ->
    {ok, {200, _, CSV}} = hex_repo:get_hex_installs(?CONFIG),
    ?assert(is_binary(CSV)),
    ?assert(binary:match(CSV, <<"1.0.0,abc123,1.13.0\n">>) =/= nomatch),
    ok.

get_public_key_test(_Config) ->
    {ok, {200, #{<<"etag">> := ETag}, PublicKey}} = hex_repo:get_public_key(?CONFIG),
    [{'SubjectPublicKeyInfo', _, not_encrypted}] = public_key:pem_decode(PublicKey),

    {ok, {304, _, _}} = hex_repo:get_public_key(maps:put(http_etag, ETag, ?CONFIG)),

    {ok, {403, _, _}} = hex_repo:get_public_key(
        maps:put(repo_url, <<"https://repo.test/not_found">>, ?CONFIG)
    ),
    ok.

update_key_lists_test(_Config) ->
    #{root_pem := RootPem, key_lists := V1} = Keys = root_keys_fixture(1),
    #{key_lists := V2} = root_keys_fixture(2, Keys),
    Config = (key_lists_config(V2))#{repo_root_keys => [RootPem]},

    ?assertMatch(
        {ok, V2, #{revoked := false, root_keys_retiring := false}},
        hex_repo:update_key_lists(Config)
    ),
    ?assertMatch({ok, V2, _}, hex_repo:update_key_lists(Config#{repo_key_lists => V1})),
    ?assertEqual(
        {error, key_list_rollback},
        hex_repo:update_key_lists((key_lists_config(V1))#{
            repo_root_keys => [RootPem], repo_key_lists => V2
        })
    ),
    ?assertEqual(
        {error, key_list_rollback},
        hex_repo:update_key_lists(Config#{repo_min_key_list_version => 3})
    ),
    #{root_pem := OtherRootPem} = root_keys_fixture(1),
    ?assertEqual(
        {error, untrusted_key_list},
        hex_repo:update_key_lists(Config#{repo_root_keys => [OtherRootPem]})
    ),
    %% One root key signed the lists
    Threshold = Config#{repo_root_keys => [RootPem, OtherRootPem], repo_root_threshold => 2},
    ?assertEqual({error, untrusted_key_list}, hex_repo:update_key_lists(Threshold)),
    ?assertMatch({ok, V2, _}, hex_repo:update_key_lists(Threshold#{repo_root_threshold => 1})),
    ?assertError(
        {badkey, repo_root_threshold},
        hex_repo:update_key_lists(maps:remove(repo_root_threshold, Threshold))
    ),
    ?assertEqual(
        {error, key_list_unavailable},
        hex_repo:update_key_lists((fixtures_config(#{}))#{repo_root_keys => [RootPem]})
    ),
    #{intermediate := V2Intermediate} = V2,
    Unreachable = fixtures_config(#{
        <<"https://repo.test/keys/intermediate">> => fun(_) -> {ok, {200, #{}, V2Intermediate}} end,
        <<"https://repo.test/keys/signing">> => fun(_) -> {error, timeout} end
    }),
    ?assertEqual(
        {error, key_list_unavailable},
        hex_repo:update_key_lists(Unreachable#{repo_root_keys => [RootPem]})
    ),
    ?assertError(
        {bad_root_key, <<"not a key">>},
        hex_repo:update_key_lists(Config#{repo_root_keys => [<<"not a key">>]})
    ),
    ok.

root_keys_test(_Config) ->
    #{root_pem := RootPem, signing := Signing, key_lists := KeyLists} = root_keys_fixture(1),
    Names = #{repository => <<"hexpm">>, packages => [#{name => <<"ecto">>}]},
    Package = #{repository => <<"hexpm">>, name => <<"ecto">>, releases => []},
    RSAKey = ct:get_config({ssl_certs, test_priv}),
    Fixtures = fun(SigningKeys) ->
        #{
            <<"https://repo.test/names">> => fun(_) ->
                {ok, {200, #{}, hex_registry:build_names(Names, RSAKey, SigningKeys)}}
            end,
            <<"https://repo.test/packages/ecto">> => fun(_) ->
                {ok, {200, #{}, hex_registry:build_package(Package, RSAKey, SigningKeys)}}
            end
        }
    end,
    Config = (fixtures_config(Fixtures([Signing])))#{
        repo_root_keys => [RootPem], repo_key_lists => KeyLists
    },

    ?assertMatch(
        {ok, {200, _, #{packages := [#{name := <<"ecto">>}]}}}, hex_repo:get_names(Config)
    ),
    ?assertMatch(
        {ok, {200, _, #{name := <<"ecto">>}}}, hex_repo:get_package(Config, <<"ecto">>)
    ),

    %% Without stored key lists
    ?assertEqual(
        {error, untrusted_signature}, hex_repo:get_names(maps:remove(repo_key_lists, Config))
    ),
    ?assertEqual(
        {error, untrusted_signature}, hex_repo:get_names(Config#{repo_key_lists => undefined})
    ),

    %% Stored key lists that fewer root keys signed than the client requires
    ?assertEqual(
        {error, untrusted_signature}, hex_repo:get_names(Config#{repo_root_threshold => 2})
    ),

    %% Stored key lists below the lowest version the client accepts
    ?assertEqual(
        {error, untrusted_signature},
        hex_repo:get_names(Config#{repo_min_key_list_version => 2})
    ),

    %% Key lists that another root key signed
    #{key_lists := OtherKeyLists} = root_keys_fixture(1),
    ?assertEqual(
        {error, untrusted_signature}, hex_repo:get_names(Config#{repo_key_lists => OtherKeyLists})
    ),

    %% A resource with only the RSA signature, and one by a key that the
    %% signing key list doesn't name
    Unsigned = (fixtures_config(Fixtures([])))#{
        repo_root_keys => [RootPem], repo_key_lists => KeyLists
    },
    ?assertEqual({error, untrusted_signature}, hex_repo:get_names(Unsigned)),
    ?assertEqual({error, untrusted_signature}, hex_repo:get_package(Unsigned, <<"ecto">>)),
    OtherKey = (fixtures_config(Fixtures([public_key:generate_key({namedCurve, secp256r1})])))#{
        repo_root_keys => [RootPem], repo_key_lists => KeyLists
    },
    ?assertEqual({error, untrusted_signature}, hex_repo:get_names(OtherKey)),

    %% The names resource served as the versions resource
    Swapped = (fixtures_config(#{
        <<"https://repo.test/versions">> => maps:get(
            <<"https://repo.test/names">>, Fixtures([Signing])
        )
    }))#{
        repo_root_keys => [RootPem], repo_key_lists => KeyLists
    },
    ?assertEqual({error, untrusted_signature}, hex_repo:get_versions(Swapped)),

    %% Without root keys the RSA signature is verified as before, and
    %% repo_verify => false skips both
    ?assertMatch(
        {ok, {200, _, _}},
        hex_repo:get_names(maps:without([repo_root_keys, repo_key_lists], Config))
    ),
    ?assertMatch({ok, {200, _, _}}, hex_repo:get_names(Unsigned#{repo_verify => false})),
    ok.

root_keys_organization_test(_Config) ->
    #{root_pem := RootPem, signing := Signing, key_lists := KeyLists} = root_keys_fixture(1),
    Policy = #{repository => <<"myorg">>, name => <<"strict">>, visibility => 'VISIBILITY_PUBLIC'},
    Config = (key_lists_config(KeyLists, #{
        <<"https://repo.test/repos/myorg/policies/strict">> => fun(_) ->
            {ok, {200, #{}, hex_registry:build_policy(Policy, none, [Signing])}}
        end
    }))#{
        repo_root_keys => [RootPem], repo_organization => <<"myorg">>
    },

    {ok, Updated, _} = hex_repo:update_key_lists(Config),

    %% The lists are fetched without the repository key and without an ETag
    #{intermediate := Intermediate, signing := SigningList} = KeyLists,
    NoCredentials = fun(Body) ->
        fun(Headers) ->
            ?assertEqual(#{}, maps:with([<<"authorization">>, <<"if-none-match">>], Headers)),
            {ok, {200, #{}, Body}}
        end
    end,
    WithCredentials = (fixtures_config(#{
        <<"https://repo.test/keys/intermediate">> => NoCredentials(Intermediate),
        <<"https://repo.test/keys/signing">> => NoCredentials(SigningList)
    }))#{
        repo_root_keys => [RootPem],
        repo_organization => <<"myorg">>,
        repo_key => <<"key">>,
        http_etag => <<"\"etag\"">>
    },
    ?assertMatch({ok, KeyLists, _}, hex_repo:update_key_lists(WithCredentials)),
    ?assertMatch(
        {ok, {200, _, #{name := <<"strict">>}}},
        hex_repo:get_policy(Config#{repo_key_lists => Updated}, <<"strict">>)
    ),
    ok.

default_root_keys_test(_Config) ->
    #{
        repo_public_key := undefined,
        repo_root_keys := [_, _, _] = RootKeys,
        repo_root_threshold := 2,
        repo_min_key_list_version := 1
    } = hex_core:default_config(),
    [
        begin
            [{'SubjectPublicKeyInfo', Der, not_encrypted}] = public_key:pem_decode(RootKey),
            ?assertEqual(
                {ok, 'KEY_ALGORITHM_ECDSA_P384_SHA384'}, hex_registry:public_key_algorithm(Der)
            )
        end
     || RootKey <- RootKeys
    ],

    %% Key lists that the default root keys didn't sign
    #{key_lists := KeyLists} = root_keys_fixture(1),
    Config = (key_lists_config(KeyLists))#{
        repo_root_keys => RootKeys, repo_root_threshold => 2, repo_min_key_list_version => 1
    },
    ?assertEqual({error, untrusted_key_list}, hex_repo:update_key_lists(Config)),
    ok.

root_keys_p384_test(_Config) ->
    Generate = fun(Curve) -> public_key:generate_key({namedCurve, Curve}) end,
    #{root_pem := RootPem, signing := Signing, key_lists := KeyLists} =
        root_keys_fixture(1, #{
            root => Generate(secp384r1),
            intermediate => Generate(secp256r1),
            signing => Generate(secp256r1)
        }),
    Names = #{repository => <<"hexpm">>, packages => [#{name => <<"ecto">>}]},
    Config = (key_lists_config(KeyLists, #{
        <<"https://repo.test/names">> => fun(_) ->
            {ok, {200, #{}, hex_registry:build_names(Names, none, [Signing])}}
        end
    }))#{
        repo_root_keys => [RootPem]
    },

    {ok, Updated, _} = hex_repo:update_key_lists(Config),
    ?assertMatch(
        {ok, {200, _, #{packages := [_]}}}, hex_repo:get_names(Config#{repo_key_lists => Updated})
    ),

    %% A root key on a curve that isn't P-256 or P-384
    #'ECPrivateKey'{parameters = P521, publicKey = Point} = Generate(secp521r1),
    P521Pem = public_key:pem_encode([
        public_key:pem_entry_encode('SubjectPublicKeyInfo', {#'ECPoint'{point = Point}, P521})
    ]),
    ?assertError(
        {bad_root_key, P521Pem}, hex_repo:update_key_lists(Config#{repo_root_keys => [P521Pem]})
    ),
    ok.

%% Hex.pm's root, intermediate, signing and freshness keys are all P-384
p384_keys_test(_Config) ->
    Generate = fun() -> public_key:generate_key({namedCurve, secp384r1}) end,
    #{root_pem := RootPem, signing := Signing, freshness := Freshness, key_lists := KeyLists} =
        root_keys_fixture(1, #{
            root => Generate(),
            intermediate => Generate(),
            signing => Generate(),
            freshness => Generate()
        }),
    Names = #{repository => <<"hexpm">>, packages => [#{name => <<"ecto">>}]},
    Hash = crypto:hash(sha256, hex_registry:encode_names(Names)),
    Header = hex_registry:build_freshness(Hash, erlang:system_time(second) + 3600, [Freshness]),
    Response = fun(Headers) ->
        fun(_) -> {ok, {200, Headers, hex_registry:build_names(Names, none, [Signing])}} end
    end,
    Config = fun(Headers) ->
        (key_lists_config(KeyLists, #{<<"https://repo.test/names">> => Response(Headers)}))#{
            repo_root_keys => [RootPem]
        }
    end,

    {ok, Updated, _} = hex_repo:update_key_lists(Config(#{})),
    Fresh = (Config(#{<<"x-hex-freshness">> => Header}))#{repo_key_lists => Updated},
    ?assertMatch({ok, {200, _, #{packages := [_]}}}, hex_repo:get_names(Fresh)),
    ?assertEqual(
        {error, untrusted_freshness},
        hex_repo:get_names((Config(#{}))#{repo_key_lists => Updated})
    ),
    ok.

freshness_test(_Config) ->
    Keys = root_keys_fixture(1),
    Freshness = public_key:generate_key({namedCurve, secp256r1}),
    #{root_pem := RootPem, signing := Signing, key_lists := KeyLists} =
        root_keys_fixture(1, Keys#{freshness => Freshness}),
    Names = #{repository => <<"hexpm">>, packages => [#{name => <<"ecto">>}]},
    Payload = hex_registry:encode_names(Names),
    Hash = crypto:hash(sha256, Payload),
    HexHash = string:lowercase(binary:encode_hex(Hash)),
    Body = hex_registry:build_names(Names, none, [Signing]),
    Now = erlang:system_time(second),
    Header = hex_registry:build_freshness(Hash, Now + 3600, [Freshness]),
    Config = fun(Headers) ->
        (fixtures_config(#{
            <<"https://repo.test/names">> => fun
                (#{<<"if-none-match">> := _}) -> {ok, {304, Headers, <<>>}};
                (_) -> {ok, {200, Headers, Body}}
            end
        }))#{
            repo_root_keys => [RootPem], repo_key_lists => KeyLists
        }
    end,
    Fresh = Config(#{<<"x-hex-freshness">> => Header, <<"etag">> => <<"\"a\"">>}),

    %% A 200 gives the payload hash and the freshness expiry to keep with the
    %% cached entry
    Expires = integer_to_binary(Now + 3600),
    {ok, {200, Headers, #{packages := [_]}}} = hex_repo:get_names(Fresh),
    ?assertEqual(HexHash, maps:get(<<"x-hex-payload-hash">>, Headers)),
    ?assertEqual(Expires, maps:get(<<"x-hex-freshness-expires">>, Headers)),
    ?assertEqual(<<"\"a\"">>, maps:get(<<"etag">>, Headers)),

    %% A 304 is checked against the hash of the cached entry
    Cached = Fresh#{http_etag => <<"\"a\"">>, repo_payload_hash => HexHash},
    ?assertMatch(
        {ok, {304, #{<<"x-hex-freshness-expires">> := Expires}, _}}, hex_repo:get_names(Cached)
    ),
    ?assertEqual(
        {error, untrusted_freshness}, hex_repo:get_names(Fresh#{http_etag => <<"\"a\"">>})
    ),
    OtherHash = string:lowercase(binary:encode_hex(crypto:hash(sha256, <<"other">>))),
    ?assertEqual(
        {error, untrusted_freshness}, hex_repo:get_names(Cached#{repo_payload_hash => OtherHash})
    ),
    ?assertEqual(
        {error, untrusted_freshness},
        hex_repo:get_names(Cached#{repo_payload_hash => <<"not a hash">>})
    ),
    ?assertEqual(
        {error, untrusted_freshness}, hex_repo:get_names(maps:remove(repo_key_lists, Cached))
    ),

    %% Responses without the header, with an expired one and with one for
    %% another payload
    Missing = Config(#{}),
    ?assertEqual({error, untrusted_freshness}, hex_repo:get_names(Missing)),
    ?assertEqual(
        {error, untrusted_freshness},
        hex_repo:get_names(Missing#{http_etag => <<"\"a\"">>, repo_payload_hash => HexHash})
    ),
    Expired = Config(#{
        <<"x-hex-freshness">> => hex_registry:build_freshness(Hash, Now - 10, [Freshness])
    }),
    ?assertEqual({error, {freshness_expired, Now - 10}}, hex_repo:get_names(Expired)),
    Other = Config(#{
        <<"x-hex-freshness">> => hex_registry:build_freshness(
            crypto:hash(sha256, <<"other">>), Now + 3600, [Freshness]
        )
    }),
    ?assertEqual({error, untrusted_freshness}, hex_repo:get_names(Other)),

    %% A signing key list without freshness keys needs no header, and the
    %% check is skipped without verification and without root keys
    #{key_lists := NoFreshness} = root_keys_fixture(1, Keys),
    {ok, {200, #{<<"x-hex-payload-hash">> := HexHash} = WithoutKeys, _}} =
        hex_repo:get_names(Missing#{repo_key_lists => NoFreshness}),
    ?assertNot(maps:is_key(<<"x-hex-freshness-expires">>, WithoutKeys)),
    ?assertMatch(
        {ok, {304, _, _}},
        hex_repo:get_names(Missing#{repo_key_lists => NoFreshness, http_etag => <<"\"a\"">>})
    ),
    {ok, {200, Unverified, _}} = hex_repo:get_names(Missing#{repo_verify => false}),
    ?assertNot(maps:is_key(<<"x-hex-payload-hash">>, Unverified)),
    %% A payload hash that the repository sends is dropped
    Sent = Config(#{<<"x-hex-freshness">> => Header, <<"x-hex-payload-hash">> => OtherHash}),
    {ok, {200, FromServer, _}} = hex_repo:get_names(Sent#{repo_verify => false}),
    ?assertNot(maps:is_key(<<"x-hex-payload-hash">>, FromServer)),
    ?assertMatch({ok, {200, #{<<"x-hex-payload-hash">> := HexHash}, _}}, hex_repo:get_names(Sent)),
    {ok, {304, NotModified, _}} = hex_repo:get_names(Sent#{
        http_etag => <<"\"a\"">>, repo_payload_hash => HexHash
    }),
    ?assertNot(maps:is_key(<<"x-hex-payload-hash">>, NotModified)),
    %% A freshness expiry that the repository sends is dropped too
    Later = #{<<"x-hex-freshness-expires">> => <<"9999999999">>},
    SentExpiry = Config(Later#{<<"x-hex-freshness">> => Header}),
    ?assertMatch(
        {ok, {200, #{<<"x-hex-freshness-expires">> := Expires}, _}}, hex_repo:get_names(SentExpiry)
    ),
    ?assertMatch(
        {ok, {304, #{<<"x-hex-freshness-expires">> := Expires}, _}},
        hex_repo:get_names(SentExpiry#{http_etag => <<"\"a\"">>, repo_payload_hash => HexHash})
    ),
    {ok, {304, NoFreshnessKeys, _}} = hex_repo:get_names(
        (Config(Later))#{repo_key_lists => NoFreshness, http_etag => <<"\"a\"">>}
    ),
    ?assertNot(maps:is_key(<<"x-hex-freshness-expires">>, NoFreshnessKeys)),
    ?assertMatch(
        {ok, {304, _, _}},
        hex_repo:get_names(Missing#{repo_verify => false, http_etag => <<"\"a\"">>})
    ),
    ok.

repo_org_not_set(_Config) ->
    Config = maps:remove(repo_organization, ?CONFIG),
    {ok, {200, _, #{repository := <<"hexpm">>, releases := Releases}}} = hex_repo:get_package(
        Config, <<"ecto">>
    ),
    [#{version := <<"1.0.0">>}] =
        lists:filter(fun(#{version := Version}) -> Version == <<"1.0.0">> end, Releases),

    {ok, {403, _, _}} = hex_repo:get_package(Config, <<"nonexisting">>),
    ok.

fingerprint_test(_Config) ->
    PublicKeyPem = <<
        "-----BEGIN PUBLIC KEY-----\n"
        "MIIBIjANBgkqhkiG9w0BAQEFAAOCAQ8AMIIBCgKCAQEApqREcFDt5vV21JVe2QNB\n"
        "Edvzk6w36aNFhVGWN5toNJRjRJ6m4hIuG4KaXtDWVLjnvct6MYMfqhC79HAGwyF+\n"
        "IqR6Q6a5bbFSsImgBJwz1oadoVKD6ZNetAuCIK84cjMrEFRkELtEIPNHblCzUkkM\n"
        "3rS9+DPlnfG8hBvGi6tvQIuZmXGCxF/73hU0/MyGhbmEjIKRtG6b0sJYKelRLTPW\n"
        "XgK7s5pESgiwf2YC/2MGDXjAJfpfCd0RpLdvd4eRiXtVlE9qO9bND94E7PgQ/xqZ\n"
        "J1i2xWFndWa6nfFnRxZmCStCOZWYYPlaxr+FZceFbpMwzTNs4g3d4tLNUcbKAIH4\n"
        "0wIDAQAB\n"
        "-----END PUBLIC KEY-----\n"
    >>,
    ExpectedFingerprint = "SHA256:O1LOYhHFW4kcrblKAxROaDEzLD8bn1seWbe5tq8TRsk",
    ?assertEqual(ExpectedFingerprint, hex_repo:fingerprint(PublicKeyPem)),
    ok.

fingerprint_equal_test(_Config) ->
    PublicKeyPem = <<
        "-----BEGIN PUBLIC KEY-----\n"
        "MIIBIjANBgkqhkiG9w0BAQEFAAOCAQ8AMIIBCgKCAQEApqREcFDt5vV21JVe2QNB\n"
        "Edvzk6w36aNFhVGWN5toNJRjRJ6m4hIuG4KaXtDWVLjnvct6MYMfqhC79HAGwyF+\n"
        "IqR6Q6a5bbFSsImgBJwz1oadoVKD6ZNetAuCIK84cjMrEFRkELtEIPNHblCzUkkM\n"
        "3rS9+DPlnfG8hBvGi6tvQIuZmXGCxF/73hU0/MyGhbmEjIKRtG6b0sJYKelRLTPW\n"
        "XgK7s5pESgiwf2YC/2MGDXjAJfpfCd0RpLdvd4eRiXtVlE9qO9bND94E7PgQ/xqZ\n"
        "J1i2xWFndWa6nfFnRxZmCStCOZWYYPlaxr+FZceFbpMwzTNs4g3d4tLNUcbKAIH4\n"
        "0wIDAQAB\n"
        "-----END PUBLIC KEY-----\n"
    >>,
    CorrectFingerprint = "SHA256:O1LOYhHFW4kcrblKAxROaDEzLD8bn1seWbe5tq8TRsk",
    WrongFingerprint = <<"SHA256:WrongFingerprint123456789012345678901234567">>,
    DifferentLengthFingerprint = "SHA256:TooShort",
    ?assert(hex_repo:fingerprint_equal(PublicKeyPem, CorrectFingerprint)),
    ?assertNot(hex_repo:fingerprint_equal(PublicKeyPem, WrongFingerprint)),
    ?assertNot(hex_repo:fingerprint_equal(PublicKeyPem, DifferentLengthFingerprint)),
    ok.

path_encoding_test(_Config) ->
    Config = ?CONFIG#{repo_organization => <<"my org">>},
    {ok, {200, _, Docs}} = hex_repo:get_docs(Config, <<"a/../b">>, <<"1.0.0?x">>),
    {ok, _} = hex_tarball:unpack_docs(Docs, memory),
    ok.

%%====================================================================
%% Helpers
%%====================================================================

fixtures_config(Fixtures) ->
    ?CONFIG#{http_adapter => {hex_http_test, #{fixtures => Fixtures}}}.

key_lists_config(KeyLists) ->
    key_lists_config(KeyLists, #{}).

key_lists_config(#{intermediate := Intermediate, signing := Signing}, Fixtures) ->
    fixtures_config(Fixtures#{
        <<"https://repo.test/keys/intermediate">> => fun(_) -> {ok, {200, #{}, Intermediate}} end,
        <<"https://repo.test/keys/signing">> => fun(_) -> {ok, {200, #{}, Signing}} end
    }).

%% A root key, an intermediate key and a signing key, with both key lists at
%% the given version. The lists expire a day from now.
root_keys_fixture(Version) ->
    Generate = fun() -> public_key:generate_key({namedCurve, secp256r1}) end,
    root_keys_fixture(Version, #{
        root => Generate(), intermediate => Generate(), signing => Generate()
    }).

root_keys_fixture(
    Version, #{root := Root, intermediate := Intermediate, signing := Signing} = Keys
) ->
    ExpiresAt = erlang:system_time(second) + 24 * 60 * 60,
    Active = fun(Key) ->
        PublicKey = hex_registry:public_key_der(Key),
        {ok, Algorithm} = hex_registry:public_key_algorithm(PublicKey),
        #{algorithm => Algorithm, public_key => PublicKey, status => 'KEY_ACTIVE'}
    end,
    KeyLists = #{
        intermediate => hex_registry:build_intermediate_keys(
            #{
                version => Version,
                expires_at => ExpiresAt,
                intermediate_keys => [Active(Intermediate)],
                root_keys => [Active(Root)]
            },
            [Root]
        ),
        signing => hex_registry:build_signing_keys(
            #{
                version => Version,
                expires_at => ExpiresAt,
                signing_keys => [Active(Signing)],
                freshness_keys => [Active(Key) || Key <- maps:values(maps:with([freshness], Keys))]
            },
            [Intermediate]
        )
    },
    RootPem = public_key:pem_encode([
        {'SubjectPublicKeyInfo', hex_registry:public_key_der(Root), not_encrypted}
    ]),
    Keys#{root_pem => RootPem, key_lists => KeyLists}.

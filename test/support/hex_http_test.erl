-module(hex_http_test).
-behaviour(hex_http).
-export([request/5, request_to_file/6]).
-define(TEST_REPO_URL, "https://repo.test").
-define(TEST_API_URL, "https://api.test").
-define(TEST_CI_URL, "https://ci.test").
-define(PRIVATE_KEY, ct:get_config({ssl_certs, test_priv})).
-define(PUBLIC_KEY, ct:get_config({ssl_certs, test_pub})).

%%====================================================================
%% API functions
%%====================================================================

%% A test can give responses of its own in the adapter config, as a map from
%% URI to a fun taking the headers (GET) or the headers and body (POST).
request(Method, URI, Headers, Body, Options) when is_binary(URI) and is_map(Headers) ->
    case maps:find(URI, maps:get(fixtures, Options, #{})) of
        {ok, Fixture} when Method =:= get -> Fixture(Headers);
        {ok, Fixture} when Method =:= post -> Fixture(Headers, Body);
        _ -> fixture(Method, URI, Headers, Body)
    end.

request_to_file(Method, URI, Headers, Body, Filename, Options) ->
    case request(Method, URI, Headers, Body, Options) of
        {ok, {200, RespHeaders, RespBody}} ->
            ok = file:write_file(Filename, RespBody),
            {ok, {200, RespHeaders}};
        {ok, {StatusCode, RespHeaders, _RespBody}} ->
            {ok, {StatusCode, RespHeaders}};
        {error, _} = Error ->
            Error
    end.

%%====================================================================
%% Internal functions
%%====================================================================

api_headers() ->
    #{
        <<"content-type">> => <<"application/vnd.hex+erlang; charset=utf-8">>
    }.

device_authorization_fixture() ->
    DeviceCode = base64:encode(crypto:strong_rand_bytes(32)),
    UserCode = iolist_to_binary([
        integer_to_binary(rand:uniform(9999)), "-",
        integer_to_binary(rand:uniform(9999))
    ]),
    Payload = #{
        <<"device_code">> => DeviceCode,
        <<"user_code">> => UserCode,
        <<"verification_uri">> => <<"https://hex.pm/oauth/device">>,
        <<"verification_uri_complete">> => <<"https://hex.pm/oauth/device?user_code=", UserCode/binary>>,
        <<"expires_in">> => 600,
        <<"interval">> => 0
    },
    {ok, {200, api_headers(), term_to_binary(Payload)}}.

fixture(get, _, #{<<"if-none-match">> := <<"\"dummy\"">> = ETag}, _) ->
    Headers = #{
      <<"etag">> => ETag
    },
    {ok, {304, Headers, <<"">>}};

%% Repo API

fixture(get, <<?TEST_REPO_URL, "/names">>, _, _) ->
    Names = #{
        repository => <<"hexpm">>,
        packages => [
            #{name => <<"ecto">>}
        ]
    },
    Payload = hex_registry:encode_names(Names),
    Signed = hex_registry:sign_protobuf(Payload, ?PRIVATE_KEY),
    Compressed = zlib:gzip(Signed),
    Headers = #{
      <<"etag">> => <<"\"dummy\"">>
    },
    {ok, {200, Headers, Compressed}};

fixture(get, <<?TEST_REPO_URL, "/versions">>, _, _) ->
    Versions = #{
        repository => <<"hexpm">>,
        packages => [
            #{name => <<"ecto">>, versions => [<<"1.0.0">>]}
        ]
    },
    Payload = hex_registry:encode_versions(Versions),
    Signed = hex_registry:sign_protobuf(Payload, ?PRIVATE_KEY),
    Compressed = zlib:gzip(Signed),
    Headers = #{
      <<"etag">> => <<"\"dummy\"">>
    },
    {ok, {200, Headers, Compressed}};

fixture(get, <<?TEST_REPO_URL, "/packages/ecto">>, _, _) ->
    Package = #{
        repository => <<"hexpm">>,
        name => <<"ecto">>,
        releases => [
            #{
                version => <<"1.0.0">>,
                inner_checksum => <<"dummy">>,
                outer_checksum => <<"dummy">>,
                dependencies => []
            }
        ]
    },
    Payload = hex_registry:encode_package(Package),
    Signed = hex_registry:sign_protobuf(Payload, ?PRIVATE_KEY),
    Compressed = zlib:gzip(Signed),
    Headers = #{
      <<"etag">> => <<"\"dummy\"">>
    },
    {ok, {200, Headers, Compressed}};

fixture(get, <<?TEST_REPO_URL, "/repos/myorg/policies/strict-prod">>, _, _) ->
    Policy = #{
        repository => <<"myorg">>,
        name => <<"strict-prod">>,
        description => <<"Production policy">>,
        visibility => 'VISIBILITY_PUBLIC',
        repositories => [
            #{
                repository => <<"hexpm">>,
                restriction => #{
                    advisory_min_severity => 'SEVERITY_HIGH',
                    retirement_reasons => ['RETIRED_INVALID', 'RETIRED_SECURITY'],
                    cooldown => <<"14d">>
                },
                overrides => [
                    #{
                        action => 'OVERRIDE_ACTION_ALLOW',
                        ref => #{package => <<"phoenix">>, requirement => <<"1.7.18">>},
                        comment => <<"Approved release">>
                    },
                    #{action => 'OVERRIDE_ACTION_DENY', ref => #{package => <<"foo">>}},
                    #{
                        action => 'OVERRIDE_ACTION_ADVISORY',
                        ref => #{package => <<"phoenix">>, requirement => <<"~> 1.7">>},
                        advisory_id => <<"CVE-2026-0001">>
                    },
                    #{
                        action => 'OVERRIDE_ACTION_RETIREMENT',
                        ref => #{package => <<"legacy">>},
                        retirement_reason => 'RETIRED_DEPRECATED'
                    },
                    #{
                        action => 'OVERRIDE_ACTION_COOLDOWN',
                        ref => #{package => <<"hotfix">>, requirement => <<"== 2.0.1">>}
                    }
                ]
            },
            #{
                repository => <<"myorg">>,
                overrides => []
            }
        ]
    },
    Payload = hex_registry:encode_policy(Policy),
    Signed = hex_registry:sign_protobuf(Payload, ?PRIVATE_KEY),
    Compressed = zlib:gzip(Signed),
    Headers = #{
      <<"etag">> => <<"\"dummy\"">>
    },
    {ok, {200, Headers, Compressed}};

fixture(get, <<?TEST_REPO_URL, "/tarballs/ecto-1.0.0.tar">>, _, _) ->
    Headers = #{
      <<"etag">> => <<"\"dummy\"">>
    },
    Metadata = #{
        <<"name">> => <<"ecto">>,
        <<"version">> => <<"1.0.0">>
    },
    {ok, #{tarball := Tarball}} = hex_tarball:create(Metadata, []),
    {ok, {200, Headers, Tarball}};

fixture(get, <<?TEST_REPO_URL, "/docs/ecto-1.0.0.tar.gz">>, _, _) ->
    Headers = #{
      <<"etag">> => <<"\"dummy\"">>
    },
    {ok, Docs} = hex_tarball:create_docs([]),
    {ok, {200, Headers, Docs}};

fixture(get, <<?TEST_REPO_URL, "/repos/my%20org/docs/a%2F..%2Fb-1.0.0%3Fx.tar.gz">>, _, _) ->
    {ok, Docs} = hex_tarball:create_docs([]),
    {ok, {200, #{}, Docs}};

fixture(get, <<?TEST_REPO_URL, "/installs/hex-1.x.csv">>, _, _) ->
    Headers = #{
      <<"etag">> => <<"\"dummy\"">>
    },
    CSV = <<"1.0.0,abc123,1.13.0\n1.1.0,def456,1.14.0\n">>,
    {ok, {200, Headers, CSV}};

fixture(get, <<?TEST_REPO_URL, "/public_key">>, _, _) ->
    Headers = #{
      <<"etag">> => <<"\"dummy\"">>
    },
    {ok, {200, Headers, ?PUBLIC_KEY}};

fixture(get, <<?TEST_REPO_URL, _/binary>>, _, _) ->
    {ok, {403, #{}, <<"not found">>}};

%% HTTP API

fixture(get, <<?TEST_API_URL, "/auth?domain=repository&resource=gustafson_motors">>, _, _) ->
    {ok, {204, api_headers(), term_to_binary(nil)}};

fixture(get, <<?TEST_API_URL, "/auth?domain=package&resource=acme%2Fecto">>, _, _) ->
    {ok, {204, api_headers(), term_to_binary(nil)}};

fixture(get, <<?TEST_API_URL, "/users/josevalim">>, _, _) ->
    Payload = #{
        <<"username">> => <<"josevalim">>,
        <<"packages">> => []
    },
    {ok, {200, api_headers(), term_to_binary(Payload)}};

%% /packages/:package

fixture(get, <<?TEST_API_URL, "/packages/ecto">>, _, _) ->
    Payload = #{
        <<"name">> => <<"ecto">>,
        <<"releases">> => []
    },
    {ok, {200, api_headers(), term_to_binary(Payload)}};

fixture(get, <<?TEST_API_URL, "/packages/compressed">>, _, _) ->
    Payload = #{
        <<"name">> => <<"compressed">>,
        <<"releases">> => lists:duplicate(1000, #{<<"version">> => <<"1.0.0">>})
    },
    {ok, {200, api_headers(), term_to_binary(Payload, [compressed])}};

fixture(get, <<?TEST_API_URL, "/packages/nonexisting">>, _, _) ->
    Payload = #{
        <<"message">> => <<"Page not found">>,
        <<"status">> => 404
    },
    {ok, {404, api_headers(), term_to_binary(Payload)}};

%% /packages/:package/releases/:version

fixture(get, <<?TEST_API_URL, "/packages/ecto/releases/1.0.0">>, _, _) ->
    Payload = #{
        <<"version">> => <<"1.0.0">>,
        <<"requirements">> => #{
            <<"decimal">> => #{
                <<"requirement">> => <<"~> 1.0">>,
                <<"optional">> => false,
                <<"app">> => <<"decimal">>
            }
        }
    },
    {ok, {200, api_headers(), term_to_binary(Payload)}};

%% /packages/:name/releases - test expect header presence

fixture(post, <<?TEST_API_URL, "/packages/expect_test/releases?replace=false">>, Headers, _) ->
    % Verify that Expect: 100-continue header is present
    case maps:get(<<"expect">>, Headers, undefined) of
        <<"100-continue">> ->
            Payload = #{
                <<"version">> => <<"1.0.0">>,
                <<"requirements">> => #{}
            },
            {ok, {200, api_headers(), term_to_binary(Payload)}};
        _ ->
            error({expect_header_missing, Headers})
    end;

%% /packages/:name/releases - test expect header absence

fixture(post, <<?TEST_API_URL, "/packages/no_expect_test/releases?replace=false">>, Headers, _) ->
    % Verify that Expect header is NOT present
    case maps:get(<<"expect">>, Headers, undefined) of
        undefined ->
            Payload = #{
                <<"version">> => <<"1.0.0">>,
                <<"requirements">> => #{}
            },
            {ok, {200, api_headers(), term_to_binary(Payload)}};
        Value ->
            error({expect_header_present, Value})
    end;

%% /packages/:name/releases

fixture(post, <<?TEST_API_URL, "/packages/ecto/releases?replace=false">>, _, _) ->
    Payload = #{
        <<"version">> => <<"1.0.0">>,
        <<"requirements">> => #{
            <<"decimal">> => #{
                <<"requirement">> => <<"~> 1.0">>,
                <<"optional">> => false,
                <<"app">> => <<"decimal">>
            }
        }
    },
    {ok, {200, api_headers(), term_to_binary(Payload)}};

%% /packages/:name/releases?replace=false&owner=acme

fixture(post, <<?TEST_API_URL, "/packages/ecto/releases?replace=false&owner=acme">>, _, _) ->
    Payload = #{<<"version">> => <<"1.0.0">>},
    {ok, {201, api_headers(), term_to_binary(Payload)}};

%% /packages/:name/releases?replace=true

fixture(post, <<?TEST_API_URL, "/packages/ecto/releases?replace=true">>, _, _) ->
    Payload = #{
        <<"version">> => <<"1.0.0">>,
        <<"requirements">> => #{
            <<"decimal">> => #{
                <<"requirement">> => <<"~> 1.0">>,
                <<"optional">> => false,
                <<"app">> => <<"decimal">>
            }
        }
    },
    {ok, {201, api_headers(), term_to_binary(Payload)}};

%% /packages

fixture(get, <<?TEST_API_URL, "/packages?search=ecto", _/binary>>, _, _) ->
    Payload = [
        #{
            <<"name">> => <<"ecto">>,
            <<"releases">> => []
        }
    ],
    {ok, {200, api_headers(), term_to_binary(Payload)}};

%% /packages/:package/owners

fixture(get, <<?TEST_API_URL, "/packages/decimal/owners", _/binary>>, #{<<"authorization">> := Token}, _) when is_binary(Token) ->
    Payload = [
        #{
            <<"username">> => <<"ericmj">>
        }
    ],
    {ok, {200, api_headers(), term_to_binary(Payload)}};

fixture(get, <<?TEST_API_URL, "/packages/decimal/owners", _/binary>>, _, _) ->
    {ok, {401, api_headers(), <<"">>}};

%% /keys

fixture(get, <<?TEST_API_URL, "/keys">>, #{<<"authorization">> := Token}, _) when is_binary(Token) ->
    Payload = [
        #{
            <<"name">> => <<"key-1">>
        }
    ],
    {ok, {200, api_headers(), term_to_binary(Payload)}};

fixture(get, <<?TEST_API_URL, "/keys/", Name/binary>>, #{<<"authorization">> := Token}, _) when is_binary(Token) ->
    Payload = #{
        <<"name">> => Name
    },
    {ok, {200, api_headers(), term_to_binary(Payload)}};

fixture(get, <<?TEST_API_URL, "/keys", _/binary>>, _, _) ->
    {ok, {401, api_headers(), <<"">>}};

fixture(post, <<?TEST_API_URL, "/keys">>, #{<<"authorization">> := Token}, {_, Body}) when is_binary(Token) ->
    {ok, {201, api_headers(), Body}};

fixture(delete, <<?TEST_API_URL, "/keys/", Name/binary>>, #{<<"authorization">> := Token}, _) when is_binary(Token) ->
    Payload = #{
        <<"name">> => Name
    },
    {ok, {200, api_headers(), term_to_binary(Payload)}};

fixture(post, <<?TEST_API_URL, "/short_url">>, _, {_, Body}) ->
    DecodedBody = binary_to_term(Body),
    #{<<"url">> := URL} = DecodedBody,
    ShortURL = <<"https://hex.pm/l/", (integer_to_binary(erlang:phash2(URL)))/binary>>,
    Payload = #{
        <<"url">> => ShortURL
    },
    {ok, {201, api_headers(), term_to_binary(Payload)}};

%% OAuth API

%% hexpm authenticates an API request before routing it, so a device or token
%% request that carries a credential it refuses gets a 401 and never reaches
%% the grant. Every credential in these tests is one it would refuse.
fixture(Method, <<?TEST_API_URL, Path/binary>>, #{<<"authorization">> := _}, _) when
    (Method =:= post andalso
        (Path =:= <<"/oauth/device_authorization">> orelse Path =:= <<"/oauth/token">>)) orelse
        (Method =:= get andalso Path =:= <<"/oidc/audience">>)
->
    Headers = maps:put(
        <<"www-authenticate">>, <<"Bearer realm=\"hex\", error=\"invalid_token\"">>, api_headers()
    ),
    Payload = #{<<"message">> => <<"invalid or expired access token">>},
    {ok, {401, Headers, term_to_binary(Payload)}};

fixture(post, <<?TEST_API_URL, "/oauth/device_authorization">>, _, {_, Body}) ->
    DecodedBody = binary_to_term(Body),
    #{<<"client_id">> := _ClientId, <<"scope">> := _Scope} = DecodedBody,
    receive
        {hex_http_test, oauth_device_authorization_response, Response} ->
            Response
    after 0 ->
        device_authorization_fixture()
    end;

fixture(post, <<?TEST_API_URL, "/oauth/token">>, _, {_, Body}) ->
    DecodedBody = binary_to_term(Body),
    case maps:get(<<"grant_type">>, DecodedBody) of
        <<"urn:ietf:params:oauth:grant-type:device_code">> ->
            receive
                {hex_http_test, oauth_device_response, Response} ->
                    Response
            after 0 ->
                % Default: simulate pending authorization
                ErrorPayload = #{
                    <<"error">> => <<"authorization_pending">>,
                    <<"error_description">> => <<"Authorization pending">>
                },
                {ok, {400, api_headers(), term_to_binary(ErrorPayload)}}
            end;
        <<"urn:ietf:params:oauth:grant-type:token-exchange">> ->
            % Simulate successful token exchange
            AccessToken = base64:encode(crypto:strong_rand_bytes(32)),
            Payload = #{
                <<"access_token">> => AccessToken,
                <<"token_type">> => <<"Bearer">>,
                <<"expires_in">> => 3600
            },
            {ok, {200, api_headers(), term_to_binary(Payload)}};
        <<"refresh_token">> ->
            receive
                {hex_http_test, oauth_refresh_response, Response} ->
                    Response
            after 0 ->
                % Default: simulate successful token refresh
                NewAccessToken = base64:encode(crypto:strong_rand_bytes(32)),
                NewRefreshToken = base64:encode(crypto:strong_rand_bytes(32)),
                Payload = #{
                    <<"access_token">> => NewAccessToken,
                    <<"refresh_token">> => NewRefreshToken,
                    <<"token_type">> => <<"Bearer">>,
                    <<"expires_in">> => 3600
                },
                {ok, {200, api_headers(), term_to_binary(Payload)}}
            end;
        <<"client_credentials">> ->
            receive
                {hex_http_test, client_credentials_response, Response} ->
                    Response
            after 0 ->
                % Simulate successful client credentials token exchange
                #{<<"scope">> := Scope} = DecodedBody,
                AccessToken = base64:encode(crypto:strong_rand_bytes(32)),
                Payload = #{
                    <<"access_token">> => AccessToken,
                    <<"token_type">> => <<"bearer">>,
                    <<"expires_in">> => 1800,
                    <<"scope">> => Scope
                },
                {ok, {200, api_headers(), term_to_binary(Payload)}}
            end;
        <<"urn:ietf:params:oauth:grant-type:jwt-bearer">> ->
            receive
                {hex_http_test, jwt_bearer_response, Response} ->
                    Response
            after 0 ->
                % Named after the scope, so a test can tell what was asked for
                #{<<"scope">> := Scope} = DecodedBody,
                AccessToken = <<"minted.", Scope/binary>>,
                Payload = #{
                    <<"access_token">> => AccessToken,
                    <<"token_type">> => <<"bearer">>,
                    <<"expires_in">> => 900,
                    <<"scope">> => Scope
                },
                {ok, {200, api_headers(), term_to_binary(Payload)}}
            end;
        _ ->
            ErrorPayload = #{
                <<"error">> => <<"unsupported_grant_type">>,
                <<"error_description">> => <<"Unsupported grant type">>
            },
            {ok, {400, api_headers(), term_to_binary(ErrorPayload)}}
    end;

fixture(post, <<?TEST_API_URL, "/oauth/organization_authorization">>, _, {_, Body}) ->
    #{<<"organizations">> := Organizations} = binary_to_term(Body),
    Joined = iolist_to_binary(lists:join(<<"-">>, Organizations)),
    Payload = #{
        <<"verification_uri">> => <<"https://hex.pm/organizations/authorize/", Joined/binary>>,
        <<"expires_in">> => 600
    },
    {ok, {201, api_headers(), term_to_binary(Payload)}};

fixture(post, <<?TEST_API_URL, "/oauth/revoke">>, _, _) ->
    % OAuth revoke always returns 200 OK per RFC 7009
    {ok, {200, api_headers(), term_to_binary(nil)}};

fixture(get, <<?TEST_API_URL, "/oidc/audience">>, _, _) ->
    receive
        {hex_http_test, oidc_audience_response, Response} ->
            Response
    after 0 ->
        Payload = #{<<"audience">> => <<"hexpm">>},
        {ok, {200, api_headers(), term_to_binary(Payload)}}
    end;

%% CI OIDC token providers (Workload Identity)

fixture(get, <<?TEST_CI_URL, "/token", _/binary>>, Headers, _) when
    not is_map_key(<<"authorization">>, Headers) orelse
        map_get(<<"authorization">>, Headers) =/= <<"Bearer request_token">>
->
    {ok, {401, #{}, <<"">>}};
fixture(get, <<?TEST_CI_URL, "/token", _/binary>> = URI, _Headers, _) ->
    receive
        {hex_http_test, ci_oidc_token_response, Response} ->
            Response
    after 0 ->
        #{query := Query} = uri_string:parse(URI),
        #{<<"audience">> := Audience} = maps:from_list(uri_string:dissect_query(Query)),
        Value = <<"oidc.", Audience/binary, ".token">>,
        Headers = #{<<"content-type">> => <<"application/json">>},
        {ok, {200, Headers, <<"{\"count\":1,\"value\":\"", Value/binary, "\"}">>}}
    end;

%% Other

fixture(Method, URI, _, _) ->
    error({no_fixture, Method, URI}).

-module(hex_registry_SUITE).

-compile([export_all]).

-include_lib("eunit/include/eunit.hrl").
-include_lib("public_key/include/public_key.hrl").
-include_lib("common_test/include/ct.hrl").

suite() ->
    [{require, {ssl_certs, [test_pub, test_priv, hexpm_pub]}}].

all() ->
    [
        names_test,
        versions_test,
        package_test,
        policy_test,
        policy_malformed_test,
        signed_test,
        signatures_test,
        signatures_prefix_test,
        signatures_key_status_test,
        key_lists_test,
        trusted_root_keys_test,
        too_many_signatures_test,
        unknown_algorithm_test,
        update_key_lists_test,
        update_key_lists_rollback_test,
        min_signing_keys_version_test,
        update_key_lists_expiry_test,
        update_key_lists_revoked_test,
        revoked_root_key_stays_revoked_test,
        public_key_encoding_test,
        unpack_without_rsa_signature_test,
        signature_entries_not_decoded_test,
        update_key_lists_retiring_test,
        unpack_key_lists_test,
        p384_test,
        root_threshold_test,
        freshness_test,
        freshness_vector_test,
        sign_fun_test,
        sign_fun_bad_signature_test,
        signed_bytes_test,
        gunzip_test,
        gunzip_empty_members_test,
        gunzip_one_byte_members_test,
        unpack_too_big_test
    ].

names_test(_Config) ->
    TestPublicKey = ct:get_config({ssl_certs, test_pub}),
    TestPrivateKey = ct:get_config({ssl_certs, test_priv}),
    Packages = [
        #{name => <<"foo">>, updated_at => #{seconds => 0, nanos => 0}},
        #{name => <<"bar">>, updated_at => #{seconds => 1619818073, nanos => 999}}
    ],
    Names = #{
        repository => <<"hexpm">>,
        packages => Packages
    },
    Payload = hex_registry:build_names(Names, TestPrivateKey),
    ?assertMatch({ok, Names}, hex_registry:unpack_names(Payload, <<"hexpm">>, TestPublicKey)),
    ?assertMatch({ok, Names}, hex_registry:unpack_names(Payload, no_verify, TestPublicKey)),
    ?assertMatch(
        {error, bad_repo_name}, hex_registry:unpack_names(Payload, <<"other_repo">>, TestPublicKey)
    ),
    ok.

versions_test(_Config) ->
    TestPublicKey = ct:get_config({ssl_certs, test_pub}),
    TestPrivateKey = ct:get_config({ssl_certs, test_priv}),
    Packages = [
        #{
            name => <<"foo">>,
            versions => [<<"1.0.0-rc.1">>, <<"1.1.0-rc.2">>, <<"1.1.0">>],
            retired => [0, 1],
            with_advisories => [0, 1]
        },
        #{
            name => <<"bar">>,
            versions => [<<"1.0.0">>],
            retired => [],
            with_advisories => []
        }
    ],
    Versions = #{
        repository => <<"hexpm">>,
        packages => Packages
    },
    Payload = hex_registry:build_versions(Versions, TestPrivateKey),
    ?assertMatch({ok, Versions}, hex_registry:unpack_versions(Payload, <<"hexpm">>, TestPublicKey)),
    ?assertMatch({ok, Versions}, hex_registry:unpack_versions(Payload, no_verify, TestPublicKey)),
    ?assertMatch(
        {error, bad_repo_name},
        hex_registry:unpack_versions(Payload, <<"other_repo">>, TestPublicKey)
    ),
    ok.

package_test(_Config) ->
    TestPublicKey = ct:get_config({ssl_certs, test_pub}),
    TestPrivateKey = ct:get_config({ssl_certs, test_priv}),
    Releases = [
        #{
            version => <<"1.0.0">>,
            inner_checksum => <<"some checksum">>,
            outer_checksum => <<"some checksum">>,
            dependencies => [
                #{
                    package => <<"foo">>,
                    requirement => <<"~> 1.0">>,
                    optional => false,
                    app => <<"foo_app">>,
                    repository => <<"hexpm">>
                },
                #{
                    package => <<"bar">>,
                    requirement => <<"~> 1.0">>,
                    optional => false,
                    app => <<>>,
                    repository => <<>>
                }
            ],
            retired => #{
                reason => 'RETIRED_SECURITY',
                message => <<"CVE-XXXX">>
            },
            advisory_indexes => [0]
        }
    ],
    Package = #{
        name => <<"foobar">>,
        repository => <<"hexpm">>,
        releases => Releases,
        advisories => [
            #{
                id => <<"GHSA-abcd-1234-efgh">>,
                summary => <<"Remote code execution via malformed input">>,
                html_url => <<"https://github.com/advisories/GHSA-abcd-1234-efgh">>,
                severity => 'SEVERITY_HIGH',
                cvss_score => 8.0,
                api_url => <<"https://api.osv.dev/v1/vulns/GHSA-abcd-1234-efgh">>,
                aliases => [<<"CVE-2026-0001">>, <<"NVD-CVE-2026-0001">>]
            }
        ]
    },
    Payload = hex_registry:build_package(Package, TestPrivateKey),
    ?assertMatch(
        {ok, Package},
        hex_registry:unpack_package(Payload, <<"hexpm">>, <<"foobar">>, TestPublicKey)
    ),
    ?assertMatch(
        {ok, Package}, hex_registry:unpack_package(Payload, no_verify, no_verify, TestPublicKey)
    ),
    ?assertMatch(
        {error, bad_repo_name},
        hex_registry:unpack_package(Payload, <<"other_repo">>, <<"foobar">>, TestPublicKey)
    ),
    ?assertMatch(
        {error, bad_repo_name},
        hex_registry:unpack_package(Payload, <<"hexpm">>, <<"other_package">>, TestPublicKey)
    ),
    ok.

policy_test(_Config) ->
    TestPublicKey = ct:get_config({ssl_certs, test_pub}),
    TestPrivateKey = ct:get_config({ssl_certs, test_priv}),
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
                        advisory_id => <<"CVE-2026-0001">>,
                        comment => <<"Mitigated by configuration">>
                    },
                    #{
                        action => 'OVERRIDE_ACTION_RETIREMENT',
                        ref => #{package => <<"legacy">>},
                        retirement_reason => 'RETIRED_DEPRECATED'
                    },
                    #{
                        action => 'OVERRIDE_ACTION_COOLDOWN',
                        ref => #{package => <<"hotfix">>, requirement => <<"== 2.0.1">>},
                        comment => <<"Urgent security fix">>
                    }
                ]
            },
            #{
                repository => <<"myorg">>,
                overrides => [
                    #{action => 'OVERRIDE_ACTION_DENY', ref => #{package => <<"old-package">>}}
                ]
            }
        ]
    },
    Payload = hex_registry:build_policy(Policy, TestPrivateKey),
    ?assertMatch(
        {ok, Policy},
        hex_registry:unpack_policy(Payload, <<"myorg">>, <<"strict-prod">>, TestPublicKey)
    ),
    ?assertMatch(
        {error, bad_repo_name},
        hex_registry:unpack_policy(Payload, <<"other">>, <<"strict-prod">>, TestPublicKey)
    ),
    ?assertMatch(
        {error, bad_repo_name},
        hex_registry:unpack_policy(Payload, <<"myorg">>, <<"other">>, TestPublicKey)
    ),
    EncodedPayload = hex_registry:encode_policy(Policy),
    ?assertMatch({ok, Policy}, hex_registry:decode_policy(EncodedPayload, no_verify, no_verify)),
    %% unpack while skipping repo/name check; signature still verified
    {ok, _} =
        hex_registry:unpack_policy(Payload, no_verify, no_verify, TestPublicKey),
    ok.

policy_malformed_test(_Config) ->
    MissingRef = hex_pb_policy:decode_msg(
        <<26, 13, "CVE-2026-0001">>,
        'Override'
    ),
    ?assertEqual(
        #{action => '$undef', advisory_id => <<"CVE-2026-0001">>},
        MissingRef
    ),
    ?assertException(
        error,
        {gpb_type_error, _},
        hex_pb_policy:verify_msg(MissingRef, 'Override')
    ),
    ?assertException(
        error,
        {gpb_error, {decoding_failure, _}},
        hex_pb_policy:decode_msg(<<18, 20, "truncated">>, 'Override')
    ),
    ok.

signed_test(_Config) ->
    TestPublicKey = ct:get_config({ssl_certs, test_pub}),
    TestPrivateKey = ct:get_config({ssl_certs, test_priv}),
    HexpmPublicKey = ct:get_config({ssl_certs, hexpm_pub}),

    Names = #{repository => <<"hexpm">>, packages => []},
    Payload = hex_registry:encode_names(Names),

    Signed = hex_registry:sign_protobuf(Payload, TestPrivateKey),
    #{payload := Payload} = hex_registry:decode_signed(Signed),
    {ok, Payload} = hex_registry:decode_and_verify_signed(Signed, TestPublicKey),
    {ok, #{packages := []}} = hex_registry:decode_names(Payload, <<"hexpm">>),

    {error, bad_key} = hex_registry:decode_and_verify_signed(Signed, <<"bad">>),

    {error, bad_signature} = hex_registry:decode_and_verify_signed(Signed, HexpmPublicKey),

    ok.

signatures_test(_Config) ->
    TestPublicKey = ct:get_config({ssl_certs, test_pub}),
    TestPrivateKey = ct:get_config({ssl_certs, test_priv}),
    KeyA = generate_key(),
    KeyB = generate_key(),
    Names = #{repository => <<"hexpm">>, packages => [#{name => <<"foo">>}]},

    Payload = hex_registry:build_names(Names, none, [KeyA, KeyB]),
    Signed = zlib:gunzip(Payload),
    EncodedNames = hex_registry:encode_names(Names),
    #{payload := EncodedNames, signatures := [_, _]} = Decoded = hex_registry:decode_signed(Signed),
    ?assertNot(maps:is_key(signature, Decoded)),
    ?assertEqual(
        {ok, EncodedNames},
        hex_registry:decode_and_verify_signatures(Signed, names, signing_keys([KeyA, KeyB]))
    ),
    ?assertEqual(
        {ok, EncodedNames},
        hex_registry:decode_and_verify_signatures(Signed, names, signing_keys([KeyA]))
    ),
    ?assertEqual(
        {ok, EncodedNames},
        hex_registry:decode_and_verify_signatures(Signed, names, signing_keys([KeyB]))
    ),
    ?assertEqual(
        {error, bad_signature},
        hex_registry:decode_and_verify_signatures(Signed, names, signing_keys([generate_key()]))
    ),
    ?assertEqual(
        {error, bad_signature},
        hex_registry:decode_and_verify_signatures(Signed, names, signing_keys([]))
    ),
    ?assertEqual(
        {error, bad_signature},
        hex_registry:decode_and_verify_signatures(<<"garbage!">>, names, signing_keys([KeyA]))
    ),

    WithRSA = hex_registry:build_names(Names, TestPrivateKey, [KeyA]),
    ?assertEqual({ok, Names}, hex_registry:unpack_names(WithRSA, <<"hexpm">>, TestPublicKey)),
    ?assertEqual(
        {ok, EncodedNames},
        hex_registry:decode_and_verify_signatures(
            zlib:gunzip(WithRSA), names, signing_keys([KeyA])
        )
    ),

    Versions = #{repository => <<"hexpm">>, packages => []},
    {ok, EncodedVersions} = hex_registry:decode_and_verify_signatures(
        zlib:gunzip(hex_registry:build_versions(Versions, none, [KeyA])),
        versions,
        signing_keys([KeyA])
    ),
    ?assertEqual({ok, Versions}, hex_registry:decode_versions(EncodedVersions, <<"hexpm">>)),

    Package = #{name => <<"foo">>, repository => <<"hexpm">>, releases => [], advisories => []},
    {ok, EncodedPackage} = hex_registry:decode_and_verify_signatures(
        zlib:gunzip(hex_registry:build_package(Package, none, [KeyA])),
        package,
        signing_keys([KeyA])
    ),
    ?assertEqual(
        {ok, Package}, hex_registry:decode_package(EncodedPackage, <<"hexpm">>, <<"foo">>)
    ),

    Policy = #{repository => <<"myorg">>, name => <<"prod">>, visibility => 'VISIBILITY_PUBLIC'},
    {ok, EncodedPolicy} = hex_registry:decode_and_verify_signatures(
        zlib:gunzip(hex_registry:build_policy(Policy, none, [KeyA])),
        policy,
        signing_keys([KeyA])
    ),
    ?assertMatch(
        {ok, #{name := <<"prod">>}},
        hex_registry:decode_policy(EncodedPolicy, <<"myorg">>, <<"prod">>)
    ),
    ok.

signatures_prefix_test(_Config) ->
    Key = generate_key(),
    SigningKeys = signing_keys([Key]),
    Payload = hex_registry:encode_names(#{repository => <<"hexpm">>, packages => []}),
    Signed = hex_registry:sign_protobuf(names, Payload, none, [Key]),
    ?assertEqual(
        {ok, Payload}, hex_registry:decode_and_verify_signatures(Signed, names, SigningKeys)
    ),
    [
        ?assertEqual(
            {error, bad_signature},
            hex_registry:decode_and_verify_signatures(Signed, Resource, SigningKeys)
        )
     || Resource <- [versions, package, policy]
    ],

    [
        begin
            SignedKeys = hex_registry:sign_keys(KeyList, Payload, [Key]),
            #{signatures := Signatures} = hex_pb_signed:decode_msg(SignedKeys, 'SignedKeys'),
            OtherTier = hex_pb_signed:encode_msg(
                #{payload => Payload, signatures => Signatures}, 'Signed'
            ),
            ?assertEqual(
                {error, bad_signature},
                hex_registry:decode_and_verify_signatures(OtherTier, names, SigningKeys)
            )
        end
     || KeyList <- [intermediate_keys, signing_keys]
    ],

    Root = generate_key(),
    Intermediate = generate_key(),
    Opts = #{root_keys => active_keys([Root]), now => 1999999000},
    IntermediatePayload = hex_registry:encode_intermediate_keys(intermediate_keys([Intermediate])),
    SigningPayload = hex_registry:encode_signing_keys(SigningKeys),
    Lists = fun(IntermediatePrefix, SigningPrefix) ->
        #{
            intermediate => zlib:gzip(
                hex_registry:sign_keys(IntermediatePrefix, IntermediatePayload, [Root])
            ),
            signing => zlib:gzip(
                hex_registry:sign_keys(SigningPrefix, SigningPayload, [Intermediate])
            )
        }
    end,
    ?assertMatch(
        {ok, _}, hex_registry:unpack_key_lists(Lists(intermediate_keys, signing_keys), Opts)
    ),
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:unpack_key_lists(Lists(signing_keys, signing_keys), Opts)
    ),
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:unpack_key_lists(Lists(intermediate_keys, intermediate_keys), Opts)
    ),
    ok.

signatures_key_status_test(_Config) ->
    Key = generate_key(),
    OtherKey = generate_key(),
    Payload = hex_registry:encode_names(#{repository => <<"hexpm">>, packages => []}),
    Signed = hex_registry:sign_protobuf(names, Payload, none, [Key]),
    PublicKey = hex_registry:public_key_der(Key),
    Verify = fun(ListKeys) ->
        hex_registry:decode_and_verify_signatures(
            Signed, names, #{version => 1, expires_at => 0, signing_keys => ListKeys}
        )
    end,
    Active = #{
        algorithm => 'KEY_ALGORITHM_ECDSA_P256_SHA256',
        public_key => PublicKey,
        status => 'KEY_ACTIVE'
    },
    ?assertEqual({ok, Payload}, Verify([Active])),

    ?assertEqual({error, bad_signature}, Verify([maps:remove(algorithm, Active)])),
    ?assertEqual(
        {error, bad_signature}, Verify([Active#{algorithm := 'KEY_ALGORITHM_UNSPECIFIED'}])
    ),
    ?assertEqual({error, bad_signature}, Verify([Active#{algorithm := 9}])),
    ?assertEqual({ok, Payload}, Verify([Active#{algorithm := 9}, Active])),
    %% A key on another curve than its algorithm names
    ?assertEqual(
        {error, bad_signature},
        Verify([Active#{algorithm := 'KEY_ALGORITHM_ECDSA_P384_SHA384'}])
    ),

    ?assertEqual({error, bad_signature}, Verify([maps:remove(status, Active)])),
    ?assertEqual({error, bad_signature}, Verify([Active#{status := 'KEY_STATUS_UNSPECIFIED'}])),
    ?assertEqual({error, bad_signature}, Verify([Active#{status := 'KEY_REVOKED'}])),
    ?assertEqual({error, bad_signature}, Verify([Active#{status := 'KEY_RETIRING'}])),
    ?assertEqual({error, bad_signature}, Verify([Active#{status := 4}])),

    ListBytes = hex_registry:encode_signing_keys(#{
        version => 1,
        expires_at => 0,
        signing_keys => [
            #{public_key => PublicKey, status => 'KEY_ACTIVE'},
            #{algorithm => 'KEY_ALGORITHM_ECDSA_P256_SHA256', public_key => PublicKey}
        ]
    }),
    ?assertEqual(
        {error, bad_signature},
        hex_registry:decode_and_verify_signatures(
            Signed, names, hex_registry:decode_signing_keys(ListBytes)
        )
    ),

    %% Field 1 = 9 and field 3 = 4 are values that the enums don't define
    UnknownKey = hex_pb_signed:decode_msg(
        <<8, 9, 18, (byte_size(PublicKey)), PublicKey/binary, 24, 4>>, 'Key'
    ),
    ?assertEqual(#{algorithm => 9, public_key => PublicKey, status => 4}, UnknownKey),
    ?assertEqual({error, bad_signature}, Verify([UnknownKey])),
    ?assertEqual({error, bad_signature}, Verify([UnknownKey#{status := 'KEY_ACTIVE'}])),
    ?assertEqual(
        {error, bad_signature},
        Verify([UnknownKey#{algorithm := 'KEY_ALGORITHM_ECDSA_P256_SHA256'}])
    ),

    #{signatures := [Signature]} = hex_registry:decode_signed(Signed),
    #{signatures := [OtherSignature]} = hex_registry:decode_signed(
        hex_registry:sign_protobuf(names, Payload, none, [OtherKey])
    ),
    Invalid = [
        Signature#{key_id := <<"bad">>},
        Signature#{signature := <<"bad">>},
        OtherSignature#{key_id := maps:get(key_id, Signature)},
        Signature#{signature := maps:get(signature, OtherSignature)}
    ],
    [
        ?assertEqual(
            {error, bad_signature},
            hex_registry:decode_and_verify_signatures(
                hex_pb_signed:encode_msg(
                    #{payload => Payload, signatures => [InvalidSignature]}, 'Signed'
                ),
                names,
                signing_keys([Key])
            )
        )
     || InvalidSignature <- Invalid
    ],
    WithInvalid = hex_pb_signed:encode_msg(
        #{payload => Payload, signatures => Invalid ++ [Signature]}, 'Signed'
    ),
    ?assertEqual(
        {ok, Payload},
        hex_registry:decode_and_verify_signatures(WithInvalid, names, signing_keys([Key]))
    ),

    [RSAPublicKey] = public_key:pem_decode(ct:get_config({ssl_certs, test_pub})),
    RSAKeyId = crypto:hash(sha256, element(2, RSAPublicKey)),
    ?assertEqual(
        {error, bad_signature},
        Verify([Active#{public_key := element(2, RSAPublicKey)}])
    ),
    ?assertEqual(
        {error, bad_signature},
        hex_registry:decode_and_verify_signatures(
            hex_pb_signed:encode_msg(
                #{
                    payload => Payload,
                    signatures => [Signature#{key_id := RSAKeyId}]
                },
                'Signed'
            ),
            names,
            #{signing_keys => [Active#{public_key := element(2, RSAPublicKey)}]}
        )
    ),
    ok.

key_lists_test(_Config) ->
    Root = generate_key(),
    OtherRoot = generate_key(),
    Intermediate = generate_key(),
    OtherIntermediate = generate_key(),
    Signing = generate_key(),
    [RootKey] = active_keys([Root]),
    [OtherRootKey] = active_keys([OtherRoot]),

    IntermediateList = (intermediate_keys([Intermediate]))#{root_keys => [RootKey]},
    IntermediateFile = hex_registry:build_intermediate_keys(IntermediateList, [Root]),
    SigningList = signing_keys([Signing]),
    SigningFile = hex_registry:build_signing_keys(SigningList, [Intermediate]),
    Unpack = fun(IntermediateGz, SigningGz, RootKeys) ->
        hex_registry:unpack_key_lists(
            #{intermediate => IntermediateGz, signing => SigningGz},
            #{root_keys => RootKeys, now => 1999999000}
        )
    end,
    ?assertMatch(
        {ok, #{intermediate_keys := IntermediateList, signing_keys := SigningList}},
        Unpack(IntermediateFile, SigningFile, [RootKey])
    ),
    ?assertMatch({ok, _}, Unpack(IntermediateFile, SigningFile, [OtherRootKey, RootKey])),
    ?assertEqual(
        {error, untrusted_key_list}, Unpack(IntermediateFile, SigningFile, [OtherRootKey])
    ),
    ?assertEqual({error, untrusted_key_list}, Unpack(IntermediateFile, SigningFile, [])),
    ?assertEqual(
        {error, untrusted_key_list},
        Unpack(zlib:gzip(<<"garbage!">>), SigningFile, [RootKey])
    ),

    ?assertEqual(
        {error, untrusted_key_list},
        Unpack(
            IntermediateFile,
            hex_registry:build_signing_keys(SigningList, [OtherIntermediate]),
            [RootKey]
        )
    ),
    ?assertEqual(
        {error, untrusted_key_list},
        Unpack(IntermediateFile, hex_registry:build_signing_keys(SigningList, [Root]), [RootKey])
    ),
    [RevokedIntermediate] = active_keys([Intermediate]),
    ?assertEqual(
        {error, untrusted_key_list},
        Unpack(
            hex_registry:build_intermediate_keys(
                IntermediateList#{
                    intermediate_keys := [RevokedIntermediate#{status := 'KEY_REVOKED'}]
                },
                [Root]
            ),
            SigningFile,
            [RootKey]
        )
    ),
    ?assertMatch(
        {ok, #{signing_keys := SigningList}},
        Unpack(
            IntermediateFile,
            hex_registry:build_signing_keys(SigningList, [OtherIntermediate, Intermediate]),
            [RootKey]
        )
    ),

    Names = #{repository => <<"hexpm">>, packages => []},
    {ok, Verified} = hex_registry:decode_and_verify_signatures(
        zlib:gunzip(hex_registry:build_names(Names, none, [Signing])), names, SigningList
    ),
    ?assertEqual({ok, Names}, hex_registry:decode_names(Verified, <<"hexpm">>)),
    ?assertEqual(
        {error, bad_signature},
        hex_registry:decode_and_verify_signatures(
            zlib:gunzip(hex_registry:build_names(Names, none, [Intermediate])), names, SigningList
        )
    ),
    ok.

sign_fun_test(_Config) ->
    PrivateKey = generate_key(),
    PublicKey = hex_registry:public_key_der(PrivateKey),
    Self = self(),
    FunKey = #{
        public_key => PublicKey,
        sign => fun(Message) ->
            Self ! {signed, Message},
            public_key:sign(Message, sha256, PrivateKey)
        end
    },
    ?assertEqual(PublicKey, hex_registry:public_key_der(FunKey)),
    SigningKeys = signing_keys([PrivateKey]),
    Names = #{repository => <<"hexpm">>, packages => []},
    Payload = hex_registry:encode_names(Names),

    FromFun = zlib:gunzip(hex_registry:build_names(Names, none, [FunKey])),
    FromPrivateKey = zlib:gunzip(hex_registry:build_names(Names, none, [PrivateKey])),
    Expected = <<"hex-registry-names\n", Payload/binary>>,
    receive
        {signed, Message} -> ?assertEqual(Expected, Message)
    after 0 -> error(not_signed)
    end,

    #{signatures := [#{key_id := KeyId}]} = hex_registry:decode_signed(FromFun),
    #{signatures := [#{key_id := KeyId}]} = hex_registry:decode_signed(FromPrivateKey),
    ?assertEqual(crypto:hash(sha256, PublicKey), KeyId),
    ?assertEqual(
        {ok, Payload}, hex_registry:decode_and_verify_signatures(FromFun, names, SigningKeys)
    ),
    ?assertEqual(
        {ok, Payload},
        hex_registry:decode_and_verify_signatures(FromPrivateKey, names, SigningKeys)
    ),

    Root = generate_key(),
    SigningList = signing_keys([generate_key()]),
    KeyLists = #{
        intermediate => hex_registry:build_intermediate_keys(
            intermediate_keys([PrivateKey]), [Root]
        ),
        signing => hex_registry:build_signing_keys(SigningList, [FunKey])
    },
    ?assertMatch(
        {ok, #{signing_keys := SigningList}},
        hex_registry:unpack_key_lists(
            KeyLists, #{root_keys => active_keys([Root]), now => 1999999000}
        )
    ),
    ok.

sign_fun_bad_signature_test(_Config) ->
    PrivateKey = generate_key(),
    OtherKey = generate_key(),
    PublicKey = hex_registry:public_key_der(PrivateKey),
    KeyId = crypto:hash(sha256, PublicKey),
    FunKey = fun(Sign) -> #{public_key => PublicKey, sign => Sign} end,
    Names = #{repository => <<"hexpm">>, packages => []},
    SigningList = signing_keys([generate_key()]),

    BadKeys = [
        FunKey(fun(Message) -> public_key:sign(Message, sha256, OtherKey) end),
        FunKey(fun(_Message) -> <<"garbage">> end),
        FunKey(fun(_Message) -> {error, timeout} end)
    ],
    lists:foreach(
        fun(BadKey) ->
            ?assertError(
                {bad_signature, KeyId}, hex_registry:build_names(Names, none, [BadKey])
            ),
            ?assertError(
                {bad_signature, KeyId}, hex_registry:build_signing_keys(SigningList, [BadKey])
            ),
            ?assertError(
                {bad_signature, KeyId},
                hex_registry:build_names(Names, none, [PrivateKey, BadKey])
            )
        end,
        BadKeys
    ),

    #'ECPrivateKey'{parameters = P384, publicKey = P384Point} =
        public_key:generate_key({namedCurve, secp384r1}),
    {'SubjectPublicKeyInfo', P384Der, not_encrypted} =
        public_key:pem_entry_encode(
            'SubjectPublicKeyInfo', {#'ECPoint'{point = P384Point}, P384}
        ),
    lists:foreach(
        fun(BadPublicKey) ->
            BadKey = #{
                public_key => BadPublicKey,
                sign => fun(Message) -> public_key:sign(Message, sha256, PrivateKey) end
            },
            BadKeyId = crypto:hash(sha256, BadPublicKey),
            ?assertError(
                {bad_signature, BadKeyId}, hex_registry:build_names(Names, none, [BadKey])
            ),
            ?assertError(
                {bad_signature, BadKeyId},
                hex_registry:build_intermediate_keys(intermediate_keys([PrivateKey]), [BadKey])
            )
        end,
        [<<"not a key">>, P384Der]
    ),

    Raises = FunKey(fun(_Message) -> erlang:error({kms, unavailable}) end),
    ?assertError({kms, unavailable}, hex_registry:build_names(Names, none, [Raises])),
    ?assertError({kms, unavailable}, hex_registry:build_signing_keys(SigningList, [Raises])),
    Throws = FunKey(fun(_Message) -> throw(kms_timeout) end),
    ?assertThrow(kms_timeout, hex_registry:build_names(Names, none, [Throws])),
    ok.

signed_bytes_test(_Config) ->
    PrivateKey = generate_key(),
    Self = self(),
    Key = #{
        public_key => hex_registry:public_key_der(PrivateKey),
        sign => fun(Message) ->
            Self ! {signed, Message},
            public_key:sign(Message, sha256, PrivateKey)
        end
    },
    Signed = fun(Sign) ->
        Sign(),
        receive
            {signed, Message} -> Message
        after 0 -> error(not_signed)
        end
    end,
    [
        ?assertEqual(
            <<Prefix/binary, "payload">>,
            Signed(fun() -> hex_registry:sign_protobuf(Resource, <<"payload">>, none, [Key]) end)
        )
     || {Resource, Prefix} <- [
            {names, <<"hex-registry-names\n">>},
            {versions, <<"hex-registry-versions\n">>},
            {package, <<"hex-registry-package\n">>},
            {policy, <<"hex-registry-policy\n">>}
        ]
    ],
    [
        ?assertEqual(
            <<Prefix/binary, "payload">>,
            Signed(fun() -> hex_registry:sign_keys(KeyList, <<"payload">>, [Key]) end)
        )
     || {KeyList, Prefix} <- [
            {intermediate_keys, <<"hex-registry-intermediate-keys\n">>},
            {signing_keys, <<"hex-registry-signing-keys\n">>}
        ]
    ],
    ok.

gunzip_test(_Config) ->
    Data = binary:copy(<<0>>, 100000),
    Compressed = zlib:gzip(Data),
    ?assertEqual({ok, Data}, hex_registry:gunzip(Compressed, 100000)),
    ?assertEqual({ok, Data}, hex_registry:gunzip(Compressed, infinity)),
    ?assertEqual({error, {too_big_uncompressed, 99999}}, hex_registry:gunzip(Compressed, 99999)),
    ?assertEqual({error, {too_big_uncompressed, 100}}, hex_registry:gunzip(Compressed, 100)),

    Concatenated = <<(zlib:gzip(<<"foo">>))/binary, (zlib:gzip(<<"bar">>))/binary>>,
    ?assertEqual({ok, <<"foobar">>}, hex_registry:gunzip(Concatenated, 6)),
    ?assertEqual({error, {too_big_uncompressed, 5}}, hex_registry:gunzip(Concatenated, 5)),

    Truncated = binary:part(Compressed, 0, byte_size(Compressed) - 4),
    ?assertError(data_error, hex_registry:gunzip(Truncated, infinity)),
    ?assertError(data_error, hex_registry:gunzip(<<"not gzip">>, infinity)),
    ok.

gunzip_empty_members_test(_Config) ->
    Empty = zlib:gzip(<<>>),
    Compressed = iolist_to_binary([lists:duplicate(200000, Empty), zlib:gzip(<<"foo">>)]),
    %% The heap limit fails the gunzip if every empty member adds to the
    %% accumulated output
    {Pid, Ref} = spawn_opt(
        fun() -> exit({result, hex_registry:gunzip(Compressed, infinity)}) end,
        [monitor, {max_heap_size, #{size => 100000, kill => true, error_logger => false}}]
    ),
    receive
        {'DOWN', Ref, process, Pid, Reason} -> ?assertEqual({result, {ok, <<"foo">>}}, Reason)
    end,
    ok.

gunzip_one_byte_members_test(_Config) ->
    Compressed = binary:copy(zlib:gzip(<<"a">>), 200000),
    Expected = {ok, binary:copy(<<"a">>, 200000)},
    %% The heap limit fails the gunzip if every member adds an element to the
    %% accumulated output
    {Pid, Ref} = spawn_opt(
        fun() -> exit({result, hex_registry:gunzip(Compressed, infinity) =:= Expected}) end,
        [monitor, {max_heap_size, #{size => 100000, kill => true, error_logger => false}}]
    ),
    receive
        {'DOWN', Ref, process, Pid, Reason} -> ?assertEqual({result, true}, Reason)
    end,
    ok.

trusted_root_keys_test(_Config) ->
    [KeyA, KeyB] = Configured = active_keys([generate_key(), generate_key()]),
    List = intermediate_keys([generate_key()]),
    Stored = fun(RootKeys) -> List#{root_keys := RootKeys} end,

    ?assertEqual(Configured, hex_registry:trusted_root_keys(Configured, none)),
    ?assertEqual(
        [KeyB],
        hex_registry:trusted_root_keys(Configured, Stored([KeyA#{status := 'KEY_REVOKED'}, KeyB]))
    ),
    ?assertEqual(
        Configured,
        hex_registry:trusted_root_keys(Configured, Stored([KeyA#{status := 'KEY_RETIRING'}, KeyB]))
    ),

    NotUsable = [
        KeyA#{status := 'KEY_STATUS_UNSPECIFIED'},
        maps:remove(status, KeyA),
        KeyA#{status := 99}
    ],
    lists:foreach(
        fun(StoredKeyA) ->
            ?assertEqual(
                [KeyB], hex_registry:trusted_root_keys(Configured, Stored([StoredKeyA, KeyB]))
            )
        end,
        NotUsable
    ),

    ?assertEqual(Configured, hex_registry:trusted_root_keys(Configured, Stored([KeyB]))),
    ?assertEqual(Configured, hex_registry:trusted_root_keys(Configured, Stored([]))),

    %% The status of a configured key isn't used.
    RevokedA = KeyA#{status := 'KEY_REVOKED'},
    ?assertEqual([RevokedA], hex_registry:trusted_root_keys([RevokedA], none)),
    ok.

%% A repository can add keys of an algorithm that this client doesn't
%% implement and sign with them too
unknown_algorithm_test(_Config) ->
    Root = generate_key(),
    Intermediate = generate_key(),
    Signing = generate_key(),
    Freshness = generate_key(),
    Unknown = #{algorithm => 99, public_key => <<"a key">>, status => 'KEY_ACTIVE'},
    Entry = #{key_id => crypto:hash(sha256, <<"a key">>), signature => <<"a signature">>},
    AddEntry = fun(Gzipped, Message) ->
        #{signatures := Signatures} =
            Decoded = hex_pb_signed:decode_msg(zlib:gunzip(Gzipped), Message),
        zlib:gzip(hex_pb_signed:encode_msg(Decoded#{signatures := [Entry | Signatures]}, Message))
    end,
    KeyLists = #{
        intermediate => AddEntry(
            hex_registry:build_intermediate_keys(
                #{
                    version => 1,
                    expires_at => 2000,
                    intermediate_keys => [Unknown | active_keys([Intermediate])],
                    root_keys => [Unknown | active_keys([Root])]
                },
                [Root]
            ),
            'SignedKeys'
        ),
        signing => AddEntry(
            hex_registry:build_signing_keys(
                #{
                    version => 1,
                    expires_at => 2000,
                    signing_keys => [Unknown | active_keys([Signing])],
                    freshness_keys => [Unknown | active_keys([Freshness])]
                },
                [Intermediate]
            ),
            'SignedKeys'
        )
    },
    Opts = #{root_keys => active_keys([Root]), now => 1000},
    ?assertMatch(
        {ok, KeyLists, #{root_keys_retiring := false}},
        hex_registry:update_key_lists(KeyLists, none, Opts)
    ),
    {ok, #{signing_keys := SigningList}} = hex_registry:unpack_key_lists(KeyLists, Opts),

    Names = #{repository => <<"hexpm">>, packages => []},
    File = AddEntry(hex_registry:build_names(Names, none, [Signing]), 'Signed'),
    {ok, Payload} = hex_registry:decode_and_verify_signatures(
        zlib:gunzip(File), names, SigningList
    ),
    ?assertEqual({ok, Names}, hex_registry:decode_names(Payload, <<"hexpm">>)),

    Hash = crypto:hash(sha256, Payload),
    Header = <<
        "expires=2000; key=",
        (string:lowercase(binary:encode_hex(maps:get(key_id, Entry))))/binary,
        "; sig=YSBzaWduYXR1cmU=, ",
        (hex_registry:build_freshness(Hash, 2000, [Freshness]))/binary
    >>,
    ?assertEqual(
        {ok, 2000}, hex_registry:check_freshness(Header, Hash, SigningList, #{now => 1000})
    ),
    ok.

too_many_signatures_test(_Config) ->
    Key = generate_key(),
    SigningKeys = signing_keys([Key]),
    Names = #{repository => <<"hexpm">>, packages => []},
    #{payload := Payload, signatures := [Signature]} =
        Signed = hex_registry:decode_signed(
            zlib:gunzip(hex_registry:build_names(Names, none, [Key]))
        ),
    Junk = Signature#{signature := <<"junk">>},
    With = fun(Count) ->
        hex_pb_signed:encode_msg(
            Signed#{signatures := lists:duplicate(Count, Junk) ++ [Signature]}, 'Signed'
        )
    end,
    ?assertEqual(
        {ok, Payload}, hex_registry:decode_and_verify_signatures(With(15), names, SigningKeys)
    ),
    ?assertEqual(
        {error, bad_signature},
        hex_registry:decode_and_verify_signatures(With(16), names, SigningKeys)
    ),
    ok.

update_key_lists_test(_Config) ->
    Root = generate_key(),
    Intermediate = generate_key(),
    Signing = generate_key(),
    RootKeys = active_keys([Root]),
    Opts = #{root_keys => RootKeys, now => 1000},
    Fetched = key_lists(1, [Root], [Intermediate], [Signing]),

    ?assertEqual(
        {ok, Fetched, #{revoked => false, root_keys_retiring => false, retires_at => undefined}},
        hex_registry:update_key_lists(Fetched, none, Opts)
    ),
    ?assertMatch({ok, Fetched, _}, hex_registry:update_key_lists(Fetched, Fetched, Opts)),
    %% Keys of the result that aren't key lists are dropped
    ?assertMatch(
        {ok, Fetched, _}, hex_registry:update_key_lists(Fetched#{etag => <<"a">>}, none, Opts)
    ),

    %% Stored lists that can't be decoded count as no stored lists
    ?assertMatch(
        {ok, Fetched, #{revoked := false}},
        hex_registry:update_key_lists(
            Fetched, #{intermediate => <<"garbage">>, signing => <<"garbage">>}, Opts
        )
    ),

    OtherRoot = generate_key(),
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:update_key_lists(Fetched, none, Opts#{root_keys := active_keys([OtherRoot])})
    ),
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:update_key_lists(Fetched, none, Opts#{root_keys := []})
    ),
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:update_key_lists(
            Fetched#{intermediate := zlib:gzip(<<"garbage!">>)}, none, Opts
        )
    ),
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:update_key_lists(Fetched#{signing := <<"not gzip">>}, none, Opts)
    ),

    %% A signing key list by a key that the intermediate key list doesn't name,
    %% by a root key, and by an intermediate key that isn't active
    #{signing := BySigningKey} = key_lists(1, [Root], [Signing], [Signing]),
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:update_key_lists(Fetched#{signing := BySigningKey}, none, Opts)
    ),
    #{signing := ByRoot} = key_lists(1, [Root], [Root], [Signing]),
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:update_key_lists(Fetched#{signing := ByRoot}, none, Opts)
    ),
    [IntermediateKey] = active_keys([Intermediate]),
    Revoking = hex_registry:build_intermediate_keys(
        #{
            version => 1,
            expires_at => 2000,
            intermediate_keys => [IntermediateKey#{status := 'KEY_REVOKED'}],
            root_keys => RootKeys
        },
        [Root]
    ),
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:update_key_lists(Fetched#{intermediate := Revoking}, none, Opts)
    ),

    %% The intermediate key list is signed with its own prefix
    #{signing := SigningFile} = Fetched,
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:update_key_lists(Fetched#{intermediate := SigningFile}, none, Opts)
    ),
    ok.

update_key_lists_rollback_test(_Config) ->
    Root = generate_key(),
    Intermediate = generate_key(),
    Signing = generate_key(),
    Opts = #{root_keys => active_keys([Root]), now => 1000},
    V1 = key_lists(1, [Root], [Intermediate], [Signing]),
    V2 = key_lists(2, [Root], [Intermediate], [Signing]),

    ?assertMatch({ok, V2, _}, hex_registry:update_key_lists(V2, V1, Opts)),
    #{intermediate := I1, signing := S1} = V1,
    ?assertEqual(
        {error, key_list_rollback},
        hex_registry:update_key_lists(V2#{intermediate := I1}, V2, Opts)
    ),
    ?assertEqual(
        {error, key_list_rollback}, hex_registry:update_key_lists(V2#{signing := S1}, V2, Opts)
    ),

    %% The same version with other contents
    Other = key_lists(2, [Root], [Intermediate], [Signing, generate_key()]),
    #{signing := OtherSigning} = Other,
    ?assertEqual(
        {error, key_list_conflict},
        hex_registry:update_key_lists(V2#{signing := OtherSigning}, V2, Opts)
    ),
    OtherIntermediate = hex_registry:build_intermediate_keys(
        #{
            version => 2,
            expires_at => 3000,
            intermediate_keys => active_keys([Intermediate]),
            root_keys => active_keys([Root])
        },
        [Root]
    ),
    ?assertEqual(
        {error, key_list_conflict},
        hex_registry:update_key_lists(V2#{intermediate := OtherIntermediate}, V2, Opts)
    ),

    %% A list signed again with the same contents isn't a conflict
    ?assertNotEqual(V2, key_lists(2, [Root], [Intermediate], [Signing])),
    ?assertMatch(
        {ok, _, _},
        hex_registry:update_key_lists(key_lists(2, [Root], [Intermediate], [Signing]), V2, Opts)
    ),

    %% A stored signing key list that can't be decoded leaves the stored
    %% intermediate key list in use
    ?assertEqual(
        {error, key_list_rollback},
        hex_registry:update_key_lists(V1, V2#{signing := <<"garbage">>}, Opts)
    ),
    ?assertMatch(
        {ok, V2, #{revoked := false}},
        hex_registry:update_key_lists(V2, V2#{signing := <<"garbage">>}, Opts)
    ),

    %% A list that the root keys didn't sign gets that error whatever its
    %% version is
    Unsigned = key_lists(1, [generate_key()], [Intermediate], [Signing]),
    ?assertEqual({error, untrusted_key_list}, hex_registry:update_key_lists(Unsigned, V2, Opts)),

    %% min_version
    ?assertEqual(
        {error, key_list_rollback},
        hex_registry:update_key_lists(V1, none, Opts#{min_version => 2})
    ),
    ?assertMatch({ok, V2, _}, hex_registry:update_key_lists(V2, none, Opts#{min_version => 2})),
    %% Stored lists below min_version are dropped, so the stored signing key
    %% list with version 5 doesn't count. Their keys still count for `revoked'
    Stored = V1#{signing := maps:get(signing, key_lists(5, [Root], [Intermediate], [Signing]))},
    ?assertEqual(
        {error, key_list_rollback}, hex_registry:update_key_lists(V2, Stored, Opts)
    ),
    ?assertMatch(
        {ok, V2, #{revoked := false}},
        hex_registry:update_key_lists(V2, Stored, Opts#{min_version => 2})
    ),
    OtherKeys = key_lists(2, [Root], [generate_key()], [Signing]),
    ?assertMatch(
        {ok, OtherKeys, #{revoked := true}},
        hex_registry:update_key_lists(OtherKeys, Stored, Opts#{min_version => 2})
    ),

    %% A stored signing key list that no usable intermediate key signed
    %% doesn't count for the rollback check
    NewIntermediate = generate_key(),
    Replaced = key_lists(3, [Root], [NewIntermediate], [Signing]),
    ?assertMatch(
        {ok, _, _},
        hex_registry:update_key_lists(
            Replaced#{
                signing := maps:get(signing, key_lists(1, [Root], [NewIntermediate], [Signing]))
            },
            V2,
            Opts
        )
    ),
    ok.

%% The intermediate key list sets the lowest version of the signing key
%% list, which holds after the intermediate key that signed the stored list
%% is revoked
min_signing_keys_version_test(_Config) ->
    Root = generate_key(),
    I1 = generate_key(),
    I2 = generate_key(),
    Signing = generate_key(),
    Opts = #{root_keys => active_keys([Root]), now => 1000},
    [I1Key, I2Key] = active_keys([I1, I2]),
    Intermediate = fun(Version, IntermediateKeys, Extra) ->
        hex_registry:build_intermediate_keys(
            maps:merge(
                #{
                    version => Version,
                    expires_at => 2000,
                    intermediate_keys => IntermediateKeys,
                    root_keys => active_keys([Root])
                },
                Extra
            ),
            [Root]
        )
    end,
    SigningList = fun(Version, Signer) ->
        hex_registry:build_signing_keys(
            #{version => Version, expires_at => 2000, signing_keys => active_keys([Signing])},
            [Signer]
        )
    end,
    S10 = SigningList(10, I1),
    S51 = SigningList(51, I2),
    S52 = SigningList(52, I1),
    Stored = #{intermediate => Intermediate(1, [I1Key, I2Key], #{}), signing => S51},
    ?assertMatch({ok, Stored, _}, hex_registry:update_key_lists(Stored, none, Opts)),
    ?assertEqual(
        {error, key_list_rollback},
        hex_registry:update_key_lists(Stored#{signing := S10}, Stored, Opts)
    ),

    Revoked = [I1Key, I2Key#{status := 'KEY_REVOKED'}],
    WithFloor = Intermediate(2, Revoked, #{min_signing_keys_version => 51}),
    ?assertEqual(
        {error, key_list_rollback},
        hex_registry:update_key_lists(#{intermediate => WithFloor, signing => S10}, Stored, Opts)
    ),
    ?assertEqual(
        {error, key_list_rollback},
        hex_registry:update_key_lists(#{intermediate => WithFloor, signing => S10}, none, Opts)
    ),
    ?assertEqual(
        {error, key_list_rollback},
        hex_registry:unpack_key_lists(#{intermediate => WithFloor, signing => S10}, Opts)
    ),
    Newest = #{intermediate => WithFloor, signing => S52},
    ?assertMatch({ok, Newest, _}, hex_registry:update_key_lists(Newest, Stored, Opts)),
    ?assertMatch({ok, _}, hex_registry:unpack_key_lists(Newest, Opts)),

    %% A list without the field sets no lowest version
    WithoutFloor = Intermediate(2, Revoked, #{}),
    ?assertMatch(
        {ok, _, _},
        hex_registry:update_key_lists(
            #{intermediate => WithoutFloor, signing => S10}, Stored, Opts
        )
    ),
    ok.

update_key_lists_expiry_test(_Config) ->
    Root = generate_key(),
    Intermediate = generate_key(),
    Signing = generate_key(),
    Opts = #{root_keys => active_keys([Root])},
    %% Both lists expire at 2000
    Fetched = key_lists(1, [Root], [Intermediate], [Signing]),

    ?assertMatch({ok, _, _}, hex_registry:update_key_lists(Fetched, none, Opts#{now => 1999})),
    ?assertEqual(
        {error, {key_list_expired, 2000}},
        hex_registry:update_key_lists(Fetched, none, Opts#{now => 2000})
    ),

    Day = 24 * 60 * 60,
    Signed = fun(ExpiresAt) ->
        hex_registry:build_signing_keys(
            #{version => 1, expires_at => ExpiresAt, signing_keys => active_keys([Signing])},
            [Intermediate]
        )
    end,
    LongIntermediate = hex_registry:build_intermediate_keys(
        #{
            version => 1,
            expires_at => 400 * Day,
            intermediate_keys => active_keys([Intermediate]),
            root_keys => active_keys([Root])
        },
        [Root]
    ),
    Lists = fun(ExpiresAt) -> #{intermediate => LongIntermediate, signing => Signed(ExpiresAt)} end,
    ?assertMatch(
        {ok, _, _}, hex_registry:update_key_lists(Lists(60 * Day), none, Opts#{now => 0})
    ),
    ?assertEqual(
        {error, {key_list_expiry_too_far, 60 * Day + 1}},
        hex_registry:update_key_lists(Lists(60 * Day + 1), none, Opts#{now => 0})
    ),
    ?assertEqual(
        {error, {key_list_expired, 10}},
        hex_registry:update_key_lists(Lists(10), none, Opts#{now => 10})
    ),
    %% The intermediate key list expires at most 400 days from now
    TooLong = hex_registry:build_intermediate_keys(
        #{
            version => 1,
            expires_at => 400 * Day + 1,
            intermediate_keys => active_keys([Intermediate]),
            root_keys => active_keys([Root])
        },
        [Root]
    ),
    ?assertEqual(
        {error, {key_list_expiry_too_far, 400 * Day + 1}},
        hex_registry:update_key_lists(
            #{intermediate => TooLong, signing => Signed(60 * Day)}, none, Opts#{now => 0}
        )
    ),
    ok.

%% A root key that the stored list revokes can't be left out or made usable
%% again by a later list
revoked_root_key_stays_revoked_test(_Config) ->
    Root = generate_key(),
    BackupRoot = generate_key(),
    Intermediate = generate_key(),
    Signing = generate_key(),
    Opts = #{root_keys => active_keys([Root, BackupRoot]), now => 1000},
    [RootKey, BackupRootKey] = active_keys([Root, BackupRoot]),
    Lists = fun(Version, RootKeys) ->
        #{
            intermediate => hex_registry:build_intermediate_keys(
                #{
                    version => Version,
                    expires_at => 2000,
                    intermediate_keys => active_keys([Intermediate]),
                    root_keys => RootKeys
                },
                [Root]
            ),
            signing => hex_registry:build_signing_keys(
                #{version => Version, expires_at => 2000, signing_keys => active_keys([Signing])},
                [Intermediate]
            )
        }
    end,
    Revoked = BackupRootKey#{status := 'KEY_REVOKED'},
    Stored = Lists(2, [RootKey, Revoked]),

    ?assertMatch(
        {ok, _, _}, hex_registry:update_key_lists(Lists(3, [RootKey, Revoked]), Stored, Opts)
    ),
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:update_key_lists(Lists(3, [RootKey]), Stored, Opts)
    ),
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:update_key_lists(Lists(3, [RootKey, BackupRootKey]), Stored, Opts)
    ),
    %% Also when the stored lists are below min_version
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:update_key_lists(Lists(3, [RootKey]), Stored, Opts#{min_version => 3})
    ),
    ?assertMatch(
        {ok, _, _},
        hex_registry:update_key_lists(
            Lists(3, [RootKey, Revoked]), Stored, Opts#{min_version => 3}
        )
    ),
    %% A root key that the client isn't configured with can be left out
    ?assertMatch(
        {ok, _, _},
        hex_registry:update_key_lists(
            Lists(3, [RootKey]), Stored, Opts#{root_keys := active_keys([Root])}
        )
    ),
    %% A client without stored lists has nothing to compare with
    ?assertMatch({ok, _, _}, hex_registry:update_key_lists(Lists(3, [RootKey]), none, Opts)),
    ok.

%% A key is accepted as DER with a named curve and the uncompressed point
%% only, so one key has one `public_key'
public_key_encoding_test(_Config) ->
    Root = generate_key(),
    Intermediate = generate_key(),
    Signing = generate_key(),
    Opts = #{root_keys => active_keys([Root]), now => 1000},
    Compressed = fun(PrivateKey) ->
        #'ECPrivateKey'{publicKey = <<4, X:32/binary, Y:32/binary>>, parameters = Parameters} =
            PrivateKey,
        Point = #'ECPoint'{point = <<(2 + (binary:last(Y) band 1)), X/binary>>},
        {'SubjectPublicKeyInfo', Der, not_encrypted} =
            public_key:pem_entry_encode('SubjectPublicKeyInfo', {Point, Parameters}),
        Der
    end,
    Key = fun(PublicKey, Status) ->
        #{
            algorithm => 'KEY_ALGORITHM_ECDSA_P256_SHA256',
            public_key => PublicKey,
            status => Status
        }
    end,

    ?assertEqual(
        {ok, 'KEY_ALGORITHM_ECDSA_P256_SHA256'},
        hex_registry:public_key_algorithm(hex_registry:public_key_der(Root))
    ),
    ?assertEqual(
        {ok, 'KEY_ALGORITHM_ECDSA_P384_SHA384'},
        hex_registry:public_key_algorithm(
            hex_registry:public_key_der(public_key:generate_key({namedCurve, secp384r1}))
        )
    ),
    ?assertEqual(error, hex_registry:public_key_algorithm(Compressed(Root))),

    %% A signature doesn't verify with the key in another encoding
    Names = #{repository => <<"hexpm">>, packages => []},
    {ok, Signed} = hex_registry:gunzip(hex_registry:build_names(Names, none, [Signing]), infinity),
    ?assertMatch(
        {ok, _},
        hex_registry:decode_and_verify_signatures(Signed, names, signing_keys([Signing]))
    ),
    #{signatures := [Signature]} = SignedMessage = hex_pb_signed:decode_msg(Signed, 'Signed'),
    CompressedSigned = hex_pb_signed:encode_msg(
        SignedMessage#{
            signatures := [Signature#{key_id := crypto:hash(sha256, Compressed(Signing))}]
        },
        'Signed'
    ),
    ?assertEqual(
        {error, bad_signature},
        hex_registry:decode_and_verify_signatures(
            CompressedSigned,
            names,
            (signing_keys([]))#{signing_keys => [Key(Compressed(Signing), 'KEY_ACTIVE')]}
        )
    ),

    %% An intermediate key list can't name a root key in another encoding
    Lists = fun(RootKeys) ->
        #{
            intermediate => hex_registry:build_intermediate_keys(
                #{
                    version => 1,
                    expires_at => 2000,
                    intermediate_keys => active_keys([Intermediate]),
                    root_keys => RootKeys
                },
                [Root]
            ),
            signing => hex_registry:build_signing_keys(
                #{version => 1, expires_at => 2000, signing_keys => active_keys([Signing])},
                [Intermediate]
            )
        }
    end,
    ?assertMatch(
        {ok, _, _}, hex_registry:update_key_lists(Lists(active_keys([Root])), none, Opts)
    ),
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:update_key_lists(
            Lists(active_keys([Root]) ++ [Key(Compressed(Root), 'KEY_REVOKED')]), none, Opts
        )
    ),
    %% A key of an algorithm that the client doesn't know is skipped
    ?assertMatch(
        {ok, _, _},
        hex_registry:update_key_lists(
            Lists(
                active_keys([Root]) ++
                    [#{public_key => <<"a key of another algorithm">>, status => 'KEY_ACTIVE'}]
            ),
            none,
            Opts
        )
    ),
    ok.

%% A resource without an RSA signature, or one that isn't a `Signed' message,
%% isn't signed for a client with a single public key
unpack_without_rsa_signature_test(_Config) ->
    TestPublicKey = ct:get_config({ssl_certs, test_pub}),
    Names = #{repository => <<"hexpm">>, packages => []},
    ?assertEqual(
        {error, bad_signature},
        hex_registry:unpack_names(
            hex_registry:build_names(Names, none, [generate_key()]), <<"hexpm">>, TestPublicKey
        )
    ),
    ?assertEqual(
        {error, bad_signature},
        hex_registry:unpack_names(zlib:gzip(<<"garbage">>), <<"hexpm">>, TestPublicKey)
    ),
    %% A signature without a payload
    ?assertEqual(
        {error, bad_signature},
        hex_registry:unpack_names(zlib:gzip(<<16#12, 1, 0>>), <<"hexpm">>, TestPublicKey)
    ),
    ok.

%% A message with more signature entries than a client verifies isn't
%% decoded, so a small response can't make the client build millions of terms
signature_entries_not_decoded_test(_Config) ->
    TestPublicKey = ct:get_config({ssl_certs, test_pub}),
    Signing = generate_key(),
    Names = #{repository => <<"hexpm">>, packages => []},
    {ok, Signed} = hex_registry:gunzip(hex_registry:build_names(Names, none, [Signing]), infinity),
    Entries = fun(Count) -> <<Signed/binary, (binary:copy(<<16#1A, 0>>, Count))/binary>> end,
    List = signing_keys([Signing]),
    ?assertMatch({ok, _}, hex_registry:decode_and_verify_signatures(Entries(15), names, List)),
    ?assertEqual(
        {error, bad_signature}, hex_registry:decode_and_verify_signatures(Entries(16), names, List)
    ),

    %% 16 MiB of empty entries, also after a group, which the decoder skips
    Many = binary:copy(<<16#1A, 0>>, 8 * 1024 * 1024),
    Memory = fun(Fun) ->
        Parent = self(),
        {Pid, Ref} = spawn_monitor(fun() ->
            Result = Fun(),
            {memory, Bytes} = process_info(self(), memory),
            Parent ! {result, Result, Bytes}
        end),
        receive
            {result, Result, Bytes} ->
                receive
                    {'DOWN', Ref, process, Pid, _} -> ok
                end,
                {Result, Bytes}
        end
    end,
    [
        ?assertMatch(
            {{error, bad_signature}, Bytes} when Bytes < 1024 * 1024,
            Memory(Fun)
        )
     || Fun <- [
            fun() -> hex_registry:decode_and_verify_signatures(Many, names, List) end,
            fun() ->
                hex_registry:decode_and_verify_signatures(
                    <<16#7B, 16#7C, Many/binary>>, names, List
                )
            end,
            fun() -> hex_registry:unpack_names(zlib:gzip(Many), <<"hexpm">>, TestPublicKey) end
        ]
    ],

    %% A key list file is at most 64 KiB
    Root = generate_key(),
    Intermediate = generate_key(),
    Opts = #{root_keys => active_keys([Root]), now => 1000},
    Lists = key_lists(1, [Root], [Intermediate], [Signing]),
    {ok, SignedKeys} = hex_registry:gunzip(maps:get(signing, Lists), infinity),
    Padded = fun(Size) ->
        %% An unknown field, which a decoder skips
        Padding = Size - byte_size(SignedKeys) - 4,
        Lists#{
            signing := zlib:gzip(
                <<SignedKeys/binary, 16#7A, (16#80 bor (Padding band 16#7F)),
                    (16#80 bor ((Padding bsr 7) band 16#7F)), (Padding bsr 14), 0:(Padding * 8)>>
            )
        }
    end,
    ?assertMatch({ok, _, _}, hex_registry:update_key_lists(Padded(64 * 1024), none, Opts)),
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:update_key_lists(Padded(64 * 1024 + 1), none, Opts)
    ),
    ok.

update_key_lists_revoked_test(_Config) ->
    Root = generate_key(),
    BackupRoot = generate_key(),
    Intermediate = generate_key(),
    Signing = generate_key(),
    NewSigning = generate_key(),
    Opts = #{root_keys => active_keys([Root, BackupRoot]), now => 1000},
    Stored = key_lists(1, [Root], [Intermediate], [Signing, NewSigning]),

    %% A key that is added doesn't revoke anything
    ?assertMatch(
        {ok, _, #{revoked := false}},
        hex_registry:update_key_lists(
            key_lists(2, [Root], [Intermediate], [Signing, NewSigning, generate_key()]),
            Stored,
            Opts
        )
    ),
    %% A signing key that is left out
    ?assertMatch(
        {ok, _, #{revoked := true}},
        hex_registry:update_key_lists(
            key_lists(2, [Root], [Intermediate], [NewSigning]), Stored, Opts
        )
    ),
    %% A signing key that is marked revoked
    [SigningKey, NewSigningKey] = active_keys([Signing, NewSigning]),
    MarkedRevoked = Stored#{
        signing := hex_registry:build_signing_keys(
            #{
                version => 2,
                expires_at => 2000,
                signing_keys => [SigningKey#{status := 'KEY_REVOKED'}, NewSigningKey]
            },
            [Intermediate]
        )
    },
    ?assertMatch(
        {ok, _, #{revoked := true}}, hex_registry:update_key_lists(MarkedRevoked, Stored, Opts)
    ),
    %% An intermediate key that is replaced
    NewIntermediate = generate_key(),
    ?assertMatch(
        {ok, _, #{revoked := true}},
        hex_registry:update_key_lists(
            key_lists(2, [Root], [NewIntermediate], [Signing, NewSigning]), Stored, Opts
        )
    ),

    %% A root key that the stored list revokes isn't trusted for the next list
    [RootKey, BackupRootKey] = active_keys([Root, BackupRoot]),
    RevokesRoot = fun(Version, Signers) ->
        hex_registry:build_intermediate_keys(
            #{
                version => Version,
                expires_at => 2000,
                intermediate_keys => active_keys([Intermediate]),
                root_keys => [RootKey#{status := 'KEY_REVOKED'}, BackupRootKey]
            },
            Signers
        )
    end,
    StoredRevoking = Stored#{intermediate := RevokesRoot(2, [BackupRoot])},
    ?assertMatch(
        {ok, _, #{revoked := true}}, hex_registry:update_key_lists(StoredRevoking, Stored, Opts)
    ),
    %% A list that revokes the root key that signed it is one that
    %% unpack_key_lists/2 rejects, so it isn't returned for storing
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:update_key_lists(Stored#{intermediate := RevokesRoot(2, [Root])}, Stored, Opts)
    ),
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:update_key_lists(
            Stored#{intermediate := RevokesRoot(3, [Root])}, StoredRevoking, Opts
        )
    ),
    ?assertMatch(
        {ok, _, _},
        hex_registry:update_key_lists(
            Stored#{intermediate := RevokesRoot(3, [BackupRoot])}, StoredRevoking, Opts
        )
    ),
    ok.

update_key_lists_retiring_test(_Config) ->
    Root = generate_key(),
    BackupRoot = generate_key(),
    NewRoot = generate_key(),
    Intermediate = generate_key(),
    Signing = generate_key(),
    Opts = #{root_keys => active_keys([Root, BackupRoot]), now => 1000},
    [RootKey, BackupRootKey, NewRootKey] = active_keys([Root, BackupRoot, NewRoot]),
    #{signing := SigningFile} = key_lists(1, [Root], [Intermediate], [Signing]),
    Lists = fun(RootKeys) ->
        #{
            intermediate => hex_registry:build_intermediate_keys(
                #{
                    version => 1,
                    expires_at => 2000,
                    intermediate_keys => active_keys([Intermediate]),
                    root_keys => RootKeys
                },
                [Root, NewRoot]
            ),
            signing => SigningFile
        }
    end,

    ?assertMatch(
        {ok, _, #{root_keys_retiring := false, retires_at := undefined}},
        hex_registry:update_key_lists(Lists([RootKey, BackupRootKey, NewRootKey]), none, Opts)
    ),
    %% One configured root key is still active
    ?assertMatch(
        {ok, _, #{root_keys_retiring := false}},
        hex_registry:update_key_lists(
            Lists([
                RootKey#{status := 'KEY_RETIRING', retires_at => 5000}, BackupRootKey, NewRootKey
            ]),
            none,
            Opts
        )
    ),
    ?assertMatch(
        {ok, _, #{root_keys_retiring := true, retires_at := 6000}},
        hex_registry:update_key_lists(
            Lists([
                RootKey#{status := 'KEY_RETIRING', retires_at => 5000},
                BackupRootKey#{status := 'KEY_RETIRING', retires_at => 6000},
                NewRootKey
            ]),
            none,
            Opts
        )
    ),
    ?assertMatch(
        {ok, _, #{root_keys_retiring := true, retires_at := undefined}},
        hex_registry:update_key_lists(
            Lists([
                RootKey#{status := 'KEY_RETIRING'},
                BackupRootKey#{status := 'KEY_REVOKED'},
                NewRootKey
            ]),
            none,
            Opts
        )
    ),
    ok.

unpack_key_lists_test(_Config) ->
    Root = generate_key(),
    Intermediate = generate_key(),
    Signing = generate_key(),
    Opts = #{root_keys => active_keys([Root]), now => 1000},
    KeyLists = key_lists(1, [Root], [Intermediate], [Signing]),

    {ok, #{intermediate_keys := IntermediateList, signing_keys := SigningList}} =
        hex_registry:unpack_key_lists(KeyLists, Opts),
    ?assertEqual(active_keys([Intermediate]), maps:get(intermediate_keys, IntermediateList)),
    ?assertEqual(active_keys([Signing]), maps:get(signing_keys, SigningList)),

    ?assertEqual(
        {error, {key_list_expired, 2000}},
        hex_registry:unpack_key_lists(KeyLists, Opts#{now := 2000})
    ),
    ?assertMatch({ok, _}, hex_registry:unpack_key_lists(KeyLists, Opts#{min_version => 1})),
    ?assertEqual(
        {error, key_list_rollback},
        hex_registry:unpack_key_lists(KeyLists, Opts#{min_version => 2})
    ),
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:unpack_key_lists(KeyLists, Opts#{root_keys := active_keys([generate_key()])})
    ),
    #{signing := OtherSigning} = key_lists(1, [Root], [generate_key()], [Signing]),
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:unpack_key_lists(KeyLists#{signing := OtherSigning}, Opts)
    ),
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:unpack_key_lists(KeyLists#{intermediate := <<"garbage">>}, Opts)
    ),

    %% A root key that the list itself revokes didn't sign it
    [RootKey] = active_keys([Root]),
    SelfRevoked = hex_registry:build_intermediate_keys(
        #{
            version => 1,
            expires_at => 2000,
            intermediate_keys => active_keys([Intermediate]),
            root_keys => [RootKey#{status := 'KEY_REVOKED'}]
        },
        [Root]
    ),
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:unpack_key_lists(KeyLists#{intermediate := SelfRevoked}, Opts)
    ),
    ok.

p384_test(_Config) ->
    Root = public_key:generate_key({namedCurve, secp384r1}),
    Backup = public_key:generate_key({namedCurve, secp384r1}),
    Intermediate = generate_key(),
    Signing = generate_key(),
    RootDer = hex_registry:public_key_der(Root),
    ?assertEqual(
        {ok, 'KEY_ALGORITHM_ECDSA_P384_SHA384'}, hex_registry:public_key_algorithm(RootDer)
    ),
    ?assertEqual(
        {ok, 'KEY_ALGORITHM_ECDSA_P256_SHA256'},
        hex_registry:public_key_algorithm(hex_registry:public_key_der(Intermediate))
    ),
    ?assertEqual(error, hex_registry:public_key_algorithm(<<"not a key">>)),
    #'ECPrivateKey'{parameters = P521, publicKey = P521Point} =
        public_key:generate_key({namedCurve, secp521r1}),
    {'SubjectPublicKeyInfo', P521Der, not_encrypted} =
        public_key:pem_entry_encode('SubjectPublicKeyInfo', {#'ECPoint'{point = P521Point}, P521}),
    ?assertEqual(error, hex_registry:public_key_algorithm(P521Der)),

    P384Key = fun(Key) ->
        #{
            algorithm => 'KEY_ALGORITHM_ECDSA_P384_SHA384',
            public_key => hex_registry:public_key_der(Key),
            status => 'KEY_ACTIVE'
        }
    end,
    RootKeys = [P384Key(Root), P384Key(Backup)],
    Opts = #{root_keys => RootKeys, root_threshold => 2, now => 1000},
    #{signing := SigningFile} = key_lists(1, [Intermediate], [Intermediate], [Signing]),
    Lists = fun(Signers) ->
        #{
            intermediate => hex_registry:build_intermediate_keys(
                #{
                    version => 1,
                    expires_at => 2000,
                    intermediate_keys => active_keys([Intermediate]),
                    root_keys => RootKeys
                },
                Signers
            ),
            signing => SigningFile
        }
    end,

    %% P-384 root keys sign the list of a P-256 intermediate key
    Signed = Lists([Root, Backup]),
    ?assertMatch({ok, Signed, _}, hex_registry:update_key_lists(Signed, none, Opts)),
    {ok, #{signing_keys := SigningList}} = hex_registry:unpack_key_lists(Signed, Opts),
    Names = #{repository => <<"hexpm">>, packages => []},
    ?assertMatch(
        {ok, _},
        hex_registry:decode_and_verify_signatures(
            zlib:gunzip(hex_registry:build_names(Names, none, [Signing])), names, SigningList
        )
    ),
    ?assertEqual(
        {error, untrusted_key_list}, hex_registry:update_key_lists(Lists([Root]), none, Opts)
    ),

    %% The signature is over SHA-384
    #{payload := Payload, signatures := [#{signature := Signature} | _]} =
        hex_pb_signed:decode_msg(zlib:gunzip(maps:get(intermediate, Signed)), 'SignedKeys'),
    Message = <<"hex-registry-intermediate-keys\n", Payload/binary>>,
    PublicKey = public_key:pem_entry_decode({'SubjectPublicKeyInfo', RootDer, not_encrypted}),
    ?assert(public_key:verify(Message, sha384, Signature, PublicKey)),
    ?assertNot(public_key:verify(Message, sha256, Signature, PublicKey)),

    %% A P-384 key that is configured as a P-256 key doesn't verify
    Mislabeled = [Key#{algorithm := 'KEY_ALGORITHM_ECDSA_P256_SHA256'} || Key <- RootKeys],
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:update_key_lists(Signed, none, Opts#{root_keys := Mislabeled})
    ),
    ok.

root_threshold_test(_Config) ->
    A = generate_key(),
    B = generate_key(),
    C = generate_key(),
    Intermediate = generate_key(),
    Signing = generate_key(),
    [KeyA, KeyB, KeyC] = active_keys([A, B, C]),
    Opts = #{root_keys => [KeyA, KeyB, KeyC], root_threshold => 2, now => 1000},
    #{signing := SigningFile} = key_lists(1, [A], [Intermediate], [Signing]),
    Lists = fun(Version, RootKeys, Signers) ->
        #{
            intermediate => hex_registry:build_intermediate_keys(
                #{
                    version => Version,
                    expires_at => 2000,
                    intermediate_keys => active_keys([Intermediate]),
                    root_keys => RootKeys
                },
                Signers
            ),
            signing => SigningFile
        }
    end,
    All = [KeyA, KeyB, KeyC],

    %% Any two of the three root keys
    lists:foreach(
        fun(Signers) ->
            Signed = Lists(1, All, Signers),
            ?assertMatch({ok, Signed, _}, hex_registry:update_key_lists(Signed, none, Opts)),
            ?assertMatch({ok, _}, hex_registry:unpack_key_lists(Signed, Opts))
        end,
        [[A, B], [B, C], [C, A], [A, B, C]]
    ),

    %% One root key, the same root key twice, and a second key that isn't a
    %% root key
    lists:foreach(
        fun(Signers) ->
            Signed = Lists(1, All, Signers),
            ?assertEqual(
                {error, untrusted_key_list}, hex_registry:update_key_lists(Signed, none, Opts)
            ),
            ?assertEqual({error, untrusted_key_list}, hex_registry:unpack_key_lists(Signed, Opts))
        end,
        [[A], [A, A], [A, generate_key()], [A, Intermediate]]
    ),

    %% A root key that is configured twice counts once
    Twice = Opts#{root_keys := [KeyA, KeyA, KeyB]},
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:update_key_lists(Lists(1, All, [A]), none, Twice)
    ),

    %% One signature is enough without a threshold, and with a threshold of 1
    OneSigner = Lists(1, All, [C]),
    ?assertMatch(
        {ok, _, _},
        hex_registry:update_key_lists(OneSigner, none, maps:remove(root_threshold, Opts))
    ),
    ?assertMatch(
        {ok, _, _}, hex_registry:update_key_lists(OneSigner, none, Opts#{root_threshold := 1})
    ),

    %% A root key that the stored list revokes doesn't count, so the two
    %% that are left both have to sign
    Revoking = [KeyA#{status := 'KEY_REVOKED'}, KeyB, KeyC],
    Stored = Lists(2, Revoking, [B, C]),
    ?assertMatch(
        {ok, Stored, _}, hex_registry:update_key_lists(Stored, Lists(1, All, [A, B]), Opts)
    ),
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:update_key_lists(Lists(3, Revoking, [A, B]), Stored, Opts)
    ),
    ?assertMatch(
        {ok, _, _}, hex_registry:update_key_lists(Lists(3, Revoking, [B, C]), Stored, Opts)
    ),
    %% A list that revokes one of its two signers
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:update_key_lists(Lists(2, Revoking, [A, B]), Lists(1, All, [A, B]), Opts)
    ),
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:unpack_key_lists(Lists(2, Revoking, [A, B]), Opts)
    ),

    %% A threshold that would accept a list without a root signature
    lists:foreach(
        fun(Bad) ->
            ?assertError(
                {bad_root_threshold, Bad},
                hex_registry:update_key_lists(Lists(1, All, [A, B]), none, Opts#{
                    root_threshold := Bad
                })
            ),
            ?assertError(
                {bad_root_threshold, Bad},
                hex_registry:unpack_key_lists(Lists(1, All, [A, B]), Opts#{root_threshold := Bad})
            )
        end,
        [0, -1, 1.5, undefined]
    ),

    %% More signatures than trusted root keys can give
    ?assertEqual(
        {error, untrusted_key_list},
        hex_registry:update_key_lists(Lists(1, All, [A, B, C]), none, Opts#{root_threshold := 4})
    ),
    ok.

freshness_test(_Config) ->
    Key = generate_key(),
    OtherKey = generate_key(),
    [FreshnessKey] = active_keys([Key]),
    List = (signing_keys([generate_key()]))#{freshness_keys => [FreshnessKey]},
    Hash = crypto:hash(sha256, <<"payload">>),
    Header = hex_registry:build_freshness(Hash, 2000, [Key]),
    Opts = #{now => 1000},

    ?assertEqual({ok, 2000}, hex_registry:check_freshness(Header, Hash, List, Opts)),
    ?assertEqual({ok, 2000}, hex_registry:check_freshness(Header, Hash, List, #{now => 1999})),
    %% An entry that expires more than 60 days from now doesn't count
    MaxValidity = 60 * 24 * 60 * 60,
    ?assertEqual(
        {ok, 1000 + MaxValidity},
        hex_registry:check_freshness(
            hex_registry:build_freshness(Hash, 1000 + MaxValidity, [Key]), Hash, List, Opts
        )
    ),
    ?assertEqual(
        {error, untrusted_freshness},
        hex_registry:check_freshness(
            hex_registry:build_freshness(Hash, 1001 + MaxValidity, [Key]), Hash, List, Opts
        )
    ),
    ?assertEqual(
        {error, {freshness_expired, 2000}},
        hex_registry:check_freshness(Header, Hash, List, #{now => 2000})
    ),

    %% A header with more than 16 entries isn't checked
    Entries = fun(Count) ->
        iolist_to_binary(lists:join(<<", ">>, lists:duplicate(Count, Header)))
    end,
    ?assertEqual({ok, 2000}, hex_registry:check_freshness(Entries(16), Hash, List, Opts)),
    ?assertEqual(
        {error, untrusted_freshness}, hex_registry:check_freshness(Entries(17), Hash, List, Opts)
    ),
    ?assertEqual(
        {error, untrusted_freshness},
        hex_registry:check_freshness(
            <<(binary:copy(<<"garbage, ">>, 16))/binary, Header/binary>>, Hash, List, Opts
        )
    ),

    %% A signing key list without freshness keys turns the check off
    NoKeys = signing_keys([generate_key()]),
    ?assertEqual({ok, undefined}, hex_registry:check_freshness(undefined, Hash, NoKeys, Opts)),
    ?assertEqual({ok, undefined}, hex_registry:check_freshness(<<"garbage">>, Hash, NoKeys, Opts)),

    %% A missing header and one that can't be decoded
    ?assertEqual(
        {error, untrusted_freshness}, hex_registry:check_freshness(undefined, Hash, List, Opts)
    ),
    ?assertEqual(
        {error, untrusted_freshness},
        hex_registry:check_freshness(<<"garbage">>, Hash, List, Opts)
    ),

    %% Another payload, also when the header is expired
    OtherHash = crypto:hash(sha256, <<"other payload">>),
    ?assertEqual(
        {error, untrusted_freshness}, hex_registry:check_freshness(Header, OtherHash, List, Opts)
    ),
    ?assertEqual(
        {error, untrusted_freshness},
        hex_registry:check_freshness(Header, OtherHash, List, #{now => 3000})
    ),
    ?assertEqual(
        {error, untrusted_freshness}, hex_registry:check_freshness(Header, undefined, List, Opts)
    ),

    %% A key that the list doesn't name, a revoked key and a signing key
    ByOther = hex_registry:build_freshness(Hash, 2000, [OtherKey]),
    ?assertEqual(
        {error, untrusted_freshness}, hex_registry:check_freshness(ByOther, Hash, List, Opts)
    ),
    Revoked = List#{freshness_keys := [FreshnessKey#{status := 'KEY_REVOKED'}]},
    ?assertEqual(
        {error, untrusted_freshness}, hex_registry:check_freshness(Header, Hash, Revoked, Opts)
    ),
    BySigningKey = (signing_keys([Key]))#{freshness_keys => active_keys([OtherKey])},
    ?assertEqual(
        {error, untrusted_freshness},
        hex_registry:check_freshness(Header, Hash, BySigningKey, Opts)
    ),
    ?assertEqual(
        {ok, 2000},
        hex_registry:check_freshness(
            hex_registry:build_freshness(Hash, 2000, [OtherKey, Key]), Hash, List, Opts
        )
    ),

    %% The value is expires, key and sig, and the key is the hash of the
    %% public key
    [<<"expires=2000">>, <<"key=", KeyId:64/binary>>, <<"sig=", Sig/binary>>] =
        binary:split(Header, <<"; ">>, [global]),
    ?assertEqual(
        string:lowercase(
            binary:encode_hex(crypto:hash(sha256, maps:get(public_key, FreshnessKey)))
        ),
        KeyId
    ),
    Entry = fun(Expires, Signature) ->
        <<"expires=", Expires/binary, "; key=", KeyId/binary, "; sig=", Signature/binary>>
    end,

    %% A changed expiry doesn't verify. Neither does one that doesn't fit the
    %% 8 bytes that are signed and has 2000 as its low bits.
    ?assertEqual(
        {error, untrusted_freshness},
        hex_registry:check_freshness(Entry(<<"9000">>, Sig), Hash, List, Opts)
    ),
    TooBig = integer_to_binary((1 bsl 64) + 2000),
    ?assertEqual(
        {error, untrusted_freshness},
        hex_registry:check_freshness(Entry(TooBig, Sig), Hash, List, Opts)
    ),
    ?assertEqual(
        {error, untrusted_freshness},
        hex_registry:check_freshness(Entry(<<"-1">>, Sig), Hash, List, Opts)
    ),

    %% A signature with the prefix of a registry resource
    #{signatures := [#{signature := NamesSignature}]} = hex_pb_signed:decode_msg(
        hex_registry:sign_protobuf(names, <<2000:64, Hash/binary>>, none, [Key]), 'Signed'
    ),
    ?assertEqual(
        {error, untrusted_freshness},
        hex_registry:check_freshness(
            Entry(<<"2000">>, base64:encode(NamesSignature)), Hash, List, Opts
        )
    ),

    %% Parameters in another order, with other spacing and with one that
    %% isn't known
    Reordered = <<"sig = ", Sig/binary, " ;v=1;key=", KeyId/binary, ";\texpires=2000">>,
    ?assertEqual({ok, 2000}, hex_registry:check_freshness(Reordered, Hash, List, Opts)),

    %% Entries that can't be parsed are skipped, and one entry that counts is
    %% enough
    lists:foreach(
        fun(Bad) ->
            ?assertEqual(
                {error, untrusted_freshness},
                hex_registry:check_freshness(Bad, Hash, List, Opts)
            ),
            Both = <<Bad/binary, ", ", Header/binary>>,
            ?assertEqual({ok, 2000}, hex_registry:check_freshness(Both, Hash, List, Opts))
        end,
        [
            <<>>,
            <<"expires=2000">>,
            <<"expires=soon; key=", KeyId/binary, "; sig=", Sig/binary>>,
            <<"expires=+2000; key=", KeyId/binary, "; sig=", Sig/binary>>,
            <<"expires=9000; expires=2000; key=", KeyId/binary, "; sig=", Sig/binary>>,
            <<"expires=2000; expires=9000; key=", KeyId/binary, "; sig=", Sig/binary>>,
            <<"expires=2000; key=", KeyId/binary, "; sig=", (binary:part(Sig, 0, 10))/binary, " ",
                (binary:part(Sig, 10, byte_size(Sig) - 10))/binary>>,
            <<255>>,
            <<"expires=2000; key=", (string:uppercase(KeyId))/binary, "; sig=", Sig/binary>>,
            <<"expires=2000; key=abc; sig=", Sig/binary>>,
            <<"expires=2000; key=", KeyId/binary, "; sig=not base64!">>,
            <<"expires=2000; key=", KeyId/binary>>
        ]
    ),

    %% With an expired entry and one that isn't, the response is current, and
    %% the error has the latest expiry when all are expired
    Old = hex_registry:build_freshness(Hash, 500, [Key]),
    ?assertEqual(
        {ok, 2000},
        hex_registry:check_freshness(<<Old/binary, ", ", Header/binary>>, Hash, List, Opts)
    ),
    ?assertEqual(
        {error, {freshness_expired, 2000}},
        hex_registry:check_freshness(<<Header/binary, ", ", Old/binary>>, Hash, List, #{now => 5000})
    ),
    %% An expired entry by a key that isn't a freshness key doesn't count
    OldByOther = hex_registry:build_freshness(Hash, 500, [OtherKey]),
    ?assertEqual(
        {error, untrusted_freshness},
        hex_registry:check_freshness(OldByOther, Hash, List, Opts)
    ),

    %% One entry for each key
    TwoKeys = hex_registry:build_freshness(Hash, 2000, [OtherKey, Key]),
    ?assertMatch([_, _], binary:split(TwoKeys, <<", ">>, [global])),
    ok.

%% A header that the Fastly repo service's implementation signed
freshness_vector_test(_Config) ->
    Header = <<
        "expires=87400; key=0f84facb739748848b26b2a0ef7aee4fcac880b419f7b5944bbd1e981f6e61e9; "
        "sig=MEUCIArUHA/P/Zroe0usqAoR0otW8Qlv+ZrowGdcbv6xvJaPAiEA7+SfHqb7DMqyhxAEneYz+QXZcmgrtjuk"
        "6ql5qqZ/LNU="
    >>,
    [{'SubjectPublicKeyInfo', PublicKey, not_encrypted}] = public_key:pem_decode(<<
        "-----BEGIN PUBLIC KEY-----\n"
        "MFkwEwYHKoZIzj0CAQYIKoZIzj0DAQcDQgAEZ5gpCr21fPX9OyVQKhviz4XgjRkH\n"
        "8YnKUivlduVyCZnSmxp4be+6rsZtBVrp8k0k/joNzdJYlnp51+A1T12sAw==\n"
        "-----END PUBLIC KEY-----\n"
    >>),
    List = (signing_keys([generate_key()]))#{
        freshness_keys => [
            #{
                algorithm => 'KEY_ALGORITHM_ECDSA_P256_SHA256',
                public_key => PublicKey,
                status => 'KEY_ACTIVE'
            }
        ]
    },
    Hash = binary:decode_hex(
        <<"9f86d081884c7d659a2feaa0c55ad015a3bf4f1b2b0b822cd15d6c15b0f00a08">>
    ),
    ?assertEqual({ok, 87400}, hex_registry:check_freshness(Header, Hash, List, #{now => 1000})),
    ?assertEqual(
        {error, {freshness_expired, 87400}},
        hex_registry:check_freshness(Header, Hash, List, #{now => 87400})
    ),
    ok.

unpack_too_big_test(_Config) ->
    TestPublicKey = ct:get_config({ssl_certs, test_pub}),
    MaxSize = maps:get(registry_max_uncompressed_size, hex_core:default_config()),
    Payload = zlib:gzip(binary:copy(<<0>>, MaxSize + 1)),
    ?assertEqual(
        {error, {too_big_uncompressed, MaxSize}},
        hex_registry:unpack_names(Payload, <<"hexpm">>, TestPublicKey)
    ),
    ok.

%%====================================================================
%% Helpers
%%====================================================================

generate_key() ->
    public_key:generate_key({namedCurve, secp256r1}).

active_keys(PrivateKeys) ->
    [
        #{
            algorithm => 'KEY_ALGORITHM_ECDSA_P256_SHA256',
            public_key => hex_registry:public_key_der(PrivateKey),
            status => 'KEY_ACTIVE'
        }
     || PrivateKey <- PrivateKeys
    ].

%% Both lists expire at 2000. The first root key signs the intermediate key
%% list and the first intermediate key signs the signing key list.
key_lists(Version, [Root | _] = Roots, [Intermediate | _] = Intermediates, Signing) ->
    #{
        intermediate => hex_registry:build_intermediate_keys(
            #{
                version => Version,
                expires_at => 2000,
                intermediate_keys => active_keys(Intermediates),
                root_keys => active_keys(Roots)
            },
            [Root]
        ),
        signing => hex_registry:build_signing_keys(
            #{version => Version, expires_at => 2000, signing_keys => active_keys(Signing)},
            [Intermediate]
        )
    }.

signing_keys(PrivateKeys) ->
    #{
        version => 1,
        expires_at => 2000000000,
        signing_keys => active_keys(PrivateKeys),
        freshness_keys => []
    }.

intermediate_keys(PrivateKeys) ->
    #{
        version => 1,
        expires_at => 2000000000,
        intermediate_keys => active_keys(PrivateKeys),
        root_keys => []
    }.

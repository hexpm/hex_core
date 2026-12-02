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

    [ListKey] = active_keys([Key]),
    SigningList = zlib:gunzip(hex_registry:build_signing_keys(SigningKeys, [Key])),
    ?assertMatch(
        {ok, _}, hex_registry:decode_and_verify_signed_keys(SigningList, signing_keys, [ListKey])
    ),
    ?assertEqual(
        {error, bad_signature},
        hex_registry:decode_and_verify_signed_keys(SigningList, intermediate_keys, [ListKey])
    ),
    IntermediateList = zlib:gunzip(
        hex_registry:build_intermediate_keys(intermediate_keys([Key]), [Key])
    ),
    ?assertMatch(
        {ok, _},
        hex_registry:decode_and_verify_signed_keys(IntermediateList, intermediate_keys, [ListKey])
    ),
    ?assertEqual(
        {error, bad_signature},
        hex_registry:decode_and_verify_signed_keys(IntermediateList, signing_keys, [ListKey])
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
    ?assertEqual({error, bad_signature}, Verify([Active#{algorithm := 2}])),
    ?assertEqual({ok, Payload}, Verify([Active#{algorithm := 2}, Active])),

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

    %% Field 1 = 2 and field 3 = 4 are values that the enums don't define
    UnknownKey = hex_pb_signed:decode_msg(
        <<8, 2, 18, (byte_size(PublicKey)), PublicKey/binary, 24, 4>>, 'Key'
    ),
    ?assertEqual(#{algorithm => 2, public_key => PublicKey, status => 4}, UnknownKey),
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
    ?assertEqual(
        {ok, IntermediateList},
        hex_registry:unpack_intermediate_keys(IntermediateFile, [RootKey], none)
    ),
    ?assertEqual(
        {ok, IntermediateList},
        hex_registry:unpack_intermediate_keys(IntermediateFile, [OtherRootKey, RootKey], none)
    ),
    ?assertEqual(
        {error, bad_signature},
        hex_registry:unpack_intermediate_keys(IntermediateFile, [OtherRootKey], none)
    ),
    ?assertEqual(
        {error, bad_signature}, hex_registry:unpack_intermediate_keys(IntermediateFile, [], none)
    ),
    ?assertEqual(
        {error, bad_signature},
        hex_registry:unpack_intermediate_keys(zlib:gzip(<<"garbage!">>), [RootKey], none)
    ),

    SigningList = signing_keys([Signing]),
    SigningFile = hex_registry:build_signing_keys(SigningList, [Intermediate]),
    ?assertEqual(
        {ok, SigningList}, hex_registry:unpack_signing_keys(SigningFile, IntermediateList)
    ),
    ?assertEqual(
        {error, bad_signature},
        hex_registry:unpack_signing_keys(
            hex_registry:build_signing_keys(SigningList, [OtherIntermediate]), IntermediateList
        )
    ),
    ?assertEqual(
        {error, bad_signature},
        hex_registry:unpack_signing_keys(
            hex_registry:build_signing_keys(SigningList, [Root]), IntermediateList
        )
    ),
    [RevokedIntermediate] = active_keys([Intermediate]),
    ?assertEqual(
        {error, bad_signature},
        hex_registry:unpack_signing_keys(
            SigningFile,
            IntermediateList#{
                intermediate_keys := [RevokedIntermediate#{status := 'KEY_REVOKED'}]
            }
        )
    ),
    ?assertEqual(
        {ok, SigningList},
        hex_registry:unpack_signing_keys(
            hex_registry:build_signing_keys(SigningList, [OtherIntermediate, Intermediate]),
            IntermediateList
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

    SigningList = signing_keys([generate_key()]),
    IntermediateList = intermediate_keys([PrivateKey]),
    ?assertEqual(
        {ok, SigningList},
        hex_registry:unpack_signing_keys(
            hex_registry:build_signing_keys(SigningList, [FunKey]), IntermediateList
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
    A = generate_key(),
    B = generate_key(),
    [KeyA, KeyB] = Configured = active_keys([A, B]),
    List = intermediate_keys([generate_key()]),
    SignedByA = hex_registry:build_intermediate_keys(List, [A]),
    SignedByB = hex_registry:build_intermediate_keys(List, [B]),
    SignedByBoth = hex_registry:build_intermediate_keys(List, [A, B]),
    Unpack = fun(File, Stored) ->
        hex_registry:unpack_intermediate_keys(File, Configured, Stored)
    end,
    Stored = fun(RootKeys) -> List#{root_keys := RootKeys} end,

    ?assertEqual(Configured, hex_registry:trusted_root_keys(Configured, none)),
    ?assertEqual({ok, List}, Unpack(SignedByA, none)),
    ?assertEqual({ok, List}, Unpack(SignedByB, none)),

    Revoked = Stored([KeyA#{status := 'KEY_REVOKED'}, KeyB]),
    ?assertEqual([KeyB], hex_registry:trusted_root_keys(Configured, Revoked)),
    ?assertEqual({error, bad_signature}, Unpack(SignedByA, Revoked)),
    ?assertEqual({ok, List}, Unpack(SignedByB, Revoked)),
    ?assertEqual({ok, List}, Unpack(SignedByBoth, Revoked)),

    Retiring = Stored([KeyA#{status := 'KEY_RETIRING'}, KeyB]),
    ?assertEqual(Configured, hex_registry:trusted_root_keys(Configured, Retiring)),
    ?assertEqual({ok, List}, Unpack(SignedByA, Retiring)),

    NotUsable = [
        KeyA#{status := 'KEY_STATUS_UNSPECIFIED'},
        maps:remove(status, KeyA),
        KeyA#{status := 99}
    ],
    lists:foreach(
        fun(StoredKeyA) ->
            ?assertEqual({error, bad_signature}, Unpack(SignedByA, Stored([StoredKeyA, KeyB]))),
            ?assertEqual({ok, List}, Unpack(SignedByB, Stored([StoredKeyA, KeyB])))
        end,
        NotUsable
    ),

    ?assertEqual({ok, List}, Unpack(SignedByA, Stored([KeyB]))),
    ?assertEqual({ok, List}, Unpack(SignedByA, Stored([]))),

    %% The status of a configured key isn't used.
    ?assertEqual(
        {ok, List},
        hex_registry:unpack_intermediate_keys(SignedByA, [KeyA#{status := 'KEY_REVOKED'}], none)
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

signing_keys(PrivateKeys) ->
    #{version => 1, expires_at => 2000000000, signing_keys => active_keys(PrivateKeys)}.

intermediate_keys(PrivateKeys) ->
    #{
        version => 1,
        expires_at => 2000000000,
        intermediate_keys => active_keys(PrivateKeys),
        root_keys => []
    }.

%% Vendored from hex_core v0.21.1 (3c9ff80), do not edit manually

%% @doc
%% Functions for encoding and decoding Hex registries.
-module(mix_hex_registry).
-export([
    encode_names/1,
    decode_names/2,
    build_names/2,
    build_names/3,
    unpack_names/3,
    encode_versions/1,
    decode_versions/2,
    build_versions/2,
    build_versions/3,
    unpack_versions/3,
    encode_package/1,
    decode_package/3,
    build_package/2,
    build_package/3,
    unpack_package/4,
    encode_policy/1,
    decode_policy/3,
    build_policy/2,
    build_policy/3,
    unpack_policy/4,
    encode_signing_keys/1,
    decode_signing_keys/1,
    build_signing_keys/2,
    encode_intermediate_keys/1,
    decode_intermediate_keys/1,
    build_intermediate_keys/2,
    trusted_root_keys/2,
    update_key_lists/3,
    unpack_key_lists/2,
    build_freshness/3,
    check_freshness/4,
    sign_protobuf/2,
    sign_protobuf/4,
    sign_keys/3,
    decode_and_verify_signatures/3,
    public_key_der/1,
    public_key_algorithm/1,
    gunzip/2,
    decode_signed/1,
    decode_and_verify_signed/2,
    sign/2,
    verify/3
]).
-include_lib("public_key/include/public_key.hrl").

-type private_key() :: #'RSAPrivateKey'{} | binary().
-type public_key() :: #'RSAPublicKey'{} | binary().
-type signing_key() ::
    #'ECPrivateKey'{}
    | #{public_key := binary(), sign := fun((binary()) -> binary())}.
-type key() :: #{
    algorithm =>
        'KEY_ALGORITHM_UNSPECIFIED'
        | 'KEY_ALGORITHM_ECDSA_P256_SHA256'
        | 'KEY_ALGORITHM_ECDSA_P384_SHA384'
        | integer(),
    public_key := binary(),
    status => 'KEY_STATUS_UNSPECIFIED' | 'KEY_ACTIVE' | 'KEY_RETIRING' | 'KEY_REVOKED' | integer(),
    retires_at => integer()
}.
-type resource() :: names | versions | package | policy.
-type key_list() :: intermediate_keys | signing_keys.
-type key_lists() :: #{intermediate := binary(), signing := binary()}.
-type key_lists_opts() :: #{
    root_keys := [key()],
    root_threshold => pos_integer(),
    min_version => non_neg_integer(),
    now => integer()
}.
-type key_list_error() ::
    untrusted_key_list
    | key_list_rollback
    | key_list_conflict
    | {key_list_expired, ExpiresAt :: integer()}
    | {key_list_expiry_too_far, ExpiresAt :: integer()}.

%% A signing key list can expire at most this many seconds from now
-define(SIGNING_KEYS_MAX_VALIDITY, 60 * 24 * 60 * 60).
-define(MAX_SIGNATURES, 16).
%% The SubjectPublicKeyInfo of an ML-DSA-65 key: the algorithm identifier
%% id-ml-dsa-65 without parameters and the 1952 bytes of the key
-define(ML_DSA_65_PUBLIC_KEY(Key),
    <<16#30, 16#82, 16#07, 16#B2, 16#30, 16#0B, 16#06, 16#09, 16#60, 16#86, 16#48, 16#01, 16#65,
        16#03, 16#04, 16#03, 16#12, 16#03, 16#82, 16#07, 16#A1, 16#00, Key:1952/binary>>
).

%%====================================================================
%% API functions
%%====================================================================

%% @doc
%% Builds names resource.
build_names(Names, PrivateKey) ->
    Payload = encode_names(Names),
    zlib:gzip(sign_protobuf(Payload, PrivateKey)).

%% @doc
%% Builds names resource and signs it with the given signing keys.
%%
%% The RSA signature is added only when `PrivateKey' isn't `none'.
%%
%% Raises `{bad_signature, KeyId}' when a key returns a signature that doesn't
%% verify with its public key. `KeyId' is the SHA-256 hash of that public key.
-spec build_names(map(), private_key() | none, [signing_key()]) -> binary().
build_names(Names, PrivateKey, SigningKeys) ->
    Payload = encode_names(Names),
    zlib:gzip(sign_protobuf(names, Payload, PrivateKey, SigningKeys)).

%% @doc
%% Unpacks names resource.
unpack_names(Payload, Repository, PublicKey) ->
    case gunzip_and_verify(Payload, PublicKey) of
        {ok, Names} -> decode_names(Names, Repository);
        Other -> Other
    end.

%% @private
encode_names(Names) ->
    mix_hex_pb_names:encode_msg(Names, 'Names').

%% @private
decode_names(Payload, no_verify) ->
    {ok, mix_hex_pb_names:decode_msg(Payload, 'Names')};
decode_names(Payload, Repository) ->
    case mix_hex_pb_names:decode_msg(Payload, 'Names') of
        #{repository := Repository, packages := _Packages} = Result ->
            {ok, Result};
        _ ->
            {error, bad_repo_name}
    end.

%% @doc
%% Builds versions resource.
build_versions(Versions, PrivateKey) ->
    Payload = encode_versions(Versions),
    zlib:gzip(sign_protobuf(Payload, PrivateKey)).

%% @doc
%% Builds versions resource and signs it with the given signing keys.
%%
%% The RSA signature is added only when `PrivateKey' isn't `none'.
%%
%% Raises `{bad_signature, KeyId}' when a key returns a signature that doesn't
%% verify with its public key. `KeyId' is the SHA-256 hash of that public key.
-spec build_versions(map(), private_key() | none, [signing_key()]) -> binary().
build_versions(Versions, PrivateKey, SigningKeys) ->
    Payload = encode_versions(Versions),
    zlib:gzip(sign_protobuf(versions, Payload, PrivateKey, SigningKeys)).

%% @doc
%% Unpacks versions resource.
unpack_versions(Payload, Repository, PublicKey) ->
    case gunzip_and_verify(Payload, PublicKey) of
        {ok, Versions} -> decode_versions(Versions, Repository);
        Other -> Other
    end.

%% @private
encode_versions(Versions) ->
    mix_hex_pb_versions:encode_msg(Versions, 'Versions').

%% @private
decode_versions(Payload, no_verify) ->
    {ok, mix_hex_pb_versions:decode_msg(Payload, 'Versions')};
decode_versions(Payload, Repository) ->
    case mix_hex_pb_versions:decode_msg(Payload, 'Versions') of
        #{repository := Repository, packages := _Packages} = Result ->
            {ok, Result};
        _ ->
            {error, bad_repo_name}
    end.

%% @doc
%% Builds package resource.
build_package(Package, PrivateKey) ->
    Payload = encode_package(Package),
    zlib:gzip(sign_protobuf(Payload, PrivateKey)).

%% @doc
%% Builds package resource and signs it with the given signing keys.
%%
%% The RSA signature is added only when `PrivateKey' isn't `none'.
%%
%% Raises `{bad_signature, KeyId}' when a key returns a signature that doesn't
%% verify with its public key. `KeyId' is the SHA-256 hash of that public key.
-spec build_package(map(), private_key() | none, [signing_key()]) -> binary().
build_package(Package, PrivateKey, SigningKeys) ->
    Payload = encode_package(Package),
    zlib:gzip(sign_protobuf(package, Payload, PrivateKey, SigningKeys)).

%% @doc
%% Unpacks package resource.
unpack_package(Payload, Repository, Name, PublicKey) ->
    case gunzip_and_verify(Payload, PublicKey) of
        {ok, Package} -> decode_package(Package, Repository, Name);
        Other -> Other
    end.

%% @private
encode_package(Package) ->
    mix_hex_pb_package:encode_msg(Package, 'Package').

%% @private
decode_package(Payload, no_verify, no_verify) ->
    {ok, mix_hex_pb_package:decode_msg(Payload, 'Package')};
decode_package(Payload, Repository, Package) ->
    case mix_hex_pb_package:decode_msg(Payload, 'Package') of
        #{repository := Repository, name := Package, releases := _Releases} = Result ->
            {ok, Result};
        _ ->
            {error, bad_repo_name}
    end.

%% @doc
%% Builds policy resource.
build_policy(Policy, PrivateKey) ->
    Payload = encode_policy(Policy),
    zlib:gzip(sign_protobuf(Payload, PrivateKey)).

%% @doc
%% Builds policy resource and signs it with the given signing keys.
%%
%% The RSA signature is added only when `PrivateKey' isn't `none'.
%%
%% Raises `{bad_signature, KeyId}' when a key returns a signature that doesn't
%% verify with its public key. `KeyId' is the SHA-256 hash of that public key.
-spec build_policy(map(), private_key() | none, [signing_key()]) -> binary().
build_policy(Policy, PrivateKey, SigningKeys) ->
    Payload = encode_policy(Policy),
    zlib:gzip(sign_protobuf(policy, Payload, PrivateKey, SigningKeys)).

%% @doc
%% Unpacks policy resource.
unpack_policy(Payload, Repository, Name, PublicKey) ->
    case gunzip_and_verify(Payload, PublicKey) of
        {ok, Policy} -> decode_policy(Policy, Repository, Name);
        Other -> Other
    end.

%% @private
encode_policy(Policy) ->
    mix_hex_pb_policy:encode_msg(Policy, 'Policy').

%% @private
decode_policy(Payload, no_verify, no_verify) ->
    {ok, mix_hex_pb_policy:decode_msg(Payload, 'Policy')};
decode_policy(Payload, Repository, Name) ->
    case mix_hex_pb_policy:decode_msg(Payload, 'Policy') of
        #{repository := Repository, name := Name} = Result ->
            {ok, Result};
        _ ->
            {error, bad_repo_name}
    end.

%% @doc
%% Builds signing key list, signed by the given intermediate keys.
%%
%% Raises `{bad_signature, KeyId}' when a key returns a signature that doesn't
%% verify with its public key. `KeyId' is the SHA-256 hash of that public key.
-spec build_signing_keys(map(), [signing_key()]) -> binary().
build_signing_keys(SigningKeys, IntermediateKeys) ->
    Payload = encode_signing_keys(SigningKeys),
    zlib:gzip(sign_keys(signing_keys, Payload, IntermediateKeys)).

%% @private
encode_signing_keys(SigningKeys) ->
    mix_hex_pb_signed:encode_msg(SigningKeys, 'SigningKeys').

%% @private
decode_signing_keys(Payload) ->
    mix_hex_pb_signed:decode_msg(Payload, 'SigningKeys').

%% @doc
%% Builds intermediate key list, signed by the given root keys.
%%
%% Raises `{bad_signature, KeyId}' when a key returns a signature that doesn't
%% verify with its public key. `KeyId' is the SHA-256 hash of that public key.
-spec build_intermediate_keys(map(), [signing_key()]) -> binary().
build_intermediate_keys(IntermediateKeys, RootKeys) ->
    Payload = encode_intermediate_keys(IntermediateKeys),
    zlib:gzip(sign_keys(intermediate_keys, Payload, RootKeys)).

%% @doc
%% Returns the configured root keys that the stored intermediate key list
%% doesn't revoke.
%%
%% The `status' of a configured root key isn't used. A configured root key
%% isn't trusted if `root_keys' of the stored list has an entry with the same
%% `public_key' and a status other than `KEY_ACTIVE' or `KEY_RETIRING'. That
%% includes an absent status and a status that the client doesn't know. A
%% configured root key without an entry in `root_keys' is trusted.
%%
%% With `none', all configured root keys are trusted.
-spec trusted_root_keys([key()], map() | none) -> [key()].
trusted_root_keys(ConfiguredRootKeys, none) ->
    ConfiguredRootKeys;
trusted_root_keys(ConfiguredRootKeys, #{root_keys := StoredRootKeys}) ->
    Revoked = [
        PublicKey
     || #{public_key := PublicKey} = Key <- StoredRootKeys, not usable_root_key(Key)
    ],
    [
        Key
     || #{public_key := PublicKey} = Key <- ConfiguredRootKeys, not lists:member(PublicKey, Revoked)
    ].

%% @doc
%% Checks the key lists that a client fetched against the ones it stored, and
%% returns the lists to store.
%%
%% `Fetched' and `Stored' hold the files `keys/intermediate' and
%% `keys/signing' as the repository serves them. `Stored' is `none' for a
%% client without stored lists. Stored lists whose intermediate key list
%% can't be decoded or has a version below `min_version' count as `none', and
%% a stored signing key list that can't be decoded isn't used.
%%
%% Options:
%%
%%   * `root_keys' - the root keys the client is configured with
%%   * `root_threshold' - how many different trusted root keys have to sign
%%     the intermediate key list, at least 1 (default: `1')
%%   * `min_version' - the lowest version of the intermediate key list that
%%     the client accepts (default: `0')
%%   * `now' - Unix time in seconds (default: the system time)
%%
%% The second map of the result has:
%%
%%   * `revoked' - `true' when a key that is usable in the stored lists
%%     isn't usable in the fetched ones. The client then drops the registry
%%     files it cached.
%%   * `root_keys_retiring' - `true' when the fetched intermediate key list
%%     marks no configured root key `KEY_ACTIVE'. The client then tells the
%%     user to update it.
%%   * `retires_at' - the latest `retires_at' of the configured root keys
%%     that the list marks `KEY_RETIRING', or `undefined'
%%
%% Errors:
%%
%%   * `untrusted_key_list' - a list isn't signed by the keys trusted for
%%     it, or by too few root keys, or can't be decoded
%%   * `key_list_rollback' - a list has a lower version than the stored one,
%%     or than `min_version'
%%   * `key_list_conflict' - a list has the version of the stored one and
%%     different contents
%%   * `{key_list_expired, ExpiresAt}' - a list is expired
%%   * `{key_list_expiry_too_far, ExpiresAt}' - the signing key list expires
%%     more than 60 days from now
-spec update_key_lists(key_lists(), key_lists() | none, key_lists_opts()) ->
    {ok, key_lists(), #{
        revoked := boolean(),
        root_keys_retiring := boolean(),
        retires_at := integer() | undefined
    }}
    | {error, key_list_error()}.
update_key_lists(
    #{intermediate := _, signing := _} = Fetched, Stored0, #{root_keys := RootKeys} = Opts
) ->
    MinVersion = maps:get(min_version, Opts, 0),
    Now = maps:get(now, Opts, erlang:system_time(second)),
    Stored = stored_key_lists(Stored0, MinVersion),
    try
        Threshold = root_threshold(Opts),
        Intermediate = newest_intermediate_keys(
            Fetched, Stored, RootKeys, Threshold, MinVersion, Now
        ),
        Signing = newest_signing_keys(Fetched, Stored, Intermediate, Now),
        Info = maps:merge(
            #{revoked => revoked(Stored, Intermediate, Signing)},
            root_keys_retiring(RootKeys, Intermediate)
        ),
        {ok, maps:with([intermediate, signing], Fetched), Info}
    catch
        throw:{key_list_error, Reason} -> {error, Reason}
    end.

%% @doc
%% Verifies stored key lists from the configured root keys down, and returns
%% both lists decoded.
%%
%% `KeyLists' holds the files `keys/intermediate' and `keys/signing' as
%% {@link update_key_lists/3} returned them. Takes the options of that
%% function. An intermediate key list with a version below `min_version'
%% returns `{error, key_list_rollback}'.
-spec unpack_key_lists(key_lists(), key_lists_opts()) ->
    {ok, #{intermediate_keys := map(), signing_keys := map()}}
    | {error, untrusted_key_list | key_list_rollback | {key_list_expired, integer()}}.
unpack_key_lists(#{intermediate := _, signing := _} = KeyLists, #{root_keys := RootKeys} = Opts) ->
    Now = maps:get(now, Opts, erlang:system_time(second)),
    try
        Intermediate = decode_key_list(intermediate, KeyLists),
        #{list := #{version := Version} = IntermediateList} = Intermediate,
        Version < maps:get(min_version, Opts, 0) andalso
            throw({key_list_error, key_list_rollback}),
        verify_key_list(
            intermediate_keys,
            Intermediate,
            trusted_root_keys(strongest_keys(RootKeys), IntermediateList),
            root_threshold(Opts),
            Now
        ),
        Signing = decode_key_list(signing, KeyLists),
        #{list := SigningList} = Signing,
        IntermediateKeys = usable_keys(maps:get(intermediate_keys, IntermediateList, [])),
        verify_key_list(signing_keys, Signing, IntermediateKeys, 1, Now),
        {ok, #{intermediate_keys => IntermediateList, signing_keys => SigningList}}
    catch
        throw:{key_list_error, Reason} -> {error, Reason}
    end.

%% @doc
%% Builds the value of the `x-hex-freshness' response header for a payload
%% hash, with one entry for each of the given freshness keys.
%%
%% `PayloadHash' is the SHA-256 of the `payload' of the `Signed' message in
%% the response. An entry is `expires=EXPIRES; key=KEY; sig=SIGNATURE': the
%% expiry in Unix seconds, the SHA-256 of the key's DER-encoded
%% SubjectPublicKeyInfo in lowercase hex, and the signature in base64. The
%% entries are separated by commas.
-spec build_freshness(binary(), non_neg_integer(), [signing_key()]) -> binary().
build_freshness(PayloadHash, ExpiresAt, FreshnessKeys) ->
    Signatures = signatures(
        prefix(freshness), freshness_payload(ExpiresAt, PayloadHash), FreshnessKeys
    ),
    Entries = [
        [
            <<"expires=">>,
            integer_to_binary(ExpiresAt),
            <<"; key=">>,
            hex_encode(KeyId),
            <<"; sig=">>,
            base64:encode(Signature)
        ]
     || #{key_id := KeyId, signature := Signature} <- Signatures
    ],
    iolist_to_binary(lists:join(<<", ">>, Entries)).

%% @doc
%% Checks the `x-hex-freshness' header of a response against the freshness
%% keys of the decoded signing key list.
%%
%% `Header' is the header value, or `undefined' for a response without the
%% header. `PayloadHash' is the SHA-256 of the `payload' of the `Signed'
%% message that the response is for. A signing key list without freshness
%% keys turns the check off.
%%
%% An entry of the header counts when a usable freshness key of the strongest
%% algorithm family that this client implements signed it for the payload
%% hash. Entries that can't be parsed are skipped.
%%
%% Options:
%%
%%   * `now' - Unix time in seconds (default: the system time)
%%
%% Errors:
%%
%%   * `untrusted_freshness' - the header is missing or has no entry that
%%     counts
%%   * `{freshness_expired, ExpiresAt}' - every entry that counts is expired.
%%     `ExpiresAt' is the latest expiry among them.
-spec check_freshness(binary() | undefined, binary(), map(), #{now => integer()}) ->
    ok | {error, untrusted_freshness | {freshness_expired, integer()}}.
check_freshness(Header, PayloadHash, SigningKeys, Opts) ->
    case maps:get(freshness_keys, SigningKeys, []) of
        [] ->
            ok;
        FreshnessKeys ->
            Now = maps:get(now, Opts, erlang:system_time(second)),
            Keys = strongest_keys(usable_keys(FreshnessKeys)),
            Valid = [
                ExpiresAt
             || #{expires := ExpiresAt} = Entry <- freshness_entries(Header),
                valid_freshness_entry(Entry, PayloadHash, Keys)
            ],
            case Valid of
                [] ->
                    {error, untrusted_freshness};
                _ ->
                    case lists:max(Valid) of
                        ExpiresAt when ExpiresAt =< Now -> {error, {freshness_expired, ExpiresAt}};
                        _ -> ok
                    end
            end
    end.

%% @private
encode_intermediate_keys(IntermediateKeys) ->
    mix_hex_pb_signed:encode_msg(IntermediateKeys, 'IntermediateKeys').

%% @private
decode_intermediate_keys(Payload) ->
    mix_hex_pb_signed:decode_msg(Payload, 'IntermediateKeys').

%% @private
sign_protobuf(Payload, PrivateKey) ->
    Signature = sign(Payload, PrivateKey),
    mix_hex_pb_signed:encode_msg(#{payload => Payload, signature => Signature}, 'Signed').

%% @private
%% Raises `{bad_signature, KeyId}' when a key returns a signature that doesn't
%% verify with its public key. `KeyId' is the SHA-256 hash of that public key.
-spec sign_protobuf(resource(), binary(), private_key() | none, [signing_key()]) -> binary().
sign_protobuf(Resource, Payload, PrivateKey, SigningKeys) ->
    Signatures = signatures(prefix(Resource), Payload, SigningKeys),
    Signed = #{payload => Payload, signatures => Signatures},
    mix_hex_pb_signed:encode_msg(rsa_sign_protobuf(Signed, PrivateKey), 'Signed').

%% @private
%% Raises `{bad_signature, KeyId}' when a key returns a signature that doesn't
%% verify with its public key. `KeyId' is the SHA-256 hash of that public key.
-spec sign_keys(key_list(), binary(), [signing_key()]) -> binary().
sign_keys(KeyList, Payload, Keys) ->
    Signatures = signatures(prefix(KeyList), Payload, Keys),
    mix_hex_pb_signed:encode_msg(#{payload => Payload, signatures => Signatures}, 'SignedKeys').

%% @private
%% Decompresses a gzipped registry resource, stopping as soon as the output
%% exceeds `MaxSize' bytes. Registry resources are decompressed before their
%% signature is verified, so the limit applies to unauthenticated data.
-spec gunzip(binary(), pos_integer() | infinity) ->
    {ok, binary()} | {error, {too_big_uncompressed, pos_integer()}}.
gunzip(Compressed, MaxSize) ->
    Z = zlib:open(),
    try
        ok = zlib:inflateInit(Z, 31, reset),
        gunzip_loop(Z, zlib:safeInflate(Z, Compressed), MaxSize, <<>>)
    after
        zlib:close(Z)
    end.

%% @private
decode_signed(Signed) ->
    mix_hex_pb_signed:decode_msg(Signed, 'Signed').

%% @private
-spec decode_and_verify_signed(binary(), public_key()) -> {ok, binary()} | {error, term()}.
decode_and_verify_signed(Signed, PublicKey) ->
    #{payload := Payload, signature := Signature} = decode_signed(Signed),
    case verify(Payload, Signature, PublicKey) of
        true -> {ok, Payload};
        false -> {error, bad_signature};
        {error, Reason} -> {error, Reason}
    end.

%% @doc
%% Verifies that a registry resource is signed by a usable key of the given
%% signing key list, with the prefix of `Resource'.
-spec decode_and_verify_signatures(binary(), resource(), map()) ->
    {ok, binary()} | {error, bad_signature}.
decode_and_verify_signatures(Signed, Resource, #{signing_keys := SigningKeys}) ->
    decode_and_verify('Signed', Signed, prefix(Resource), usable_keys(SigningKeys)).

%% @doc
%% Returns the DER-encoded SubjectPublicKeyInfo of a signing key.
-spec public_key_der(signing_key()) -> binary().
public_key_der(#{public_key := PublicKey}) ->
    PublicKey;
public_key_der(#'ECPrivateKey'{parameters = {namedCurve, Curve} = Parameters} = Key) when
    Curve =:= ?'secp256r1'; Curve =:= ?'secp384r1'
->
    Point = #'ECPoint'{point = Key#'ECPrivateKey'.publicKey},
    {'SubjectPublicKeyInfo', Der, not_encrypted} =
        public_key:pem_entry_encode('SubjectPublicKeyInfo', {Point, Parameters}),
    Der.

%% @doc
%% Returns the algorithm of a DER-encoded SubjectPublicKeyInfo:
%% `KEY_ALGORITHM_ECDSA_P256_SHA256' for a P-256 key,
%% `KEY_ALGORITHM_ECDSA_P384_SHA384' for a P-384 key and
%% `KEY_ALGORITHM_ML_DSA_65' for an ML-DSA-65 key.
-spec public_key_algorithm(binary()) ->
    {ok,
        'KEY_ALGORITHM_ECDSA_P256_SHA256'
        | 'KEY_ALGORITHM_ECDSA_P384_SHA384'
        | 'KEY_ALGORITHM_ML_DSA_65'}
    | error.
public_key_algorithm(?ML_DSA_65_PUBLIC_KEY(_)) ->
    {ok, 'KEY_ALGORITHM_ML_DSA_65'};
public_key_algorithm(PublicKey) ->
    try public_key:pem_entry_decode({'SubjectPublicKeyInfo', PublicKey, not_encrypted}) of
        {#'ECPoint'{}, {namedCurve, ?'secp256r1'}} -> {ok, 'KEY_ALGORITHM_ECDSA_P256_SHA256'};
        {#'ECPoint'{}, {namedCurve, ?'secp384r1'}} -> {ok, 'KEY_ALGORITHM_ECDSA_P384_SHA384'};
        _ -> error
    catch
        error:_ -> error
    end.

%% @private
-spec sign(binary(), private_key()) -> binary().
sign(Binary, PrivateKey) ->
    {ok, RSAPrivateKey} = key(PrivateKey),
    public_key:sign(Binary, sha512, RSAPrivateKey).

%% @private
-spec verify(binary(), binary(), public_key()) -> boolean() | {error, term()}.
verify(Binary, Signature, PublicKey) ->
    case key(PublicKey) of
        {ok, RSAPublicKey} -> public_key:verify(Binary, sha512, Signature, RSAPublicKey);
        {error, Reason} -> {error, Reason}
    end.

%%====================================================================
%% Internal functions
%%====================================================================

%% @private
gunzip_and_verify(Payload, PublicKey) ->
    MaxSize = maps:get(registry_max_uncompressed_size, mix_hex_core:default_config()),
    case gunzip(Payload, MaxSize) of
        {ok, Signed} -> decode_and_verify_signed(Signed, PublicKey);
        {error, _} = Error -> Error
    end.

%% @private
%% Each output is appended to one binary, which the runtime grows in place,
%% so memory use follows the output size however many gzip members the input
%% has, and the binary is returned without another copy
gunzip_loop(Z, {Status, Output}, MaxSize, Acc0) ->
    Acc = gunzip_append(Output, Acc0),
    case is_integer(MaxSize) andalso byte_size(Acc) > MaxSize of
        true ->
            {error, {too_big_uncompressed, MaxSize}};
        false when Status =:= continue ->
            gunzip_loop(Z, zlib:safeInflate(Z, []), MaxSize, Acc);
        false when Status =:= finished ->
            %% Raises data_error when the input ends before the gzip stream does
            zlib:inflateEnd(Z),
            {ok, Acc}
    end.

%% @private
gunzip_append([], Acc) ->
    Acc;
gunzip_append([Output | Rest], Acc) ->
    gunzip_append(Rest, gunzip_append(Output, Acc));
gunzip_append(Output, Acc) when is_binary(Output) ->
    <<Acc/binary, Output/binary>>.

%% @private
%% Anyone who passes a response on can add entries, and each one costs a
%% verification
freshness_entries(Header) when is_binary(Header) ->
    case length(binary:split(Header, <<",">>, [global])) > ?MAX_SIGNATURES of
        true -> [];
        false -> parse_freshness(Header)
    end;
freshness_entries(Header) ->
    parse_freshness(Header).

%% @private
parse_freshness(Header) when is_binary(Header) ->
    lists:filtermap(fun parse_freshness_entry/1, binary:split(Header, <<",">>, [global]));
parse_freshness(_Header) ->
    [].

%% @private
%% An entry has each of expires, key and sig once. The expiry is signed as 8
%% bytes, so a number that doesn't fit isn't one that the signature covers.
parse_freshness_entry(Entry) ->
    try
        Parameters = [
            freshness_parameter(Part)
         || Part <- binary:split(Entry, <<";">>, [global])
        ],
        [Expires] = [Value || {<<"expires">>, Value} <- Parameters],
        [Key] = [Value || {<<"key">>, Value} <- Parameters],
        [Sig] = [Value || {<<"sig">>, Value} <- Parameters],
        true =
            Expires =/= <<>> andalso
                lists:all(
                    fun(Digit) -> Digit >= $0 andalso Digit =< $9 end, binary_to_list(Expires)
                ),
        ExpiresAt = binary_to_integer(Expires),
        true = ExpiresAt < (1 bsl 63),
        Signature = base64:decode(Sig),
        true = base64:encode(Signature) =:= Sig,
        {true, #{expires => ExpiresAt, key_id => hex_decode(Key), signature => Signature}}
    catch
        error:_ -> false
    end.

%% @private
freshness_parameter(Part) ->
    case binary:split(Part, <<"=">>) of
        [Name, Value] -> {trim(Name), trim(Value)};
        [Name] -> {trim(Name), <<>>}
    end.

%% @private
%% Spaces and tabs are the whitespace of an HTTP field value
trim(<<Char, Rest/binary>>) when Char =:= $\s; Char =:= $\t ->
    trim(Rest);
trim(Binary) ->
    case Binary of
        <<>> ->
            <<>>;
        _ ->
            case binary:last(Binary) of
                Char when Char =:= $\s; Char =:= $\t ->
                    trim(binary:part(Binary, 0, byte_size(Binary) - 1));
                _ ->
                    Binary
            end
    end.

%% @private
valid_freshness_entry(#{expires := ExpiresAt} = Entry, PayloadHash, Keys) when
    is_binary(PayloadHash)
->
    Prefix = prefix(freshness),
    Message = <<Prefix/binary, (freshness_payload(ExpiresAt, PayloadHash))/binary>>,
    signed_by_any(Message, [maps:with([key_id, signature], Entry)], Keys);
valid_freshness_entry(_Entry, _PayloadHash, _Keys) ->
    false.

%% @private
hex_encode(Binary) ->
    <<<<(hex_digit(N))>> || <<N:4>> <= Binary>>.

%% @private
hex_digit(N) when N < 10 -> $0 + N;
hex_digit(N) -> $a + N - 10.

%% @private
hex_decode(Hex) when byte_size(Hex) rem 2 =:= 0 ->
    <<<<(hex_value(Digit)):4>> || <<Digit>> <= Hex>>.

%% @private
hex_value(Digit) when Digit >= $0, Digit =< $9 -> Digit - $0;
hex_value(Digit) when Digit >= $a, Digit =< $f -> Digit - $a + 10.

%% @private
freshness_payload(ExpiresAt, PayloadHash) ->
    <<ExpiresAt:64/signed-big, PayloadHash/binary>>.

%% @private
stored_key_lists(none, _MinVersion) ->
    none;
stored_key_lists(#{intermediate := _, signing := _} = Stored, MinVersion) ->
    try decode_key_list(intermediate, Stored) of
        #{list := #{version := Version}} when Version < MinVersion ->
            none;
        Intermediate ->
            Signing =
                try
                    decode_key_list(signing, Stored)
                catch
                    throw:{key_list_error, _} -> none
                end,
            #{intermediate => Intermediate, signing => Signing}
    catch
        throw:{key_list_error, _} -> none
    end.

%% @private
%% The list has to verify with the root keys that the stored list trusts and
%% with the ones that it trusts itself, which is what unpack_key_lists/2
%% checks once the list is stored.
newest_intermediate_keys(Fetched, Stored, RootKeys, Threshold, MinVersion, Now) ->
    #{payload := Payload, list := #{version := Version} = List} =
        Intermediate = decode_key_list(intermediate, Fetched),
    case Stored of
        none ->
            Version < MinVersion andalso throw({key_list_error, key_list_rollback}),
            StoredList = none;
        #{
            intermediate := #{
                payload := StoredPayload, list := #{version := StoredVersion} = StoredList
            }
        } ->
            Version < StoredVersion andalso throw({key_list_error, key_list_rollback}),
            Version =:= StoredVersion andalso Payload =/= StoredPayload andalso
                throw({key_list_error, key_list_conflict})
    end,
    %% The family is the one of the configured root keys. A list that revokes
    %% the root keys of the strongest family doesn't make the client verify
    %% with the keys of another one.
    Strongest = strongest_keys(RootKeys),
    Trusted = trusted_root_keys(trusted_root_keys(Strongest, StoredList), List),
    verify_key_list(intermediate_keys, Intermediate, Trusted, Threshold, Now),
    List.

%% @private
%% A stored signing key list only counts for the rollback check when a
%% usable intermediate key of the fetched intermediate key list signed it.
newest_signing_keys(Fetched, Stored, IntermediateList, Now) ->
    #{payload := Payload, list := #{version := Version, expires_at := ExpiresAt} = List} =
        Signing = decode_key_list(signing, Fetched),
    Keys = usable_keys(maps:get(intermediate_keys, IntermediateList, [])),
    signed_key_list(signing_keys, Signing, Keys) orelse
        throw({key_list_error, untrusted_key_list}),
    case Stored of
        #{
            signing := #{payload := StoredPayload, list := #{version := StoredVersion}} =
                StoredSigning
        } ->
            case signed_key_list(signing_keys, StoredSigning, Keys) of
                true ->
                    Version < StoredVersion andalso throw({key_list_error, key_list_rollback}),
                    Version =:= StoredVersion andalso Payload =/= StoredPayload andalso
                        throw({key_list_error, key_list_conflict});
                false ->
                    ok
            end;
        _ ->
            ok
    end,
    ExpiresAt =< Now andalso throw({key_list_error, {key_list_expired, ExpiresAt}}),
    ExpiresAt > Now + ?SIGNING_KEYS_MAX_VALIDITY andalso
        throw({key_list_error, {key_list_expiry_too_far, ExpiresAt}}),
    List.

%% @private
verify_key_list(KeyList, #{list := #{expires_at := ExpiresAt}} = Decoded, Keys, Threshold, Now) ->
    signed_by_threshold(KeyList, Decoded, Keys, Threshold) orelse
        throw({key_list_error, untrusted_key_list}),
    ExpiresAt =< Now andalso throw({key_list_error, {key_list_expired, ExpiresAt}}),
    ok.

%% @private
%% A threshold below 1 would accept a list that no root key signed
root_threshold(Opts) ->
    case maps:get(root_threshold, Opts, 1) of
        Threshold when is_integer(Threshold), Threshold >= 1 -> Threshold;
        Other -> erlang:error({bad_root_threshold, Other})
    end.

%% @private
%% `Threshold' different keys of the strongest algorithm family in `Keys'
%% that this client implements signed the list
signed_by_threshold(_KeyList, #{signatures := Signatures}, _Keys, _Threshold) when
    length(Signatures) > ?MAX_SIGNATURES
->
    false;
signed_by_threshold(KeyList, #{payload := Payload, signatures := Signatures}, Keys, Threshold) ->
    Prefix = prefix(KeyList),
    signers(<<Prefix/binary, Payload/binary>>, Signatures, strongest_keys(Keys)) >= Threshold.

%% @private
%% How many different keys of `Keys' signed the message
signers(Message, Signatures, Keys) ->
    PublicKeys = lists:usort([PublicKey || #{public_key := PublicKey} <- Keys]),
    length([
        PublicKey
     || PublicKey <- PublicKeys,
        signed_by_any(
            Message, Signatures, [Key || #{public_key := Other} = Key <- Keys, Other =:= PublicKey]
        )
    ]).

%% @private
signed_key_list(KeyList, #{payload := Payload, signatures := Signatures}, Keys) ->
    Prefix = prefix(KeyList),
    signed_by(<<Prefix/binary, Payload/binary>>, Signatures, Keys).

%% @private
%% A list that can't be decoded gets the same error as one without a valid
%% signature
decode_key_list(Name, KeyLists) ->
    MaxSize = maps:get(registry_max_uncompressed_size, mix_hex_core:default_config()),
    try
        {ok, SignedKeys} = gunzip(maps:get(Name, KeyLists), MaxSize),
        #{payload := Payload, signatures := Signatures} =
            mix_hex_pb_signed:decode_msg(SignedKeys, 'SignedKeys'),
        #{version := Version, expires_at := ExpiresAt} =
            List =
            case Name of
                intermediate -> decode_intermediate_keys(Payload);
                signing -> decode_signing_keys(Payload)
            end,
        true = is_integer(Version) andalso is_integer(ExpiresAt),
        #{payload => Payload, signatures => Signatures, list => List}
    catch
        error:_ -> throw({key_list_error, untrusted_key_list})
    end.

%% @private
revoked(none, _Intermediate, _Signing) ->
    false;
revoked(#{intermediate := #{list := StoredIntermediate}, signing := none}, Intermediate, Signing) ->
    usable_public_keys(StoredIntermediate, #{}) -- usable_public_keys(Intermediate, Signing) =/= [];
revoked(
    #{intermediate := #{list := StoredIntermediate}, signing := #{list := StoredSigning}},
    Intermediate,
    Signing
) ->
    usable_public_keys(StoredIntermediate, StoredSigning) --
        usable_public_keys(Intermediate, Signing) =/= [].

%% @private
usable_public_keys(Intermediate, Signing) ->
    [
        {root, PublicKey}
     || #{public_key := PublicKey} = Key <- maps:get(root_keys, Intermediate, []),
        usable_root_key(Key)
    ] ++
        [
            {intermediate, PublicKey}
         || #{public_key := PublicKey} <- usable_keys(maps:get(intermediate_keys, Intermediate, []))
        ] ++
        [
            {signing, PublicKey}
         || #{public_key := PublicKey} <- usable_keys(maps:get(signing_keys, Signing, []))
        ].

%% @private
root_keys_retiring(RootKeys, Intermediate) ->
    %% The root keys that this client verifies with
    Configured = [PublicKey || #{public_key := PublicKey} <- strongest_keys(RootKeys)],
    Listed = [
        Key
     || #{public_key := PublicKey} = Key <- maps:get(root_keys, Intermediate, []),
        lists:member(PublicKey, Configured)
    ],
    Active = [Key || #{status := 'KEY_ACTIVE'} = Key <- Listed],
    RetiresAt = [
        RetiresAt
     || #{status := 'KEY_RETIRING', retires_at := RetiresAt} <- Listed, is_integer(RetiresAt)
    ],
    #{
        root_keys_retiring => Active =:= [],
        retires_at =>
            case RetiresAt of
                [] -> undefined;
                _ -> lists:max(RetiresAt)
            end
    }.

%% @private
prefix(names) -> <<"hex-registry-names\n">>;
prefix(versions) -> <<"hex-registry-versions\n">>;
prefix(package) -> <<"hex-registry-package\n">>;
prefix(policy) -> <<"hex-registry-policy\n">>;
prefix(intermediate_keys) -> <<"hex-registry-intermediate-keys\n">>;
prefix(signing_keys) -> <<"hex-registry-signing-keys\n">>;
prefix(freshness) -> <<"hex-registry-freshness\n">>.

%% @private
rsa_sign_protobuf(Signed, none) ->
    Signed;
rsa_sign_protobuf(#{payload := Payload} = Signed, PrivateKey) ->
    Signed#{signature => sign(Payload, PrivateKey)}.

%% @private
signatures(Prefix, Payload, Keys) ->
    Message = <<Prefix/binary, Payload/binary>>,
    [signature(Message, Key) || Key <- Keys].

%% @private
%% A remote signer, such as a KMS, can return a signature that doesn't match
%% `public_key'. Clients reject a file with such a signature.
signature(Message, Key) ->
    PublicKey = public_key_der(Key),
    KeyId = crypto:hash(sha256, PublicKey),
    Signature = key_sign(Message, Key),
    Verified =
        case public_key_algorithm(PublicKey) of
            {ok, Algorithm} when is_binary(Signature) ->
                verify_signature(Message, Signature, PublicKey, Algorithm);
            _ ->
                false
        end,
    case Verified of
        true -> #{key_id => KeyId, signature => Signature};
        false -> erlang:error({bad_signature, KeyId})
    end.

%% @private
key_sign(Message, #{sign := Sign}) ->
    Sign(Message);
key_sign(Message, #'ECPrivateKey'{parameters = {namedCurve, ?'secp256r1'}} = Key) ->
    public_key:sign(Message, sha256, Key);
key_sign(Message, #'ECPrivateKey'{parameters = {namedCurve, ?'secp384r1'}} = Key) ->
    public_key:sign(Message, sha384, Key).

%% @private
%% A message that can't be decoded gets the same error as one without a
%% valid signature
decode_and_verify(MessageName, Binary, Prefix, Keys) ->
    try mix_hex_pb_signed:decode_msg(Binary, MessageName) of
        #{payload := Payload, signatures := Signatures} when is_binary(Payload) ->
            case signed_by(<<Prefix/binary, Payload/binary>>, Signatures, Keys) of
                true -> {ok, Payload};
                false -> {error, bad_signature}
            end;
        _ ->
            {error, bad_signature}
    catch
        error:{gpb_error, _} -> {error, bad_signature}
    end.

%% @private
usable_keys(Keys) ->
    [Key || #{status := 'KEY_ACTIVE'} = Key <- Keys].

%% @private
%% `KEY_RETIRING' is usable for root keys only, so this differs from
%% `usable_keys/1'.
usable_root_key(#{status := 'KEY_ACTIVE'}) -> true;
usable_root_key(#{status := 'KEY_RETIRING'}) -> true;
usable_root_key(_Key) -> false.

%% @private
%% A message is signed by `Keys' when a key of the strongest algorithm family
%% in `Keys' that this client implements signed it. A client that implements
%% ML-DSA doesn't accept a message that only an ECDSA key signed once the
%% keys include an ML-DSA key.
%%
%% The signatures aren't part of the signed payload, so anyone who passes a
%% file on can add entries, and each one costs a verification.
signed_by(_Message, Signatures, _Keys) when length(Signatures) > ?MAX_SIGNATURES ->
    false;
signed_by(Message, Signatures, Keys) ->
    signed_by_any(Message, Signatures, strongest_keys(Keys)).

%% @private
signed_by_any(Message, Signatures, Keys) ->
    lists:any(
        fun(Key) ->
            lists:any(fun(Signature) -> valid_signature(Message, Signature, Key) end, Signatures)
        end,
        Keys
    ).

%% @private
%% The keys of the strongest algorithm family that this client implements and
%% that has a key in `Keys'
strongest_keys(Keys) ->
    lists:foldl(
        fun
            (Family, []) -> [Key || Key <- Keys, key_family(Key) =:= Family];
            (_Family, Strongest) -> Strongest
        end,
        [],
        implemented_families()
    ).

%% @private
key_family(#{algorithm := 'KEY_ALGORITHM_ECDSA_P256_SHA256'}) -> ecdsa;
key_family(#{algorithm := 'KEY_ALGORITHM_ECDSA_P384_SHA384'}) -> ecdsa;
key_family(#{algorithm := 'KEY_ALGORITHM_ML_DSA_65'}) -> ml_dsa;
key_family(_Key) -> undefined.

%% @private
%% The strongest family first. ML-DSA needs an OTP whose crypto application
%% is linked with a library that has it, OTP 28.1 with OpenSSL 3.5.
implemented_families() ->
    case ml_dsa_implemented() of
        true -> [ml_dsa, ecdsa];
        false -> [ecdsa]
    end.

%% @private
ml_dsa_implemented() ->
    try
        lists:member(mldsa65, crypto:supports(public_keys))
    catch
        error:_ -> false
    end.

%% @private
valid_signature(
    Message,
    #{key_id := KeyId, signature := Signature},
    #{algorithm := Algorithm, public_key := PublicKey}
) when
    is_binary(KeyId),
    is_binary(Signature),
    is_binary(PublicKey),
    (Algorithm =:= 'KEY_ALGORITHM_ECDSA_P256_SHA256' orelse
        Algorithm =:= 'KEY_ALGORITHM_ECDSA_P384_SHA384' orelse
        Algorithm =:= 'KEY_ALGORITHM_ML_DSA_65')
->
    KeyId =:= crypto:hash(sha256, PublicKey) andalso
        verify_signature(Message, Signature, PublicKey, Algorithm);
valid_signature(_Message, _Signature, _Key) ->
    false.

%% @private
verify_signature(Message, Signature, ?ML_DSA_65_PUBLIC_KEY(Key), 'KEY_ALGORITHM_ML_DSA_65') ->
    try
        crypto:verify(mldsa65, none, Message, Signature, Key)
    catch
        error:_ -> false
    end;
verify_signature(_Message, _Signature, _PublicKey, 'KEY_ALGORITHM_ML_DSA_65') ->
    false;
verify_signature(Message, Signature, PublicKey, Algorithm) ->
    ecdsa_verify(Message, Signature, PublicKey, Algorithm).

%% @private
%% The key has to be on the curve of its algorithm
ecdsa_verify(Message, Signature, PublicKey, Algorithm) ->
    try
        case public_key:pem_entry_decode({'SubjectPublicKeyInfo', PublicKey, not_encrypted}) of
            {#'ECPoint'{}, {namedCurve, ?'secp256r1'}} = ECPublicKey when
                Algorithm =:= 'KEY_ALGORITHM_ECDSA_P256_SHA256'
            ->
                public_key:verify(Message, sha256, Signature, ECPublicKey);
            {#'ECPoint'{}, {namedCurve, ?'secp384r1'}} = ECPublicKey when
                Algorithm =:= 'KEY_ALGORITHM_ECDSA_P384_SHA384'
            ->
                public_key:verify(Message, sha384, Signature, ECPublicKey);
            _ ->
                false
        end
    catch
        error:_ -> false
    end.

%% @private
key(#'RSAPublicKey'{} = Key) ->
    {ok, Key};
key(#'RSAPrivateKey'{} = Key) ->
    {ok, Key};
key(Binary) when is_binary(Binary) ->
    case public_key:pem_decode(Binary) of
        [Entry | _] -> {ok, public_key:pem_entry_decode(Entry)};
        _ -> {error, bad_key}
    end.

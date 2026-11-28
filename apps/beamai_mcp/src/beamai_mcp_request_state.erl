%%%-------------------------------------------------------------------
%%% @doc HMAC-signed state used by MCP 2026 Multi Round-Trip Requests.
%%%
%%% The token is `hex(payload) ++ "." ++ hex(hmac)'. It is deliberately
%%% self-contained and opaque to clients. Expiry is checked against server
%%% monotonic-independent wall-clock milliseconds.
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_mcp_request_state).

-export([encode/3, verify/2, verify/3]).

-type payload() :: map().
-type token() :: binary().

-export_type([payload/0, token/0]).

%% @doc Encode a payload with an expiry and HMAC-SHA-256 signature.
-spec encode(payload(), binary(), non_neg_integer()) -> {ok, token()} |
                                                        {error, bad_key}.
encode(Payload, Key, TtlMs) when is_map(Payload), is_binary(Key),
                                 Key =/= <<>>, is_integer(TtlMs),
                                 TtlMs >= 0 ->
    Signed = Payload#{
        <<"__expiresAtMs">> => erlang:system_time(millisecond) + TtlMs
    },
    Json = beamai_utils:encode_json(Signed),
    Mac = crypto:mac(hmac, sha256, Key, Json),
    {ok, <<(hex(Json))/binary, $., (hex(Mac))/binary>>};
encode(_, _, _) ->
    {error, bad_key}.

%% @doc Verify using the default tolerance of zero elapsed milliseconds.
-spec verify(token(), binary()) -> {ok, payload()} |
                                   {error, bad_token | expired | bad_key}.
verify(Token, Key) ->
    verify(Token, Key, 0).

%% @doc Verify a token, optionally allowing a small clock tolerance.
-spec verify(token(), binary(), non_neg_integer()) ->
    {ok, payload()} | {error, bad_token | expired | bad_key}.
verify(Token, Key, ToleranceMs) when is_binary(Token), is_binary(Key),
                                     Key =/= <<>>, is_integer(ToleranceMs),
                                     ToleranceMs >= 0 ->
    case binary:split(Token, <<".">>) of
        [HexPayload, HexMac] ->
            case {unhex(HexPayload), unhex(HexMac)} of
                {error, _} -> {error, bad_token};
                {Json, Mac} ->
                    ValidMac = crypto:hash_equals(
                        Mac, crypto:mac(hmac, sha256, Key, Json)),
                    case ValidMac of
                        true -> verify_payload(Json, ToleranceMs);
                        false -> {error, bad_token}
                    end
            end;
        _ ->
            {error, bad_token}
    end;
verify(_, _, _) ->
    {error, bad_key}.

verify_payload(Json, ToleranceMs) ->
    try json:decode(Json) of
        Payload when is_map(Payload) ->
            case maps:get(<<"__expiresAtMs">>, Payload, undefined) of
                ExpiresAt when is_integer(ExpiresAt) ->
                    Now = erlang:system_time(millisecond),
                    case ExpiresAt + ToleranceMs >= Now of
                        true -> {ok, maps:remove(<<"__expiresAtMs">>, Payload)};
                        false -> {error, expired}
                    end;
                _ ->
                    {error, bad_token}
            end;
        _ ->
            {error, bad_token}
    catch
        _:_ ->
            {error, bad_token}
    end.

hex(Data) ->
    binary:encode_hex(Data, lowercase).

unhex(Data) ->
    try
        binary:decode_hex(Data)
    catch
        _:_ -> error
    end.

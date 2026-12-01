%%%-------------------------------------------------------------------
%%% @doc 占位符（设计见
%%% designs/privacy_sandbox.md §2.2）。
%%%
%%% 占位符 = `{{KIND_xxxxxxxx}}'，后缀是 HMAC-SHA256(Key, Kind ‖ 0x00 ‖ Value)
%%% 前 40 位的 base32（小写，字母表 a–z 2–7）。确定性：同一把钥匙下同一个值
%%% 永远得到同一个占位符——历史消息每轮重新脱敏时字节不变，provider 的 prompt
%%% cache 前缀照样命中；不同钥匙之间不可关联。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_privacy_placeholder).

-export([key_bytes/0, check_key/1, placeholder/3, ranges/1, canonical_pattern/0]).

-define(KEY_BYTES, 32).
-define(ALPHABET, <<"abcdefghijklmnopqrstuvwxyz234567">>).

%% @doc HMAC 密钥的字节数
-spec key_bytes() -> pos_integer().
key_bytes() -> ?KEY_BYTES.

%% @doc 钥匙必须恰好 32 字节
-spec check_key(term()) -> {ok, binary()} | {error, {bad_key, term()}}.
check_key(Key) when is_binary(Key), byte_size(Key) =:= ?KEY_BYTES -> {ok, Key};
check_key(Key) when is_binary(Key) -> {error, {bad_key, {expected_bytes, ?KEY_BYTES, byte_size(Key)}}};
check_key(_) -> {error, {bad_key, not_binary}}.

%% @doc 值 ⇒ 占位符
-spec placeholder(binary(), binary(), binary()) -> binary().
placeholder(Key, Kind, Value) ->
    <<Bits:40, _/bitstring>> = crypto:mac(hmac, sha256, Key, [Kind, 0, Value]),
    Suffix = << <<(binary:at(?ALPHABET, (Bits bsr (35 - I * 5)) band 31))>> || I <- lists:seq(0, 7) >>,
    <<"{{", Kind/binary, "_", Suffix/binary, "}}">>.

%% @doc 规范形占位符的正则（只认大写类型名 + 8 位小写后缀）
-spec canonical_pattern() -> binary().
canonical_pattern() -> <<"\\{\\{([A-Z][A-Z0-9_]*)_([a-z2-7]{8})\\}\\}">>.

%% @doc 正文里已有的规范形占位符所在的字节区间（[{Start, End}]）
%%
%% 脱敏时这些区间里面不再找东西：一段文字被遮过一次再进来（历史消息每轮都会
%% 再来），不能把占位符本身当成新的命中。
-spec ranges(binary()) -> [{non_neg_integer(), non_neg_integer()}].
ranges(Text) ->
    case binary:match(Text, <<"{{">>) of
        nomatch -> [];
        _ ->
            case re:run(Text, canonical_pattern(), [global, {capture, first, index}]) of
                {match, Ms} -> [{S, S + L} || [{S, L}] <- Ms];
                nomatch -> []
            end
    end.

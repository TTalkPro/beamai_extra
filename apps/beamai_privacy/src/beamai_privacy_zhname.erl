%%%-------------------------------------------------------------------
%%% @doc 中文人名启发式（思路照 magpie
%%% redact/zhname.go，只取高精度的两类）：
%%%
%%% ① 提示词后面的名字：`姓名 / 联系人 / 收件人 / 客户 / 患者 / 当事人 / 申请人 /
%%%    负责人' + `:'/`：' + 2–4 个汉字；
%%% ② 姓 + 1–2 字 + 称谓：`王建国先生'、`李女士'、`张老师'（姓要在姓氏表里）。
%%%
%%% ⛔ 无提示的裸名字（那是模型识别器的事）；误报宁少勿多。命中 kind = PERSON，
%%% finder = zhname。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_privacy_zhname).

-export([find/1, surname/1]).

-define(CUE_RE,
        "(?:姓名|联系人|收件人|收货人|客户|患者|病人|当事人|申请人|负责人|经办人)\\s*[:：]\\s*(\\p{Han}{2,4})").
-define(TITLE_RE, "(\\p{Han}{1,3})(?=先生|女士|小姐|老师|经理|医生|律师|主任|总监)").

%% @doc 正文 ⇒ 人名命中
-spec find(binary()) -> [beamai_privacy_mask:span()].
find(<<>>) -> [];
find(Text) ->
    Cue = [span(S, L) || [{S, L}] <- beamai_privacy_text:find_all(
                                        Text, beamai_privacy_text:rx(zh_cue, ?CUE_RE), [1])],
    Cue ++ title_hits(Text).

%% @doc 名字是不是以表里的姓开头（复姓先看）
-spec surname(binary()) -> boolean().
surname(Name) ->
    Surnames = surnames(),
    case string:slice(Name, 0, 2) of
        Two when is_map_key(Two, Surnames) -> true;
        _ -> maps:is_key(string:slice(Name, 0, 1), Surnames)
    end.

%%====================================================================
%% 内部
%%====================================================================

span(S, L) -> #{start => S, 'end' => S + L, kind => <<"PERSON">>, finder => zhname}.

%% 「王建国先生」⇒ 名字可能是 2–3 字；从姓开始的最长一段
title_hits(Text) ->
    lists:filtermap(
      fun([{S, L}]) ->
          V = binary:part(Text, S, L),
          case surname_offset(V, 0) of
              {Bytes, Chars} ->
                  case beamai_privacy_text:char_count(V) - Chars >= 1 of
                      true -> {true, span(S + Bytes, L - Bytes)};
                      false -> false
                  end;
              none ->
                  false
          end
      end,
      beamai_privacy_text:find_all(Text, beamai_privacy_text:rx(zh_title, ?TITLE_RE), [1])).

%% 第一个「从这里起以姓开头」的位置 ⇒ {字节偏移, 字符偏移}
surname_offset(<<>>, _) -> none;
surname_offset(V, Chars) ->
    case surname(V) of
        true -> {0, Chars};
        false ->
            <<C/utf8, Rest/binary>> = V,
            case surname_offset(Rest, Chars + 1) of
                none -> none;
                {B, N} -> {B + byte_size(<<C/utf8>>), N}
            end
    end.

%% 常见单姓 + 复姓（persistent_term 缓存的集合）
surnames() ->
    case persistent_term:get({?MODULE, surnames}, undefined) of
        undefined ->
            Compound = ["欧阳", "司马", "上官", "诸葛", "东方", "皇甫", "尉迟", "公孙", "慕容",
                        "长孙", "宇文", "司徒", "夏侯", "令狐", "端木"],
            Single = "王李张刘陈杨黄赵吴周徐孙马朱胡郭何高林罗郑梁谢宋唐许韩冯邓曹彭曾肖田董袁潘于蒋蔡余"
                     "杜叶程苏魏吕丁任沈姚卢姜崔钟谭陆汪范金石廖贾夏韦付方白邹孟熊秦邱江尹薛闫段雷侯龙史"
                     "陶黎贺顾毛郝龚邵万钱严覃武戴莫孔向汤常温康施文牛樊葛邢安齐易乔伍庞颜倪庄聂章鲁岳翟"
                     "殷詹申欧耿关兰焦俞左柳甘祝包宁尚符舒阮柯纪梅童凌毕单季裴霍涂成苗谷盛曲翁冉骆蓝路游"
                     "辛靳管柴蒙鲍华喻祁蒲房滕屈饶解牟艾尤阳时穆农司卓古吉缪简车项连芦麦褚娄窦戚岑景党宫"
                     "费卜冷晏席卫米柏宗瞿桂全佟应臧闵苟邬边卞姬师和仇栾隋商刁沙荣巫寇桑郎甄丛仲虞敖巩明"
                     "佘池查麻苑迟邝",
            Set = maps:from_keys([unicode:characters_to_binary(N) || N <- Compound]
                                 ++ [unicode:characters_to_binary([C]) || C <- Single], true),
            persistent_term:put({?MODULE, surnames}, Set),
            Set;
        Set ->
            Set
    end.

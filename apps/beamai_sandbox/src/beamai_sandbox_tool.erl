%%%-------------------------------------------------------------------
%%% @doc 接 beamai 工具的两件东西：
%%%
%%% 1. `shell_tool(Config)'：沙盒版的 `shell_execute'（与 beamai_tool_shell 同名同参，
%%%    可以直接替换）：命令经 `/bin/sh -c' 在编排器里跑——审批、沙盒、拒判后重跑
%%%    都由 beamai_sandbox_orchestrator 决定。
%%% 2. `guard_file_tools(Tools, Policy, Context)'：给 beamai_tool_file 那几件工具的
%%%    handler 包一层路径守卫（与子进程沙盒同一份策略）；`path' 参数先按上下文 cwd
%%%    解析成绝对路径再交给原 handler（两边对「相对于哪儿」的理解才一致）。
%%%    ⚠ glob / grep / list 只查起点目录；起点之下被 deny glob 遮住的文件它们仍能
%%%    读到——要严格就别把这几件给模型，改用沙盒里的 shell。
%%%
%%% Config（shell_tool）：
%%% ```
%%% #{policy := Policy, context := Context,
%%%   sandbox => beamai_sandbox:bwrap(),            %% undefined = 本机没有沙盒
%%%   approver => fun(Req) -> deny end,             %% 缺省一律拒（没有人在回路里）
%%%   approval_policy => beamai_sandbox_approval:never(),
%%%   approval_cache => ets:tid(),                  %% approve_for_session 记在这里
%%%   timeout_ms => pos_integer(),                  %% 缺省不限（同 beamai_tool_shell）
%%%   max_output => 1048576,
%%%   name => <<"shell_execute">>}
%%% '''
%%% 缺省审批策略是 never：不问人，沙盒兜底；沙盒拒了也不升级。要「拒了问一句再裸跑」
%%% 就给 `unless_trusted()' 或 `granular(true)' 并接上真正的审批者（例如经 beamai 的
%%% human 工具 / interrupt）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_sandbox_tool).

-export([shell_tool/1, guard_file_tools/3, file_tool_access/1]).

-define(DEFAULT_MAX_OUTPUT, 1048576).

%% @doc 沙盒版 shell_execute 的工具定义
-spec shell_tool(map()) -> map().
shell_tool(#{policy := Pol, context := Ctx} = Config) ->
    ok = case beamai_sandbox_policy:validate(Pol) of
             ok -> ok;
             {error, E} -> error(E)
         end,
    O = beamai_sandbox_orchestrator:new(
          maps:get(sandbox, Config, beamai_sandbox:bwrap()),
          maps:get(approver, Config, fun(_) -> deny end),
          #{approval_cache => maps:get(approval_cache, Config, undefined)}),
    #{name => maps:get(name, Config, <<"shell_execute">>),
      description => <<"Execute a shell command inside the sandbox (writes limited to the workspace, "
                       "network as configured). Returns exit code and combined output.">>,
      tag => <<"shell">>,
      timeout => infinity,
      parameters => #{
          <<"command">> => #{type => string, description => <<"Shell command to execute">>, required => true},
          <<"timeout">> => #{type => integer,
                             description => <<"Optional timeout in milliseconds. Omit to run without a time limit.">>},
          <<"working_dir">> => #{type => string, description => <<"Working directory (optional)">>}
      },
      metadata => #{dangerous => true, sandboxed => true},
      handler => fun(Args, _Context) -> execute(O, Pol, Ctx, Config, Args) end}.

execute(O, Pol, Ctx, Config, Args) ->
    Command = maps:get(<<"command">>, Args),
    Cwd = case maps:get(<<"working_dir">>, Args, undefined) of
              undefined -> maps:get(cwd, Ctx);
              Wd -> beamai_sandbox_paths:resolve(Wd, maps:get(cwd, Ctx))
          end,
    Timeout = case maps:get(<<"timeout">>, Args, undefined) of
                  T when is_integer(T), T > 0 -> T;
                  _ -> maps:get(timeout_ms, Config, infinity)
              end,
    ExecReq = #{argv => [<<"/bin/sh">>, <<"-c">>, Command], cwd => Cwd, timeout_ms => Timeout,
                max_output => maps:get(max_output, Config, ?DEFAULT_MAX_OUTPUT)},
    Request = #{policy => Pol, context => Ctx,
                approval_policy => maps:get(approval_policy, Config, beamai_sandbox_approval:never()),
                approval_key => {shell, Command}},
    try beamai_sandbox_orchestrator:run_exec(O, Request, ExecReq) of
        #{status := Status, output := #{exit_code := Code, output := Out} = R}
          when Status =:= completed; Status =:= denied; Status =:= escalated ->
            {ok, #{success => Code =:= 0, exit_code => Code, output => Out,
                   timed_out => maps:get(timed_out, R, false), sandboxed => Status =/= escalated,
                   sandbox_denied => Status =:= denied}};
        #{status := Status, reason := Reason} ->
            {error, {sandbox_rejected, Status, Reason}}
    catch
        error:{sandbox, Code, Detail} -> {error, {sandbox_error, Code, Detail}}
    end.

%% @doc beamai_tool_file 的工具名 ⇒ 它要的访问级别（不认识 ⇒ undefined，不包）
-spec file_tool_access(binary()) -> read | write | undefined.
file_tool_access(<<"file_read">>) -> read;
file_tool_access(<<"file_glob">>) -> read;
file_tool_access(<<"file_grep">>) -> read;
file_tool_access(<<"file_list">>) -> read;
file_tool_access(<<"file_write">>) -> write;
file_tool_access(<<"file_mkdir">>) -> write;
file_tool_access(_) -> undefined.

%% @doc 给文件工具包路径守卫（见模块头）
-spec guard_file_tools([map()], beamai_sandbox_policy:policy(), beamai_sandbox_policy:context()) -> [map()].
guard_file_tools(Tools, Pol, Ctx) ->
    Guard = beamai_sandbox_path_policy:new(Pol, Ctx),
    [case file_tool_access(maps:get(name, T, undefined)) of
         undefined -> T;
         Access -> T#{handler => guarded(maps:get(handler, T), Guard, Access, maps:get(cwd, Ctx))}
     end || T <- Tools].

guarded(Handler, Guard, Access, Cwd) ->
    fun(Args, Context) ->
        Path = maps:get(<<"path">>, Args, <<".">>),
        case beamai_sandbox_path_policy:check(Guard, Path, Access) of
            ok -> Handler(Args#{<<"path">> => beamai_sandbox_paths:resolve(Path, Cwd)}, Context);
            {deny, Code, Full} -> {error, {sandbox_path_denied, Code, Full}}
        end
    end.

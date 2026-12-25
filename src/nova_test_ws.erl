-module(nova_test_ws).
-moduledoc """
WebSocket client for integration testing Nova WebSocket endpoints.

Uses `gun` to connect, send frames, and receive responses.

```erlang
{ok, Conn} = nova_test_ws:connect("/ws", Config),
ok = nova_test_ws:send_json(#{<<"action">> => <<"ping">>}, Conn),
{ok, Data} = nova_test_ws:recv_json(Conn),
ok = nova_test_ws:close(Conn).
```

The upgrade request carries the cookies `Config` holds for `Path` (see
`nova_test:session/1`), so a WebSocket behind a session login works.
""".

-export([
    connect/2,
    connect/3,
    send_text/2,
    send_json/2,
    recv/1,
    recv/2,
    recv_json/1,
    recv_json/2,
    close/1
]).

-export_type([conn/0, ws_opts/0]).

-ifdef(TEST).
-export([
    maybe_log_ws/3
]).
-endif.

-doc "An open WebSocket connection returned by `connect/2,3`.".
-type conn() :: #{
    gun_pid := pid(),
    stream_ref := reference(),
    monitor_ref := reference(),
    config := [{atom(), term()}]
}.

-doc """
Options for `connect/3`: extra upgrade request `headers`, and `protocols`,
the subprotocols offered in `sec-websocket-protocol`. The server may pick
one of them or none.
""".
-type ws_opts() :: #{
    headers => [{binary(), binary()}],
    protocols => [binary()]
}.

-doc "Equivalent to `connect(Path, #{}, Config)`.".
-spec connect(Path :: string(), Config :: [{atom(), term()}]) ->
    {ok, conn()} | {error, term()}.
connect(Path, Config) ->
    connect(Path, #{}, Config).

-doc """
Open a WebSocket to `Path` on the application started by `nova_test:start/1,2`.
`Path` must start with `/`, as for `nova_test:request/4`; anything else raises
`{nova_test_invalid_path, #{path, reason}}`.
""".
-spec connect(Path :: string(), Opts :: ws_opts(), Config :: [{atom(), term()}]) ->
    {ok, conn()} | {error, term()}.
connect(Path, Opts, Config) ->
    ok = nova_test:check_path(Path),
    {ok, _} = application:ensure_all_started(gun),
    Port = nova_test:port(Config),
    {ok, GunPid} = gun:open("localhost", Port, #{protocols => [http]}),
    case gun:await_up(GunPid, 5000) of
        {ok, _Protocol} ->
            Headers = nova_test:with_cookie_header(maps:get(headers, Opts, []), Path, Config),
            StreamRef = gun:ws_upgrade(GunPid, Path, Headers, upgrade_opts(Opts)),
            MonRef = monitor(process, GunPid),
            receive
                {gun_upgrade, GunPid, StreamRef, [<<"websocket">>], _RespHeaders} ->
                    maybe_log_ws("CONNECT", Path, Config),
                    {ok, #{
                        gun_pid => GunPid,
                        stream_ref => StreamRef,
                        monitor_ref => MonRef,
                        config => Config
                    }};
                {gun_response, GunPid, _, _, Status, _} ->
                    demonitor(MonRef, [flush]),
                    gun:close(GunPid),
                    {error, {upgrade_failed, Status}};
                {gun_error, GunPid, StreamRef, Reason} ->
                    demonitor(MonRef, [flush]),
                    gun:close(GunPid),
                    {error, Reason};
                {'DOWN', MonRef, process, GunPid, Reason} ->
                    {error, {gun_down, Reason}}
            after 5000 ->
                demonitor(MonRef, [flush]),
                gun:close(GunPid),
                {error, timeout}
            end;
        {error, Reason} ->
            gun:close(GunPid),
            {error, Reason}
    end.

-doc "Send `Text` as a text frame. Returns `ok` without waiting for the server.".
-spec send_text(Text :: binary(), Conn :: conn()) -> ok.
send_text(Text, #{gun_pid := Pid, stream_ref := Ref, config := Config}) ->
    maybe_log_ws("SEND", Text, Config),
    gun:ws_send(Pid, Ref, {text, Text}).

-doc "Encode `Json` and send it as a text frame.".
-spec send_json(Json :: term(), Conn :: conn()) -> ok.
send_json(Json, Conn) ->
    send_text(nova_test_json:encode(Json), Conn).

-doc "Equivalent to `recv(Conn, 5000)`.".
-spec recv(Conn :: conn()) -> {ok, binary()} | {error, timeout | term()}.
recv(Conn) ->
    recv(Conn, 5000).

-doc """
Wait up to `Timeout` milliseconds for the next text or binary frame and
return `{ok, Data}`. Returns `{error, closed}` or `{error, {closed, Code}}`
when the server closes the socket, `{error, {gun_down, Reason}}` when the
connection process exits, and `{error, timeout}` otherwise.
""".
-spec recv(Conn :: conn(), Timeout :: non_neg_integer()) ->
    {ok, binary()} | {error, timeout | term()}.
recv(#{gun_pid := Pid, stream_ref := Ref, monitor_ref := MonRef, config := Config}, Timeout) ->
    receive
        {gun_ws, Pid, Ref, {text, Data}} ->
            maybe_log_ws("RECV", Data, Config),
            {ok, Data};
        {gun_ws, Pid, Ref, {binary, Data}} ->
            maybe_log_ws("RECV (binary)", Data, Config),
            {ok, Data};
        {gun_ws, Pid, Ref, close} ->
            {error, closed};
        {gun_ws, Pid, Ref, {close, Code, _}} ->
            {error, {closed, Code}};
        {'DOWN', MonRef, process, Pid, Reason} ->
            {error, {gun_down, Reason}}
    after Timeout ->
        {error, timeout}
    end.

-doc "Equivalent to `recv_json(Conn, 5000)`.".
-spec recv_json(Conn :: conn()) -> {ok, dynamic()} | {error, term()}.
recv_json(Conn) ->
    recv_json(Conn, 5000).

-doc """
Like `recv/2`, but decodes the frame as JSON. Raises
`{json_decode_failed, Reason}` when the frame is not valid JSON.
""".
-spec recv_json(Conn :: conn(), Timeout :: non_neg_integer()) -> {ok, dynamic()} | {error, term()}.
recv_json(Conn, Timeout) ->
    case recv(Conn, Timeout) of
        {ok, Data} ->
            {ok, nova_test_json:decode(Data)};
        {error, Reason} ->
            {error, Reason}
    end.

-doc "Close the connection and its `gun` process. Always returns `ok`.".
-spec close(Conn :: conn()) -> ok.
close(#{gun_pid := Pid, monitor_ref := MonRef, config := Config}) ->
    maybe_log_ws("CLOSE", "", Config),
    demonitor(MonRef, [flush]),
    gun:close(Pid),
    ok.

%% Internal

upgrade_opts(#{protocols := [_ | _] = Protocols}) ->
    #{protocols => [{P, gun_ws_h} || P <- Protocols]};
upgrade_opts(_Opts) ->
    #{}.

maybe_log_ws(Action, Detail, Config) ->
    case proplists:get_value(nova_test_logging, Config, false) of
        true ->
            ct:pal("~n=== nova_test_ws ~s ===~n~ts~n", [Action, Detail]);
        false ->
            ok
    end.

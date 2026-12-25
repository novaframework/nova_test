-module(nova_test_ws_tests).
-include_lib("eunit/include/eunit.hrl").

maybe_log_ws_disabled_test() ->
    Config = [{nova_test_logging, false}],
    ?assertEqual(ok, nova_test_ws:maybe_log_ws("TEST", "detail", Config)).

maybe_log_ws_default_test() ->
    ?assertEqual(ok, nova_test_ws:maybe_log_ws("TEST", "detail", [])).

connect_invalid_path_test_() ->
    Config = [{nova_test_port, 1}],
    [
        ?_assertError(
            {nova_test_invalid_path, #{path := "@127.0.0.1:1/x"}},
            nova_test_ws:connect("@127.0.0.1:1/x", Config)
        ),
        ?_assertError({nova_test_invalid_path, #{path := "x"}}, nova_test_ws:connect("x", Config))
    ].

protocols_test_() ->
    {setup, fun listen/0, fun unlisten/1, fun(Config) ->
        [
            ?_assertEqual({ok, ~"v2.chat"}, negotiated(#{protocols => [~"v2.chat"]}, Config)),
            ?_assertEqual({ok, ~"none"}, negotiated(#{}, Config))
        ]
    end}.

listen() ->
    {ok, _} = application:ensure_all_started([cowboy, gun]),
    Dispatch = cowboy_router:compile([{'_', [{"/ws", test_subprotocol_handler, []}]}]),
    {ok, _} = cowboy:start_clear(?MODULE, [{port, 0}], #{env => #{dispatch => Dispatch}}),
    [{nova_test_port, ranch:get_port(?MODULE)}].

unlisten(_Config) ->
    cowboy:stop_listener(?MODULE).

negotiated(Opts, Config) ->
    {ok, Conn} = nova_test_ws:connect("/ws", Opts, Config),
    ok = nova_test_ws:send_text(~"?", Conn),
    Reply = nova_test_ws:recv(Conn),
    ok = nova_test_ws:close(Conn),
    Reply.

-module(test_subprotocol_handler).
-behaviour(cowboy_websocket).

-export([init/2, websocket_handle/2, websocket_info/2]).

init(Req, _Opts) ->
    case cowboy_req:parse_header(~"sec-websocket-protocol", Req) of
        [Protocol | _] when is_binary(Protocol) ->
            {cowboy_websocket, cowboy_req:set_resp_header(~"sec-websocket-protocol", Protocol, Req),
                Protocol};
        _ ->
            {cowboy_websocket, Req, ~"none"}
    end.

websocket_handle({text, _}, Protocol) ->
    {[{text, Protocol}], Protocol};
websocket_handle(_Frame, Protocol) ->
    {[], Protocol}.

websocket_info(_Info, Protocol) ->
    {[], Protocol}.

# minirest

A mini RESTful API framework built on cowboy and swagger

# UseAge
## Create erlang application

```shell
rebar3 new app my_server
```

## Add dep
open `rebar.config` and add minirest in deps

```erlang
{deps, [{minirest, {git, "https://github.com/emqx/minirest", {tag, "1.1.2"}}}]}.
```

After add dep, rebar.config file should be like
```erlang
{erl_opts, [debug_info]}.

{deps, [{minirest, {git, "https://github.com/emqx/minirest", {tag, "1.1.2"}}}]}.

{shell, [
    {apps, [my_server]}
]}.
```

## Write an API provider module, example.erl

```erlang
-module(example).

-behavior(minirest_api).

%% API
-export([api_spec/0]).

-export([hello/2]).

api_spec() ->
  {
    [hello_api()],
    []
  }.

hello_api() ->
    MetaData = #{
        get => #{
            description => "hello world",
            responses => #{
            <<"200">> => #{
                content => #{
                    'application/json' => #{
                        schema => #{
                            type => object,
                            properties => #{
                                msg => #{
                                    type => string}}}},
                  'text/plain' => #{
                        schema => #{
                            type => string}}}}}}},
  {"/hello", MetaData, hello}.

hello(get, #{bindings := Bindins,
             body := Body,
             query_string := QueryString,
             headers := Headers}) ->
    Content = maps:get(<<"accept">>, Headers),
    Body =
        case Content of
            <<"text/plain">> ->
                <<"hello, minirest">>;
             <<"application/json">> ->
                #{msg => <<"hello minirest">>}
        end,
    {200, #{<<"content-type">> => Content},  Body}.


% Supports callback functions for 2/3 parameters
% The first parameter is Method
% The second argument is the parsed parameters, including (bindings, query_string, headers, body)
% The third argument is the request of cowboy
-export([hello/3]).
hello(Method, #{bindings := Bindins,
                body := Body,
                query_string := QueryString,
                headers := Headers}, Request) ->
    Content = maps:get(<<"accept">>, Headers),
    Body =
        case Content of
            <<"text/plain">> ->
                <<"hello, minirest">>;
             <<"application/json">> ->
                #{msg => <<"hello minirest">>}
        end,
    {200, #{<<"content-type">> => Content},  Body}.

```

## Set a response cookie

Return the formatted cookie under the lower case `set-cookie` key of the
response headers. Use `cow_cookie:setcookie/3` to build it. Pass a list of
binaries to send several cookies, which minirest sends as one `set-cookie`
header each.

```erlang
login(post, _Params) ->
    Cookie = iolist_to_binary(
        cow_cookie:setcookie(<<"session">>, Token, #{
            path => <<"/api">>, http_only => true, secure => true, max_age => 3600
        })
    ),
    {200, #{<<"set-cookie">> => Cookie}, #{}}.
```

## Add log meta

Call `minirest_handler:update_log_meta/1` from a handler or an
`authorization` callback to add meta for the `log` hook. The call does
nothing in a process that does not handle a minirest request, for example
when a test calls the callback directly.

## Start your HTTP server

```erlang
    ServerName = example_server,
    App = my_server, %% or your app name
    {ok, _} = application:ensure_all_started(minirest),
    Options = #{
        port => 8088,
        apps => [App]
    },
    minirest:start(ServerName, Options).
```

## Now, Visit `http://localhost:8088/api-docs` and see what happened

## Run the listener yourself

To run the listener with your own options, or on another acceptor library,
get the cowboy protocol options from `minirest:cowboy_options/2` and start the
listener yourself. Keep the minirest options: `minirest:update_dispatch/2`
needs them to install the REST routes, now and each time the modules change.
Stop the listener yourself too: `minirest:stop/1` calls
`cowboy:stop_listener/1`, which stops only a ranch listener.

The routes of `ServerName` live as long as the node, not as long as the
listener. `minirest:cowboy_options/2` keeps the routes that a listener of the
same name installed before. Call `minirest:update_dispatch/2` before you start
the listener, so that the first request gets the current routes.

```erlang
    CowboyOpts = minirest:cowboy_options(ServerName, Options),
    ok = minirest:update_dispatch(ServerName, Options),
    {ok, _} = cowboy:start_clear(ServerName, #{socket_opts => [{port, 8088}]}, CowboyOpts).
```

## Example

See detail by example/my_server

## TODO

- Request filter

    query & headers

- Parameters check

- Test suite

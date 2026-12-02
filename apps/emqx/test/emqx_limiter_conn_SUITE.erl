%%--------------------------------------------------------------------
%% Copyright (c) 2026 EMQ Technologies Co., Ltd. All Rights Reserved.
%%--------------------------------------------------------------------

-module(emqx_limiter_conn_SUITE).

-compile(export_all).
-compile(nowarn_export_all).

-include_lib("eunit/include/eunit.hrl").
-include_lib("common_test/include/ct.hrl").

-define(ZONE, conn_test_zone).
-define(LISTENER, 'tcp:conn_test').
-define(NS, <<"conn_test_ns">>).
-define(CI, #{zone => ?ZONE, listener => ?LISTENER}).
-define(MT_CI, #{zone => ?ZONE, listener => ?LISTENER, client_attrs => #{<<"tns">> => ?NS}}).

-define(UNLIMITED, #{capacity => infinity}).

%%--------------------------------------------------------------------
%% Setups
%%--------------------------------------------------------------------

all() ->
    emqx_common_test_helpers:all(?MODULE).

init_per_suite(Config) ->
    %% No listener is needed; not binding ports lets the suite run
    %% beside a running broker.
    ListenerConf =
        "listeners.tcp.default.enable = false\n"
        "listeners.ssl.default.enable = false\n"
        "listeners.ws.default.enable = false\n"
        "listeners.wss.default.enable = false",
    Apps = emqx_cth_suite:start(
        [{emqx, ListenerConf}],
        #{work_dir => emqx_cth_suite:work_dir(Config)}
    ),
    [{apps, Apps} | Config].

end_per_suite(Config) ->
    emqx_cth_suite:stop(?config(apps, Config)).

init_per_testcase(_TestCase, Config) ->
    Config.

end_per_testcase(_TestCase, Config) ->
    lists:foreach(
        fun(Group) -> catch emqx_limiter:delete_group(Group) end,
        [{zone, ?ZONE}, {channel, ?LISTENER}, {mt_tenant, ?NS}, {mt_client, ?NS}]
    ),
    Config.

%%--------------------------------------------------------------------
%% Tests
%%--------------------------------------------------------------------

-doc "A per-client bucket refills to its capacity after one interval.".
t_client_refill(_) ->
    groups(#{}, #{messages => #{capacity => 2, interval => 100, burst_capacity => 0}}),
    Q1 = consume_ok(emqx_limiter_conn:new(), [{messages, 1}], 2),
    ?assertEqual(
        {false, Q1, {failed_to_consume_from_limiter, {{channel, ?LISTENER}, messages}}},
        try_consume(Q1, [{messages, 1}])
    ),
    ct:sleep(110),
    Q2 = consume_ok(Q1, [{messages, 1}], 2),
    ?assertMatch({false, _, _}, try_consume(Q2, [{messages, 1}])).

-doc "Two connections have their own per-client buckets.".
t_client_independent(_) ->
    groups(#{}, #{messages => #{capacity => 2, interval => 1000, burst_capacity => 0}}),
    A = consume_ok(emqx_limiter_conn:new(), [{messages, 1}], 2),
    B = consume_ok(emqx_limiter_conn:new(), [{messages, 1}], 2),
    ?assertMatch({false, _, _}, try_consume(A, [{messages, 1}])),
    ?assertMatch({false, _, _}, try_consume(B, [{messages, 1}])).

-doc "Burst tokens are granted once per burst interval, after the regular ones run out.".
t_client_burst(_) ->
    groups(#{}, #{
        messages => #{capacity => 2, interval => 100, burst_capacity => 8, burst_interval => 1000}
    }),
    Q1 = consume_ok(emqx_limiter_conn:new(), [{messages, 1}], 10),
    ?assertMatch({false, _, _}, try_consume(Q1, [{messages, 1}])),
    ct:sleep(110),
    %% Only regularly refilled tokens are available
    Q2 = consume_ok(Q1, [{messages, 1}], 2),
    ?assertMatch({false, _, _}, try_consume(Q2, [{messages, 1}])),
    ct:sleep(900),
    %% Burst tokens are available again
    _ = consume_ok(Q2, [{messages, 1}], 10).

-doc "A large burst with a long burst interval is granted once.".
t_client_burst_wide_interval(_) ->
    groups(#{}, #{
        messages => #{
            capacity => 10, interval => 200, burst_capacity => 1000, burst_interval => 3600_000
        }
    }),
    Q1 = consume_ok(emqx_limiter_conn:new(), [{messages, 1}], 1010),
    ?assertMatch({false, _, _}, try_consume(Q1, [{messages, 1}])),
    ct:sleep(1000),
    Q2 = consume_ok(Q1, [{messages, 1}], 10),
    ?assertMatch({false, _, _}, try_consume(Q2, [{messages, 1}])).

-doc "New options apply to an existing bucket at its next refill.".
t_client_change_options(_) ->
    groups(#{}, #{messages => #{capacity => 1, interval => 100, burst_capacity => 0}}),
    Q1 = consume_ok(emqx_limiter_conn:new(), [{messages, 1}], 1),
    ?assertMatch({false, _, _}, try_consume(Q1, [{messages, 1}])),
    ok = emqx_limiter:update_group(
        {channel, ?LISTENER},
        client_options(#{
            messages => #{capacity => 2, interval => 200, burst_capacity => 0}
        })
    ),
    ct:sleep(210),
    Q2 = consume_ok(Q1, [{messages, 1}], 2),
    ?assertMatch({false, _, _}, try_consume(Q2, [{messages, 1}])).

-doc """
A refused need puts back the tokens already taken for the other needs of the
same call, from both the shared and the per-client buckets.
""".
t_put_back(_) ->
    groups(
        #{messages => #{capacity => 2, interval => 1000, burst_capacity => 0}},
        #{
            messages => #{capacity => 2, interval => 1000, burst_capacity => 0},
            bytes => #{capacity => 10, interval => 1000, burst_capacity => 0}
        }
    ),
    Q0 = emqx_limiter_conn:new(),
    {false, Q1, {failed_to_consume_from_limiter, {{channel, ?LISTENER}, bytes}}} =
        try_consume(Q0, [{messages, 1}, {bytes, 11}]),
    %% Both message tokens are still there, in the zone and in the client bucket.
    Q2 = consume_ok(Q1, [{messages, 1}, {bytes, 1}], 2),
    ?assertMatch(
        {false, _, {failed_to_consume_from_limiter, {{zone, ?ZONE}, messages}}},
        try_consume(Q2, [{messages, 1}])
    ).

-doc "Without a finite per-client limit, no bucket array is created.".
t_no_client_limit_no_buckets(_) ->
    groups(#{messages => #{capacity => 100, interval => 1000, burst_capacity => 0}}, #{}),
    Q = consume_ok(emqx_limiter_conn:new(), [{messages, 1}, {bytes, 10}, {subscribes, 1}], 3),
    ?assertEqual(active, Q),
    groups_update(#{}, #{subscribes => #{capacity => 100, interval => 1000, burst_capacity => 0}}),
    Q1 = consume_ok(Q, [{subscribes, 1}], 1),
    ?assert(is_reference(Q1)).

-doc "A vanished zone or listener group allows the consume (fail open).".
t_fail_open(_) ->
    groups(#{}, #{messages => #{capacity => 1, interval => 1000, burst_capacity => 0}}),
    Q = consume_ok(emqx_limiter_conn:new(), [{messages, 1}], 1),
    ok = emqx_limiter:delete_group({channel, ?LISTENER}),
    ok = emqx_limiter:delete_group({zone, ?ZONE}),
    _ = consume_ok(Q, [{messages, 1}], 3).

-doc """
A multi-tenant client limiter replaces the listener's per-client limiter, and
the tenant limiter applies after the zone one.
""".
t_mt_groups(_) ->
    groups(#{}, #{messages => #{capacity => 1, interval => 1000, burst_capacity => 0}}),
    ok = emqx_limiter:create_group(shared, {mt_tenant, ?NS}, [
        {messages, #{capacity => 3, interval => 1000, burst_capacity => 0}},
        {bytes, ?UNLIMITED}
    ]),
    ok = emqx_limiter:create_group(
        exclusive,
        {mt_client, ?NS},
        client_options(#{
            messages => #{capacity => 5, interval => 1000, burst_capacity => 0}
        })
    ),
    %% Client limit only: 5 per client.
    C1 = consume_ok(emqx_limiter_conn:new_mt(false, true), ?MT_CI, [{messages, 1}], 5),
    ?assertMatch(
        {false, _, {failed_to_consume_from_limiter, {{mt_client, ?NS}, messages}}},
        emqx_limiter_conn:try_consume(C1, ?MT_CI, [{messages, 1}])
    ),
    %% Tenant limit only: the listener's per-client limit of 1 applies.
    T1 = consume_ok(emqx_limiter_conn:new_mt(true, false), ?MT_CI, [{messages, 1}], 1),
    ?assertMatch(
        {false, _, {failed_to_consume_from_limiter, {{channel, ?LISTENER}, messages}}},
        emqx_limiter_conn:try_consume(T1, ?MT_CI, [{messages, 1}])
    ),
    %% Both: the tenant has 2 tokens left (3 - 1).
    B1 = consume_ok(emqx_limiter_conn:new_mt(true, true), ?MT_CI, [{messages, 1}], 2),
    ?assertMatch(
        {false, _, {failed_to_consume_from_limiter, {{mt_tenant, ?NS}, messages}}},
        emqx_limiter_conn:try_consume(B1, ?MT_CI, [{messages, 1}])
    ).

-doc "A namespace group that the client connected with and that is gone denies the consume.".
t_mt_fail_closed(_) ->
    groups(#{}, #{}),
    ok = emqx_limiter:create_group(shared, {mt_tenant, ?NS}, [
        {messages, ?UNLIMITED}, {bytes, ?UNLIMITED}
    ]),
    ok = emqx_limiter:create_group(exclusive, {mt_client, ?NS}, client_options(#{})),
    Q = consume_ok(emqx_limiter_conn:new_mt(true, true), ?MT_CI, [{messages, 1}], 1),
    ok = emqx_limiter:delete_group({mt_client, ?NS}),
    ?assertMatch(
        {false, _, {limiter_not_found, {{mt_client, ?NS}, messages}}},
        emqx_limiter_conn:try_consume(Q, ?MT_CI, [{messages, 1}])
    ),
    ok = emqx_limiter:delete_group({mt_tenant, ?NS}),
    ?assertMatch(
        {false, _, {limiter_not_found, {{mt_tenant, ?NS}, messages}}},
        emqx_limiter_conn:try_consume(Q, ?MT_CI, [{messages, 1}])
    ),
    %% A client that connected without these groups is not affected.
    _ = consume_ok(emqx_limiter_conn:new_mt(false, false), ?MT_CI, [{messages, 1}], 1).

-doc "Session (delivery) limits use their own bucket array.".
t_delivery(_) ->
    groups(#{}, #{
        delivery_messages => #{capacity => 2, interval => 1000, burst_capacity => 0},
        messages => #{capacity => 1, interval => 1000, burst_capacity => 0}
    }),
    S = consume_ok(emqx_limiter_conn:new(), [{delivery_messages, 1}, {delivery_bytes, 100}], 2),
    ?assertMatch(
        {false, _, {failed_to_consume_from_limiter, {{channel, ?LISTENER}, delivery_messages}}},
        try_consume(S, [{delivery_messages, 1}])
    ),
    ?assertEqual(8, maps:get(size, atomics:info(S))).

%%--------------------------------------------------------------------
%% Helpers
%%--------------------------------------------------------------------

groups(Zone, Client) ->
    ok = emqx_limiter:create_group(shared, {zone, ?ZONE}, zone_options(Zone)),
    ok = emqx_limiter:create_group(exclusive, {channel, ?LISTENER}, client_options(Client)).

groups_update(Zone, Client) ->
    ok = emqx_limiter:update_group({zone, ?ZONE}, zone_options(Zone)),
    ok = emqx_limiter:update_group({channel, ?LISTENER}, client_options(Client)).

zone_options(Opts) ->
    [{Name, maps:get(Name, Opts, ?UNLIMITED)} || Name <- [max_conn, messages, bytes]].

client_options(Opts) ->
    [
        {Name, maps:get(Name, Opts, ?UNLIMITED)}
     || Name <- [messages, bytes, subscribes, delivery_messages, delivery_bytes]
    ].

try_consume(Q, Needs) ->
    emqx_limiter_conn:try_consume(Q, ?CI, Needs).

consume_ok(Q, Needs, N) ->
    consume_ok(Q, ?CI, Needs, N).

consume_ok(Q, _CI, _Needs, 0) ->
    Q;
consume_ok(Q0, CI, Needs, N) ->
    {true, Q} = emqx_limiter_conn:try_consume(Q0, CI, Needs),
    consume_ok(Q, CI, Needs, N - 1).

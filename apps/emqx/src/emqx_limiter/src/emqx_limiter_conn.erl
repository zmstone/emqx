%%--------------------------------------------------------------------
%% Copyright (c) 2026 EMQ Technologies Co., Ltd. All Rights Reserved.
%%--------------------------------------------------------------------

-module(emqx_limiter_conn).

-moduledoc """
The rate limits of one MQTT connection: publish (`messages`, `bytes`),
subscribe (`subscribes`) and delivery (`delivery_messages`, `delivery_bytes`).

The limiter names and the groups that apply to each name are fixed. For a
name, a consume checks, in this order:

1. the shared zone limiter `{zone, Zone}` (`messages` and `bytes` only);
2. for a multi-tenant client with a tenant limiter, the shared tenant
   limiter `{mt_tenant, Ns}` (`messages` and `bytes` only);
3. the per-client (exclusive) limiter: `{mt_client, Ns}` for a multi-tenant
   client with a client limiter, otherwise `{channel, ListenerId}`.

The zone, the listener and the namespace come from the client info, so the
connection stores no limiter id. The options come from
`emqx_limiter_registry` and the shared buckets from
`emqx_limiter_bucket_registry`, both in `persistent_term`.

The per-client buckets are in an `atomics` array that the connection
process owns, 4 slots for each name of the level (`channel` or `session`).
The array is created on the first consume from a finite per-client limit.
So the term that the connection keeps is one of:

- `active`: a finite limit applies, no per-client bucket has been used yet;
- the `atomics` reference;
- `{mt, Flags, Ref | undefined}` for a multi-tenant client, where `Flags`
  records whether the tenant and the client limiters of the namespace
  existed when the client connected. A limiter recorded in `Flags` that is
  gone later denies the consume (the namespace is being deleted).

A per-client bucket refills to its capacity when at least one interval has
passed since the last refill, as `emqx_limiter_exclusive` does.
""".

-include("logger.hrl").
-include("emqx.hrl").
-include_lib("snabbkaffe/include/snabbkaffe.hrl").

-export([
    new/0,
    new_mt/2,
    try_consume/3
]).

-export_type([t/0, need/0]).

-type name() :: messages | bytes | subscribes | delivery_messages | delivery_bytes.
-type need() :: {name(), non_neg_integer()}.
-type flags() :: 0..3.
-type t() ::
    active
    | atomics:atomics_ref()
    | {mt, flags(), atomics:atomics_ref() | undefined}.

-define(F_TENANT, 1).
-define(F_CLIENT, 2).

%% Slots of a per-client bucket, from the bucket base.
-define(TOKENS, 1).
-define(BURST_TOKENS, 2).
-define(LAST_TIME, 3).
-define(LAST_BURST_TIME, 4).
-define(SLOTS, 4).
%% An initial refill time that lets the first consume refill the bucket.
-define(FAR_PAST_MS, (1 bsl 50)).

%% Bits of the consumed mask of one need.
-define(C_ZONE, 1).
-define(C_TENANT, 2).
-define(C_CLIENT, 4).

-define(IS_SHARED_NAME(NAME), ((NAME) =:= messages orelse (NAME) =:= bytes)).

%%--------------------------------------------------------------------
%% API
%%--------------------------------------------------------------------

-doc "The limits of a client that is not multi-tenant.".
-spec new() -> t().
new() ->
    active.

-doc """
The limits of a multi-tenant client. `Tenant` and `Client` say whether the
namespace has a tenant and a client limiter.
""".
-spec new_mt(boolean(), boolean()) -> t().
new_mt(Tenant, Client) ->
    {mt, flag(Tenant, ?F_TENANT) bor flag(Client, ?F_CLIENT), undefined}.

-doc """
Consume all `Needs`, or none: when one is refused, the tokens already taken
for the others are put back.
""".
-spec try_consume(t(), emqx_types:clientinfo(), [need()]) ->
    {true, t()} | {false, t(), emqx_limiter_client:reason()}.
try_consume(Container, ClientInfo, Needs) when is_map(Container) ->
    %% A limiter container of an older release, kept by a connection over a
    %% code change: start over with fresh buckets.
    try_consume(active, ClientInfo, Needs);
try_consume(Q, ClientInfo, Needs) ->
    consume(Needs, Q, ClientInfo, []).

%%--------------------------------------------------------------------
%% Internal functions
%%--------------------------------------------------------------------

flag(true, F) -> F;
flag(false, _) -> 0.

flags({mt, Flags, _}) -> Flags;
flags(_) -> 0.

consume([], Q, _ClientInfo, _Done) ->
    {true, Q};
consume([{Name, Amount} = Need | Rest], Q0, ClientInfo, Done) ->
    case consume_need(Q0, ClientInfo, Name, Amount) of
        {true, Q, Mask} ->
            consume(Rest, Q, ClientInfo, [{Need, Mask} | Done]);
        {false, Q, Reason} ->
            ok = put_back(Done, Q, ClientInfo),
            {false, Q, Reason}
    end.

consume_need(Q0, ClientInfo, Name, Amount) ->
    Flags = flags(Q0),
    maybe
        {true, M1} ?= zone(ClientInfo, Name, Amount, 0),
        {true, M2} ?= tenant(Flags, ClientInfo, Name, Amount, M1),
        {true, Q, M3} ?= client(Q0, Flags, ClientInfo, Name, Amount, M2),
        {true, Q, M3}
    else
        {false, Reason, Mask} ->
            ok = put_back_need(Mask, Q0, ClientInfo, Name, Amount),
            {false, Q0, Reason}
    end.

zone(ClientInfo, Name, Amount, Mask) when ?IS_SHARED_NAME(Name) ->
    shared(zone_id(ClientInfo, Name), open, Amount, Mask, ?C_ZONE);
zone(_ClientInfo, _Name, _Amount, Mask) ->
    {true, Mask}.

tenant(Flags, ClientInfo, Name, Amount, Mask) when
    ?IS_SHARED_NAME(Name), Flags band ?F_TENANT =/= 0
->
    shared(tenant_id(ClientInfo, Name), close, Amount, Mask, ?C_TENANT);
tenant(_Flags, _ClientInfo, _Name, _Amount, Mask) ->
    {true, Mask}.

client(Q0, Flags, ClientInfo, Name, Amount, Mask) ->
    {Id, NotFound} = client_id(Flags, ClientInfo, Name),
    try emqx_limiter_registry:get_limiter_options(Id) of
        #{capacity := infinity} ->
            {true, Q0, Mask};
        Options ->
            {Q, Ref} = ensure_buckets(Q0, Name),
            Success = bucket_consume(Ref, base(Name), Options, Amount),
            ?tp(limiter_exclusive_try_consume, #{
                limiter_id => Id, amount => Amount, success => Success
            }),
            case Success of
                true -> {true, Q, Mask bor ?C_CLIENT};
                false -> {false, {failed_to_consume_from_limiter, Id}, Mask}
            end
    catch
        error:Reason ->
            case failure(NotFound, Reason) of
                true -> {true, Q0, Mask};
                false -> {false, Reason, Mask}
            end
    end.

shared(Id, NotFound, Amount, Mask, Bit) ->
    try emqx_limiter_shared:try_consume(Id, Amount) of
        true -> {true, Mask bor Bit};
        {false, _, Reason} -> {false, Reason, Mask}
    catch
        error:Reason ->
            case failure(NotFound, Reason) of
                true -> {true, Mask};
                false -> {false, Reason, Mask}
            end
    end.

%% A limiter that is gone allows the consume (fail open), unless the client
%% connected while it existed and it is a namespace limiter (fail closed).
failure(close, {limiter_not_found, _}) ->
    false;
failure(_NotFound, Reason) ->
    ?SLOG_THROTTLE(
        error,
        #{msg => failed_to_consume_from_limiter, reason => Reason},
        #{tag => "QUOTA"}
    ),
    true.

put_back([], _Q, _ClientInfo) ->
    ok;
put_back([{{Name, Amount}, Mask} | Rest], Q, ClientInfo) ->
    ok = put_back_need(Mask, Q, ClientInfo, Name, Amount),
    put_back(Rest, Q, ClientInfo).

put_back_need(Mask, Q, ClientInfo, Name, Amount) ->
    Mask band ?C_ZONE =/= 0 andalso
        shared_put_back(zone_id(ClientInfo, Name), Amount),
    Mask band ?C_TENANT =/= 0 andalso
        shared_put_back(tenant_id(ClientInfo, Name), Amount),
    Mask band ?C_CLIENT =/= 0 andalso
        atomics:add(buckets(Q), base(Name) + ?TOKENS, Amount),
    ok.

shared_put_back(Id, Amount) ->
    try
        _ = emqx_limiter_shared:put_back(Id, Amount)
    catch
        error:_ -> ok
    end.

zone_id(#{zone := Zone}, Name) ->
    {{zone, Zone}, Name}.

tenant_id(ClientInfo, Name) ->
    {{mt_tenant, tns(ClientInfo)}, Name}.

client_id(Flags, ClientInfo, Name) when Flags band ?F_CLIENT =/= 0 ->
    {{{mt_client, tns(ClientInfo)}, Name}, close};
client_id(_Flags, #{listener := ListenerId}, Name) ->
    {{{channel, ListenerId}, Name}, open}.

tns(#{client_attrs := #{?CLIENT_ATTR_NAME_TNS := Ns}}) ->
    Ns.

%%--------------------------------------------------------------------
%% Per-client buckets

%% Bucket index of each name. The channel names and the session names are
%% in different arrays, so their indexes overlap.
base(messages) -> 0 * ?SLOTS;
base(bytes) -> 1 * ?SLOTS;
base(subscribes) -> 2 * ?SLOTS;
base(delivery_messages) -> 0 * ?SLOTS;
base(delivery_bytes) -> 1 * ?SLOTS.

array_size(delivery_messages) -> 2 * ?SLOTS;
array_size(delivery_bytes) -> 2 * ?SLOTS;
array_size(_ChannelName) -> 3 * ?SLOTS.

buckets({mt, _, Ref}) -> Ref;
buckets(Ref) -> Ref.

ensure_buckets(active, Name) ->
    Ref = new_buckets(Name),
    {Ref, Ref};
ensure_buckets({mt, Flags, undefined}, Name) ->
    Ref = new_buckets(Name),
    {{mt, Flags, Ref}, Ref};
ensure_buckets({mt, _, Ref} = Q, _Name) ->
    {Q, Ref};
ensure_buckets(Ref, _Name) ->
    {Ref, Ref}.

new_buckets(Name) ->
    Size = array_size(Name),
    Ref = atomics:new(Size, [{signed, true}]),
    Past = now_ms() - ?FAR_PAST_MS,
    lists:foreach(
        fun(Base) ->
            ok = atomics:put(Ref, Base + ?LAST_TIME, Past),
            ok = atomics:put(Ref, Base + ?LAST_BURST_TIME, Past)
        end,
        lists:seq(0, Size - 1, ?SLOTS)
    ),
    Ref.

%% The algorithm of `emqx_limiter_exclusive', on integer slots. A refill
%% happens only when a whole interval has passed, so it always fills the
%% bucket to its capacity.
%%
%% Without burst, the regular tokens are taken with one call while they
%% last. A refusal restores them and takes the full path.
bucket_consume(Ref, B, #{burst_capacity := 0} = Options, Amount) ->
    case atomics:sub_get(Ref, B + ?TOKENS, Amount) of
        Left when Left >= 0 ->
            true;
        _ ->
            ok = atomics:add(Ref, B + ?TOKENS, Amount),
            bucket_consume_full(Ref, B, Options, Amount)
    end;
bucket_consume(Ref, B, Options, Amount) ->
    bucket_consume_full(Ref, B, Options, Amount).

bucket_consume_full(Ref, B, Options, Amount) ->
    Tokens = atomics:get(Ref, B + ?TOKENS),
    Burst = atomics:get(Ref, B + ?BURST_TOKENS),
    case Amount =< Tokens + Burst of
        true ->
            take(Ref, B, Tokens, Burst, Amount);
        false ->
            Now = now_ms(),
            case refill(Ref, B, Options, Burst, Amount, Now) of
                true -> true;
                false -> burst(Ref, B, Options, Amount, Now)
            end
    end.

refill(Ref, B, #{capacity := Capacity, interval := Interval}, Burst, Amount, Now) ->
    case Now < atomics:get(Ref, B + ?LAST_TIME) + Interval of
        true ->
            false;
        false ->
            ok = atomics:put(Ref, B + ?LAST_TIME, Now),
            ok = atomics:put(Ref, B + ?TOKENS, Capacity),
            Capacity + Burst >= Amount andalso take(Ref, B, Capacity, Burst, Amount)
    end.

burst(_Ref, _B, #{burst_capacity := 0}, _Amount, _Now) ->
    false;
burst(Ref, B, #{burst_capacity := BurstCapacity, burst_interval := BurstInterval}, Amount, Now) ->
    case Now < atomics:get(Ref, B + ?LAST_BURST_TIME) + BurstInterval of
        true ->
            false;
        false ->
            ok = atomics:put(Ref, B + ?LAST_BURST_TIME, Now),
            ok = atomics:put(Ref, B + ?BURST_TOKENS, BurstCapacity),
            Tokens = atomics:get(Ref, B + ?TOKENS),
            Tokens + BurstCapacity >= Amount andalso
                take(Ref, B, Tokens, BurstCapacity, Amount)
    end.

%% Burst tokens go first.
take(Ref, B, Tokens, Burst, Amount) ->
    FromBurst = min(Amount, Burst),
    FromBurst =/= 0 andalso atomics:put(Ref, B + ?BURST_TOKENS, Burst - FromBurst),
    FromBurst =/= Amount andalso atomics:put(Ref, B + ?TOKENS, Tokens - (Amount - FromBurst)),
    true.

now_ms() ->
    erlang:monotonic_time(millisecond).

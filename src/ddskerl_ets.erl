-module(ddskerl_ets).
-moduledoc """
DDSketch implementation in Erlang.

This implements an optimised pre-allocated bounded bucket count, that is, on a degenerate case,
memory consumption won't grow but quantiles might lose accuracy as values escape bounds.

In this optimisation, buckets are preallocated using `m:ets` tables.
Values within `(0,1)` will be inserted into the underflow bucket;
values above the expected limit will be inserted into the overflow bucket.

## Calculating the bucket size
If you have an expected highest value `M` and a given error `E`,
your ideal bucket size would be given by the formula:
`ceil(math:log2(M) * (1.0 / math:log2((1 + E) / (1 - E))))`.

For example, if you measure microseconds and you expect no operation to take more than an hour:
```erlang
1> F = fun(M, E) -> ceil(math:log2(M) * (1.0 / math:log2((1 + E) / (1 - E)))) end.
2> F(3600000000, 0.01).
1101
```

Note than for an expected error of 1% and 2184 buckets, we can fit values
all the way as big to the biggest 64bits signed integer.
If we're measuring picoseconds, this would suffice to measure 107 days.

> #### When to use {: .tip}
> This is a good choice when shared ets tables are a more efficient way to ensure dynamicity
> and potentially code upgrades.
>
> For example:
> ```erlang
> ddskerl_ets:new(#{ets_table => Table, name => Name, ...}).
> ...
> ddskerl_ets:insert(Table, Name, Value).
> ...
> ddskerl_ets:quantile(Table, Name, Q).
> ```
""".

-include("./ddskerl.hrl").

-behaviour(ddskerl).

-export([
    new/1, new/4,
    total/1, total/2,
    sum/1, sum/2,
    insert/2, insert/3,
    merge/2, merge/4,
    reset/1, reset/2,
    quantile/2, quantile/3,
    foldl/3, foldl/4,
    buckets/1, buckets/2
]).

-export([
    total_tuple/1,
    sum_tuple/1,
    merge_out/2,
    merge_tuples/2,
    quantile_tuple/2,
    foldl_tuple/3,
    buckets_tuple/1
]).

-doc """
Options for the DDSketch.

`ets_table` refers to the table weher the sketch is stored,
`name` is the key to use when storing the sketch in the ets table.
""".
-type opts() :: #{
    ets_table := ets:tab(),
    name := term(),
    error := float(),
    bound := non_neg_integer()
}.

-doc "DDSketch instance.".
-opaque ddsketch() :: #ddskerl_ets{}.
-doc "DDSketch tuple.".
-opaque object() :: tuple().

-export_type([ddsketch/0, opts/0, object/0]).

-doc "Create a new DDSketch instance.".
-spec new(opts()) -> ddsketch().
new(#{ets_table := Ref, name := Name, error := Err, bound := Bound}) ->
    new(Ref, Name, Err, Bound),
    #ddskerl_ets{ref = Ref, name = Name}.

-doc "Create a new DDSketch instance.".
-spec new(ets:table(), term(), float(), non_neg_integer()) -> boolean().
new(Ref, Name, Err, Bound) ->
    Gamma = (1 + Err) / (1 - Err),
    InvLogGamma = 1.0 / math:log2(Gamma),
    Object = create_object(Name, Bound, Gamma, InvLogGamma),
    ets:insert_new(Ref, Object).

-doc "Get the total number of elements in the DDSketch.".
-spec total(ddsketch()) -> non_neg_integer().
total(#ddskerl_ets{ref = Ref, name = Name}) ->
    total(Ref, Name).

-doc "Get the total number of elements in the DDSketch.".
-spec total(ets:table(), term()) -> non_neg_integer().
total(Ref, Name) ->
    ets:lookup_element(Ref, Name, ?E_TOTAL_POS).

-doc "Get the sum of elements in the DDSketch.".
-spec sum(ddsketch()) -> number().
sum(#ddskerl_ets{ref = Ref, name = Name}) ->
    sum(Ref, Name).

-doc "Get the sum of elements in the DDSketch.".
-spec sum(ets:table(), term()) -> number().
sum(Ref, Name) ->
    from_fixed(ets:lookup_element(Ref, Name, ?E_SUM_POS)).

-doc "Reset the DDSketch values to zero".
-spec reset(ddsketch()) -> ddsketch().
reset(#ddskerl_ets{ref = Ref, name = Name} = S) ->
    reset(Ref, Name),
    S.

-doc "Reset the DDSketch values to zero".
-spec reset(ets:tab(), term()) -> boolean().
reset(Ref, Name) ->
    Gamma = ets:lookup_element(Ref, Name, ?E_GAMMA_POS),
    Bound = ets:lookup_element(Ref, Name, ?E_BOUND_POS),
    InvLogGamma = ets:lookup_element(Ref, Name, ?E_INV_LOG_GAMMA_POS),
    ets:insert(Ref, create_object(Name, Bound, Gamma, InvLogGamma)).

-doc "Insert a value into the DDSketch.".
-spec insert(ddsketch(), number()) -> ddsketch().
insert(#ddskerl_ets{ref = Ref, name = Name} = S, Val) ->
    insert(Ref, Name, Val),
    S.

-doc "Insert a value into the DDSketch.".
-spec insert(ets:tab(), term(), number()) -> any().
insert(Ref, Name, Val) when 0 =< Val ->
    Spec = [{?E_TOTAL_POS, 1}, {bucket_pos(Ref, Name, Val), 1} | sum_min_max(to_fixed(Val))],
    ets:update_counter(Ref, Name, Spec).

-spec bucket_pos(ets:tab(), term(), number()) -> pos_integer().
bucket_pos(_, _, Val) when Val =:= 0; Val =:= +0.0 ->
    ?E_ZERO_POS;
bucket_pos(_, _, Val) when Val =< 1 ->
    ?E_UNDERFLOW_POS;
bucket_pos(Ref, Name, Val) ->
    Bound = ets:lookup_element(Ref, Name, ?E_BOUND_POS),
    InvLogGamma = ets:lookup_element(Ref, Name, ?E_INV_LOG_GAMMA_POS),
    case ceil(math:log2(Val) * InvLogGamma) of
        Key when Key =< Bound -> ?E_PREFIX + Key;
        _ -> ?E_OVERFLOW_POS
    end.

-spec sum_min_max(non_neg_integer()) -> [tuple()].
sum_min_max(Value) ->
    [{?E_SUM_POS, Value} | min_max(Value, Value)].

%% Updates the minimum and the maximum in the same `ets:update_counter/3` call as
%% the counts and the sum, so that concurrent inserts and merges cannot lose updates.
%% With an increment of 0, the minimum is set to `Min` when it is above it.
%% The maximum is lowered by one and set to `Max - 1` when it is then below that,
%% and raised by one again.
-spec min_max(non_neg_integer(), non_neg_integer()) -> [tuple()].
min_max(Min, Max) ->
    [
        {?E_MIN_POS, 0, Min, Min},
        {?E_MAX_POS, -1, Max - 1, Max - 1},
        {?E_MAX_POS, 1}
    ].

%% Every finite double is an integer multiple of 2^-1074, the smallest subnormal,
%% so the sketch keeps the sum, the minimum and the maximum as exact integers in
%% units of 2^-1074, which `ets:update_counter/3` can update atomically.
-define(FIXED_SHIFT, 1074).

-spec to_fixed(number()) -> non_neg_integer().
to_fixed(Value) when is_integer(Value) ->
    Value bsl ?FIXED_SHIFT;
to_fixed(Value) when is_float(Value) ->
    %% The sign is ignored: the only value inserted with the sign bit set is -0.0
    case <<Value/float>> of
        <<_:1, 0:11, Fraction:52>> -> Fraction;
        <<_:1, Exponent:11, Fraction:52>> -> (Fraction bor (1 bsl 52)) bsl (Exponent - 1)
    end.

%% Integers come back as integers, and other values as the nearest float.
-spec from_fixed(non_neg_integer()) -> number().
from_fixed(Value) when Value band (1 bsl ?FIXED_SHIFT - 1) =:= 0 ->
    Value bsr ?FIXED_SHIFT;
from_fixed(Value) when Value < 1 bsl 53 ->
    %% Exact, as a subnormal or with the smallest exponent
    <<Float/float>> = <<0:1, (Value bsr 52):11, Value:52>>,
    Float;
from_fixed(Value) ->
    Shift = bit_length(Value) - 53,
    from_fixed(Value bsr Shift, Value band (1 bsl Shift - 1), Shift).

-spec bit_length(pos_integer()) -> pos_integer().
bit_length(Value) ->
    <<Top, _/binary>> = Bin = binary:encode_unsigned(Value),
    8 * (byte_size(Bin) - 1) + length(integer_to_list(Top, 2)).

%% Rounds to nearest, ties to even, as float arithmetic does
-spec from_fixed(pos_integer(), non_neg_integer(), pos_integer()) -> float().
from_fixed(Mantissa, Rest, Shift) ->
    Half = 1 bsl (Shift - 1),
    Rounded =
        case Rest > Half orelse (Rest =:= Half andalso Mantissa band 1 =:= 1) of
            true -> Mantissa + 1;
            false -> Mantissa
        end,
    {Fraction, Exponent} =
        case Rounded of
            Carry when Carry =:= 1 bsl 53 -> {0, Shift + 2};
            _ -> {Rounded band (1 bsl 52 - 1), Shift + 1}
        end,
    %% The sum of large values can be beyond the largest float
    Exponent < 2047 orelse error(badarith),
    <<Float/float>> = <<0:1, Exponent:11, Fraction:52>>,
    Float.

-doc "Calculate the quantile of a DDSketch.".
-spec quantile(ddsketch(), float()) -> float() | undefined.
quantile(#ddskerl_ets{ref = Ref, name = Name}, Q) ->
    quantile(Ref, Name, Q).

-doc "Calculate the quantile of a DDSketch.".
-spec quantile(ets:tab(), term(), float()) -> float() | undefined.
quantile(Ref, Name, +0.0) ->
    from_fixed(ets:lookup_element(Ref, Name, ?E_MIN_POS));
quantile(Ref, Name, 1.0) ->
    from_fixed(ets:lookup_element(Ref, Name, ?E_MAX_POS));
quantile(Ref, Name, Quantile) when
    0 < Quantile, Quantile < 1
->
    [Element] = ets:lookup(Ref, Name),
    quantile_tuple(Element, Quantile).

-doc """
Fold over all non-empty buckets of the DDSketch, in ascending order of value.

Preallocated buckets that were never written to are skipped, so a sketch
configured with a large bound is not expensive to export when sparsely used.
The values within `[0,1]` are reported as the `underflow` bucket,
and those above the configured bound as the `overflow` bucket.
""".
-spec foldl(ddsketch(), Fun, Acc0) -> Acc1 when
    Fun :: fun((Bucket :: ddskerl:bucket(), AccIn :: term()) -> AccOut :: term()),
    Acc0 :: term(),
    Acc1 :: term().
foldl(#ddskerl_ets{ref = Ref, name = Name}, Fun, Acc) ->
    foldl(Ref, Name, Fun, Acc).

-doc "Fold over all non-empty buckets of the DDSketch, in ascending order of value.".
-spec foldl(ets:tab(), term(), Fun, Acc0) -> Acc1 when
    Fun :: fun((Bucket :: ddskerl:bucket(), AccIn :: term()) -> AccOut :: term()),
    Acc0 :: term(),
    Acc1 :: term().
foldl(Ref, Name, Fun, Acc) when is_function(Fun, 2) ->
    lists:foldl(Fun, Acc, buckets(Ref, Name)).

-doc "Fold over all non-empty buckets of the underlying tuple, in ascending order of value.".
-spec foldl_tuple(object(), Fun, Acc0) -> Acc1 when
    Fun :: fun((Bucket :: ddskerl:bucket(), AccIn :: term()) -> AccOut :: term()),
    Acc0 :: term(),
    Acc1 :: term().
foldl_tuple(Val, Fun, Acc) when is_function(Fun, 2) ->
    lists:foldl(Fun, Acc, buckets_tuple(Val)).

-doc "Export all non-empty buckets of the DDSketch, in ascending order of value.".
-spec buckets(ddsketch()) -> [ddskerl:bucket()].
buckets(#ddskerl_ets{ref = Ref, name = Name}) ->
    buckets(Ref, Name).

-doc "Export all non-empty buckets of the DDSketch, in ascending order of value.".
-spec buckets(ets:tab(), term()) -> [ddskerl:bucket()].
buckets(Ref, Name) ->
    [Val] = ets:lookup(Ref, Name),
    buckets_tuple(Val).

-doc "Export all non-empty buckets of the underlying tuple, in ascending order of value.".
-spec buckets_tuple(object()) -> [ddskerl:bucket()].
buckets_tuple(Val) ->
    Gamma = element(?E_GAMMA_POS, Val),
    Bound = element(?E_BOUND_POS, Val),
    Overflow =
        case element(?E_OVERFLOW_POS, Val) of
            0 -> [];
            OverflowCount -> [overflow_bucket(Gamma, Bound, OverflowCount)]
        end,
    Regular = collect_buckets(Val, Gamma, Bound, Overflow),
    Underflow =
        case element(?E_UNDERFLOW_POS, Val) of
            0 -> Regular;
            UnderflowCount -> [underflow_bucket(UnderflowCount) | Regular]
        end,
    case element(?E_ZERO_POS, Val) of
        0 -> Underflow;
        ZeroCount -> [zero_bucket(ZeroCount) | Underflow]
    end.

-spec zero_bucket(pos_integer()) -> ddskerl:bucket().
zero_bucket(Count) ->
    #{index => zero, lower => 0.0, upper => 0.0, count => Count}.

%% Walks the buckets downwards, prepending the non-empty ones to the accumulator
-spec collect_buckets(object(), float(), non_neg_integer(), [ddskerl:bucket()]) ->
    [ddskerl:bucket()].
collect_buckets(_, _, 0, Acc) ->
    Acc;
collect_buckets(Val, Gamma, Key, Acc) ->
    NewAcc =
        case element(?E_PREFIX + Key, Val) of
            0 -> Acc;
            Count -> [bucket(Gamma, Key, Count) | Acc]
        end,
    collect_buckets(Val, Gamma, Key - 1, NewAcc).

-spec underflow_bucket(pos_integer()) -> ddskerl:bucket().
underflow_bucket(Count) ->
    #{index => underflow, lower => 0.0, upper => 1.0, count => Count}.

-spec overflow_bucket(float(), non_neg_integer(), pos_integer()) -> ddskerl:bucket().
overflow_bucket(Gamma, Bound, Count) ->
    #{index => overflow, lower => math:pow(Gamma, Bound), upper => infinity, count => Count}.

-spec bucket(float(), pos_integer(), pos_integer()) -> ddskerl:bucket().
bucket(Gamma, Key, Count) ->
    #{
        index => Key,
        lower => math:pow(Gamma, Key - 1),
        upper => math:pow(Gamma, Key),
        count => Count
    }.

-doc "Merge the second DDSketch instance into the first".
-spec merge(ddsketch(), ddsketch()) -> ddsketch().
merge(#ddskerl_ets{ref = Ref1, name = Name1} = S1, #ddskerl_ets{ref = Ref2, name = Name2}) ->
    merge(Ref1, Name1, Ref2, Name2),
    S1.

-doc "Merge the second DDSketch instance into the first".
-spec merge(ets:tab(), term(), ets:tab(), term()) -> any().
merge(Ref1, Name1, Ref2, Name2) ->
    [Val2] = ets:lookup(Ref2, Name2),
    verify_compatible(Ref1, Name1, Val2),
    merge_counts(Ref1, Name1, Val2).

verify_compatible(Ref1, Name1, Val2) ->
    true = ets:lookup_element(Ref1, Name1, ?E_BOUND_POS) =:= element(?E_BOUND_POS, Val2),
    true = ets:lookup_element(Ref1, Name1, ?E_GAMMA_POS) =:= element(?E_GAMMA_POS, Val2).

merge_counts(Ref1, Name1, Val2) ->
    Bound = ets:lookup_element(Ref1, Name1, ?E_BOUND_POS),
    %% `ets:update_counter/3` takes the increment, so only the second sketch's counts and sum
    Counts = [{Pos, element(Pos, Val2)} || Pos <- lists:seq(?E_TOTAL_POS, ?E_PREFIX + Bound)],
    MinMax = min_max(element(?E_MIN_POS, Val2), element(?E_MAX_POS, Val2)),
    ets:update_counter(Ref1, Name1, MinMax ++ Counts).

-doc "Merge the second DDSketch instance into the first".
-spec merge_out(ddsketch(), ddsketch()) -> tuple().
merge_out(#ddskerl_ets{ref = Ref1, name = Name1}, #ddskerl_ets{ref = Ref2, name = Name2}) ->
    merge_out(Ref1, Name1, Ref2, Name2).

-doc "Merges the second DDSketch instance into the first on the underlying tuples".
-spec merge_out(ets:tab(), term(), ets:tab(), term()) -> tuple().
merge_out(Ref1, Name1, Ref2, Name2) ->
    [Val1 | _] = ets:lookup(Ref1, Name1),
    [Val2 | _] = ets:lookup(Ref2, Name2),
    merge_tuples(Val1, Val2).

-doc "Get the total number of elements in the DDSketch.".
-spec total_tuple(tuple()) -> non_neg_integer().
total_tuple(Val) ->
    element(?E_TOTAL_POS, Val).

-doc "Get the sum of elements in the DDSketch.".
-spec sum_tuple(tuple()) -> number().
sum_tuple(Val) ->
    from_fixed(element(?E_SUM_POS, Val)).

-doc "Merges the second DDSketch instance into the first on the underlying tuples".
-spec merge_tuples(tuple(), tuple()) -> tuple().
merge_tuples(Val1, Val2) ->
    Bound = element(?E_BOUND_POS, Val1),
    Bound = element(?E_BOUND_POS, Val2),
    true = element(?E_GAMMA_POS, Val1) =:= element(?E_GAMMA_POS, Val2),
    V0 = setelement(?E_MIN_POS, Val1, min(element(?E_MIN_POS, Val1), element(?E_MIN_POS, Val2))),
    V1 = setelement(?E_MAX_POS, V0, max(element(?E_MAX_POS, Val1), element(?E_MAX_POS, Val2))),
    lists:foldl(
        fun(Pos, Acc) ->
            Value = element(Pos, Val1) + element(Pos, Val2),
            setelement(Pos, Acc, Value)
        end,
        V1,
        lists:seq(?E_TOTAL_POS, ?E_PREFIX + Bound)
    ).

-doc "Calculate the quantile of a DDSketch.".
-spec quantile_tuple(tuple(), float()) -> float() | undefined.
quantile_tuple(Val, +0.0) ->
    from_fixed(element(?E_MIN_POS, Val));
quantile_tuple(Val, 1.0) ->
    from_fixed(element(?E_MAX_POS, Val));
quantile_tuple(Val, Quantile) when
    0 < Quantile, Quantile < 1
->
    case element(?E_TOTAL_POS, Val) of
        0 ->
            0.0;
        Total ->
            TotalQuantile = Total * Quantile,
            Zeroes = element(?E_ZERO_POS, Val),
            case TotalQuantile =< Zeroes of
                true ->
                    0.0;
                false ->
                    Gamma = element(?E_GAMMA_POS, Val),
                    AccRank = Zeroes + element(?E_UNDERFLOW_POS, Val),
                    ToIndex = tuple_size(Val) + 2,
                    get_quantile(Val, Gamma, TotalQuantile, AccRank, ?E_PREFIX, ToIndex)
            end
    end.

-spec get_quantile(
    object(), float(), float(), non_neg_integer(), non_neg_integer(), non_neg_integer()
) ->
    float() | undefined.
get_quantile(_, _, _, _, OverEnd, OverEnd) ->
    undefined;
get_quantile(_, Gamma, TotalQuantile, AccRank, Pos, _) when TotalQuantile =< AccRank ->
    result(Gamma, Pos - ?E_PREFIX);
get_quantile(Element, Gamma, TotalQuantile, AccRank, Pos, OverflowPos) ->
    NewPos = Pos + 1,
    Value = element(NewPos, Element),
    NewAccRank = AccRank + Value,
    get_quantile(Element, Gamma, TotalQuantile, NewAccRank, NewPos, OverflowPos).

-spec create_object(term(), pos_integer(), float(), float()) -> object().
create_object(Name, Bound, Gamma, InvLogGamma) ->
    Min = to_fixed(?E_MAX_INT),
    Max = to_fixed(?E_MIN_INT),
    Header = [Name, Bound, Gamma, InvLogGamma, Min, Max, 0, 0, 0, 0, 0],
    Counters = lists:duplicate(Bound, 0),
    Object = Header ++ Counters,
    list_to_tuple(Object).

-compile({inline, [result/2]}).
-spec result(number(), integer()) -> number().
result(Gamma, Pos) ->
    2 * math:pow(Gamma, Pos) / (Gamma + 1).

-module(ddskerl_SUITE).
-compile([export_all, nowarn_export_all]).
-behaviour(ct_suite).
-include_lib("stdlib/include/assert.hrl").
-include_lib("proper/include/proper.hrl").
-include("../src/ddskerl.hrl").

%% Exported functions
-export([all/0, init_per_suite/1, end_per_suite/1, init_per_testcase/2, end_per_testcase/2]).

%% Test suite configuration
-spec all() -> [ct_suite:ct_test_def()].
all() ->
    [
        {group, ddskerl_std},
        {group, ddskerl_bound},
        {group, ddskerl_counters},
        {group, ddskerl_ets},
        {group, reset_preallocated}
    ].

-spec groups() -> [ct_suite:ct_group_def()].
groups() ->
    [
        {ddskerl_std, tests()},
        {ddskerl_bound, tests()},
        {ddskerl_counters, tests()},
        {ddskerl_ets, tests_ets_tuples() ++ tests()},
        {reset_preallocated, [reset_counters, reset_ets]}
    ].

-spec tests_ets_tuples() -> [atom()].
tests_ets_tuples() ->
    [
        merge_ets_tuples,
        total_ets_tuple,
        sum_ets_tuple,
        quantile_ets_tuple,
        buckets_ets_tuple,
        exact_sum_ets,
        parallel_insert_ets,
        parallel_merge_ets
    ].

-spec tests() -> [atom()].
tests() ->
    [
        get_quantile_test,
        zero_test,
        zero_insert_test,
        sum_test,
        merge_test,
        merge_totals_test,
        quantile_with_zero_test,
        quantile_below_one_test,
        buckets_empty_test,
        buckets_test,
        buckets_with_zero_test,
        buckets_overflow_test,
        buckets_foldl_test,
        prop_quantile_error_test,
        prop_buckets_test
    ].

-spec init_per_suite(ct_suite:ct_config()) -> ct_suite:ct_config().
init_per_suite(Config) ->
    Config.

-spec end_per_suite(ct_suite:ct_config()) -> term().
end_per_suite(_Config) ->
    ok.

-spec init_per_group(ct_suite:ct_groupname(), ct_suite:ct_config()) -> ct_suite:ct_config().
init_per_group(GroupModule, Config) ->
    [{module, GroupModule} | Config].

-spec end_per_group(ct_suite:ct_groupname(), ct_suite:ct_config()) -> term().
end_per_group(_Group, _Config) ->
    ok.

-spec init_per_testcase(ct_suite:ct_testcase(), ct_suite:ct_config()) -> ct_suite:ct_config().
init_per_testcase(TestCase, Config) ->
    ets:new(TestCase, [public, named_table]),
    Config.

-spec end_per_testcase(ct_suite:ct_testcase(), ct_suite:ct_config()) -> term().
end_per_testcase(_TestCase, _Config) ->
    ok.

reset_counters(_Config) ->
    Sample = [4, 8],
    RelativeError = 0.01,
    Bound = bucket_size(10, RelativeError),
    Sketch = estimate_sketch(ddskerl_counters, Sample, ?FUNCTION_NAME, RelativeError, Bound),
    ddskerl_counters:reset(Sketch),
    ?assertEqual(0, ddskerl_counters:total(Sketch)),
    ddskerl_counters:insert(Sketch, 2),
    [
        ?assert(abs(2 - ddskerl_counters:quantile(Sketch, Q)) =< RelativeError, Q)
     || Q <- quantiles()
    ].

reset_ets(_Config) ->
    Sample = [4, 8],
    RelativeError = 0.01,
    Bound = bucket_size(10, RelativeError),
    Sketch = estimate_sketch(ddskerl_ets, Sample, ?FUNCTION_NAME, RelativeError, Bound),
    ddskerl_ets:reset(Sketch),
    ?assertEqual(0, ddskerl_ets:total(Sketch)),
    ddskerl_ets:insert(Sketch, 2),
    [
        ?assert(abs(2 - ddskerl_ets:quantile(Sketch, Q)) =< RelativeError, Q)
     || Q <- quantiles()
    ].

%% Test cases
get_quantile_test(Config) ->
    Module = proplists:get_value(module, Config),
    Sample = [4, 8],
    RelativeError = 0.02,
    Bound = bucket_size(10, RelativeError),
    Sketch = estimate_sketch(Module, Sample, ?FUNCTION_NAME, RelativeError, Bound),
    Quantile = Module:quantile(Sketch, 0.5),
    assert_quantile(4.0, Quantile, RelativeError, Quantile, Sketch).

assert_quantile(Expected, Quantile, RelativeError, Quantile, Sketch) ->
    ?assert(
        abs(Quantile - Expected) =< RelativeError * 4.0,
        #{quantile => Quantile, sketch => Sketch}
    ).

basic_ets_sample() ->
    [2, 4, 6, 8, 10].

prepare_basic_ets_sketch(FName, RelativeError) ->
    Bound = bucket_size(10, RelativeError),
    estimate_sketch(ddskerl_ets, basic_ets_sample(), FName, RelativeError, Bound).

total_ets_tuple(_) ->
    RelativeError = 0.02,
    #ddskerl_ets{name = Name} = prepare_basic_ets_sketch(?FUNCTION_NAME, RelativeError),
    [Tuple] = ets:lookup(?FUNCTION_NAME, Name),
    ?assertEqual(5, ddskerl_ets:total_tuple(Tuple)).

%% The sum is exact, so the sum of two floats rounds as float addition does,
%% and the sum of integers or of floats with integer values is an integer
exact_sum_ets(_) ->
    Values = [
        0,
        1,
        0.0,
        -0.0,
        0.5,
        1.0,
        0.1,
        1.0e300,
        %% The smallest subnormal, the largest subnormal and the smallest normal
        5.0e-324,
        2.225073858507201e-308,
        2.2250738585072014e-308,
        %% Rounds up to the next power of two when added to itself plus a bit
        9007199254740991.0,
        1.7976931348623157e308
    ],
    [exact_sum_ets(A, B) || A <- Values, B <- Values].

exact_sum_ets(A, B) ->
    Name = make_ref(),
    Opts = #{ets_table => exact_sum_ets, name => Name, error => 0.01, bound => 100},
    Sketch = ddskerl_ets:insert(ddskerl_ets:insert(ddskerl_ets:new(Opts), A), B),
    Sum = ddskerl_ets:sum(Sketch),
    case A == trunc(A) andalso B == trunc(B) of
        true -> ?assertEqual(trunc(A) + trunc(B), Sum, #{a => A, b => B});
        false -> ?assertEqual(A + B, float(Sum), #{a => A, b => B, sum => Sum})
    end,
    Max = ddskerl_ets:quantile(Sketch, 1.0),
    ?assert(max(A, B) == Max, #{a => A, b => B, max => Max}).

%% Inserts from many processes at once must not lose updates
parallel_insert_ets(_) ->
    RelativeError = 0.01,
    Bound = bucket_size(1000000, RelativeError),
    Name = make_ref(),
    Opts = #{ets_table => ?FUNCTION_NAME, name => Name, error => RelativeError, bound => Bound},
    Sketch = ddskerl_ets:new(Opts),
    Procs = 2 * erlang:system_info(schedulers_online),
    PerProc = 5000,
    Values = fun(P) -> [P * PerProc + I || I <- lists:seq(1, PerProc)] end,
    run_parallel(Procs, fun(P) ->
        [ddskerl_ets:insert(Sketch, V) || V <- Values(P)],
        [ddskerl_ets:insert(Sketch, V + 0.5) || V <- Values(P)]
    end),
    All = lists:append([Values(P) || P <- lists:seq(0, Procs - 1)]),
    Expected = 2 * lists:sum(All) + 0.5 * length(All),
    ?assertEqual(2 * length(All), ddskerl_ets:total(Sketch)),
    ?assertEqual(Expected, float(ddskerl_ets:sum(Sketch))),
    ?assertEqual(1, ddskerl_ets:quantile(Sketch, 0.0)),
    ?assertEqual(lists:max(All) + 0.5, ddskerl_ets:quantile(Sketch, 1.0)).

%% Merges into a sketch while other processes insert into it must not lose updates
parallel_merge_ets(_) ->
    RelativeError = 0.01,
    Bound = bucket_size(1000000, RelativeError),
    New = fun() ->
        ddskerl_ets:new(#{
            ets_table => ?FUNCTION_NAME, name => make_ref(), error => RelativeError, bound => Bound
        })
    end,
    Target = New(),
    Procs = erlang:system_info(schedulers_online),
    PerProc = 2000,
    run_parallel(2 * Procs, fun
        (P) when P < Procs ->
            [ddskerl_ets:insert(Target, 2.5) || _ <- lists:seq(1, PerProc)];
        (P) ->
            %% Above the 2.5 of the inserts, however few schedulers are online
            Source = ddskerl_ets:insert(ddskerl_ets:insert(New(), 10 + P), 1.0e6 + P),
            [ddskerl_ets:merge(Target, Source) || _ <- lists:seq(1, PerProc)]
    end),
    Merged = [10 + P + 1.0e6 + P || P <- lists:seq(Procs, 2 * Procs - 1)],
    Expected = 2.5 * Procs * PerProc + PerProc * lists:sum(Merged),
    ?assertEqual(3 * Procs * PerProc, ddskerl_ets:total(Target)),
    ?assertEqual(Expected, float(ddskerl_ets:sum(Target))),
    ?assertEqual(2.5, float(ddskerl_ets:quantile(Target, 0.0))),
    ?assertEqual(1.0e6 + 2 * Procs - 1, float(ddskerl_ets:quantile(Target, 1.0))).

run_parallel(N, Fun) ->
    Parent = self(),
    Pids = [
        spawn_link(fun() ->
            receive
                go -> ok
            after 60000 -> error(timeout)
            end,
            Fun(P),
            Parent ! {done, self()}
        end)
     || P <- lists:seq(0, N - 1)
    ],
    [Pid ! go || Pid <- Pids],
    [
        receive
            {done, Pid} -> ok
        after 60000 -> error(timeout)
        end
     || Pid <- Pids
    ],
    ok.

sum_ets_tuple(_) ->
    RelativeError = 0.02,
    #ddskerl_ets{name = Name} = prepare_basic_ets_sketch(?FUNCTION_NAME, RelativeError),
    [Tuple] = ets:lookup(?FUNCTION_NAME, Name),
    ?assertEqual(30, ddskerl_ets:sum_tuple(Tuple)).

quantile_ets_tuple(_) ->
    RelativeError = 0.02,
    Sketch = #ddskerl_ets{name = Name} = prepare_basic_ets_sketch(?FUNCTION_NAME, RelativeError),
    [Tuple] = ets:lookup(?FUNCTION_NAME, Name),
    Quantile = ddskerl_ets:quantile_tuple(Tuple, 0.50),
    assert_quantile(6, Quantile, RelativeError, Quantile, Sketch),
    %% The extremes are tracked exactly rather than estimated from a bucket
    ?assertEqual(hd(basic_ets_sample()), ddskerl_ets:quantile_tuple(Tuple, 0.0)),
    ?assertEqual(lists:last(basic_ets_sample()), ddskerl_ets:quantile_tuple(Tuple, 1.0)).

merge_ets_tuples(_) ->
    RelativeError = 0.02,
    Bound = bucket_size(10, RelativeError),
    Sketch1 = estimate_sketch(ddskerl_ets, [4], ?FUNCTION_NAME, RelativeError, Bound),
    Sketch2 = estimate_sketch(ddskerl_ets, [8], ?FUNCTION_NAME, RelativeError, Bound),
    MergedSketch = ddskerl_ets:merge_out(Sketch1, Sketch2),
    ets:insert(?FUNCTION_NAME, MergedSketch),
    Quantile = ddskerl_ets:quantile(Sketch1, 0.5),
    assert_merge(Quantile, RelativeError, Sketch1, Sketch2).

buckets_ets_tuple(_) ->
    RelativeError = 0.02,
    #ddskerl_ets{name = Name} = prepare_basic_ets_sketch(?FUNCTION_NAME, RelativeError),
    [Tuple] = ets:lookup(?FUNCTION_NAME, Name),
    Buckets = ddskerl_ets:buckets_tuple(Tuple),
    assert_buckets(Buckets, basic_ets_sample(), ddskerl_ets:total_tuple(Tuple)),
    ?assertEqual(
        lists:reverse(Buckets),
        ddskerl_ets:foldl_tuple(Tuple, fun(B, Acc) -> [B | Acc] end, [])
    ).

buckets_empty_test(Config) ->
    Module = proplists:get_value(module, Config),
    RelativeError = 0.01,
    Bound = bucket_size(10, RelativeError),
    Sketch = estimate_sketch(Module, [], ?FUNCTION_NAME, RelativeError, Bound),
    ?assertEqual([], Module:buckets(Sketch), #{sketch => Sketch}).

buckets_test(Config) ->
    Module = proplists:get_value(module, Config),
    RelativeError = 0.02,
    Sample = lists:seq(1, 100),
    Bound = bucket_size(101, RelativeError),
    Sketch = estimate_sketch(Module, Sample, ?FUNCTION_NAME, RelativeError, Bound),
    assert_buckets(Module:buckets(Sketch), Sample, Module:total(Sketch)).

%% Zeroes are accounted for in a bucket that no index can describe, and that
%% bucket has to come first, as it holds the smallest values of the sketch.
buckets_with_zero_test(Config) ->
    Module = proplists:get_value(module, Config),
    RelativeError = 0.02,
    Bound = bucket_size(10, RelativeError),
    Sample = [0, 2, 4, 0.0, 8],
    Sketch = estimate_sketch(Module, Sample, ?FUNCTION_NAME, RelativeError, Bound),
    Buckets = Module:buckets(Sketch),
    ?assert(is_ordered(Buckets), #{buckets => Buckets}),
    ?assertEqual(
        Module:total(Sketch),
        lists:sum([Count || #{count := Count} <- Buckets]),
        #{buckets => Buckets}
    ),
    [#{index := First, count := Count} | _] = Buckets,
    ?assert(lists:member(First, [zero, underflow]), #{buckets => Buckets}),
    ?assertEqual(2, Count, #{buckets => Buckets}).

%% Values too large for the last preallocated bucket are accounted for in the
%% overflow bucket, which is the last one exported and is unbounded above.
buckets_overflow_test(Config) ->
    Module = proplists:get_value(module, Config),
    buckets_overflow_test(Config, Module).

%% The unbounded implementations create buckets on demand, so nothing overflows
buckets_overflow_test(_, Module) when ddskerl_std =:= Module; ddskerl_bound =:= Module ->
    {skip, no_preallocated_bounds};
buckets_overflow_test(_, Module) ->
    RelativeError = 0.02,
    Bound = bucket_size(10, RelativeError),
    Sample = [2, 4, 1 bsl 40],
    Sketch = estimate_sketch(Module, Sample, ?FUNCTION_NAME, RelativeError, Bound),
    Buckets = Module:buckets(Sketch),
    assert_buckets(Buckets, Sample, Module:total(Sketch)),
    ?assertMatch(
        [#{index := overflow, upper := infinity, count := 1} | _],
        lists:reverse(Buckets),
        #{buckets => Buckets}
    ).

buckets_foldl_test(Config) ->
    Module = proplists:get_value(module, Config),
    RelativeError = 0.02,
    Sample = lists:seq(1, 100),
    Bound = bucket_size(101, RelativeError),
    Sketch = estimate_sketch(Module, Sample, ?FUNCTION_NAME, RelativeError, Bound),
    %% Folding accumulates in the same order buckets/1 exports
    Folded = Module:foldl(Sketch, fun(Bucket, Acc) -> [Bucket | Acc] end, []),
    ?assertEqual(lists:reverse(Module:buckets(Sketch)), Folded),
    %% A cumulative export, as a Prometheus histogram would be laid out,
    %% ends up on the total count of the sketch
    {Cumulative, Running} = Module:foldl(
        Sketch,
        fun(#{upper := Upper, count := Count}, {Acc, Sum}) ->
            {[{Upper, Sum + Count} | Acc], Sum + Count}
        end,
        {[], 0}
    ),
    ?assertEqual(Module:total(Sketch), Running),
    ?assertEqual(length(Module:buckets(Sketch)), length(Cumulative)).

%% All buckets are non-empty, sorted, non-overlapping, their counts add up to the
%% total, and every value of the sample is covered by exactly one of them.
assert_buckets(Buckets, Sample, Total) ->
    [
        ?assert(0 < Count, #{bucket => Bucket})
     || #{count := Count} = Bucket <- Buckets
    ],
    ?assertEqual(Total, lists:sum([Count || #{count := Count} <- Buckets]), #{buckets => Buckets}),
    ?assert(is_ordered(Buckets), #{buckets => Buckets}),
    [?assert(is_covered(Buckets, V), #{value => V, buckets => Buckets}) || V <- Sample].

is_ordered([_]) ->
    true;
is_ordered([#{upper := Upper}, #{lower := Lower} = Next | Rest]) ->
    Upper =< Lower andalso is_ordered([Next | Rest]);
is_ordered([]) ->
    true.

%% A value belongs in exactly one bucket, unless `m:ddskerl_bound` saturated and
%% collapsed the smallest buckets, in which case it is accounted for in the first one.
is_covered([#{upper := FirstUpper} | _] = Buckets, Value) ->
    Covering = [
        B
     || #{lower := Lower, upper := Upper} = B <- Buckets, Lower < Value, Value =< Upper
    ],
    case Covering of
        [_] -> true;
        [] -> Value =< FirstUpper;
        _ -> false
    end.

prop_buckets_test(Config) ->
    Module = proplists:get_value(module, Config),
    Opts = proper_opts(10_000),
    case proper:counterexample(prop_buckets(Module, ?FUNCTION_NAME), Opts) of
        true ->
            ct:comment("Property check for ~s passed", [Module]);
        [{RelativeError, Sample} | _] ->
            Bound = bucket_size(1 + lists:max(Sample), RelativeError),
            Sketch = estimate_sketch(Module, Sample, ?FUNCTION_NAME, RelativeError, Bound),
            ct:pal("-buckets: ~p~n-sample: ~p~n", [Module:buckets(Sketch), Sample]),
            ct:fail(
                "Failed with relative error ~p and sample size ~B, see logs for more details",
                [RelativeError, length(Sample)]
            )
    end.

prop_buckets(Module, T) ->
    ?FORALL(
        {RelativeError, Sample},
        {relative_error(), sample(Module)},
        begin
            Bound = bucket_size(1 + lists:max(Sample), RelativeError),
            Sketch = estimate_sketch(Module, Sample, T, RelativeError, Bound),
            Buckets = Module:buckets(Sketch),
            Counts = [Count || #{count := Count} <- Buckets],
            lists:all(fun(Count) -> 0 < Count end, Counts) andalso
                lists:sum(Counts) =:= Module:total(Sketch) andalso
                is_ordered(Buckets) andalso
                lists:all(fun(V) -> is_covered(Buckets, V) end, Sample)
        end
    ).

merge_test(Config) ->
    Module = proplists:get_value(module, Config),
    RelativeError = 0.02,
    Bound = bucket_size(10, RelativeError),
    Sketch1 = estimate_sketch(Module, [4], ?FUNCTION_NAME, RelativeError, Bound),
    Sketch2 = estimate_sketch(Module, [8], ?FUNCTION_NAME, RelativeError, Bound),
    MergedSketch = Module:merge(Sketch1, Sketch2),
    Quantile = Module:quantile(MergedSketch, 0.5),
    assert_merge(Quantile, RelativeError, Sketch1, Sketch2).

assert_merge(Quantile, RelativeError, Sketch1, Sketch2) ->
    ?assert(
        abs(Quantile - 4.0) =< RelativeError * 4.0,
        #{sketch_one => Sketch1, sketch_two => Sketch2}
    ).

%% Zeroes rank below every other value, so they must be consumed first when
%% walking the buckets to find a quantile.
quantile_with_zero_test(Config) ->
    Module = proplists:get_value(module, Config),
    RelativeError = 0.01,
    Bound = bucket_size(100, RelativeError),
    %% The median of [0, 0, 0, 8, 64] is 0, and of [0, 0, 8, 64, 64] is 8
    Low = estimate_sketch(Module, [0, 0, 0, 8, 64], ?FUNCTION_NAME, RelativeError, Bound),
    ?assertEqual(0.0, float(Module:quantile(Low, 0.5)), #{sketch => Low}),
    High = estimate_sketch(Module, [0, 0, 8, 64, 64], ?FUNCTION_NAME, RelativeError, Bound),
    assert_within_error(Module:quantile(High, 0.5), 8, RelativeError, High).

%% The bucket holding the values up to one is a bucket like any other, and must
%% be estimated as such rather than collapsed onto zero.
quantile_below_one_test(Config) ->
    Module = proplists:get_value(module, Config),
    RelativeError = 0.01,
    Bound = bucket_size(100, RelativeError),
    Sketch = estimate_sketch(Module, [1, 1, 1, 64, 64], ?FUNCTION_NAME, RelativeError, Bound),
    assert_within_error(Module:quantile(Sketch, 0.5), 1, RelativeError, Sketch).

assert_within_error(Estimate, Expected, RelativeError, Sketch) ->
    ?assert(
        within_relative_error(Estimate, Expected, RelativeError),
        #{estimate => Estimate, expected => Expected, sketch => Sketch}
    ).

%% Merging must add the two sketches up, not double-count the first one.
merge_totals_test(Config) ->
    Module = proplists:get_value(module, Config),
    RelativeError = 0.02,
    Bound = bucket_size(100, RelativeError),
    %% The samples share values, so the merge has to add up colliding buckets
    SampleA = [2, 4, 6],
    SampleB = [4, 6, 16, 32],
    SketchA = estimate_sketch(Module, SampleA, ?FUNCTION_NAME, RelativeError, Bound),
    SketchB = estimate_sketch(Module, SampleB, ?FUNCTION_NAME, RelativeError, Bound),
    Merged = Module:merge(SketchA, SketchB),
    ?assertEqual(length(SampleA ++ SampleB), Module:total(Merged), #{sketch => Merged}),
    ?assertEqual(lists:sum(SampleA ++ SampleB), Module:sum(Merged), #{sketch => Merged}),
    ?assertEqual(
        Module:total(Merged),
        lists:sum([Count || #{count := Count} <- Module:buckets(Merged)]),
        #{buckets => Module:buckets(Merged)}
    ).

zero_test(Config) ->
    Module = proplists:get_value(module, Config),
    RelativeError = 0.01,
    Bound = bucket_size(10, RelativeError),
    Sketch = estimate_sketch(Module, [], ?FUNCTION_NAME, RelativeError, Bound),
    Q = Module:quantile(Sketch, 0.5),
    ?assertEqual(0.0, Q, #{sketch => Sketch, q => Q}).

zero_insert_test(Config) ->
    Module = proplists:get_value(module, Config),
    zero_insert_test(Config, Module).

zero_insert_test(_, Module) when ddskerl_ets =:= Module; ddskerl_counters =:= Module ->
    {skip, aa};
zero_insert_test(_, Module) ->
    RelativeError = 0.01,
    Bound = bucket_size(10, RelativeError),
    Opts = #{
        ets_table => ?FUNCTION_NAME, name => make_ref(), error => RelativeError, bound => Bound
    },
    Sketch0 = Module:new(Opts),
    %% Test inserting 0.0 (float) - this should not throw an error
    %% 0 represents negative infinity (log2(0) = -infinity)
    Sketch1 = Module:insert(Sketch0, 0.0),
    ?assertEqual(1, Module:total(Sketch1)),
    ?assertEqual(0.0, float(Module:sum(Sketch1))),
    Q = float(Module:quantile(Sketch1, 0.5)),
    ?assertEqual(0.0, Q, #{sketch => Sketch1, q => Q}),
    %% Test inserting integer 0 - this should also not throw an error
    Sketch2 = Module:insert(Sketch1, 0),
    ?assertEqual(2, Module:total(Sketch2)),
    ?assertEqual(0.0, float(Module:sum(Sketch2))),
    %% Test inserting multiple 0.0 values
    Sketch3 = Module:insert(Sketch2, 0.0),
    ?assertEqual(3, Module:total(Sketch3)),
    ?assertEqual(0.0, float(Module:sum(Sketch3))),
    %% Test inserting 0.0 along with other values
    Sketch4 = lists:foldl(fun(V, S) -> Module:insert(S, V) end, Sketch0, [0.0, 1.0, 2.0, 0.0]),
    ?assertEqual(4, Module:total(Sketch4)),
    ?assertEqual(3.0, Module:sum(Sketch4)),
    %% Test that quantile 0.0 returns the minimum (which should be the neg_infinity value)
    MinQ = Module:quantile(Sketch4, 0.0),
    ?assertEqual(0.0, MinQ, #{sketch => Sketch4, q => MinQ}),
    %% Test that quantile 1.0 returns the maximum (which should be 2.0)
    MaxQ = Module:quantile(Sketch4, 1.0),
    ?assertEqual(2.0, MaxQ, #{sketch => Sketch4, q => MaxQ}).

sum_test(Config) ->
    Module = proplists:get_value(module, Config),
    RelativeError = 0.02,
    Bound = bucket_size(10, RelativeError),
    Sketch = estimate_sketch(Module, lists:seq(1, 100), ?FUNCTION_NAME, RelativeError, Bound),
    Sum = Module:sum(Sketch),
    ?assertEqual(5050, Sum, #{sketch => Sketch, sum => Sum}).

%% Run the property-based test
prop_quantile_error_test(Config) ->
    Module = proplists:get_value(module, Config),
    Opts = proper_opts(1_000_000),
    case proper:counterexample(prop_quantile(Module, ?FUNCTION_NAME), Opts) of
        true ->
            ct:comment("Property check for ~s passed", [Module]);
        [{RelativeError, Sample} | _] ->
            Bound = bucket_size(1 + lists:max(Sample), RelativeError),
            Sketch = estimate_sketch(Module, Sample, ?FUNCTION_NAME, RelativeError, Bound),
            Summary = calculate_summary(Sample),
            Properties = lists:map(
                fun(Q) ->
                    SketchQuantile = Module:quantile(Sketch, Q),
                    ActualQuantile = ddskerl_exact:quantile(Summary, Q),
                    Property =
                        within_relative_error(SketchQuantile, ActualQuantile, RelativeError),
                    {Q, SketchQuantile, ActualQuantile, Property}
                end,
                quantiles()
            ),
            Format = "-properties: ~w~n-sketch: ~p~n-sample: ~p~n",
            Values = [Properties, Sketch, Sample],
            ct:pal(Format, Values),
            ct:fail(
                "Failed with relative error ~p and sample size ~B, see logs for more details",
                [RelativeError, length(Sample)]
            )
    end.

%% Property-based test for quantile error
prop_quantile(Module, T) ->
    ?FORALL(
        {RelativeError, Sample},
        {relative_error(), sample(Module)},
        prop(Module, T, RelativeError, Sample)
    ).

prop(Module, T, RelativeError, Sample) ->
    SampleSize = length(Sample),
    Bound = bucket_size(1 + lists:max(Sample), RelativeError),
    Sketch = estimate_sketch(Module, Sample, T, RelativeError, Bound),
    Summary = calculate_summary(Sample),
    lists:all(
        fun(Q) ->
            check_quantile(Sketch, Summary, Module, RelativeError, SampleSize, Q) andalso
                check_totals(Sketch, Summary, Module) andalso
                check_sums(Sketch, Summary, Module, RelativeError)
        end,
        quantiles()
    ).

check_totals(Sketch, Summary, Module) ->
    Module:total(Sketch) =:= ddskerl_exact:total(Summary).

check_sums(Sketch, Summary, Module, RelativeError) ->
    ExactSum = ddskerl_exact:sum(Summary),
    EstimatedSum = Module:sum(Sketch),
    abs(EstimatedSum - ExactSum) =< RelativeError * ExactSum.

check_quantile(Sketch, Summary, Module, RelativeError, SampleSize, Q) ->
    SketchQuantile = Module:quantile(Sketch, Q),
    ActualQuantile = ddskerl_exact:quantile(Summary, Q),
    within_relative_error(SketchQuantile, ActualQuantile, RelativeError) andalso
        SampleSize =:= Module:total(Sketch).

%% A bucket estimate meets the relative error bound with equality at both ends of
%% the bucket, so a value sitting exactly on a bucket boundary, as `1` always does,
%% leaves the comparison to be decided by floating point rounding. Measured over
%% the whole range of errors the sketches accept, the estimate never overshoots the
%% bound by more than 1.0e-12 relative, so a slack well above that settles it.
within_relative_error(Estimate, Expected, RelativeError) ->
    abs(Estimate - Expected) =< RelativeError * Expected * (1 + 1.0e-9).

estimate_sketch(Module, Sample, T, RelativeError, Bound) ->
    Opts = #{ets_table => T, name => make_ref(), error => RelativeError, bound => Bound},
    Sketch = Module:new(Opts),
    lists:foldl(fun(V, S) -> Module:insert(S, V) end, Sketch, Sample).

calculate_summary(Sample) ->
    Sketch = ddskerl_exact:new(),
    lists:foldl(fun(V, S) -> ddskerl_exact:insert(S, V) end, Sketch, Sample).

proper_opts(MaxSize) ->
    [
        quiet,
        noshrink,
        long_result,
        {start_size, 5},
        {max_size, MaxSize},
        {numtests, 100},
        {numworkers, erlang:system_info(schedulers_online)}
    ].

pos_real() ->
    union([pos_integer(), float(0.0000001, inf)]).

relative_error() ->
    float(0.001, 0.999999).

bucket_size(Max, Err) ->
    ceil(math:log2(Max) * (1.0 / math:log2((1 + Err) / (1 - Err)))).

%% Non emty list of arbitrarily big positive integers and floats
sample(Module) when ddskerl_std =:= Module; ddskerl_bound =:= Module ->
    non_empty(list(pos_real()));
sample(Module) when ddskerl_counters =:= Module; ddskerl_ets =:= Module ->
    non_empty(list(pos_integer())).

quantiles() ->
    [0.0, 0.5, 0.60, 0.75, 0.85, 0.90, 0.95, 0.96, 0.97, 0.98, 0.99, 0.999, 1.0].

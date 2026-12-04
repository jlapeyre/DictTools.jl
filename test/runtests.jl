using DictTools
using DictTools: _AbstractDict, _insert!, _set!, empty_or_similar, collect_sparse
using Dictionaries: Dictionary, IndexError

using Test
using ZChop: ZChop, zchop, zchop!, nchop, nchop!

include("test_jet.jl")
include("test_aqua.jl")
include("test_interface.jl")

@testset "collect_sparse, map_keys" begin
    d = Dictionary([2, 4, 6], [1.0, 2.0, 3.1])
    v = collect_sparse(d)
    @test v == [0.0, 1.0, 0.0, 2.0, 0.0, 3.1]
    @test collect_sparse(Dictionary{Int, Int}()) == Int[]
    @test collect_sparse(Dictionary{Int, Int}(); transform = x -> x + 1) isa Vector{Int}
    @test_throws DomainError collect_sparse(Dictionary([0, 2], [1.0, 2.0]))
    @test_throws DomainError collect_sparse(Dictionary([1, 2], [1.0, 2.0]); transform = x -> x - 1)
    # Element type is promoted. Values are not converted to the type of the neutral element.
    @test collect_sparse(Dictionary([1, 3], [1.5, 2.0]); neutral_element=Val(7)) == [1.5, 7.0, 2.0]
    @test collect_sparse(Dictionary([1, 3], [1.5, 2.0]); neutral_element=7) == [1.5, 7.0, 2.0]
    @test collect_sparse(Dictionary([1, 3], [1, 2]); max_ind=4) == [1, 0, 2, 0]
    v = collect_sparse(d; neutral_element=Val(7.2))
    @test v == [7.2, 1.0, 7.2, 2.0, 7.2, 3.1]
    v = collect_sparse(d; transform = x -> x + 1)
    @test v == [0.0, 0.0, 1.0, 0.0, 2.0, 0.0, 3.1]

    d = Dictionary([2, 4, 5, 6, 7], [9, 9, 3, 9, 7])
    dm = map_keys(d, iseven)
    @test dm == Dictionary([true, false], [27, 10])
    @test map_keys(Dictionary{Int, Int}(), iseven) == Dictionary{Bool, Int}()
    @test map_keys!(zeros(Int, 2), d, k -> 1 + iseven(k)) == [10, 27]
    dd = Dict(2 => 9, 4 => 9, 5 => 3, 6 => 9, 7 => 7)
    @test map_keys(dd, iseven) == Dict(true => 27, false => 10)
    @test map_keys(dd, iseven) isa Dict{Bool, Int}
    @test map_keys(Dict{Int, Int}(), iseven) == Dict{Bool, Int}()
    dm = map_keys!(Dictionary{Bool, Int}(), dd, iseven)
    @test dm[true] == 27 && dm[false] == 10 && length(dm) == 2
    @test map_keys(dd, iseven, max) == Dict(true => 9, false => 7)
    # combine_func that always throws: value type must not be Union{}
    @test map_keys(dd, k -> k + 100, (a, b) -> error("collision")) == Dict(k + 100 => v for (k, v) in dd)
    @test_throws ErrorException map_keys(dd, iseven, (a, b) -> error("collision"))
    @test map_keys(Dictionary([1, 2], [1, 2]), iseven, /) isa Dictionary{Bool, Float64}
    dc = Dict(1 => 10)
    @test combine_values!(dc, -, 1, 3) === dc
    @test dc == Dict(1 => -7)  # combine_func(val, old_val)
    combine_values!(dc, -, 2, 3, 100)
    @test dc[2] == 100
end

@testset "DictTools.jl" begin

    @test Dict{Int, String} <: _AbstractDict{Int, String}
    @test !(Dict{Int, String} <: _AbstractDict{Int, Int})
    @test Dictionary{Int, String} <: _AbstractDict{Int, String}
    @test !(Dictionary{Int, String} <: _AbstractDict{Int, Int})

    items = [0, 1, 2, 0, 1]
    for DT in (Dictionary, Dict)
        cm = count_map(DT, items)
        # DT([0, 1, 2], [2, 2, 1]) ; disabled this because piracy
        exp_cm = DictTools.construct(DT, [0, 1, 2], [2, 2, 1])
        @test cm == exp_cm
        @test count_map(DT, tuple(items...)) == exp_cm
        @test count_map(DT, (x for x in items)) == exp_cm
        @test normalize(cm) == DictTools.construct(DT, [0,1,2], [0.4, 0.4, 0.2])
        add_counts!(cm, [0, 1, 2])
        @test cm == DictTools.construct(DT, [0, 1, 2], [3, 3, 2])
        add_counts!(cm, [0, 1], 3)
        @test cm == DictTools.construct(DT, [0, 1, 2], [6, 6, 2])

        cm2 = count_map(DT, items, iseven)
        exp_cm2 = DictTools.construct(DT, [0, 2], [2, 1])
        @test cm2 == exp_cm2

        @test count_map(DT, Int[]) == DT{Int, Int}()
        @test count_map(DT, Int[]) isa DT{Int, Int}
        # Key types are widened, not converted
        cm = count_map(DT, Any[1, 2.5, 2.5, 1])
        @test cm isa DT{Real, Int}
        @test cm == DictTools.construct(DT, Real[1, 2.5], [2, 2])
        @test count_map(DT, (1, "a", 1)) isa DT{Any, Int}
        @test count_map(DT, (x for x in Any[1, 2, 1])) == DictTools.construct(DT, [1, 2], [2, 1])
        @test count_map(DT, (x for x in Any[1, 2, 1])) isa DT{Int, Int}
        @test count_map(DT, Any[]) isa DT{Any, Int}
        @inferred count_map(DT, [1, 2, 2])
        # Filtered keys do not widen
        @test count_map(DT, Any[1, 2.5, 3], x -> x isa Int) isa DT{Int, Int}
        @test count_map(DT, "abracadabra", !=('a')) == DictTools.construct(DT, collect("brcd"), [2, 2, 1, 1])
        @test update_map(DT, items, x -> 2x, 1) == DictTools.construct(DT, [0, 1, 2], [2, 2, 1])

        d = DictTools.construct(DT, ["a"], [1])
        @test update!(d, "a", x -> x + 10, 0) === d
        @test update!(d, "b", x -> x + 10, 0) === d
        @test d == DictTools.construct(DT, ["a", "b"], [11, 0])
        @test add_count!(d, "b") === d
        @test d["b"] == 1
        add_count!(d, "c", 3)
        @test d["c"] == 3
        @test_throws MethodError update!(d, 1, x -> x + 1, 0) # key can not be converted

        # Keys of type Any: one key is one key, even if it is a collection
        da = DT{Any, Int}()
        add_count!(da, [1, 2])
        @test da == DictTools.construct(DT, Any[[1, 2]], [1])
        add_counts!(da, [1, 2])
        @test da == DictTools.construct(DT, Any[[1, 2], 1, 2], [1, 1, 1])
        # Key is converted to the key type
        df = DT{Float64, Int}()
        add_count!(df, 1)
        @test df == DictTools.construct(DT, [1.0], [1])
    end

    ks = ["a", "b", "d"]
    vs = [1.0, 2.0, 3.0]
    d1 = construct(Dict, ks, vs)
    d2 = construct(Dictionary, ks, vs)
    _insert!(d1, "c", 4.0)
    @test d1["c"] === 4.0
    _insert!(d2, "c", 4.0)
    @test d2["c"] === 4.0
    v = [1.0, 2.0, 0.0, 3.0]
    _insert!(v, 3, 4.0)
    @test v[3] === 4.0

    _set!(d1, "c", 5.0)
    @test d1["c"] === 5.0
    _set!(d2, "c", 5.0)
    @test d2["c"] === 5.0
    _set!(v, 3, 5.0)
    @test v[3] === 5.0

    @test_throws IndexError _insert!(d2, "c", 4.0)

    d1_e = empty_or_similar(d1, keytype(d1), valtype(d1))
    @test isempty(d1_e)
    @test isa(d1_e, Dict{String, Float64})
    d2_e = empty_or_similar(d2, keytype(d2), valtype(d2))
    @test ! isempty(d2_e)
    @test isa(d2_e, Dictionary{String, Float64})
    v_e = empty_or_similar(v, Int, eltype(v))
    @test ! isempty(v_e)
    @test isa(v_e, Vector{Float64})
end

@testset "AbstractVector counters" begin
    v = zeros(Int, 3)
    @test add_counts!(v, [1, 1, 3]) === v
    @test v == [2, 0, 1]
    add_counts!(v, [2], 5)
    @test v == [2, 5, 1]
    @test add_count!(v, 3) === v
    @test v == [2, 5, 2]
    @test update!(v, 1, x -> 10x) === v
    @test v == [20, 5, 2]
    @test_throws BoundsError add_count!(v, 4)
    @test normalize([1, 3]) == [0.25, 0.75]
    w = [1.0, 3.0]
    DictTools.normalize!(w)
    @test w == [0.25, 0.75]
end

@testset "misc" begin
    @test baretype(Dict{Int, String}) === Dict
    @test baretype(Dictionary{Int, String}) === Dictionary
    @test baretypeof([1]) === Array
    d = Dictionary([1, 2], [1.0, 3.0])
    DictTools.normalize!(d)
    @test d == Dictionary([1, 2], [0.25, 0.75])
end

@testset "ZChop" begin
    d = Dictionary([1, 2], [1e-20, 1.0])
    @test zchop(d) == Dictionary([1, 2], [0.0, 1.0])
    @test d == Dictionary([1, 2], [1e-20, 1.0]) # not modified
    @test nchop(Dictionary([1], [1.23456]); digits=2) == Dictionary([1], [1.23])
    @test zchop!(d) === d
    @test d == Dictionary([1, 2], [0.0, 1.0])
    d = Dictionary([1], [1.23456])
    @test nchop!(d; digits=2) === d
    @test d == Dictionary([1], [1.23])
    # eps given explicitly. This must not be ambiguous with ZChop 0.3's zchop(x::Any, eps::Real)
    @test zchop(Dictionary([1, 2], [1e-3, 1.0]), 1e-2) == Dictionary([1, 2], [0.0, 1.0])
    d = Dictionary([1, 2], [1e-3, 1.0])
    @test zchop!(d, 1e-2) === d
    @test d == Dictionary([1, 2], [0.0, 1.0])
    @test nchop(Dictionary([1], [1.23456]), RoundDown; digits=1) == Dictionary([1], [1.2])
end

# Features of ZChop 1 only
@testset "ZChop 1" begin
    if pkgversion(ZChop) >= v"1"
        @test zchop(Dictionary([1, 2], [1e-20, 1.0]), nothing) == Dictionary([1, 2], [0.0, 1.0])
        # rtol is relative to the largest value
        @test zchop(Dictionary([1, 2], [1e-3, 1e3]); rtol=1e-5) == Dictionary([1, 2], [0.0, 1e3])
        # The result does not share keys with the input
        d = Dictionary([1, 2], [1e-20, 1.0])
        dz = zchop(d)
        insert!(dz, 3, 1.0)
        @test !haskey(d, 3)
        # Nested in an array
        @test zchop([Dictionary([1], [1e-20])]) == [Dictionary([1], [0.0])]
    end
end

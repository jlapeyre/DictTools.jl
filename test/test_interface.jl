# Test that the common interface works the same way for many kinds of dictionary.

using Test
using DictTools
using Dictionaries: Dictionaries, Dictionary, UnorderedDictionary, ArrayDictionary, IndexError
using OrderedCollections: OrderedDict, LittleDict

const DICT_TYPES = (Dict, IdDict, OrderedDict, LittleDict, Dictionary, UnorderedDictionary, ArrayDictionary)

# `empty` for `LittleDict` returns a `Dict`. So, functions that make a new dictionary with `empty` do too.
same_kind(d, T) = d isa T || (T === LittleDict && d isa Dict)

@testset "common interface: $T" for T in DICT_TYPES
    mk() = construct(T, ["a", "b", "c"], [1, 2, 3])

    @testset "construct" begin
        d = mk()
        @test d isa T
        @test d["c"] == 3
        @test construct(T, Dict("x" => 1)) == construct(T, ["x"], [1])
        @test construct(Dict, mk()) == Dict("a" => 1, "b" => 2, "c" => 3)
        @test construct(Dictionary, mk()) isa Dictionary{String, Int}
    end

    @testset "dictequal" begin
        @test dictequal(mk(), construct(T, ["c", "b", "a"], [3, 2, 1]))
        @test !dictequal(mk(), construct(T, ["a", "b"], [1, 2]))
        @test !dictequal(mk(), construct(T, ["a", "b", "c"], [1, 2, 4]))
        @test !dictequal(mk(), construct(T, ["a", "b", "z"], [1, 2, 3]))
        @test dictequal(mk(), Dict("a" => 1, "b" => 2, "c" => 3))
        @test dictequal(mk(), Dictionary(["c", "a", "b"], [3, 1, 2]))
    end

    @testset "setvalue!, insertnew!" begin
        d = mk()
        @test setvalue!(d, "a", 10) === d
        @test setvalue!(d, "z", 26) === d
        @test dictequal(d, Dict("a" => 10, "b" => 2, "c" => 3, "z" => 26))
        @test insertnew!(d, "y", 25) === d
        @test d["y"] == 25
        @test_throws IndexError insertnew!(d, "a", 0)
        @test d["a"] == 10
    end

    @testset "deletekey!, popkey!" begin
        d = mk()
        @test deletekey!(d, "a") === d
        @test !haskey(d, "a")
        @test deletekey!(d, "a") === d  # not present: no error
        @test length(d) == 2
        @test popkey!(d, "b") == 2
        @test !haskey(d, "b")
        @test_throws KeyError popkey!(d, "b")
        @test popkey!(d, "b", 0) == 0
        @test popkey!(d, "c", 0) == 3
        @test isempty(d)
    end

    @testset "mapvalues, filtervalues, filterkeys" begin
        d = mk()
        m = mapvalues(v -> v / 2, d)
        @test same_kind(m, T)
        @test dictequal(m, Dict("a" => 0.5, "b" => 1.0, "c" => 1.5))
        @test valtype(m) == Float64
        if T in (OrderedDict, Dictionary, ArrayDictionary)
            @test collect(keys(m)) == collect(keys(d))  # order is kept for ordered kinds
        end
        setvalue!(m, "z", 0.0)
        @test !haskey(d, "z")  # result is independent of `d`
        @test isempty(mapvalues(identity, construct(T, String[], Int[])))

        f = filtervalues(isodd, d)
        @test same_kind(f, T) || f isa T
        @test dictequal(f, Dict("a" => 1, "c" => 3))
        f = filterkeys(!=("b"), d)
        @test dictequal(f, Dict("a" => 1, "c" => 3))
        @test dictequal(d, Dict("a" => 1, "b" => 2, "c" => 3))  # `d` is not modified
    end

    @testset "update!, counts" begin
        d = mk()
        @test update!(d, "a", x -> x + 1, 0) === d
        update!(d, "z", x -> x + 1, 0)
        @test d["a"] == 2 && d["z"] == 0
        add_count!(d, "z")
        add_counts!(d, ["z", "y"])
        @test d["z"] == 2 && d["y"] == 1
        c = count_map(T, "abca")
        @test c isa T
        @test dictequal(c, Dict('a' => 2, 'b' => 1, 'c' => 1))
        @test dictequal(update_map(T, "aab", x -> 2x, 1), Dict('a' => 2, 'b' => 1))
    end

    @testset "normalize, map_keys, combine_values!" begin
        n = normalize(mk())
        @test same_kind(n, T)
        @test dictequal(n, Dict("a" => 1/6, "b" => 2/6, "c" => 3/6))
        d = construct(T, ["a", "b"], [1.0, 3.0])
        DictTools.normalize!(d)
        @test dictequal(d, Dict("a" => 0.25, "b" => 0.75))

        m = map_keys(mk(), ==("a"))
        @test same_kind(m, T)
        @test dictequal(m, Dict(true => 1, false => 5))
        m = map_keys!(T{Bool, Int}(), mk(), ==("a"))
        @test dictequal(m, Dict(true => 1, false => 5))

        d = mk()
        @test combine_values!(d, +, "a", 5) === d
        @test d["a"] == 6
        combine_values!(d, +, "z", 5)
        @test d["z"] == 5
    end
end

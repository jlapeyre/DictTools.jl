# DictTools

[![Build Status](https://github.com/jlapeyre/DictTools.jl/actions/workflows/CI.yml/badge.svg?branch=main)](https://github.com/jlapeyre/DictTools.jl/actions/workflows/CI.yml?query=branch%3Amain)
[![Coverage](https://codecov.io/gh/jlapeyre/DictTools.jl/branch/main/graph/badge.svg)](https://codecov.io/gh/jlapeyre/DictTools.jl)
[![Aqua QA](https://raw.githubusercontent.com/JuliaTesting/Aqua.jl/master/badge.svg)](https://github.com/JuliaTesting/Aqua.jl)
[![JET QA](https://img.shields.io/badge/JET.jl-%E2%9C%88%EF%B8%8F-%23aa4444)](https://github.com/aviatesk/JET.jl)
[![deps](https://juliahub.com/docs/DictTools/deps.svg)](https://juliahub.com/ui/Packages/DictTools/2Dg1l?t=2)
[![version](https://juliahub.com/docs/DictTools/version.svg)](https://juliahub.com/ui/Packages/DictTools/2Dg1l)

Tools for working with `Dict` and [`Dictionaries.Dictionary`](https://github.com/andyferris/Dictionaries.jl),
mostly through a common interface. The main features are counting items (`count_map`, `add_counts!`)
and updating values with a function (`update!`, `update_map`).
Some functions also accept an `AbstractVector`, treating its indices as keys.

Docstrings are more complete than what appears below.

## Counting

`count_map([T=Dictionary], itr, filt = x -> true)` returns a dictionary of type `T` (`Dictionary` or `Dict`) counting the
number of times each item in `itr` occurs. Only items for which `filt` returns `true` are counted.

```julia
julia> using DictTools, Dictionaries

julia> count_map([1, 2, 2, 3, 3, 3])
3-element Dictionary{Int64, Int64}
 1 │ 1
 2 │ 2
 3 │ 3

julia> count_map(Dict, "abracadabra", !=('a'))
Dict{Char, Int64} with 4 entries:
  'r' => 2
  'c' => 1
  'b' => 2
  'd' => 1
```

`count_map` differs from `StatsBase.countmap` in a few ways.

* It accepts any iterable. `countmap` first collects an iterable of unknown length.
* It supports both `Dict` and `Dictionary`.
* It is built on `update!`, which updates values with a function.
* It does not use radix sort to optimize the case that the data are `Int`s.

`add_counts!(counter, keys, ncounts = 1)` adds `ncounts` counts to `counter` for each key in `keys`.
`add_count!(counter, key, ncounts = 1)` adds counts for a single key.
`counter` may be a `Dict`, a `Dictionary`, or an `AbstractVector` indexed by `Int` keys.
Both return `counter`.

`normalize(counter)` returns a copy of `counter` with values divided by their sum, converting a histogram to a probability distribution.
`DictTools.normalize!(counter)` does the same in place. Note that `normalize` is also exported by `LinearAlgebra`,
so if you use both, you must qualify it as `DictTools.normalize`.

## Updating values

* `update!(dict, key, func, default)`: if `dict` has `key`, replace its value `v` by `func(v)`. Otherwise, insert `default`.
  Return `dict`. To update many keys, call it for each key, for example `foreach(k -> update!(dict, k, func, default), keys)`.
* `update_map([T=Dictionary], keys, func, default, filt = x -> true)`: like `count_map`, but using `func` and `default`
  rather than incrementing and `1`.

The specialized methods for `Dict` and `Dictionary` are faster than the naive `haskey` / `getindex` / `setindex!`.

## A common interface to `Dict` and `Dictionary`

In general, it is often not worth the trouble to support both `Dict` and `Dictionary` with a single interface.
But, sometimes it is, and these tools can be useful.

* `_AbstractDict{K, V}`: `Union{AbstractDict{K, V}, AbstractDictionary{K, V}}`. The leading `_` does not
  mean that it is private; it distinguishes the name from `AbstractDict`.
* `_Dict{K, V}`: `Union{Dict{K, V}, Dictionary{K, V}}`.
* `construct(T, keys, vals)`: construct a `Dict` or a `Dictionary` from keys and values.
  This avoids the type piracy `Base.Dict(keys, vals) = Dict(zip(keys, vals))`.
* `baretype(T)`, `baretypeof(x)`: the type `T` (or the type of `x`) with parameters removed, for example `Dict`.

## Mapping keys and combining values

* `map_keys(dict, keymap_func, combine_func = +)`: return a dictionary (`Dict` or `Dictionary`, the same as `dict`) whose keys are the images of the keys of `dict`
  under `keymap_func`. Values whose keys have the same image are combined with `combine_func`.
  If `dict` represents a probability distribution, and `keymap_func` is many-to-one, this computes a marginal distribution.
  `map_keys!(dest, dict, keymap_func, combine_func = +)` writes into `dest`.
* `combine_values!(dest, combine_func, key, val)`: if `dest` has `key`, replace its value `v` with `combine_func(val, v)`.
  Otherwise, insert `val`.

```julia
julia> map_keys(Dictionary([2, 4, 5, 6, 7], [9, 9, 3, 9, 7]), iseven)
2-element Dictionary{Bool, Int64}
  true │ 27
 false │ 10
```

## Functions for `Dictionary` only

* `collect_sparse(dict)`: convert `dict`, representing a sparse vector, to a dense `Vector`.
* Methods of `zchop`, `zchop!`, `nchop`, `nchop!` from [ZChop.jl](https://github.com/jlapeyre/ZChop.jl) (version 0.3 or 1)
  for `Dictionary`. These act on the values. They are in a package extension, loaded when you load ZChop.

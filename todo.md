# To do

Ideas and deferred work for DictTools. (We keep this file rather than opening issues.)

## Sparse array view of a `Dictionary`

Removed in 0.3.0. The last version is in `src/dok.jl` in DictTools 0.2.4 (`git show v0.2.4:src/dok.jl`).

`SparseArray{T, N}` wrapped a `Dictionary` whose keys map, through a function `transform_key`, to `Int` indices.
It supported `size`, `collect` (via `collect_sparse`), `nnz`, and `getindex`. Only `N = 1` (`SparseVector`) was implemented.

Problems to solve before bringing it back:

* `getindex` took a key of the dictionary, not an array index. These differ when `transform_key` is not `identity`.
  A real `AbstractArray` needs the inverse map from index to key. Store it, or require keys to be indices.
* The names `SparseVector` and `nnz` collide with the `SparseArrays` standard library. If this is brought back,
  `nnz` should probably extend `SparseArrays.nnz` in a package extension rather than define a new function,
  and the type needs a different name. Or consider whether an existing package (for example a
  dictionary-of-keys sparse array package) already does this.
* The neutral (fill) element was stored as a type parameter, so it had to be an `isbits` value.

## `count_map` for integers

`StatsBase.countmap` uses radix sort for large arrays of integers. Consider a similar fast path.

## Gaps in the common interface found while writing the examples

* **In-place filter.** `filter!(f, ::Dict)` passes pairs, `filter!(f, ::Dictionary)` passes values.
  Add `filtervalues!` and `filterkeys!`. (Examples 03, 06 work around this.)
* **Grouping.** `update!(d, k, v -> push!(v, x), [x])` appears three times (invert, adjacency lists,
  components). Consider `push_value!(d, k, x)` or `group_map(f, itr)`.
* **A new dictionary like `d` from keys and values.** `construct(baretypeof(d), ks, vs)` is awkward.
  Consider `construct(d, ks, vs)`.
* **Sort by value / top entries.** `sort!(collect(pairs(d)); by=last, rev=true)` is repeated.
* **Ordered or not.** No way to ask whether a dictionary keeps insertion order (example 05).
* `empty(::LittleDict)` returns a `Dict` (OrderedCollections), so results built with `empty` change kind.

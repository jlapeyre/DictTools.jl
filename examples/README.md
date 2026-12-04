# Examples

Run an example from the repository root:

```
julia --startup-file=no --project=examples -e 'using Pkg; Pkg.develop(path="."); Pkg.instantiate()'
julia --startup-file=no --project=examples examples/01_differences.jl
```

* `01_differences.jl`: where `Dict` and `Dictionary` differ, and the DictTools function that works for both.
* `02_word_counts.jl`: count words, most common words, frequencies, combine word forms with `map_keys`.
* `03_generic_functions.jl`: functions written once (invert, top entries, rename keys, ...) run on four kinds of dictionary.
* `04_distributions.jl`: probability distributions: marginals, conditionals, bitstring measurement counts.
* `05_bounded_cache.jl`: a memoizing cache with eviction, generic over the dictionary type.
* `06_inventory.jl`: stock and prices with `add_count!`, `combine_values!`, `mapvalues`, `popkey!`.
* `07_graph.jl`: adjacency lists, degrees, connected components.
* `08_sparse_vectors.jl`: a `Dictionary` as a sparse vector, `collect_sparse`, and `zchop` from ZChop.

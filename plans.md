# Plans for DictTools

Release 0.2.4 cleaned up packaging, tests, CI, and docs, and fixed bugs without changing the API.
The items below change the API, so they go in a breaking release (0.3.0).

## Move ZChop support for `Dictionary` to an extension of ZChop

DictTools adds methods for `Dictionary` to two private functions in ZChop 0.3:

* `ZChop._copy(d::Dictionary)`: ZChop's non-mutating `zchop` and `nchop` copy the input with `_copy`,
  then modify the copy in place with `applyf!`.
* `ZChop.applyf!(func, d::Dictionary, ...)`: apply `func` to each value. The method here works on the
  underlying values vector directly, which is much faster than the generic fallback.

Problems:

* These are type piracy: DictTools owns neither the functions nor `Dictionary`. Aqua's piracy test is
  marked broken because of them.
* ZChop 1.0 removes `_copy` and `applyf!`. DictTools then fails to load with
  `UndefVarError: _copy not defined in ZChop`. This is why ZChop compat is still `"0.3"`.

Plan: add a package extension `ZChopDictionariesExt` to ZChop (weak dependency on Dictionaries). It defines
`zchop`, `zchop!`, `nchop`, `nchop!` for `AbstractDictionary`, using the ZChop 1.0 interface ("to support
a new type, add methods to `zchop` and `nchop`"). Then remove the ZChop methods and the ZChop dependency
from DictTools. ZChop 1.0 requires Julia 1.10, which DictTools already requires.

## API changes

* **One key or many keys.** `update!(dict, x, ...)` and `add_counts!(dict, x)` treat `x` as a single key if it is
  of the key type of `dict`, and otherwise as an iterable of keys. This fails silently when the key type is
  `Any` or when keys are themselves collections. For example `add_counts!(Dict{Any,Int}(), [1, 2])` inserts the
  single key `[1, 2]`. Use separate functions (or methods distinguished by something other than the key type).
* **Return values.** `update!` with a single key returns the new value (or `nothing` if filtered), but with many
  keys returns the dictionary. Make these consistent, probably returning the dictionary.
* **Key type from mixed input.** For an iterable whose `eltype` is not concrete, `count_map` takes the key type
  from the first element and converts the rest. `count_map(Any[1, 2.0])` gives `Dictionary{Int,Int}`, and
  `count_map(Any[1, 2.5])` throws `InexactError`. Consider using `eltype`, or widening as needed.
* **Name collisions with exports.** `normalize` collides with `LinearAlgebra.normalize`. `SparseVector` and `nnz`
  collide with `SparseArrays`. Consider not exporting them, or renaming them.
* **`SparseArray`.** Partially implemented. `getindex` takes a key of the dictionary rather than an array index,
  which differs when `transform_key` is not `identity`. No inverse of `transform_key` is stored, so the array
  interface can not really be implemented. Either finish it (store the inverse map) or remove it.
* **`Dictionary`-only functions.** `map_keys`, `map_keys!` (destination), and `combine_values!` support only `Dictionary`
  (and `AbstractVector` destinations). Add methods for `Dict` so that the common interface is more complete.
* **`collect_sparse` keyword `neutral_element`** has the same name as the exported function `neutral_element`.
* **`baretype`, `baretypeof`.** The docstring says there are better solutions. Consider deprecating.

## Internals

* `update!` for `Dict` uses `Base.ht_keyindex2!` and `Base._setindex!`. These are internal, and may change in a
  future version of Julia. (They still work in Julia 1.13.)
* Several functions use the internal fields `Dictionary.values` and `Dictionary.indices.values`.
  (They still work in Dictionaries 0.4.6.)

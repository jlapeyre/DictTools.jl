# Plans for DictTools

Release 0.2.4 cleaned up packaging, tests, CI, and docs, and fixed bugs without changing the API.
The items below change the API, so they go in a breaking release (0.3.0).

## ZChop support for `Dictionary`: done

Moved to the package extension `DictToolsZChopExt` in DictTools, using the public ZChop 1.0 interface.
ZChop is now a weak dependency. (We decided DictTools, not ZChop, should hold the extension, so that ZChop
does not depend on DictTools.) Registering DictTools 0.3.0 must wait until ZChop 1.0 is registered.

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
  collided with `SparseArrays`; they are removed with `SparseArray`.
* **`SparseArray`.** Removed. See todo.md.
* **`Dictionary`-only functions.** `map_keys`, `map_keys!` (destination), and `combine_values!` support only `Dictionary`
  (and `AbstractVector` destinations). Add methods for `Dict` so that the common interface is more complete.
* **`collect_sparse` keyword `neutral_element`** has the same name as the exported function `neutral_element`.
* **`baretype`, `baretypeof`.** The docstring says there are better solutions. Consider deprecating.

## Internals

* `update!` for `Dict` uses `Base.ht_keyindex2!` and `Base._setindex!`. These are internal, and may change in a
  future version of Julia. (They still work in Julia 1.13.)
* Several functions use the internal fields `Dictionary.values` and `Dictionary.indices.values`.
  (They still work in Dictionaries 0.4.6.)

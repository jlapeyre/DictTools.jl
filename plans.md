# Plans for DictTools

Release 0.2.4 cleaned up packaging, tests, CI, and docs, and fixed bugs without changing the API.
The items below change the API, so they go in a breaking release (0.3.0).

## ZChop support for `Dictionary`: done

Moved to the package extension `DictToolsZChopExt` in DictTools. It adds methods only to the public
functions `zchop`, `zchop!`, `nchop`, `nchop!`, so it works with ZChop 0.3 and 1.
ZChop is now a weak dependency. (We decided DictTools, not ZChop, should hold the extension, so that ZChop
does not depend on DictTools.)

## API changes

* **One key or many keys.** Done. `update!` takes one key and returns the dictionary, as `setindex!` and
  `insert!` do. `add_count!` adds to one key, `add_counts!` to each key in an iterable; the name, not the key
  type, decides. `filt` remains only on `count_map` and `update_map`. A convenient many-key form of `update!`
  could be added later.
* **Return values.** Done: `update!`, `add_count!`, `add_counts!` return the container.
* **Key type from mixed input.** Done: the key type is widened as needed, as `collect` does.
* **Name collisions with exports.** Decided: keep exporting `normalize`, though it collides with
  `LinearAlgebra.normalize`. It is a different operation (divide by the sum, not scale to unit 2-norm), so it
  should not extend that function, and resolving a collision is up to the caller. `SparseVector` and `nnz`
  collided with `SparseArrays`; they are removed with `SparseArray`.
* **`SparseArray`.** Removed. See todo.md.
* **`Dictionary`-only functions.** Done: `map_keys`, `map_keys!`, and `combine_values!` support `Dict` too.
* **`collect_sparse` keyword `neutral_element`.** Resolved: the function `neutral_element` is removed with `SparseArray`.
* **`baretype`, `baretypeof`.** The docstring says there are better solutions. Consider deprecating.

## Internals

* `update!` for `Dict` uses `Base.ht_keyindex2!` and `Base._setindex!`. These are internal, and may change in a
  future version of Julia. (They still work in Julia 1.13.)
* Several functions use the internal fields `Dictionary.values` and `Dictionary.indices.values`.
  (They still work in Dictionaries 0.4.6.)

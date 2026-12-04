# A `Dictionary` as a sparse vector: index => value, with missing indices meaning zero.

using DictTools
using Dictionaries: Dictionary
using ZChop: zchop, zchop!  # Loading ZChop loads methods of `zchop` and `nchop` for `Dictionary`

# Sparse vectors from a few nonzero entries.
x = Dictionary([2, 5, 9], [1.0, -2.0, 0.5])
y = Dictionary([5, 7], [2.0, 3.0])

# Sparse vector addition. `mergewith` works the same way for `Dict` and `Dictionary`.
z = mergewith(+, x, y)
println("x + y (sparse): ", z)
println("x + y (dense):  ", collect_sparse(z))

# Scaling, and the dot product.
println("3x:  ", mapvalues(v -> 3v, x))
dot(a, b) = sum(v * get(b, k, zero(v)) for (k, v) in pairs(a); init=0.0)
println("x⋅y: ", dot(x, y))

# Cancellation can leave entries that are zero, or tiny because of rounding.
w = mergewith(+, x, Dictionary([5, 2], [2.0, -1.0 + 1e-16]))
println("x + (-x mostly): ", w)
println("zchop:           ", zchop(w))
# Drop the zero entries, keeping the vector sparse.
println("drop zeros:      ", filtervalues(!iszero, zchop(w)))

# Keys that are not `Int` indices: transform them to indices for `collect_sparse`.
# Here the keys are letters, and the index is the position in the alphabet.
letters = count_map(Dictionary, "mississippi")
println("letter counts: ", letters)
dense = collect_sparse(letters; transform = c -> c - 'a' + 1, max_ind = 26)
println("dense, by alphabet position: ", dense)

# A histogram of values in bins: map each value to the index of its bin with `map_keys`.
data = [0.12, 0.35, 0.37, 0.61, 0.64, 0.66, 0.91]
bins = map_keys(count_map(data), v -> floor(Int, 10v) + 1)
println("bin counts (sparse): ", bins)
println("bin counts (dense):  ", collect_sparse(bins; max_ind = 10))

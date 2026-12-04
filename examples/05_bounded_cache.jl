# A memoizing cache with a maximum size, written once for any kind of dictionary.
#
# When the cache is full, the oldest entry is evicted. This needs a dictionary that keeps
# insertion order, such as `OrderedDict` or `Dictionary`. With a `Dict`, the code still runs,
# but an arbitrary entry is evicted.

using DictTools
using Dictionaries: Dictionary
using OrderedCollections: OrderedDict

mutable struct BoundedCache{D}
    store::D
    maxsize::Int
    hits::Int
    misses::Int
end

BoundedCache(store, maxsize) = BoundedCache(store, maxsize, 0, 0)

# Return the cached value for `key`, or compute it with `f()` and cache it.
function cached!(f, c::BoundedCache, key)
    val = get(c.store, key, nothing)
    if val !== nothing
        c.hits += 1
        return val
    end
    c.misses += 1
    val = f()
    if length(c.store) >= c.maxsize
        popkey!(c.store, first(keys(c.store)))  # evict the oldest entry
    end
    insertnew!(c.store, key, val)
    return val
end

# An expensive function, cached.
function slow_square(c, x)
    return cached!(c, x) do
        sleep(0.001)
        x^2
    end
end

requests = [1, 2, 3, 1, 2, 4, 5, 1, 6, 2, 1, 7, 1]

for store in (OrderedDict{Int, Int}(), Dictionary{Int, Int}(), Dict{Int, Int}())
    c = BoundedCache(store, 3)
    results = [slow_square(c, x) for x in requests]
    println(rpad(string(nameof(typeof(store))), 12), " hits = ", c.hits, ", misses = ", c.misses,
            ", cached keys = ", collect(keys(c.store)))
end

# Note: `get(d, key, nothing)` is used to look up `key` once. `get!(f, d, key)` would be simpler,
# but there is no way to evict an entry before inserting with `get!`.

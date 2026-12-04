# Write a function once, and use it with any kind of dictionary.
#
# The functions below use only operations that work the same way for `AbstractDict`
# (`Dict`, `IdDict`, `OrderedDict`, ...) and `AbstractDictionary` (`Dictionary`, ...).

using DictTools
using Dictionaries: Dictionary, UnorderedDictionary
using OrderedCollections: OrderedDict

# Invert a dictionary: map each value to the keys that have it.
# The result is the same kind of dictionary as `d`, made with `empty`.
function invert(d)
    out = empty(d, valtype(d), Vector{keytype(d)})
    for (k, v) in pairs(d)
        # A new vector `[k]` is made for each new value.
        update!(out, v, ks -> push!(ks, k), [k])
    end
    return out
end

# Keep only the `n` entries with the largest values, in decreasing order of value.
function top_entries(d, n)
    ps = first(sort!(collect(pairs(d)); by=last, rev=true), n)
    return construct(DictTools.baretypeof(d), first.(ps), last.(ps))
end

# Scale values so that the largest is 1.
scale_to_max(d) = (m = maximum(values(d)); mapvalues(v -> v / m, d))

# Rename keys with a function. Error if two keys get the same name.
rename_keys(d, f) = map_keys(d, f, (a, b) -> error("two keys renamed to the same key"))

# Remove entries in place, if their value fails a test.
function remove_values!(test, d)
    for k in collect(keys(filtervalues(!test, d)))
        deletekey!(d, k)
    end
    return d
end

scores = [("ann", 7), ("bob", 3), ("cy", 7), ("dee", 9), ("eve", 3)]

for T in (Dict, OrderedDict, Dictionary, UnorderedDictionary)
    d = construct(T, first.(scores), last.(scores))
    println("==== ", T)
    println("invert:         ", invert(d))
    println("top 2:          ", top_entries(d, 2))
    println("scale_to_max:   ", scale_to_max(d))
    println("rename_keys:    ", rename_keys(d, uppercase))
    println("remove_values!: ", remove_values!(>(5), copy(d)))
end

# The trap that these functions avoid: destructuring the iteration of `d` works for a `Dict`,
# but for a `Dictionary` the elements are values, not pairs.
function sum_of_values_wrong(d)
    s = 0
    for (k, v) in d
        s += v
    end
    return s
end

println()
println("sum_of_values_wrong(Dict):       ", sum_of_values_wrong(Dict(scores)))
try
    sum_of_values_wrong(Dictionary(first.(scores), last.(scores)))
catch e
    println("sum_of_values_wrong(Dictionary): ", typeof(e), ": ", sprint(showerror, e)[1:min(end, 60)], "…")
end

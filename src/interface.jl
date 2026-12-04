### Common interface to `AbstractDict` and `AbstractDictionary`
###
### These functions do the same thing for any `_AbstractDict`, where the Base and Dictionaries.jl
### APIs differ. They are experimental: the names may change.

"""
    setvalue!(d::_AbstractDict, key, val)

Set the value for `key` to `val`, inserting `key` if it is not present. Return `d`.

This is `d[key] = val` for an `AbstractDict`, and `Dictionaries.set!(d, key, val)` for an
`AbstractDictionary`. (For an `AbstractDictionary`, `d[key] = val` throws an error if `key` is not present.)
"""
setvalue!(d::_AbstractDict, key, val) = (_set!(d, key, val); d)

"""
    insertnew!(d::_AbstractDict, key, val)

Insert `key` with value `val`. Throw a `Dictionaries.IndexError` if `key` is already present. Return `d`.

This is `Dictionaries.insert!` for an `AbstractDictionary`.
"""
function insertnew!(d::AbstractDict, key, val)
    haskey(d, key) && throw(Dictionaries.IndexError("Dictionary already contains index: $key"))
    d[key] = val
    return d
end
insertnew!(d::AbstractDictionary, key, val) = insert!(d, key, val)

"""
    deletekey!(d::_AbstractDict, key)

Delete `key` and its value from `d`, if `key` is present. Return `d`.

This is `delete!` for an `AbstractDict`, and `Dictionaries.unset!` for an `AbstractDictionary`.
(For an `AbstractDictionary`, `delete!` throws an error if `key` is not present.)
"""
deletekey!(d::AbstractDict, key) = delete!(d, key)
deletekey!(d::AbstractDictionary, key) = Dictionaries.unset!(d, key)

"""
    popkey!(d::_AbstractDict, key)
    popkey!(d::_AbstractDict, key, default)

Delete `key` from `d` and return its value. If `key` is not present, return `default`, or,
if `default` is not given, throw a `KeyError`.

This is `pop!` for a `Dict`. There is no `pop!(d, key)` for an `AbstractDictionary`, and
some other `AbstractDict` types do not implement all methods of `pop!`.
"""
popkey!(d::Dict, key) = pop!(d, key)
popkey!(d::Dict, key, default) = pop!(d, key, default)

# Not all `AbstractDict` types implement `pop!` fully. For example `LittleDict` has no `pop!(d, key, default)`.
function popkey!(d::_AbstractDict, key)
    haskey(d, key) || throw(KeyError(key))
    return _popkey!(d, key)
end

popkey!(d::_AbstractDict, key, default) = haskey(d, key) ? _popkey!(d, key) : default

function _popkey!(d::_AbstractDict, key)
    val = d[key]
    deletekey!(d, key)
    return val
end

"""
    mapvalues(f, d::_AbstractDict)

Return a dictionary of the same kind as `d`, with the same keys, and values `f(v)` for each value `v` of `d`.
The value type is determined as for `map`.

`map(f, d)` does this for an `AbstractDictionary`, but throws an error for an `AbstractDict`.

Note that `empty` for `OrderedCollections.LittleDict` returns a `Dict`, so in this case the result is a `Dict`.
"""
function mapvalues(f::F, d::_AbstractDict) where {F}
    vals = map(f, collect(values(d)))
    return _with_values(d, vals)
end

# Specialized for speed. Copy the keys, so that the result does not share them with `d`.
mapvalues(f::F, d::Dictionary) where {F} = Dictionary(copy(keys(d)), map(f, d.values))

# A dictionary like `d`, with the same keys, in the same order, and values `vals`.
function _with_values(d::_AbstractDict, vals)
    out = empty(d, keytype(d), eltype(vals))
    for (k, v) in zip(keys(d), vals)
        insertnew!(out, k, v)
    end
    return out
end

"""
    filtervalues(f, d::_AbstractDict)

Return a dictionary of the same kind as `d`, with the entries of `d` whose value `v` satisfies `f(v)`.

`filter(f, d)` passes the value to `f` for an `AbstractDictionary`, but passes the pair `k => v` for
an `AbstractDict`.
"""
filtervalues(f::F, d::AbstractDict) where {F} = filter(p -> f(last(p)), d)
filtervalues(f::F, d::AbstractDictionary) where {F} = filter(f, d)

"""
    filterkeys(f, d::_AbstractDict)

Return a dictionary of the same kind as `d`, with the entries of `d` whose key `k` satisfies `f(k)`.
"""
filterkeys(f::F, d::AbstractDict) where {F} = filter(p -> f(first(p)), d)

function filterkeys(f::F, d::AbstractDictionary) where {F}
    out = empty(d)
    for (k, v) in pairs(d)
        f(k) && insert!(out, k, v)
    end
    return out
end

"""
    dictequal(a::_AbstractDict, b::_AbstractDict)

Return `true` if `a` and `b` have the same keys, and `isequal` values for each key.
The order of the keys does not matter, and `a` and `b` may be of different kinds,
for example a `Dict` and a `Dictionary`.

`==` and `isequal` for `AbstractDictionary` depend on the order of the keys. `Dict` and `Dictionary`
are never `==`.
"""
function dictequal(a::_AbstractDict, b::_AbstractDict)
    length(a) == length(b) || return false
    for (k, v) in pairs(a)
        haskey(b, k) || return false
        isequal(b[k], v) || return false
    end
    return true
end

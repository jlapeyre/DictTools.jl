"""
    module DictTools

Tools for working with `Dict` and `Dictionaries.Dictionary` (and their abstract supertypes)
through a common interface.

The union `_AbstractDict` includes both `AbstractDict` and `AbstractDictionary`.

Main functions:
* `count_map`, `add_count!`, `add_counts!`: count occurrences of items.
* `update!`, `update_map`: insert a default value for a key, or update an existing value with a function.
* `normalize`, `normalize!`: normalize values so they sum to one.
* `construct`: construct a `Dict` or `Dictionary` from keys and values with one API.
* `setvalue!`, `insertnew!`, `deletekey!`, `popkey!`, `mapvalues`, `filtervalues`, `filterkeys`, `dictequal`:
  operations that work the same way for `AbstractDict` and `AbstractDictionary` (experimental).
* `map_keys`, `map_keys!`, `combine_values!`: map keys and combine values of the preimage.
* `collect_sparse`: convert a `Dictionary` representing a sparse vector to a dense `Vector`.
"""
module DictTools

export count_map, add_count!, add_counts!, update!, update_map, baretype, baretypeof, normalize,
    construct

export combine_values!, map_keys!, map_keys, collect_sparse

export setvalue!, insertnew!, deletekey!, popkey!, mapvalues, filtervalues, filterkeys, dictequal

import Dictionaries
using Dictionaries: AbstractDictionary, Dictionary, gettoken, gettokenvalue, settokenvalue!


const _TRUE_FUNC = _ -> true

# Add a layer to handle both kinds of dictionaries

"""
    _AbstractDict{T, V}

Either an `AbstractDict` or an `AbstractDictionary`. A union type
"""
const _AbstractDict{T, V} = Union{AbstractDict{T,V}, AbstractDictionary{T,V}}

"""
    _AbstractDictOrVector{V}

Either an `_AbstractDict` or an `AbstractVector`, with value (element) type `V`.
"""
const _AbstractDictOrVector{V} = Union{_AbstractDict{<:Any, V}, AbstractVector{V}}

"""
    _Dict{T, V}

Either a `Dict` or a `Dictionary`. A union type
"""
const _Dict{T, V} = Union{Dict{T,V}, Dictionary{T,V}}

# Type piracy to give Dict the same construction interface as Dictionary
# Base.Dict(inds, vals) = Dict(zip(inds, vals))

"""
    construct(::Type{T<:_AbstractDict}, inds, vals)

Construct either an `AbstractDict` or `AbstractDictionary` from `inds` and `vals`.

This is intended to give a common interface. It would be more convenient to commit type piracy with
`Base.Dict(inds, vals) = Dict(zip(inds, vals))`.

# Examples
```julia-repl
julia> construct(Dict, ["a", "b"], [1, 2])
Dict{String, Int64} with 2 entries:
  "a" => 1
  "b" => 2

julia> construct(Dictionary, ["a", "b"], [1, 2])
2-element Dictionary{String, Int64}
 "a" │ 1
 "b" │ 2
```
"""
construct(::Type{T}, inds, vals) where {T<:AbstractDict} = T(zip(inds, vals))
construct(::Type{T}, inds, vals) where {T<:AbstractDictionary} = T(inds, vals)

"""
    construct(::Type{T<:_AbstractDict}, d::_AbstractDict)

Construct a dictionary of type `T` with the keys and values of `d`. This converts between kinds of dictionary,
for example from a `Dictionary` to a `Dict`.
"""
construct(::Type{T}, d::_AbstractDict) where {T<:_AbstractDict} = construct(T, keys(d), values(d))

"""
    baretype(::Type{T})

Return `T` with its type parameters removed. For example, `baretype(Dict{Int, String})` returns `Dict`.

Note: There are better solutions than `baretype` for many (perhaps all) use cases.
This will fail for some input. In particular, and in general, if `T` is a `UnionAll` type.
However, more robust methods for `baretype` are defined for `Dict` and `Dictionary`.
"""
baretype(::Type{T}) where {T} = isempty(T.parameters) ? T : T.name.wrapper
baretype(::Type{<:Dict}) = Dict
baretype(::Type{<:Dictionary}) = Dictionary

# TODO: Use empty, similar, etc. instead of this.
"""
    baretypeof(x)

Return the typename of the type of object `x`. That is, return `baretype(typeof(x))`.
"""
baretypeof(x) = baretype(typeof(x))

### Common interface for common functions for Dict, Dictionaries, AbstractVector

"""
    _insert!(d::Union{_AbstractDict, AbstractVector}, k, v)

Insert the key value pair (`k`, `v`) in `d`. For `Dictionary`, this calls
`insert!`, which throws an error if `k` is already present. Otherwise, it calls `setindex!`.
"""
_insert!(d::AbstractDict, k, v) = (d[k] = v)
function _insert!(d::AbstractVector, k, v)
    @boundscheck checkbounds(d, k)
    @inbounds d[k] = v
end

_insert!(d::Dictionaries.AbstractDictionary, k, v) = Dictionaries.insert!(d, k, v)

"""
    _set!(d::Union{_AbstractDict, AbstractVector}, k, v)

Set the key value pair (`k`, `v`) in `d`.
"""
_set!(d::AbstractDict, k, v) = (d[k] = v)
function _set!(d::AbstractVector, k, v)
    @boundscheck checkbounds(d, k)
    @inbounds d[k] = v
end

_set!(d::Dictionaries.AbstractDictionary, k, v) = Dictionaries.set!(d, k, v)

"""
    empty_or_similar(d::Union{_AbstractDict, AbstractVector}, ::Type{KeyT}, ::Type{ValT})

For `Dict` call `empty`. For `AbstractVector` and `Dictionary` call `similar`. The key type for
`AbstractVector` must be `Int`.

Note that the result of `similar` has the same keys as `d`, with undefined values.
"""
empty_or_similar(d::AbstractDict, ::Type{KeyT}, ::Type{ValT}) where {KeyT, ValT} = empty(d, KeyT, ValT)
empty_or_similar(d::AbstractDictionary{KeyT}, ::Type{KeyT}, ::Type{ValT}) where {KeyT, ValT} = similar(d, ValT)
empty_or_similar(d::AbstractVector, ::Type{Int}, ::Type{ValT}) where {ValT} = similar(d, ValT)

# The parameter `F` is actually necessary to force specialization
@inline function _update!(dict::AbstractDictionary{T, V}, _key::T, func::F, default) where {F, T, V}
    (hasval, token) = gettoken(dict, _key)
    if hasval
        settokenvalue!(dict, token, func(gettokenvalue(dict, token)))
    else
        insert!(dict, _key, default)
    end
end

# Stolen from StatsBase. This is faster than naive method
@inline function _update!(dict::Dict{T, V}, _key::T, func::F, default) where {F, T, V}
    index = Base.ht_keyindex2!(dict, _key)
    if index > 0
        @inbounds dict.vals[index] = func(dict.vals[index])
    else
        @inbounds Base._setindex!(dict, default, _key, -index)
    end
end

# This is a bit slower than both specialized methods
@inline function _update!(dict::_AbstractDict{T,V}, _key::T, func::F, default) where {F, T, V}
    if haskey(dict, _key)
        dict[_key] = func(dict[_key])
    else
        dict[_key] = default
    end
end

"""
    update!(dict::_AbstractDict, key, func, default)

If `dict` has key `key`, replace the value by the result of calling `func` on the value.
Otherwise insert `default` for `key`. Return `dict`.

`key` is converted to the key type of `dict`.

To update many keys, call `update!` for each key, for example with `foreach`.
To make a new dictionary from many keys, use `update_map`.

Specialized, fast methods are defined for `Dict` and `AbstractDictionary`. Other subtypes of
`_AbstractDict` use a generic method.

# Examples
```julia-repl
julia> d = Dict("a" => 1);

julia> update!(d, "a", x -> x + 10, 0)
Dict{String, Int64} with 1 entry:
  "a" => 11

julia> foreach(k -> update!(d, k, x -> x + 10, 0), ["a", "b"])

julia> d
Dict{String, Int64} with 2 entries:
  "a" => 21
  "b" => 0
```
"""
@inline function update!(dict::_AbstractDict, key, func::F, default) where {F}
    _update!(dict, convert(keytype(dict), key), func, default)
    return dict
end

"""
    update!(v::AbstractVector, i::Integer, func, _ignore=nothing)

Update the value of `v` at index `i` by calling `func` on it. That is,
set `v[i] = func(v[i])`. Return `v`.

The fourth argument is ignored. It allows the same call as for a dictionary.
"""
function update!(v::AbstractVector, i::Integer, func::F, _ignore=nothing) where {F}
    v[i] = func(v[i])
    return v
end

# Call `update!` for each key in `itr` for which `filt` returns `true`. Return `counter`.
function _update_each!(counter, itr, func::F, default, filt::F2 = _TRUE_FUNC) where {F, F2}
    for k in itr
        filt(k) || continue
        update!(counter, k, func, default)
    end
    return counter
end

function update_map(_keys, func::F, default, filt::F2 = _TRUE_FUNC) where {F, F2}
    update_map(Dictionary, _keys, func, default, filt)
end

"""
    update_map([::Type{T}=Dictionary], _keys, func, default, filt = x -> true)

Like `count_map`, but instead of incrementing an existing value by one, it is replaced
by the result of calling `func` on it. Furthermore, the default is `default` rather than `1`.

The key type of the output is `eltype(_keys)` if this is a concrete type. Otherwise, the key type
starts as the type of the first key, and is widened as needed, as `collect` and `map` do.
For example, the key type of `count_map(Any[1, 2.5])` is `Real`.
"""
function update_map(::Type{DictT}, _keys, func::F, default,
                    filt::F2 = _TRUE_FUNC) where {F, DictT, F2}
    if Base.IteratorEltype(_keys) isa Base.HasEltype && isconcretetype(eltype(_keys))
        return _update_each!(DictT{eltype(_keys), typeof(default)}(), _keys, func, default, filt)
    end
    return _update_map_widen(DictT, _keys, func, default, filt)
end

# The key type is not known in advance. Start with the type of the first key and widen it as needed.
function _update_map_widen(::Type{DictT}, itr, func::F, default, filt::F2) where {DictT, F, F2}
    y = iterate(itr)
    y === nothing && return DictT{eltype(itr), typeof(default)}()
    (x, state) = y
    return _update_widen!(DictT{typeof(x), typeof(default)}(), x, state, itr, func, default, filt)
end

# Process `x`, then the rest of `itr`. If a key does not have the key type of `dict`, copy `dict`
# to a dictionary with a wider key type, and continue with that. The recursive call is a function barrier.
function _update_widen!(dict, x, state, itr, func::F, default, filt::F2) where {F, F2}
    K = keytype(dict)
    while true
        if filt(x)
            x isa K || return _update_widen!(_widen_keys(dict, Base.promote_typejoin(K, typeof(x))),
                                             x, state, itr, func, default, filt)
            _update!(dict, x, func, default)
        end
        y = iterate(itr, state)
        y === nothing && return dict
        (x, state) = y
    end
end

# Copy `dict` to a dictionary of the same kind with key type `K`.
_widen_keys(dict::_AbstractDict, ::Type{K}) where {K} =
    construct(baretypeof(dict){K, valtype(dict)}, keys(dict), values(dict))

"""
    count_map([::Type{T}=Dictionary], itr, filt = x -> true)

Return a dictionary of type `T` whose keys are elements of `itr` and whose values count
how many times each occurs. Only elements of `itr` for which `filt` returns `true` are
counted.

`count_map` has been tested for `T` being either `Dict` or `Dictionary`.

The key type is determined as for `update_map`.

`StatsBase.countmap` differs in that it has an optimization for integers and that `itr` of
indeterminate length is first collected internally.

# Examples
```julia-repl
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
"""
count_map(::Type{DictT}, itr, filt::F2 = _TRUE_FUNC) where {DictT, F2} = update_map(DictT, itr, v -> (v+1), 1, filt)
#count_map(args...) = update_map(args..., v -> (v + 1), 1)

count_map(itr, filt::F2 = _TRUE_FUNC) where {F2} = count_map(Dictionary, itr, filt)


"""
    add_count!(counter::Union{_AbstractDict{<:Any,V}, AbstractVector{V}}, key, ncounts=one(V)) where V

Add `ncounts` counts to `counter` for `key`. If `key` is not present, its count is `ncounts`.
Return `counter`.

If `counter` is an `AbstractVector`, then `key` must be an `Int` index into `counter`.

See also `add_counts!`.
"""
function add_count!(counter::_AbstractDictOrVector{V}, key, ncounts=one(V)) where V
    n = convert(V, ncounts)
    return update!(counter, key, v -> (v + n)::V, n)
end

"""
    add_counts!(counter::Union{_AbstractDict{<:Any,V}, AbstractVector{V}}, keys, ncounts=one(V)) where V

Add `ncounts` counts to `counter` for each key in the iterable `keys`. If `ncounts` is omitted,
add one count for each key. Return `counter`.

If `counter` is an `AbstractVector`, then `keys` must produce `Int` indices into `counter`.

See also `add_count!`, `count_map`.

# Examples
```julia-repl
julia> cm = count_map([1, 2, 2]);

julia> add_counts!(cm, [2, 3])
3-element Dictionary{Int64, Int64}
 1 │ 1
 2 │ 3
 3 │ 1
```
"""
function add_counts!(counter::_AbstractDictOrVector{V}, keys, ncounts=one(V)) where V
    n = convert(V, ncounts)
    return _update_each!(counter, keys, v -> (v + n)::V, n)
end

"""
    combine_values!(dest::_AbstractDict, combine_func, key, val, defaultval=val)
    combine_values!(dest::AbstractVector, combine_func, i::Int, val)

If `dest` contains `key`, replace the corresponding value `old_val` with `combine_func(val, old_val)`.
Otherwise, set the value for `key` to `defaultval`. Return `dest`.

If `dest` is an `AbstractVector`, then `i` must be a valid index.
"""
function combine_values!(dest::_AbstractDict, combine_func::F, key, val, defaultval=val) where {F}
    return update!(dest, key, old_val -> combine_func(val, old_val), defaultval)
end

function combine_values!(dest::AbstractVector{V}, combine_func::F, _key::Int, val, unused_defaultval=nothing) where {V, F}
    @boundscheck checkbounds(dest, _key)
    @inbounds dest[_key] = combine_func(val, dest[_key])
    return dest
end

"""
    map_keys!(dest, src::_AbstractDict, keymap_func, combine_func = +)

This is the same as `map_keys` except that the destination `dest` is passed as input. Existing values
in `dest` will be combined with `combine_func`. However `dest` is typically empty when passed to `map_keys!`.

`dest` may be a `Dict`, a `Dictionary`, or an `AbstractVector`, in which case the mapped keys
must be valid indices into `dest`.
"""
function map_keys!(dest, src, keymap_func::FK, combine_func::FC = +) where {FK,FC}
    for (k, v) in pairs(src)
        mapped_key = keymap_func(k)
        combine_values!(dest, combine_func, mapped_key, v)
    end
    return dest
end


# TODO: Implement for Array. Probably generate all keys in an array, then do the combination of values
# Can also get the max val and use this to allocate just one array
# The performance difference is often not great
"""
    map_keys(dict::_AbstractDict, keymap_func, combine_func = +)

Return a dictionary of the same kind as `dict` (as made by `empty`) whose keys are the image of `keys(dict)` under `keymap_func` and whose values
are created by accumulating with `combine_func` the values from the preimage of each key in the image of `keymap_func`.

For example, suppose `combine_func` is `+`, and `keymap_func` is `iseven`, and the only even keys in `dict` are in key-value pairs
`(2, 9)`, `(4, 9)`, `(6, 9)`. Then the output will contain the key-value pair `(true, 27)`.

`map_keys` is useful for computing a marginal probability distribution.
If `dict` represents counts or a probability distribution, and `combine_func` is `+` and `keymap_func` is many-to-one for
some keys, then `map_keys` effects marginalization of the distribution.

# Examples
```julia-repl
julia> map_keys(Dictionary([2, 4, 5, 6, 7], [9, 9, 3, 9, 7]), iseven)
2-element Dictionary{Bool, Int64}
  true │ 27
 false │ 10
```
"""
function map_keys(src::_AbstractDict{KS, VS}, keymap_func::FK, combine_func::FC = +) where {KS,VS,FK,FC}
    KD = isempty(src) ? Base.promote_op(keymap_func, KS) : typeof(keymap_func(first(keys(src))))
    # A value is either a value of `src`, or the result of `combine_func`. `promote_op` is only a guess,
    # and is `Union{}` if `combine_func` always throws.
    VD = promote_type(VS, Base.promote_op(combine_func, VS, VS))
    dest = empty(src, KD, VD)
    return map_keys!(dest, src, keymap_func, combine_func)
end

###
### normalize, normalize!
###

# TODO: container::Dictionary is much slower than it should be.
"""
    normalize(container::Union{_AbstractDict, AbstractVector})

Return a container similar to `container` but with values normalized so that they sum to one.
This can be used to convert a histogram (count map) to a probability distribution.
"""
function normalize(container)
    ValueT = valtype(container)
    DataT = Base.promote_op(/, ValueT, Base.promote_op(+, ValueT, ValueT))
    return _normalize!(empty_or_similar(container, keytype(container), DataT), container)
end

_normalize!(dest, src) = normalize!(dest, src)

function _normalize!(dest::Dictionary, src::Dictionary)
    thesum = sum(values(src))
    for i in eachindex(src.values)
        @inbounds dest.values[i] = src.values[i] / thesum
    end
    return dest
end

"""
    normalize!(d::Dictionary)

Normalize `d` in place. That is, scale the values of `d` so that they sum
to one.
"""
normalize!(d::Dictionary) = _normalize!(d, d)

# TODO: for Vectors normalize!(v, v) is too slow
"""
    normalize!(dest, src)

Normalize `src`, writing the result to `dest`.
Both `dest` and `src` are of type `Union{_AbstractDict, AbstractVector}`.
"""
function normalize!(dest, src)
    thesum = sum(values(src))
    for (k, v) in pairs(src) # @inbounds important for Vectors
        @inbounds _set!(dest, k, v / thesum)
    end
    return dest
end

"""
    normalize!(container::Union{_AbstractDict, AbstractVector})

Normalize `container` in place.

If the normalized value cannot be converted to the value type of `container`, an error, such as `InexactError` will be thrown.
For example if `valtype(container)` is `Int`, an `InexactError` will be thrown.
"""
normalize!(container) = normalize!(container, container)

"""
    collect_sparse(dict::Dictionary{K,V}; transform=identity, neutral_element=Val(zero(V)),
                                max_ind::Union{Nothing, Int}=nothing) where {K, V}

Convert `dict` representing a sparse vector to a dense `Vector`.

Missing keys in `dict` are set to `neutral_element` in the returned vector. `neutral_element` may be
given either as a value or wrapped in `Val`. The element type of the returned vector is
`promote_type(V, typeof(neutral_element))`.

`transform` transforms keys of type `K` to type `Int`, so that they are valid indices for `Vector`.
The transformed keys must be at least `1`.

`max_ind`, if not equal to `nothing`, is the length of the output `Vector`. This must be large enough for all of the keys
in `dict`. If `max_ind` is `nothing`, then the length will be computed. This will cost some additional allocation
if `transform` is not `identity`.

# Examples
```julia-repl
julia> collect_sparse(Dictionary([2, 4], [1.0, 2.0]))
4-element Vector{Float64}:
 0.0
 1.0
 0.0
 2.0
```
"""
function collect_sparse(dict::Dictionary{K, V}; transform::F = identity, neutral_element=Val(zero(V)),
                        max_ind=nothing
                        ) where {K, V, F}
    neutral = _val(neutral_element)
    max_ind === nothing && return _collect_sparse(dict, transform, neutral)
    return _collect_sparse(max_ind, dict, transform, neutral)
end

_val(x::Val) = x
_val(x) = Val(x)

function _check_min_ind(min_ind)
    min_ind < 1 && throw(DomainError(min_ind, "Invalid index for Vector. Transformed keys must be at least 1."))
    return nothing
end

# Element type of the output vector
_dense_eltype(vals, neutral_element) = promote_type(eltype(vals), typeof(neutral_element))

# if transform is identity, we don't need to store transformed keys to avoid transforming twice
function _collect_sparse(dict::Dictionary{K, V}, ::typeof(identity), ::Val{neutral_element}) where {K, V, neutral_element}
    isempty(dict) && return _dense_eltype(dict.values, neutral_element)[]
    ks = dict.indices.values
    (min_ind, max_ind) = extrema(ks)
    _check_min_ind(min_ind)
    return _make_dense_vector(max_ind, identity, ks, dict.values, Val(neutral_element))
end

# transform_key is not identity and we don't know max_ind. So we compute it. And assume transforming is costly, so we only do it
# once and store the results.
function _collect_sparse(dict::Dictionary{K, V}, transform_key::F, ::Val{neutral_element}) where {K, V, F, neutral_element}
    isempty(dict) && return _dense_eltype(dict.values, neutral_element)[]
    ks = dict.indices.values
    int_inds = _get_int_inds(ks, transform_key)
    (min_ind, max_ind) = extrema(int_inds)
    _check_min_ind(min_ind)
    return _make_dense_vector(max_ind, int_inds, dict.values, Val(neutral_element))
end

# Transform the dictionary keys to Vector indices
function _get_int_inds(ks, transform_key_func::F) where {F}
    int_inds = Vector{Int}(undef, length(ks))
    @inbounds for i in eachindex(ks)
        int_inds[i] = transform_key_func(ks[i])
    end
    return int_inds
end

function _make_dense_vector(max_ind::Int, int_inds::Vector, vals, ::Val{neutral_element}) where {neutral_element}
    vec = fill(convert(_dense_eltype(vals, neutral_element), neutral_element), max_ind)
    return _fill_dense_vector!(vec, int_inds, vals)
end

function _fill_dense_vector!(vec, int_inds, vals)
    for i in eachindex(int_inds)
        @inbounds vec[int_inds[i]] = vals[i]
    end
    return vec
end

###

function _collect_sparse(max_ind::Int, dict::Dictionary{K, V}, transform_key::F, ::Val{neutral_element}) where {K, V, F, neutral_element}
    ks = dict.indices.values
    return _make_dense_vector(max_ind, transform_key, ks, dict.values, Val(neutral_element))
end

function _make_dense_vector(max_ind::Int, transform_key::F, ks, vals, ::Val{neutral_element}) where {neutral_element, F}
    vec = fill(convert(_dense_eltype(vals, neutral_element), neutral_element), max_ind)
    return _fill_dense_vector!(vec, ks, vals, transform_key)
end

# Don't use @inbounds for vec[ind] because the size of vec was set via user input, which may be wrong
function _fill_dense_vector!(vec, ks, vals, transform_key::F) where {F}
    for i in eachindex(vals)
        @inbounds ind = transform_key(ks[i])
        @inbounds val = vals[i]
        vec[ind] = val
    end
    return vec
end

include("interface.jl")

end # module DictTools

"""
    module DictToolsZChopExt

Methods of `zchop`, `zchop!`, `nchop`, and `nchop!` for `Dictionaries.Dictionary`.
They act on the values. The keys are not altered.
"""
module DictToolsZChopExt

using Dictionaries: Dictionary
import ZChop

# A `Dictionary` stores its values in a `Vector`. We apply the methods for `Vector` to it.
# This is fast, and gives the same behavior, including `rtol`, as for a `Vector` of the values.

ZChop.zchop(d::Dictionary, args...; kwargs...) = _with_values(ZChop.zchop, d, args...; kwargs...)
ZChop.nchop(d::Dictionary, args...; kwargs...) = _with_values(ZChop.nchop, d, args...; kwargs...)

function ZChop.zchop!(d::Dictionary, args...; kwargs...)
    ZChop.zchop!(d.values, args...; kwargs...)
    return d
end

function ZChop.nchop!(d::Dictionary, args...; kwargs...)
    ZChop.nchop!(d.values, args...; kwargs...)
    return d
end

# Copy the keys, so that the result does not share them with `d`.
_with_values(f::F, d::Dictionary, args...; kwargs...) where {F} =
    Dictionary(copy(keys(d)), f(d.values, args...; kwargs...))

end # module DictToolsZChopExt

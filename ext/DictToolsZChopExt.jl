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

# This supports ZChop 0.3 and 1. ZChop 0.3 defines `zchop(x::Any, eps::Real)` and `zchop!(x, eps::Real)`.
# To avoid ambiguity with these, the type of `eps` is given explicitly. (ZChop 1 also allows `eps = nothing`.)

ZChop.zchop(d::Dictionary; kwargs...) = _with_values(ZChop.zchop, d; kwargs...)
ZChop.zchop(d::Dictionary, eps::Nothing; kwargs...) = _with_values(ZChop.zchop, d, eps; kwargs...)
ZChop.zchop(d::Dictionary, eps::Real; kwargs...) = _with_values(ZChop.zchop, d, eps; kwargs...)

ZChop.zchop!(d::Dictionary; kwargs...) = _values!(ZChop.zchop!, d; kwargs...)
ZChop.zchop!(d::Dictionary, eps::Nothing; kwargs...) = _values!(ZChop.zchop!, d, eps; kwargs...)
ZChop.zchop!(d::Dictionary, eps::Real; kwargs...) = _values!(ZChop.zchop!, d, eps; kwargs...)

ZChop.nchop(d::Dictionary, args...; kwargs...) = _with_values(ZChop.nchop, d, args...; kwargs...)

ZChop.nchop!(d::Dictionary, args...; kwargs...) = _values!(ZChop.nchop!, d, args...; kwargs...)

# Apply `f!` to the values of `d` in place.
function _values!(f!::F, d::Dictionary, args...; kwargs...) where {F}
    f!(d.values, args...; kwargs...)
    return d
end

# Copy the keys, so that the result does not share them with `d`.
_with_values(f::F, d::Dictionary, args...; kwargs...) where {F} =
    Dictionary(copy(keys(d)), f(d.values, args...; kwargs...))

end # module DictToolsZChopExt

"""
    Bits

This submodule implements masks, random bit strings, `undigits`, bit counting, and other
functions for manipulating bits, built on the abstractions in [`BitsX.BitsBase`](@ref).
"""
module Bits

import ..BitsX: Word

import ..BitsX.BitsBase: BitsBase, bitsizeof, bitlength, ZeroBased, OneBased, IndexBase, asint,
    from_binary_char, is_binary_char, is_zero_char, is_one_char, count_bits, bitsize,
    biteachindex, bit

import ..BitsX.BitsBase._BitsBase: _BitsBase, BoolOrVal, _toVal, _zero, _ZERO_CHAR_CODE, _ONE_CHAR_CODE

import Random

export randbitstring, randbitstring!, BitStringSampler, normalize_bitstring,
    rightmask, leftmask, rangemask, mask, masked,
    bit_count_ones, bit_count_zeros, bitcollect, BitStringArray, undigits

module _Bits

import ...BitsX.BitsBase: bitsizeof
import ...BitsX.BitsBase._BitsBase: _ZERO_CHAR_CODE, _ONE_CHAR_CODE

import Random
# This is only an optimization. Tests are highly variable for unknown reasons.
# So, I am not sure how much is saved here.
# This will fail for BigInt
function _undigits_base_2(::Type{IntT}, A, rev::Bool) where IntT <: Unsigned
    bitsizeof(IntT) < length(A) && throw(OverflowError("Output data type is too small for input data"))
    n = zero(IntT)
    inds = rev ? eachindex(A) : reverse(eachindex(A))
    @inbounds for i = inds
        n = IntT(2) * n + IntT(A[i])
    end
    return n
end

# TODO: A much faster way to generate random bits strings than the current implementation
# is to generate random bits: for example `bstring(rand(UInt))`
@inline _randbitstring(rng::Random.AbstractRNG, n::Integer) = Random.randstring(rng, (_ZERO_CHAR_CODE, _ONE_CHAR_CODE), n)::String

"""
    BitStringSampler(nbits::Int)

A sampler for use with `rand` that generates random bit strings of length `nbits`.

See [`randbitstring`](@ref).
"""
struct BitStringSampler
    nbits::Int
end

end # module _Bits

import ._Bits: _Bits, BitStringSampler

###
### randbitstring
###


# Following causes return eltype to be `String` when returning an array.
# Otherwise it is `Any`. I think this is not in the API, so this is a bit fragile.
Base.eltype(::Type{BitStringSampler}) = String

Random.rand(rng::Random.AbstractRNG, d::Random.SamplerTrivial{BitStringSampler})::String = _Bits._randbitstring(rng, d[].nbits)::String

"""
    randbitstring([rng = default_rng()], nbits::Integer, [dims])

Return a random string of `'1'`s and `'0'`s of length `nbits`.

The distribution is uniform over all such strings. If `dims` is given
return an `Array` of random bitstrings with dimensions `dims`.

# Examples
```jldoctest
julia> import Random; rng = Random.seed!(10);

julia> randbitstring(rng, 10)
"1011110111"
```

See also [`randbitstring!`](@ref).
"""
@inline randbitstring(rng::Random.AbstractRNG, nbits::Integer, args...) = rand(rng, BitStringSampler(nbits), args...)
@inline randbitstring(nbits::Integer, args...) = randbitstring(Random.default_rng(), nbits, args...)

"""
    randbitstring!([rng = default_rng()], a::AbstractArray, nbits::Integer)

Fill array `a` with random bitstrings.
"""
@inline randbitstring!(rng::Random.AbstractRNG, a::AbstractArray, nbits::Integer) = Random.rand!(rng, a, BitStringSampler(nbits))
@inline randbitstring!(a::AbstractArray, nbits::Integer) = randbitstring!(Random.default_rng(), a, nbits)

# TODO: rightmask and leftmask might be better called lomask and himask
"""
    rightmask([T=UInt], i)

Return `n::T` such that the `i`th bit and all bits to the right (lower)
are one, and all bits to the left of the `i`th bit (higher) are zero.

See also [`leftmask`](@ref), [`rangemask`](@ref), [`mask`](@ref).
# Examples
```jldoctest
julia> bitstring(rightmask(UInt8, 3))
"00000111"
```
"""
@inline rightmask(i) = rightmask(Word, i)
@inline rightmask(::Type{T}, i::Integer) where T = one(T) << i - one(T)

@inline rightmask(::IndexBase, args...) = rightmask(args...)
@inline rightmask(::ZeroBased, ::Type{T}, i::Integer) where T = rightmask(T, i + 1)
@inline rightmask(::ZeroBased, i::Integer) = rightmask(i + 1)

"""
    leftmask([T=UInt], i)

Return `n::T` such that the `i`th bit and all bits to the left (higher)
are one, and all bits to the right of the `i`th bit (lower) are zero.

See also [`rightmask`](@ref), [`rangemask`](@ref), [`mask`](@ref).
# Examples
```jldoctest
julia> bitstring(leftmask(UInt8, 3))
"11111100"
```
"""
leftmask(i) = leftmask(Word, i)
# TODO: tests show efficiency of defining as ~rightmask(i-1), is this ok?
leftmask(::Type{T}, i::Integer) where T = ~rightmask(T, i - 1)
#leftmask(::Type{T}, i::Integer) where T = ~(one(T) << (i-1) - one(T))

leftmask(::IndexBase, args...) = leftmask(args...)
leftmask(::ZeroBased, ::Type{T}, i::Integer) where T = leftmask(T, i + 1)
leftmask(::ZeroBased, i::Integer) = leftmask(i + 1)

"""
    rangemask([T=UInt], ilo, ihi)
    rangemask([T=UInt], (ilo, ihi)...)

Return `n::T` such that all bits in the range `ilo` to `ihi`, inclusive, are
one, and all other bits are zero. If tuples `(ilo, ihi)...` are given,
then set bits in each range to one.

See also [`leftmask`](@ref), [`rightmask`](@ref), [`mask`](@ref).

# Examples
```jldoctest
julia> bitstring(rangemask(UInt8, 2, 7))
"01111110"

julia> bitstring(rangemask(UInt16, (1, 3), (5, 8), (14, 16)))
"1110000011110111"

julia> bitstring(rangemask(UInt8, (1, 5), (4, 8)))
"11111111"
```
"""
rangemask(args...) = rangemask(OneBased(), Word, args...)
rangemask(ib::IndexBase, ::Type{T}, ilo::Integer, ihi::Integer) where T = leftmask(ib, T, ilo) & rightmask(ib, T, ihi)
rangemask(ib::IndexBase, ::Type{T}, ranges::NTuple{2}...) where T = mapfoldl(x->rangemask(ib, T, x...), |, ranges)
rangemask(ib::IndexBase, ::Type{T}, ur::UnitRange) where T = rangemask(ib, T, ur.start, ur.stop)
rangemask(::Type{T}, args...) where T = rangemask(OneBased(), T, args...)

"""
    mask([T=UInt], i::Integer)
    mask([T=UInt], r::UnitRange)
    mask([T=UInt], itr)

Return `n::T` with the specified bits set to one and the rest zero.
The bits specified by each item in `itr` will be set to one.
Overlaps between ranges will have their bits set to one.

See also [`leftmask`](@ref), [`rightmask`](@ref), [`rangemask`](@ref).
# Examples
```jldoctest
julia> bitstring(mask(UInt8, 3))
"00000100"

julia> bitstring(mask(UInt8, (1, 5, 8)))
"10010001"

julia> bitstring(mask(UInt8, (2, 5, 8)))
"10010010"

julia> bitstring(mask(1:2:64))
"0101010101010101010101010101010101010101010101010101010101010101"

julia> bitstring(mask(UInt16, (1:3, 9, 14:16)))
"1110000100000111"
```
"""
mask(ib::IndexBase, ::Type{T}, ur::UnitRange) where T = rangemask(ib, T, ur)
# Following method has typical problem. For literal or::OR, it happens at compile time.
# For or::OR in variable it is 10x slower than the fallback below with `inds`.
# But, the fallback is slower for literal range, does not happen at compile time.
# mask(::Type{T}, or::OrdinalRange) where T = mask(T, collect(or))
mask(ib::OneBased, ::Type{T}, i::Integer) where T = (one(T) << (i-one(T)))
mask(ib::IndexBase, ::Type{T}, inds) where T = mapfoldl(i->mask(ib, T, i), |, inds)
mask(::OneBased, ::Type{T}, r::Base.OneTo) where T = rightmask(T, length(r))
mask(arg) = mask(OneBased(), Word, arg)
mask(::Type{T}, args...) where T = mask(OneBased(), T, args...)

# Taken from Bits.jl
"""
    masked([ib::IndexBase], x::T, inds...) where {T}

Return the result of applying the mask determined by `inds` to `x`.

That is, return `x & mask(T, inds...)`

# Examples
```jldoctest
julia> masked(0b11110011, 1:5) === 0b00010011
true

julia> x = rand(); masked(-x, 1:63) === x
true
```
"""
masked(ib::IndexBase, x, args...) = x & mask(ib, typeof(x), args...)
masked(T::DataType, args...) = throw(MethodError(masked, (T, args...)))
masked(ib::IndexBase, x::AbstractFloat, args...) = reinterpret(typeof(x), masked(ib, asint(x), args...))
masked(args...) = masked(OneBased(), args...)
# TODO: support other types with masked, such as bitstring, BitVector, ...

# This is fast
"""
    normalize_bitstring(str::AbstractString)

Remove all characters (more precisely, code points) from `str` that are neither
`'0'` nor `'1'`, if such characters exist. Otherwise, return `str`
unchanged.
"""
function normalize_bitstring(str::AbstractString)
    nbits = count_bits(str)
    nbits == ncodeunits(str) && return str
    v = Base.StringVector(nbits) # Not exported, but fast
    j = 1
    for i in eachindex(codeunits(str))
        c = @inbounds codeunit(str, i)
        if is_binary_char(c)
            @inbounds v[j] = c
            j += 1
        end
    end
    return String(v)
end

###
### More bit functions
###


"""
    undigits([IntT=Int], A; base=10, rev=false)::IntT

The inverse of `digits`. That is, `undigits(digits(n; base); base) == n`.
The number returned is of type `IntT` provided that the type is stable
under `+` and `*`, and that each element of `A` can be converted to `IntT`.

# Exceptions
* `OverflowError` if `A` represents a number larger than `typemax(IntT)`. For
   `Unsigned` types the check is more strict in that `length(A)` must not be
    greater than the number of bits in `IntT`, even if there are leading zeros.


# Examples
```jldoctest
julia> undigits([2, 4])
42

julia> undigits([2, 4]; rev=true)
24

julia> undigits(UInt8, [1, 0, 1, 1]; base=2)
0x0d

julia> bstring(undigits(UInt8, [1, 0, 1, 1]; base=2); pad=true)
"1011"
```
"""
undigits(A; base=10, rev=false) = undigits(Int, A; base, rev)

function undigits(::Type{IntT}, A; base=10, rev=false) where IntT
    base == 2 && IntT <: Unsigned && return _Bits._undigits_base_2(IntT, A, rev)
    n = zero(IntT)
    b = IntT(base) # Converting `base` keeps the type of `n` stable
    inds = rev ? eachindex(A) : reverse(eachindex(A))
    @inbounds for i in inds
        n = Base.checked_add(Base.checked_mul(b, n), IntT(A[i]))
    end
    return n
end

# """
#     bit_string(n::Integer; pad=nothing)

# Give the literal bitstring representation of the number `n`. If `n` is a primitive type,
# `bit_string` is the same as `Base.bitstring`, except that the former allows specifying
# left padding.

# `pad=0` omits leading zeros in the output string

# # Examples:
# ```jldoctest
# julia> bit_string(128)
# "0000000000000000000000000000000000000000000000000000000010000000"

# julia> bit_string(128; pad = 0)
# "10000000"

# julia> bit_string(128; pad = 9)
# "010000000"

# julia> bit_string(1.0)
# "0011111111110000000000000000000000000000000000000000000000000000"
# ```
# """
# function bit_string(x::T; pad::Union{Nothing,Integer}=nothing) where T <: Integer
# # Not yet implemented
# # function bit_string(x::T; pad::Union{Nothing,Integer}=nothing, nsep::Union{Nothing,Integer}=nothing) where T <: Integer
# #     !isnothing(nsep) && return _bit_string(x, pad, nsep)
#     isnothing(pad) && return bitstring(x)
#     return string(reinterpret(Base.uinttype(T), x); pad=pad, base=2)
# end

# bit_string(x::AbstractFloat, args...;pad=nothing) = bit_string(asint(x), args...;pad=pad)


###
### bitgetindex
###

"""
    bitgetindex([::Type{OT} = T], x::T, bitinds)

Return the sub-collection of the bits in `x` specified by `bitinds`.
The return type is `OT` which defaults to the input type.

The leftmost bit has index `1`. Compare to `bits(x, bitinds)` for which
the rightmost bit has index `1`.

For example, for bitstring `x::String` this is equivalent to `x[bitinds]`, but is
more efficient.

!!! warning "Unstable interface"

`bitgetindex` will likely be removed.
"""
function bitgetindex end

@inline bitgetindex(x::T, bitind::Integer) where T = bitgetindex(T, x, bitind)
# Disabled this one

# TODO: Which behavior do we want here. Pick only one
#@inline bitgetindex(x::T, bitinds) where T = bitgetindex(T, x, bitinds)
@inline bitgetindex(x, bitinds) = bitgetindex(Bool, x, bitinds)

# In analogy to indexing into an Array, a single element is returned as an eltype
#@inline bitgetindex(x, bitind::Integer) = bitgetindex(Bool, x, bitind)

#bitgetindex(::Type{T}, v, i::Integer) where T = bitgetindex(T, v, Int(i))
bitgetindex(::Type{T}, v::AbstractArray, i::Int) where T = v[i] % T
bitgetindex(::Type{<:Any}, v::Tuple, i::Int) = v[i]
# Hmm. Yes, I do want this. But it's not tested :(
# bitgetindex(bv::AbstractArray{Bool}, inds...) = getindex(bv, inds...)

"""
    bitgetindex(bv::AbstractArray{Bool}, ind::Integer)

Return `bv[ind]`.
"""
bitgetindex(bv::AbstractArray{Bool}, ind::Integer) = getindex(bv, ind)

# Method required for dispatch disambiguation
bitgetindex(bv::AbstractArray{Bool}, ind::Int) = getindex(bv, ind)


bitgetindex(A::AbstractArray, inds::AbstractArray{<:Int}) = getindex(A, inds)
bitgetindex(A::AbstractArray, ind::Int, inds::Int...) = getindex(A, ind, inds...)
# This is really slow. Ruins some kind of inference
bitgetindex(A::AbstractArray, inds::NTuple{N, <:Integer}) where N = getindex(A, collect(inds))

# NB. StringVector is not exported. I am supposed to use IOBuffer instead.
# This may break.
# @inline function bitgetindex(::Type{Vector{UInt8}}, s::String, bitinds)
#     sv = Base.StringVector(length(bitinds)) # StringVector always seems faster
#     return _bitgetindex!(sv, s, bitinds)
# end

# @inline function _bitgetindex!(dest, s::String, bitinds)
#     for i in eachindex(bitinds)
#         bi = @inbounds bitinds[i]
#         c = codeunits(s)[bi]
#         @inbounds dest[i] = c
#     end
#     return dest
# end

# This is better than above
@inline function bitgetindex(::Type{Vector{UInt8}}, s::String, bitinds)
    s1 = s[bitinds]
    return unsafe_wrap(Vector{UInt8}, s1)
end


# This will return a single Char for bitinds::Int even though we specified Type{String}
# We call getindex, because this only deals with codeunits, and Base has optimized this.
@inline bitgetindex(::Type{String}, s::String, bitinds) = getindex(s, bitinds)
# No this is slow
# bitgetindex(::Type{String}, s::String, bitinds) = String(bitgetindex(Vector{UInt8}, s, bitinds))

# This description might mention endianness.
"""
    fliporder(::Type{T}, i::Int)
    fliporder(x::T, i::Int)

If `i` is an index into bits of `x` (or type `T`) from the left,
return the index from the right. Also flips an index from the right to
one from the left.
"""
fliporder(::Type{T}, i::Int) where T = bitsizeof(T) - i + 1
fliporder(x, i::Int) = bitlength(x) - i + 1

# Leftmost bit is index 1
# bit(x, i) considers rightmost bit 1
@inline function bitgetindex(::Type{T2}, x::Real, bitinds) where {T2}
    xin = asint(x)
    xout = zero(xin)
    for i in eachindex(bitinds)
        @inbounds bi = fliporder(xout, bitinds[i])
        xout += (xin >>> (bi - i)) & (1 << (i - 1))
    end
    return xout % T2
end

# Return same type T, same as input x::T
function bitgetindex(::Type{T2}, x::T, bitinds::AbstractUnitRange{<:Integer}) where {T<:Real, T2}
    xout = asint(x)
    _i0, _i1 = extrema(bitinds)
    i1 = fliporder(xout, _i0)
    i0 = fliporder(xout, _i1)
    return reinterpret(T, masked(xout, i0:i1) >>> (i0-1))
end

###
### bitreverse, bitrotate
###

## These are exported by Base.

# PIRACY !
# Use duck typing. This covers AbstractString, AbstractArray
Base.bitreverse(s) = reverse(s)
Base.bitreverse(n::Real) = bitreverse(asint(n))

#@inline bitreverse(x::T) where T = bitreverse(T, x)
# We could restrict the type, but we don't want to verify that x::Vector{Int} only has 0 and 1
# The downside, is you can get erroneous wrong output for wrong input
#bitreverse(v) = reverse(v)
bitreverse!(v) = reverse!(v)

"""
    bit_count_ones(v)

Count the number of bit values in `v` equal to one.
"""
bit_count_ones(x) = count_ones(x)
bit_count_ones(v::AbstractArray) = count(isone, v)

"""
    bit_count_ones(s::AbstractString)

Count the number of characters in `s` equal to `'1'`.
"""
bit_count_ones(s::AbstractString) = sum(is_one_char, codeunits(s))

"""
    bit_count_zeros(v)

Count the number of bit values in `v` equal to zero.
"""
bit_count_zeros(x) = count_zeros(x)
bit_count_zeros(s::AbstractString) = sum(is_zero_char, codeunits(s))

"""
    bit_count_zeros(s::AbstractString)

Count the number of characters in `s` equal to `'0'`.
"""
bit_count_zeros(v::AbstractArray) = count(iszero, v)

"""
    bitcollect(obj)

Convert the representation of a bit array `obj` to an `Array{Bool}`.
"""
function bitcollect(obj)
    array = Array{Bool}(undef, bitsize(obj))
    # Assume LinearIndices. Probably not always correct
    for (i, ind) in enumerate(biteachindex(obj))
        array[i] = bit(obj, ind)
    end
    array
end

# TODO: Check row vs column major
"""
    BitStringArray{T <: AbstractVector{<:AbstractString}, N} <: AbstractArray{Bool, N}

An array of `Bool`s represented by a vector of bitstrings.
"""
struct BitStringArray{T <: AbstractVector{<:AbstractString}, N} <: AbstractArray{Bool, N}
    data::T
    dims::NTuple{N, Int}
    len::Int

    function BitStringArray(strs::ST, dims::NTuple{N, Int}) where {ST <: AbstractVector{<: AbstractString}, N}
        if !isempty(strs)
            n = bitlength(first(strs))
            all(x -> bitlength(x) == n, strs) || throw(DimensionMismatch("Strings in BitStringArray must have the same length"))
        end
        len = prod(dims)
        return new{ST, length(dims)}(strs, dims, len)
    end
end

function BitStringArray(strs::T) where {T <: AbstractVector{<:AbstractString}}
    if isempty(strs)
        return BitStringArray(strs, (0,))
    end
    BitStringArray(strs, (bitlength(first(strs)), size(strs)...,))
end

Base.size(B::BitStringArray) = B.dims
Base.size(B::BitStringArray, n::Integer) = n <= ndims(B) ? B.dims[n] : 1

# We may not want to store this. rather, compute it every time.
Base.length(B::BitStringArray) = B.len

# The first dimension indexes bits within a string. The remaining dimensions index the strings.
function Base.getindex(B::BitStringArray, i::Integer)
    @boundscheck checkbounds(B, i)
    nbits = first(B.dims)
    (j, k) = divrem(i - 1, nbits)
    return bit(B.data[j + 1], k + 1) % Bool
end

function Base.getindex(B::BitStringArray, inds::Integer...)
    @boundscheck checkbounds(B, inds...)
    i1 = first(inds)
    inds = Base.tail(inds)
    return bit(B.data[inds...], i1) % Bool
end


end # module Bits

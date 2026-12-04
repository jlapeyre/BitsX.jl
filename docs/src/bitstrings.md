# Bit strings

```@meta
CurrentModule = BitsX
```

A *bit string* is an `AbstractString` whose characters are all `'0'` and `'1'`.

[`parse_bin`](@ref) converts a bit string to a bits-type value, such as `UInt64`.
[`parse_bin`](@ref) is similar to `Base.parse`, but is faster and more versatile.

[`bstring`](@ref) creates a bit string from the bits in a bits-type value, or another object representing an array of bits. [`bstring`](@ref) is similar to `Base.bitstring` in function and performance, but is more versatile.

## Creating and parsing bit strings

### `parse_bin`
```@docs
BitsX.ParseBin.parse_bin
```

### `bstring`
```@docs
BitsX.BStrings.bstring
```

### `bstringview`
```@docs
BitsX.BStringViews.bstringview
```

### `BStringView`
```@docs
BitsX.BStringViews.BStringView
```

### `@bsv`
```@docs
BitsX.BStringViews.@bsv
```

## Validating and normalizing bit strings

### `normalize_bitstring`
```@docs
BitsX.Bits.normalize_bitstring
```

### `is_bitstring`
```@docs
BitsX.BitsBase.is_bitstring
```

### `check_bitstring`
```@docs
BitsX.BitsBase.check_bitstring
```

## Random bit strings

### `randbitstring`
```@docs
BitsX.Bits.randbitstring
```

### `randbitstring!`
```@docs
BitsX.Bits.randbitstring!
```

### `BitStringSampler`
```@docs
BitsX.Bits.BitStringSampler
```

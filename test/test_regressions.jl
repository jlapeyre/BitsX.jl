# Regression tests for bugs found while reviewing the package.

using BitsX.Bits: BitStringArray

@testset "regressions: BigFloat bits" begin
    x = big"1.5"
    @test bitlength(x) == 1 + 8 * sizeof(Clong) + precision(x)
    # The most significant bit of the significand of 1.5 is set, and the next one too.
    p = precision(x)
    @test tstbit(x, p)
    @test tstbit(x, p - 1)
    @test !tstbit(x, p - 2)
    @test tstbit(-x, bitlength(x))   # sign bit
    @test !tstbit(x, bitlength(x))
end

@testset "regressions: BitStringArray" begin
    B = BitStringArray(["101", "011"])
    @test size(B) == (3, 2)
    @test size(B, 1) == 3
    @test size(B, 2) == 2
    @test size(B, 3) == 1
    @test eltype(B) == Bool
    @test [B[i] for i in 1:6] == [true, false, true, false, true, true]
    @test B[1, 2] === false
    @test B[3, 2] === true
    @test collect(B) == Bool[1 0; 0 1; 1 1]
    @test_throws BoundsError B[7]
end

@testset "regressions: bitvector and bitarray of negative values" begin
    @test bitvector(Int8(-1)) == trues(8)
    @test bitvector(Int64(-1)) == trues(64)
    @test bitvector(Int128(-1)) == trues(128)
    @test bitvector(-1.0) == bitvector(reinterpret(UInt64, -1.0))
    @test bitvector(Float32(-2)) == bitvector(reinterpret(UInt32, Float32(-2)))
    @test bitarray(-1.0) == bitvector(-1.0)
    @test bitarray(Int16(-1), (4, 4)) == trues(4, 4)
    @test bitvector(0x81) == Bool[1, 0, 0, 0, 0, 0, 0, 1]
end

@testset "regressions: parse_bin long strings" begin
    s = "1" * "0"^699 # longer than the threshold for parsing via BigInt
    x = parse_bin(UInt1024, s)
    @test x == UInt1024(1) << 699
    @test parse_bin(UInt1024, codeunits(s)) == x
    @test parse_bin(UInt1024, s; rev=true) == UInt1024(1)
    @test parse_bin(UInt1024, codeunits(s); rev=true) == UInt1024(1)
    s_spaced = join(collect(s), ' ')
    @test parse_bin(UInt1024, s_spaced; filter=true) == x
    @test parse_bin(BigInt, codeunits("1011")) == 11
    @test parse_bin(BigInt, codeunits("1011"); rev=true) == 13
end

@testset "regressions: static bit vectors" begin
    v = bits(0x0b, 4)
    @test bitlength(v) == 4
    @test bitsize(v) == (4,)
    @test count_ones(v) == 3
    @test count_zeros(v) == 1
    @test bit_count_ones(v) == 3
    @test bit_count_zeros(v) == 1
    w = bits(0x0b)
    @test bitlength(w) == 8
    @test bitsize(w) == (8,)
    @test count_zeros(w) == 5

    # Slicing
    @test w[1:4] == bits(0x0b, 4)
    @test w[2:3] == bits(0x01, 2)
    @test collect(w[2:4]) == collect(w)[2:4]
    @test collect(w[[1, 2, 4]]) == collect(w)[[1, 2, 4]]
    @test collect(bits(5)[1:2]) == [true, false]
    f = bits(Float32(-7))
    @test collect(f[1:23]) == collect(f)[1:23]
    @test length(f[1:23]) == 23
    @test_throws BoundsError w[0:3]
    @test_throws BoundsError w[7:9]

    # Zero-based
    z = bits(BitsX.ZeroBased(), 0x0b, 4)
    @test collect(z[0:1]) == [true, true]
    @test z[0:1] isa BitsX.StaticBitVectors._StaticBitVectors.StaticBitVector0
    @test getindex(BitsX.ZeroBased(), w, 0:3) == w[1:4]

    # StaticBitVectorN
    SBN = BitsX.StaticBitVectors._StaticBitVectors.StaticBitVectorN
    @test SBN{UInt8}(0x05, 3) == SBN(0x05, Val(3))
    @test bitlength(SBN{UInt8}(0x05, 3)) == 3

    # Constructing BitVector and BigFloat views
    @test bits(BitVector, "101") == BitVector([1, 0, 1])
    @test bits(BitVector, "1 0 1"; strip=true) == BitVector([1, 0, 1])
    @test length(bits(big"1.5")) == bitlength(big"1.5")
    @test occursin('|', repr(bits(big"1.5")))
end

@testset "regressions: bit array views" begin
    @test BitArrayView("1011") == Bool[1, 0, 1, 1]
    @test bitarrview("101100", (2, 3)) == Bool[1 1 0; 0 1 0]
    @test bitarrview(Int, "101100", (2, 3)) == [1 1 0; 0 1 0]
    # The integer argument is the number of rows
    @test size(bitmatview("101100", 3)) == (3, 2)
    @test size(bitmatview("101100", 2)) == (2, 3)
    v = bitvecview(0x05)
    @test String(v) == "00000101"
    @test String(v) == join(Int.(collect(v)))
    @test String(bitvecview("0110")) == "0110"
end

@testset "regressions: BStringView" begin
    sv = bstringview(0x05, 3)
    @test isvalid(sv, 1)
    @test isvalid(sv, 3)
    @test !isvalid(sv, 0)
    @test !isvalid(sv, 4)
    @test !isvalid(sv, 5)
end

@testset "regressions: BitArrayX from chunks" begin
    c = UInt8[0x0b]
    v = BitArrayX(Chunks(c))
    @test collect(v) == Bool[1, 1, 0, 1, 0, 0, 0, 0]
    @test c == UInt8[0x0b] # data is not clobbered
    # Unused bits in the final chunk are cleared, data bits are kept
    c = UInt8[0xff, 0xff]
    v = BitArrayX{UInt8, 1}(Chunks(c), 10)
    @test collect(v) == trues(10)
    @test c == UInt8[0xff, 0x03]
    @test_throws BoundsError size(BitArrayX(UInt8, undef, 3), 0)
end

@testset "regressions: setindex! into Array of StaticBitVectorN" begin
    S = BitsX.StaticBitVectors._StaticBitVectors.StaticBitVectorN{UInt8, 3}
    v = [S(0x01)]
    v[1] = 0x05
    @test v[1] == S(0x05)
    v[1] = 3
    @test v[1] == S(0x03)
    v[1] = "110"
    @test v[1] == S(0x06)
end

@testset "regressions: undigits return type" begin
    @test undigits(UInt8, [1, 2]; base=10) === 0x15
    @test (@inferred undigits(UInt8, [1, 2]; base=10)) === 0x15
    @test (@inferred undigits(UInt8, [1, 0, 1]; base=2)) === 0x05
    @test undigits(Int16, [3, 2]; base=16) === Int16(0x23)
    @test undigits(BigInt, [1, 2, 3]) == 321
    @test_throws OverflowError undigits(UInt8, [9, 9, 9])
end

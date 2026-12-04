# Tests for code paths that were not covered by other tests.

import BitsX.BitIntegersX

@testset "parse_bin without precomputed masks" begin
    # UInt1024 is wider than the types with precomputed masks, and 600 bits is below the
    # threshold for parsing via BigInt.
    @test BitIntegersX.get_one_bit_masks(UInt1024) === nothing
    @test parse_bin(UInt1024, "1"^600) == (UInt1024(1) << 600) - 1
    s = "10" * "0"^598
    @test parse_bin(UInt1024, s) == UInt1024(1) << 599
    @test parse_bin(UInt1024, s; rev=true) == UInt1024(1)
    @test parse_bin(UInt1024, codeunits(s)) == UInt1024(1) << 599
end

@testset "uint_type" begin
    @test BitIntegersX.uint_type(64) === UInt64
    @test BitIntegersX.uint_type_bytes(2) === UInt16
    T = BitIntegersX.uint_type(8 * 131) # Not created when BitsX is loaded
    @test sizeof(T) == 131
    @test T <: Unsigned
    @test BitIntegersX.uint_type(8 * 131) === T # cached
    @test BitIntegersX.min_uint_type(9) === UInt16
    @test BitIntegersX.min_uint_byte_width(0) == 1
    @test BitIntegersX.min_uint_bit_width(17) == 24
    @test_throws DomainError BitIntegersX.min_uint_byte_width(-1)
end

@testset "bitarray of wide integers" begin
    @test bitarray(typemax(UInt128), (8, 16)) == trues(8, 16)
    b = bitarray(UInt128(1) << 70, (2, 64))
    @test count(b) == 1
    @test b[1, 36]
    @test bitvector(UInt128(1) << 70) == [i == 71 for i in 1:128]
    @test_throws DimensionMismatch bitarray(0x01, (3, 3))
end

@testset "bits from digits, zero-based" begin
    z = bits(BitsX.ZeroBased(), [1, 0, 1, 1])
    @test z[0] && !z[1] && z[3]
    @test collect(z) == Bool[1, 0, 1, 1]
    @test bits(BitsX.ZeroBased(), UInt16, (1, 1, 0))[2] == false
end

@testset "BitStringArray empty" begin
    B = BitsX.Bits.BitStringArray(String[])
    @test size(B) == (0,)
    @test isempty(B)
end

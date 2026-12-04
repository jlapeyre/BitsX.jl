# Static analysis with JET. This runs only if the environment variable
# BITSX_JET_TEST is "true", because JET results depend on the Julia version.
using Test
using BitsX

@testset "jet" begin
    if get(ENV, "BITSX_JET_TEST", "") == "true"
        import JET
        JET.test_package(BitsX; target_modules=(BitsX,))
    end
end

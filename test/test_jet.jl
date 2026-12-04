using Test
using DictTools
using JET

# JET analysis is slow and sensitive to the Julia version. Run it only when requested.
@testset "JET" begin
    if get(ENV, "DICTTOOLS_JET_TEST", "") == "true"
        JET.test_package(DictTools; target_modules=(DictTools,))
    end
end

using DictTools
using Aqua: Aqua

@testset "Aqua" begin
    # The methods added to ZChop for `Dictionary` are type piracy.
    # They will be moved to an extension of ZChop. See plans.md.
    Aqua.test_all(DictTools; piracies=(broken=true,))
end

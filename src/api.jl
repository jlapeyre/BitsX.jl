"""
    API

This module re-exports the exported names of all submodules of `BitsX`. `BitsX` in turn
re-exports all names exported by `API`.
"""
module API

import Reexport

Reexport.@reexport using ..BitsX.BitsBase
Reexport.@reexport using ..BitsX.Bits
Reexport.@reexport using ..BitsX.BitArrays
Reexport.@reexport using ..BitsX.BitArraysX
Reexport.@reexport using ..BitsX.BitIntegersX
Reexport.@reexport using ..BitsX.BitArrayViews
Reexport.@reexport using ..BitsX.BStrings
Reexport.@reexport using ..BitsX.BStringViews
Reexport.@reexport using ..BitsX.StaticBitVectors
Reexport.@reexport using ..BitsX.ParseBin

end # module API

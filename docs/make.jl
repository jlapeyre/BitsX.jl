using Documenter

#push!(LOAD_PATH,"../src/")
push!(LOAD_PATH,"..")

using BitsX

# You can do this:
Documenter.DocMeta.setdocmeta!(BitsX, :DocTestSetup, :(using BitsX); recursive=true)

# The following in index.md
# ```@meta
# DocTestSetup = quote
#     using BitsX
# end
# ```

makedocs(
    sitename = "BitsX",
    format = Documenter.HTML(edit_link = "main"),
    doctest = true,
    modules = Module[BitsX],
    warnonly = false,

    pages = [
        "Introduction" => "index.md",
        "Core abstractions" => "bitsbase.md",
        "Bit strings" => "bitstrings.md",
        "Masks and bit functions" => "bits.md",
        "Constructing BitArrays" => "bitarrays.md",
        "Static bit vectors" => "staticbitvectors.md",
        "Bit array views" => "bitarrayviews.md",
        "BitArraysX" => "bitarraysx.md",
        "Wide unsigned integers" => "bitintegers.md",
    ]
)

# Documenter can also automatically deploy documentation to gh-pages.
# See "Hosting Documentation" and deploydocs() in the Documenter manual
# for more information.
deploydocs(
    repo = "https://github.com/jlapeyre/BitsX.jl.git",
    devbranch = "main",
)

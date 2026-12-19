# This file is a part of Julia. License is MIT: https://julialang.org/license

## dummy stub for https://github.com/JuliaBinaryWrappers/MPFR_jll.jl
baremodule MPFR_jll
using Base, Libdl, GMP_jll
if Sys.iswindows()
    using CompilerSupportLibraries_jll
end

export libmpfr

# These get calculated in __init__()
const PATH = Ref("")
const PATH_list = String[]
const LIBPATH = Ref("")
const LIBPATH_list = String[]
artifact_dir::String = ""

libmpfr_path::String = ""
# Base's library, so that Julia has one object for this file
const libmpfr = Base.MPFR.libmpfr

function eager_mode()
    GMP_jll.eager_mode()
    @static if @isdefined CompilerSupportLibraries_jll
        CompilerSupportLibraries_jll.eager_mode()
    end
    dlopen(libmpfr)
end
is_available() = true

# JLLWrappers path compatibility accessor
get_libmpfr_path() = libmpfr_path

function __init__()
    global libmpfr_path = string(libmpfr.path)
    global artifact_dir = dirname(Sys.BINDIR)
    LIBPATH[] = dirname(libmpfr_path)
    push!(LIBPATH_list, LIBPATH[])
end

end  # module MPFR_jll

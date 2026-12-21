# This file is a part of Julia. License is MIT: https://julialang.org/license

## dummy stub for https://github.com/JuliaBinaryWrappers/PCRE2_jll.jl
baremodule PCRE2_jll
using Base, Libdl

export libpcre2_8

# These get calculated in __init__()
const PATH = Ref("")
const PATH_list = String[]
const LIBPATH = Ref("")
const LIBPATH_list = String[]
artifact_dir::String = ""

libpcre2_8_path::String = ""
# Base's library, so that Julia has one object for this file
const libpcre2_8 = Base.PCRE.PCRE_LIB

function eager_mode()
    dlopen(libpcre2_8)
end
is_available() = true

# JLLWrappers path compatibility accessor
get_libpcre2_8_path() = libpcre2_8_path

function __init__()
    global libpcre2_8_path = string(libpcre2_8.path)
    global artifact_dir = dirname(Sys.BINDIR)
    LIBPATH[] = dirname(libpcre2_8_path)
    push!(LIBPATH_list, LIBPATH[])
end

if Base.generating_output()
    precompile(eager_mode, ())
    precompile(is_available, ())
end

end  # module PCRE2_jll

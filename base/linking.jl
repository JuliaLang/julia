# This file is a part of Julia. License is MIT: https://julialang.org/license
module Linking

import Base: isdebugbuild
import Base.Libc: Libdl

# from LLD_jll
const lld_exe = Sys.iswindows() ? "lld.exe" : "lld"
const dsymutil_exe = Sys.iswindows() ? "dsymutil.exe" : "dsymutil"

if Sys.iswindows()
    const LIBPATH_env = "PATH"
    const LIBPATH_default = ""
elseif Sys.isapple()
    const LIBPATH_env = "DYLD_FALLBACK_LIBRARY_PATH"
    const LIBPATH_default = "~/lib:/usr/local/lib:/lib:/usr/lib"
else
    const LIBPATH_env = "LD_LIBRARY_PATH"
    const LIBPATH_default = ""
end
const pathsep = Base.Filesystem.path_list_separator

function adjust_ENV!(env::Dict, PATH::String, LIBPATH::String, adjust_PATH::Bool, adjust_LIBPATH::Bool)
    if adjust_LIBPATH
        LIBPATH_base = get(env, LIBPATH_env, expanduser(LIBPATH_default))
        if !isempty(LIBPATH_base)
            env[LIBPATH_env] = string(LIBPATH, pathsep, LIBPATH_base)
        else
            env[LIBPATH_env] = LIBPATH
        end
    end
    if adjust_PATH && (LIBPATH_env != "PATH" || !adjust_LIBPATH)
        if !isempty(get(env, "PATH", ""))
            env["PATH"] = string(PATH, pathsep, env["PATH"])
        else
            env["PATH"] = PATH
        end
    end
    return env
end

const lld_path = OncePerProcess{String}() do
    # Prefer our own bundled lld, but if we don't have one, pick it up off of the PATH
    # If this is an in-tree build, `lld` will live in `tools`.  Otherwise, it'll be in `private_libexecdir`
    for bundled_lld_path in (joinpath(Sys.BINDIR, Base.PRIVATE_LIBEXECDIR, lld_exe),
                             joinpath(Sys.BINDIR, "..", "tools", lld_exe),
                             joinpath(Sys.BINDIR, lld_exe))
        if isfile(bundled_lld_path)
            return abspath(bundled_lld_path)
        end
    end
    return something(Sys.which(lld_exe), lld_exe)
end

const dsymutil_path = OncePerProcess{String}() do
    # Same as with lld but for dsymutil
    for bundled_dsymutil_path in (joinpath(Sys.BINDIR, Base.PRIVATE_LIBEXECDIR, dsymutil_exe),
                             joinpath(Sys.BINDIR, "..", "tools", dsymutil_exe),
                             joinpath(Sys.BINDIR, dsymutil_exe))
        if isfile(bundled_dsymutil_path)
            return abspath(bundled_dsymutil_path)
        end
    end
    return something(Sys.which(dsymutil_exe), dsymutil_exe)
end

PATH() = dirname(lld_path())

# This installation's shared library directories, in search order. On Windows the DLLs are
# in `Sys.BINDIR`. The two can be the same directory.
const library_dirs = OncePerProcess{Vector{String}}() do
    unique!(String[private_libdir(), shlibdir()])
end

const LIBPATH = OncePerProcess{String}() do
    join(library_dirs(), pathsep)
end

function lld(; adjust_PATH::Bool = true, adjust_LIBPATH::Bool = true)
    env = adjust_ENV!(copy(ENV), PATH(), LIBPATH(), adjust_PATH, adjust_LIBPATH)
    return Cmd(Cmd([lld_path()]); env)
end

function dsymutil(; adjust_PATH::Bool = true, adjust_LIBPATH::Bool = true)
    env = adjust_ENV!(copy(ENV), PATH(), LIBPATH(), adjust_PATH, adjust_LIBPATH)
    return Cmd(Cmd([dsymutil_path()]); env)
end

function ld(; strict_definitions::Bool = false)
    default_args = ``
    @static if Sys.iswindows()
        # From`x86_64-w64-mingw32-gcc -shared -Wl,--verbose`
        flavor = "gnu"
        m = Sys.ARCH == :x86_64 ? "i386pep" : "i386pe"
        entry = Sys.ARCH == :x86_64 ? "DllMainCRTStartup" : "_DllMainCRTStartup"
        default_args = `-m $m -Bdynamic -e $entry --enable-auto-image-base --disable-auto-import --disable-runtime-pseudo-reloc`
        if !strict_definitions
            default_args = `$default_args --allow-multiple-definition`
        end
    elseif Sys.isapple()
        flavor = "darwin"
        arch = Sys.ARCH == :aarch64 ? :arm64 : Sys.ARCH
        # `-fixup_chains` is needed because Julia's package image loader does not support
        # the older LC_DYLD_INFO format (default in LLD for macOS ≤12)
        default_args = `-arch $arch -platform_version macos $(Base.MACOS_PRODUCT_VERSION) $(Base.MACOS_PLATFORM_VERSION) -fixup_chains`
        if !strict_definitions
            default_args = `$default_args -undefined dynamic_lookup`
        end
        # due to an lld bug: https://github.com/llvm/llvm-project/issues/193646
        # we must make sure the syslibroot does not point to the system or else
        # it will not respect the provided `libSystem.tbd` file
        default_args = `$default_args -syslibroot $(private_libdir())`
    else
        flavor = "gnu"
        # From `gcc -shared -Wl,--verbose`
        # `--discard-locals` drops assembler-local `.L` labels, which RISC-V objects carry
        # in their symbol tables (every `auipc` pair has one) and which profilers would
        # otherwise report instead of the enclosing function.
        default_args = `--build-id --eh-frame-hdr --hash-style=gnu --as-needed -z relro --discard-locals`
        # Sanitizer runtimes are provided by the main executable, so instrumented
        # images must leave their runtime callbacks undefined until load time.
        # Otherwise, enforce that all symbols an image references are resolvable at link
        # time (catches regressions early instead of deferring to first-call crashes at runtime).
        opts = Base.JLOptions()
        target_sanitized = opts.target_sanitize_memory != 0 ||
                           opts.target_sanitize_thread != 0 ||
                           opts.target_sanitize_address != 0
        if !target_sanitized
            default_args = `$default_args -z defs`
        end
        if !isempty(Base.COMPRESS_PKGIMAGE_DEBUG_SECTIONS)
            default_args = `$default_args --compress-debug-sections=$(Base.COMPRESS_PKGIMAGE_DEBUG_SECTIONS)`
        end
    end

    `$(lld()) -flavor $flavor $default_args`
end

const WHOLE_ARCHIVE = if Sys.isapple()
    "-all_load"
else
    "--whole-archive"
end

const NO_WHOLE_ARCHIVE = if Sys.isapple()
    ""
else
    "--no-whole-archive"
end

# Prefer whole_archive to WHOLE_ARCHIVE
whole_archive(paths::String; is_cc=false) = whole_archive([paths]; is_cc)
function whole_archive(paths::Vector{String}; is_cc=false)
    cc_arg(a) = is_cc ? "-Wl,$a" : a
    if Sys.isapple()
        Cmd(collect(Iterators.flatmap(p -> (cc_arg("-force_load"), p), paths)))
    else
        `$(cc_arg("--whole-archive")) $paths $(cc_arg("--no-whole-archive"))`
    end
end

const SHARED = if Sys.isapple()
    "-dylib"
else
    "-shared"
end

libdir() = abspath(Sys.BINDIR, Base.LIBDIR)
private_libdir() = abspath(Sys.BINDIR, Base.PRIVATE_LIBDIR)
if Sys.iswindows()
    shlibdir() = Sys.BINDIR
else
    shlibdir() = libdir()
end

verbose_linking() = something(Base.get_bool_env("JULIA_VERBOSE_LINKING", false), false)

function _find_static(lib)
    if isfile(joinpath(private_libdir(), lib))
        return joinpath(private_libdir(), lib)
    else
        return joinpath(libdir(), lib)
    end
end

function _find_loaded_or_nothing(re::Regex)
    paths = Libdl.dllist()
    for p in paths
        occursin(re, p) && return p
    end
    # The library may have been loaded through a symlink with another name. The dynamic
    # linker is listed as the ELF interpreter of the executable, e.g. Homebrew's `lib/ld.so`.
    for p in paths
        isfile(p) && occursin(re, realpath(p)) && return p
    end
    return nothing
end

function _find_loaded(re::Regex)
    p = _find_loaded_or_nothing(re)
    p === nothing && error(lazy"no loaded shared object matching $re")
    return p
end

# The dynamic linker of glibc, musl or FreeBSD. On powerpc64le, glibc calls it `ld64.so.2`.
# Before glibc 2.34, `ld-linux*.so.N` is a symlink to e.g. `ld-2.31.so`.
const DYNAMIC_LINKER = r"/ld(?:64\.so\.\d+|-(?:(?:linux|musl|elf)[^/]*\.so\.\d+|[\d.]+\.so))$"

function link_image_cmd(path, out; is_sysimage::Bool = false, debug_runtime::Bool = isdebugbuild())
    PRIVATE_LIBDIR = "-L$(private_libdir())"
    LIBDIR = "-L$(libdir())"
    SHLIBDIR = "-L$(shlibdir())"
    LIBS = String[]
    # `debug_runtime` describes the runtime the produced image will be loaded
    # by, which may differ from this process when cross-bootstrapping.
    if debug_runtime
        push!(LIBS, "-ljulia-debug")
        push!(LIBS, "-ljulia-internal-debug")
    else
        push!(LIBS, "-ljulia")
        push!(LIBS, "-ljulia-internal")
    end
    crtbegin = String[]
    crtend = String[]
    @static if Sys.iswindows()
        # From `x86_64-w64-mingw32-gcc -shared -Wl,--verbose`.
        append!(LIBS,     String["-latomic"])
        # libmsvcrt-os.a contains MinGW CRT objects that can refer back to
        # libmingw32.a/libmingwex.a; keep the selected CRT last.
        append!(LIBS,     String["-lmingw32", "-lgcc_s", "-lgcc", "-lmoldname", "-lmingwex", "-lmsvcrt-os", "-lmingw32", "-lmingwex", "-lmsvcrt-os", "-lkernel32"])
        append!(LIBS,     String["-lpthread", "-ladvapi32", "-lshell32", "-luser32"])
        append!(crtbegin, String[_find_static("dllcrt2.o"), _find_static("crtbegin.o")])
        append!(crtend,   String[_find_static("crtend.o")])
        debug_runtime && push!(LIBS, "-lssp")
        append!(LIBS,     String["-lmingwex", "-lmsvcrt-os", "-lmingw32", "-lmingwex", "-lmsvcrt-os"])
    elseif Sys.isapple()
        # From `clang -dynamiclib -Wl,-v`
        append!(LIBS,     String[_find_static("libclang_rt.osx.a"), _find_static("libSystem.tbd")])
    else
        # From `gcc -shared -Wl,--verbose`
        # but without repeated libraries (lld auto-resolves circular library references)
        # musl has no separate libc.so: its dynamic loader is also the C library
        libc           = _find_loaded(r"/(?:libc|ld-musl-[^/]+)\.so\.\d+$")     # system libc
        ld_linux       = _find_loaded(DYNAMIC_LINKER)                           # system ld
        libc_nonshared = _find_static("libc_nonshared.a")
        append!(LIBS,     String["-lgcc", "--as-needed", "-lgcc_s", "-latomic", "--no-as-needed"])
        # musl has no separate libm: its math functions are part of libc
        libm = _find_loaded_or_nothing(r"/libm\.so\.\d+$")               # system libm
        libm === nothing || append!(LIBS, String["--as-needed", libm, "--no-as-needed"])
        push!(LIBS, libc)
        isfile(libc_nonshared) && push!(LIBS, libc_nonshared)
        append!(LIBS,     String["--as-needed", ld_linux, "--no-as-needed"])
        append!(crtbegin, String[_find_static("crti.o"), _find_static("crtbeginS.o")])
        append!(crtend,   String[_find_static("crtendS.o"), _find_static("crtn.o")])
    end

    # Images instrumented for ASAN must link the Darwin runtime dylib, which
    # deps/sanitizers.mk installs into the lib directory. On Linux, the main
    # executable provides the runtime callbacks.
    @static if Sys.isapple()
        if Base.JLOptions().target_sanitize_address != 0
            push!(LIBS, "-lclang_rt.asan_osx_dynamic")
        end
    end

    V = verbose_linking() ? "--verbose" : ""
    `$(ld(; strict_definitions = is_sysimage)) $V $SHARED -o $out $crtbegin $(whole_archive(path)) $PRIVATE_LIBDIR $LIBDIR $SHLIBDIR $LIBS $crtend`
end

function link_image(path, out, internal_stderr::IO=stderr, internal_stdout::IO=stdout;
                    is_sysimage::Bool = false, debug_runtime::Bool = isdebugbuild())
    run(link_image_cmd(path, out; is_sysimage, debug_runtime), Base.DevNull(), internal_stderr, internal_stdout)
end


## Runtime library dependencies ##

# Known components. Others are rejected, so a typo cannot drop libraries from a bundle.
const COMPONENTS = (:codegen,)

"""
    Base.Linking.DEFAULT_COMPONENTS

The optional runtime components whose libraries [`runtime_libraries`](@ref) includes by
default: all of them.
"""
const DEFAULT_COMPONENTS = COMPONENTS

# Is `file` a shared library file, or version symlink, of `name` (no extension or version)?
# A trailing `*` makes `name` a prefix, as for the sanitizer runtime.
function is_library_file(name::AbstractString, file::AbstractString)
    if endswith(name, '*')
        prefix = SubString(name, 1, prevind(name, lastindex(name)))
        return startswith(file, prefix) && occursin(string('.', Libdl.dlext), file)
    end
    parsed = try
        first(Base.BinaryPlatforms.parse_dl_name_version(file))
    catch ex
        ex isa ArgumentError || rethrow()
        return false # not the name of a shared library file
    end
    parsed == name && return true
    # `libopenblas64_.0.3.33.so` puts the soversion before the extension, as macOS does
    Sys.isapple() && return false
    parsed = first(Base.BinaryPlatforms.parse_dl_name_version(parsed * ".dylib", "macos"))
    return parsed == name
end

# `readdir` each directory once for all names
library_listings() = Pair{String,Vector{String}}[dir => readdir(dir; sort=true)
                                                 for dir in library_dirs() if isdir(dir)]

# Append the files of `name` to `paths`; return whether any were found.
function library_files!(paths::Vector{String}, name::AbstractString, listings)
    for (dir, files) in listings
        found = false
        for file in files
            is_library_file(name, file) || continue
            push!(paths, joinpath(dir, file))
            found = true
        end
        # a library lives in only one of these directories
        found && return true
    end
    return false
end

"""
    Base.Linking.library_files(name::AbstractString) -> Vector{String}
    Base.Linking.library_files(names) -> Vector{String}

Paths of the shared library files, including version symlinks, that this Julia installation
ships for the unversioned library name `name` (e.g. `"libopenblas64_"`). Names it does not
ship contribute nothing. System directories are not searched.
"""
function library_files(names)
    listings = library_listings()
    paths = String[]
    for name in names
        library_files!(paths, name, listings)
    end
    return unique!(paths)
end
library_files(name::AbstractString) = library_files((name,))

function runtime_library_names(optional_components)
    for component in optional_components
        component in COMPONENTS || throw(ArgumentError(
            "unknown optional component $(repr(component)); the optional components are " *
            join(map(repr, COMPONENTS), ", ")))
    end
    debug = isdebugbuild() ? "-debug" : ""
    # Julia's own libraries are required
    required = String["libjulia$debug", "libjulia-internal$debug"]
    # The rest come from `JL_RUNTIME_LIBS` in Make.inc and are optional: a build may use a
    # system copy (`USE_SYSTEM_LIBUV`) or turn off a feature (MMTk, Tracy, sanitizers).
    optional = copy(Base.RUNTIME_LIBRARY_NAMES)
    if :codegen in optional_components
        push!(required, "libjulia-codegen$debug")
        # LLVM may come from the system or be linked statically
        append!(optional, Base.CODEGEN_LIBRARY_NAMES)
    end
    return required, optional
end

"""
    Base.Linking.runtime_libraries(; optional_components = Base.Linking.DEFAULT_COMPONENTS) -> Vector{String}

Paths of the shared library files, including version symlinks, that this Julia installation
ships and a program embedding the runtime needs. A bundle should keep each at the same path
relative to `Sys.BINDIR`.

The only optional component is `:codegen` (`libjulia-codegen` and LLVM), which a program that
never compiles code at run time, such as one built with `--trim`, can leave out.

Only files in this installation are returned, and libraries of standard libraries are not
included; see [`library_files`](@ref) for those. Throws if the installation lacks a library
every build ships, such as `libjulia-internal`.
"""
function runtime_libraries(; optional_components = DEFAULT_COMPONENTS)
    required, optional = runtime_library_names(optional_components)
    return resolve_libraries(required, optional, library_listings())
end

function resolve_libraries(required, optional, listings)
    paths = String[]
    absent = String[]
    for name in required
        library_files!(paths, name, listings) || push!(absent, name)
    end
    if !isempty(absent)
        error("this Julia installation does not contain the shared ",
              length(absent) == 1 ? "library " : "libraries ", join(absent, ", "),
              ", which every build of Julia ships; looked in ", join(library_dirs(), ", "),
              ". The installation is incomplete.")
    end
    for name in optional
        library_files!(paths, name, listings)
    end
    return unique!(paths)
end

end # module Linking

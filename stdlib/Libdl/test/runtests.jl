# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test
using Libdl

@test isempty(Test.detect_closure_boxes(Libdl))

# these could fail on an embedded installation
# but for now, we don't handle that case
dlls = Libdl.dllist()
@test !isempty(dlls)
@test length(dlls) > 3 # at a bare minimum, probably have some version of libstdc, libgcc, libjulia, ...
if !Sys.iswindows() || Sys.windows_version() >= Sys.WINDOWS_VISTA_VER
    for dl in dlls
        if isfile(dl) && (Libdl.dlopen(dl; throw_error=false) !== nothing)
            @test Base.samefile(Libdl.dlpath(dl), dl)
        end
    end
end
@test length(filter(dlls) do dl
      return occursin(Regex("^libjulia-internal(?:.*)\\.$(Libdl.dlext)(?:\\..+)?\$"), basename(dl))
    end) == 1 # look for something libjulia-like (but only one)

# library handle pointer must not be NULL
@test_throws ArgumentError Libdl.dlsym(C_NULL, :foo)
@test_throws ArgumentError Libdl.dlsym_e(C_NULL, :foo)
@test_throws ArgumentError Libdl.dlpath(C_NULL)

# dlsym can only return nothing when throw_error=false.
@testset "dlsym return type inference ($S)" for S in (Symbol, String)
    @test Base.infer_return_type(Libdl.dlsym, Tuple{Ptr{Cvoid}, S}) === Ptr{Cvoid}
    @test Base.infer_return_type(Tuple{Ptr{Cvoid}, S}) do hnd, s
        Libdl.dlsym(hnd, s; throw_error=false)
    end === Union{Nothing, Ptr{Cvoid}}
end

# Find the library directory by finding the path of libjulia-internal (or libjulia-internal-debug,
# as the case may be) to get the private library directory
private_libdir = if Base.isdebugbuild()
    dirname(abspath(Libdl.dlpath("libjulia-internal-debug")))
else
    dirname(abspath(Libdl.dlpath("libjulia-internal")))
end

# libjulia-internal is a shared library here, so it reports its own path
let p = ccall(:jl_get_libjulia_internal_path, Cstring, ())
    @test p != C_NULL
    Sys.iswindows() && Libc.free(p)
end
@test realpath(Base.Libc.Libdl.private_shlibdir()) == realpath(private_libdir)

# a name in a list can be a Symbol, but the result is always a string
let path = joinpath(private_libdir, "libccalltest")
    @test Libdl.find_library([:libccalltest], [private_libdir]) == path
    @test Libdl.find_library([Symbol(path)]) == path
end
@test !isempty(Libdl.find_library(["libccalltest"], [private_libdir]))
@test !isempty(Libdl.find_library("libccalltest", [private_libdir]))
@test !isempty(Libdl.find_library(:libccalltest, [private_libdir]))
# a single location does not have to be in a list (#17936)
for names in (["libccalltest"], "libccalltest", :libccalltest)
    @test Libdl.find_library(names, private_libdir) == joinpath(private_libdir, "libccalltest")
end

# dlopen should be able to handle absolute and relative paths, with and without dlext
let dl = C_NULL
    try
        dl = Libdl.dlopen(abspath(joinpath(private_libdir, "libccalltest")); throw_error=false)
        @test dl !== nothing
    finally
        Libdl.dlclose(dl)
    end
end

let dl = C_NULL
    try
        dl = Libdl.dlopen(abspath(joinpath(private_libdir, "libccalltest.$(Libdl.dlext)")); throw_error=false)
        @test dl !== nothing
    finally
        Libdl.dlclose(dl)
    end
end

let dl = C_NULL
    try
        dl = Libdl.dlopen(relpath(joinpath(private_libdir, "libccalltest")); throw_error=false)
        @test dl !== nothing
    finally
        Libdl.dlclose(dl)
    end
end

let dl = C_NULL
    try
        dl = Libdl.dlopen(relpath(joinpath(private_libdir, "libccalltest.$(Libdl.dlext)")); throw_error=false)
        @test dl !== nothing
    finally
        Libdl.dlclose(dl)
    end
end

let dl = C_NULL
    try
        dl = Libdl.dlopen("./foo"; throw_error=false)
        @test dl === nothing
    finally
        Libdl.dlclose(dl)
    end
end

# unqualified names present in DL_LOAD_PATH
let dl = C_NULL
    try
        dl = Libdl.dlopen("libccalltest"; throw_error=false)
        @test dl !== nothing
    finally
        Libdl.dlclose(dl)
    end
end

let dl = C_NULL
    try
        dl = Libdl.dlopen(string("libccalltest",".",Libdl.dlext); throw_error=false)
        @test dl !== nothing
    finally
        Libdl.dlclose(dl)
    end
end

# path with dlopen-able file first in load path
#=
let dl = C_NULL,
    tmpdir = mktempdir(),
    fpath = joinpath(tmpdir,"libccalltest")
    try
        write(open(fpath,"w"))
        push!(Libdl.DL_LOAD_PATH, @__DIR__)
        push!(Libdl.DL_LOAD_PATH, dirname(fpath))
        dl = Libdl.dlopen_e("libccalltest")
        @test dl != C_NULL
    finally
        pop!(Libdl.DL_LOAD_PATH)
        pop!(Libdl.DL_LOAD_PATH)
        rm(tmpdir, recursive=true)
    end
end
=#

# path with dlopen-able file second in load path
#=
let dl = C_NULL,
    tmpdir = mktempdir(),
    fpath = joinpath(tmpdir,"libccalltest")
    try
        write(open(fpath,"w"))
        push!(Libdl.DL_LOAD_PATH, dirname(fpath))
        push!(Libdl.DL_LOAD_PATH, @__DIR__)
        dl = Libdl.dlopen_e("libccalltest")
        @test dl != C_NULL
    finally
        pop!(Libdl.DL_LOAD_PATH)
        pop!(Libdl.DL_LOAD_PATH)
        rm(tmpdir, recursive=true)
    end
end
=#

# test dlpath
let dl = C_NULL
    try
        path = abspath(joinpath(private_libdir, "libccalltest"))
        dl = Libdl.dlopen(path; throw_error=false)
        @test dl !== nothing
        @test Base.samefile(abspath(Libdl.dlpath(dl)),
                            abspath(Libdl.dlpath(path)))
        @test Base.samefile(abspath(Libdl.dlpath(dl)),
                            string(path,".",Libdl.dlext))
    finally
        Libdl.dlclose(dl)
    end
end

# test that `dlpath(name)` does not unload a library that it had to load (issue #39715), and
# does not keep a library loaded that was loaded already
let libname = "libccalllazyfoo.$(Libdl.dlext)",
    path = joinpath(private_libdir, libname),
    isloaded() = any(p -> basename(p) == libname, dllist())

    @test !isloaded()
    @test Base.samefile(dlpath(path), path)
    @test isloaded()
    dl = dlopen(path)
    @test dlpath(path) == dlpath(dl)
    # Drop our reference, and the one from the first `dlpath`
    dlclose(dl)
    @test isloaded()
    dlclose(dl)
    @test !isloaded()
end
@test_throws ErrorException dlpath("./foo")

# opening a library that does not exist throws an ErrorException
@test_throws ErrorException Libdl.dlopen("./foo")

# opening a versioned library that does not exist does not result in adding extension twice
err = @test_throws ErrorException Libdl.dlopen("./foo.$(Libdl.dlext).0")
@test !occursin("foo.$(Libdl.dlext).0.$(Libdl.dlext)", err.value.msg)
err = @test_throws ErrorException Libdl.dlopen("./foo.$(Libdl.dlext).0.22.1")
@test !occursin("foo.$(Libdl.dlext).0.22.1.$(Libdl.dlext)", err.value.msg)

# test dlsym
let dl = C_NULL
    try
        dl = Libdl.dlopen(abspath(joinpath(private_libdir, "libccalltest")))
        fptr = Libdl.dlsym(dl, :set_verbose)
        @test fptr !== nothing
        @test_throws ErrorException Libdl.dlsym(dl, :foo)

        fptr = Libdl.dlsym_e(dl, :set_verbose)
        @test fptr != C_NULL
        fptr = Libdl.dlsym_e(dl, :foo)
        @test fptr == C_NULL
    finally
        Libdl.dlclose(dl)
    end
end

# test do-block dlopen
Libdl.dlopen(abspath(joinpath(private_libdir, "libccalltest"))) do dl
    fptr = Libdl.dlsym(dl, :set_verbose)
    @test fptr !== nothing
    @test_throws ErrorException Libdl.dlsym(dl, :foo)

    fptr = Libdl.dlsym_e(dl, :set_verbose)
    @test fptr != C_NULL
    fptr = Libdl.dlsym_e(dl, :foo)
    @test fptr == C_NULL
end

# test dlclose
# If dl is NULL, jl_dlclose should return -1 and dlclose should return false
# dlclose should return true on success and false on failure
let dl = C_NULL
    @test -1 == ccall(:jl_dlclose, Cint, (Ptr{Cvoid},), dl)
    @test !Libdl.dlclose(dl)

    dl = Libdl.dlopen("libccalltest"; throw_error=false)
    @test dl !== nothing

    @test Libdl.dlclose(dl)
    @test_skip !Libdl.dlclose(dl)   # Syscall doesn't fail on Win32
end

# test DL_LOAD_PATH handling and @executable_path expansion
mktempdir() do dir
    # Create a `libdcalltest` in a directory that is not on our load path
    src_path = joinpath(private_libdir, "libccalltest.$(Libdl.dlext)")
    dst_path = joinpath(dir, "libdcalltest.$(Libdl.dlext)")
    cp(src_path, dst_path)

    # Add an absurdly long entry to the load path to verify it doesn't lead to a buffer overflow
    push!(Base.DL_LOAD_PATH, joinpath(dir, join(rand('a':'z', 10000))))

    # Add the temporary directory to load path by absolute path
    push!(Base.DL_LOAD_PATH, dir)

    # Test that we can now open that file
    Libdl.dlopen("libdcalltest") do dl
        fptr = Libdl.dlsym(dl, :set_verbose)
        @test fptr !== nothing
        @test_throws ErrorException Libdl.dlsym(dl, :foo)

        fptr = Libdl.dlsym_e(dl, :set_verbose)
        @test fptr != C_NULL
        fptr = Libdl.dlsym_e(dl, :foo)
        @test fptr == C_NULL
    end

    # Skip these tests if the temporary directory is not on the same filesystem
    # as the BINDIR, as in that case, a relative path will never work.
    if Base.Filesystem.splitdrive(dir)[1] != Base.Filesystem.splitdrive(Sys.BINDIR)[1]
        return
    end

    empty!(Base.DL_LOAD_PATH)
    push!(Base.DL_LOAD_PATH, joinpath(dir, join(rand('a':'z', 10000))))

    # Add this temporary directory to our load path, now using `@executable_path` to do so.
    push!(Base.DL_LOAD_PATH, joinpath("@executable_path", relpath(dir, Sys.BINDIR)))

    # Test that we can now open that file
    Libdl.dlopen("libdcalltest") do dl
        fptr = Libdl.dlsym(dl, :set_verbose)
        @test fptr !== nothing
        @test_throws ErrorException Libdl.dlsym(dl, :foo)

        fptr = Libdl.dlsym_e(dl, :set_verbose)
        @test fptr != C_NULL
        fptr = Libdl.dlsym_e(dl, :foo)
        @test fptr == C_NULL
    end
end

## Tests for LazyLibrary
# Path piece whose `string()` records that it was resolved, to check that `show` stays lazy
mutable struct ResolvingPiece
    resolved::Bool
end
Base.string(p::ResolvingPiece) = (p.resolved = true; "dir")

@testset "LazyLibrary" begin
    lclf_path = joinpath(private_libdir, "libccalllazyfoo.$(Libdl.dlext)")
    lclb_path = joinpath(private_libdir, "libccalllazybar.$(Libdl.dlext)")

    # Ensure that our modified copy of `libccalltest` is not currently loaded
    @test !any(contains.(dllist(), lclf_path))
    @test !any(contains.(dllist(), lclb_path))

    # Create a `LazyLibrary` structure that loads `libccalllazybar`
    global lclf_loaded = false
    global lclb_loaded = false

    # We don't provide `dlclose()` on `LazyLibrary`'s since it is dangerous, you have to manage it yourself:
    function close_libs()
        global lclf_loaded = false
        global lclb_loaded = false
        if libccalllazybar.handle != C_NULL
            dlclose(libccalllazybar.handle)
        end
        if libccalllazyfoo.handle != C_NULL
            dlclose(libccalllazyfoo.handle)
        end
        @atomic libccalllazyfoo.handle = C_NULL
        @atomic libccalllazybar.handle = C_NULL
        @test !any(contains.(dllist(), lclf_path))
        @test !any(contains.(dllist(), lclb_path))
    end

    let libccalllazyfoo = LazyLibrary(lclf_path; on_load_callback=() -> global lclf_loaded = true),
        libccalllazybar = LazyLibrary(lclb_path; dependencies=[libccalllazyfoo], on_load_callback=() -> global lclb_loaded = true)
        eval(:(const libccalllazyfoo = $libccalllazyfoo))
        eval(:(const libccalllazybar = $libccalllazybar))
    end
    Core.@latestworld

    # Creating `LazyLibrary` doesn't actually load anything
    @test !lclf_loaded
    @test !lclb_loaded

    # Explicitly calling `dlopen()` does:
    dlopen(libccalllazybar)
    @test lclf_loaded
    @test lclb_loaded
    close_libs()

    # Test that the library gets loaded when you use `ccall()`
    compiled_bar() = ccall((:bar, libccalllazybar), Cint, (Cint,), 2)
    @test ccall((:bar, libccalllazybar), Cint, (Cint,), 2) == compiled_bar() == 6
    @test lclf_loaded
    @test lclb_loaded
    close_libs()

    # Test that `@ccall` works:
    @test @ccall(libccalllazybar.bar(2::Cint)::Cint) == 6
    @test lclf_loaded
    @test lclb_loaded
    close_libs()

    # Test that `dlpath()` works
    @test dlpath(libccalllazybar) == realpath(string(libccalllazybar.path))
    @test lclf_loaded
    close_libs()

    # Test that `cglobal()` works, both compiled and runtime emulation
    compiled_cglobal() = cglobal((:bar, libccalllazybar))
    @test cglobal((:bar, libccalllazybar)) === compiled_cglobal() === dlsym(dlopen(libccalllazybar), :bar)
    @test lclf_loaded
    close_libs()

    # Test that we can use lazily-evaluated library names:
    libname = LazyLibraryPath(private_libdir, "libccalllazyfoo.$(Libdl.dlext)")
    lazy_name_lazy_lib = LazyLibrary(libname)
    @test dlpath(lazy_name_lazy_lib) == realpath(string(libname))

    # Test that `show` is compact and does not resolve the lazy path
    @test repr(libccalllazyfoo) == "LazyLibrary($(repr(lclf_path)))"
    @test repr(libname) == "LazyLibraryPath($(repr(private_libdir)), $(repr("libccalllazyfoo.$(Libdl.dlext)")))"
    @test repr(lazy_name_lazy_lib) == "LazyLibrary($(repr(libname)))"
    @test repr(LazyLibrary(BundledLazyLibraryPath("libfoo.$(Libdl.dlext)"))) ==
        "LazyLibrary($(repr("libfoo.$(Libdl.dlext)")))"
    let piece = ResolvingPiece(false),
        lazy_path = LazyLibraryPath(piece, "libfoo.$(Libdl.dlext)")
        @test repr(lazy_path) == "LazyLibraryPath($(repr(piece)), $(repr("libfoo.$(Libdl.dlext)")))"
        @test !piece.resolved
        @test string(lazy_path) == joinpath("dir", "libfoo.$(Libdl.dlext)")
        @test piece.resolved
    end

    let missing_lib = LazyLibrary("libdefinitely_missing"; on_load_callback=() -> error("unreachable")),
        missing_dep = LazyLibrary(lclf_path; dependencies=[missing_lib])
        @test dlopen(missing_lib; throw_error=false) === nothing
        @test missing_lib.handle == C_NULL
        @test dlopen(missing_dep; throw_error=false) === nothing
        @test missing_dep.handle == C_NULL
        @test_throws ErrorException dlopen(missing_lib)
    end

    # Opening a statically linked library opens its dependencies and runs its callback, but
    # does not load it
    let dep = LazyLibrary(lclf_path), callback_handles = []
        global liblinked = LazyLibrary("libdefinitely_missing"; dependencies = [dep],
                                       on_load_callback = () -> push!(callback_handles, dlopen(liblinked)))
        liblinked.linkage = :static
        @test dlopen(liblinked) == dlopen(liblinked) == C_NULL
        @test callback_handles == [C_NULL]
        @test dep.handle != C_NULL
        @test_throws ArgumentError dlsym(liblinked, :foo)
        @test_throws ArgumentError dlpath(liblinked)
        @test_throws "returned no handle" @ccall liblinked.foo()::Cvoid
        dlclose(dep.handle)
    end

    # Opening a dynamically linked library finds the copy that is already loaded
    let loaded = dlopen(lclf_path), ncallbacks = Ref(0)
        lib = LazyLibrary(joinpath("elsewhere", basename(lclf_path)); on_load_callback = () -> ncallbacks[] += 1)
        lib.linkage = :dynamic
        missing_lib = LazyLibrary("libdefinitely_missing"; on_load_callback = () -> error("unreachable"))
        missing_lib.linkage = :dynamic
        pushfirst!(DL_LOAD_PATH, private_libdir)
        try
            @test dlopen(lib) == dlopen(lib) == loaded
            @test ncallbacks[] == 1
            @test dlsym(lib, :foo) == dlsym(loaded, :foo)
            @test dlopen(missing_lib; throw_error = false) === nothing
            @test_throws ErrorException dlopen(missing_lib)
        finally
            popfirst!(DL_LOAD_PATH)
            dlclose(loaded)
            lib.handle == C_NULL || dlclose(lib.handle)
        end
    end

    # The linkage can be replaced in the image being written, without affecting this process
    mktempdir() do dir
        write(joinpath(dir, "LinkedLib.jl"), """
            module LinkedLib
            using Libdl
            const lib = LazyLibrary("libdefinitely_missing")
            const relinked = LazyLibrary("libdefinitely_missing")
            set_image_linkage(ll, linkage) =
                ccall(:jl_set_precompile_field_replace, Cvoid, (Any, Any, Any), ll, :linkage, linkage)
            set_image_linkage(lib, :static)
            set_image_linkage(relinked, :static)
            set_image_linkage(relinked, :lazy)
            lib.linkage === :lazy || error("the running process was affected")
            end
            """)
        script = """
            pushfirst!(LOAD_PATH, ARGS[1])
            pushfirst!(DEPOT_PATH, mktempdir(ARGS[1]))
            using LinkedLib
            exit(LinkedLib.lib.linkage === :static && LinkedLib.relinked.linkage === :lazy ? 0 : 1)
            """
        @test success(pipeline(`$(Base.julia_cmd()) --startup-file=no -e $script $dir`; stderr))
    end

    # Test parallel loading doesn't return C_NULL (issue #60378)
    script = """
    using Libdl
    ll = LazyLibrary(ARGS[1])
    handles = Vector{Ptr{Cvoid}}(undef, 10)
    @sync for i in 1:10
        Threads.@spawn handles[i] = dlopen(ll)
    end
    @assert all(h -> h != C_NULL, handles) "Some handles were C_NULL"
    @assert all(h -> h == handles[1], handles) "Handles were not all equal"
    """
    @test success(run(`$(Base.julia_cmd()) -t4 -e $script $lclf_path`))
end

@testset "Docstrings" begin
    @test isempty(Docs.undocumented_names(Libdl))
end

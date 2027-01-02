# This file is a part of Julia. License is MIT: https://julialang.org/license

# Where the source of a package or a file is, and what version of a package was loaded.

function find_source_file(path::AbstractString)
    (isabspath(path) || isfile(path)) && return path
    return find_base_source_file(path)
end

# Locate the source file of a method or stack frame, given the `path` recorded for it and its
# module `m`. The paths of Base and Core are relative to the `base` directory, and must not be
# mistaken for files of the same name in the current directory.
function find_source_file(path::AbstractString, m::Union{Module, Nothing})
    if m !== nothing && !isabspath(path) && (inbase(m) || moduleroot(m) === Core)
        file = find_base_source_file(path)
        file === nothing || return file
    end
    return find_source_file(path)
end

function find_base_source_file(path::AbstractString)
    share = joinpath(Sys.BINDIR, DATAROOTDIR, "julia")
    base_path = joinpath(share, "base", path)
    # The Compiler, JuliaSyntax and JuliaLowering are included from the data directory of the
    # build tree, which is next to `base` only there.
    build_share = normpath(DATAROOT, "julia", "")
    if startswith(normpath(path), build_share)
        base_path = joinpath(share, chopprefix(normpath(path), build_share))
    end
    return isfile(base_path) ? normpath(base_path) : nothing
end

"""
    @__FILE__ -> String

Expand to a string with the path to the file containing the
macrocall, or an empty string if evaluated by `julia -e <expr>`.
Return `nothing` if the macro was missing parser source information.
Alternatively see [`PROGRAM_FILE`](@ref).
"""
macro __FILE__()
    __source__.file === nothing && return nothing
    return String(__source__.file::Symbol)
end

"""
    @__DIR__ -> String

Macro to obtain the absolute path of the current directory as a string.

If in a script, returns the directory of the script containing the `@__DIR__` macrocall. If run from a
REPL or if evaluated by `julia -e <expr>`, returns the current working directory.

# Examples

The example illustrates the difference in the behaviors of `@__DIR__` and `pwd()`, by creating
a simple script in a different directory than the current working one and executing both commands:

```julia-repl
julia> cd("/home/JuliaUser") # working directory

julia> # create script at /home/JuliaUser/Projects
       open("/home/JuliaUser/Projects/test.jl","w") do io
           print(io, \"\"\"
               println("@__DIR__ = ", @__DIR__)
               println("pwd() = ", pwd())
           \"\"\")
       end

julia> # outputs script directory and current working directory
       include("/home/JuliaUser/Projects/test.jl")
@__DIR__ = /home/JuliaUser/Projects
pwd() = /home/JuliaUser
```
"""
macro __DIR__()
    __source__.file === nothing && return nothing
    _dirname = dirname(String(__source__.file::Symbol))
    return isempty(_dirname) ? pwd() : abspath(_dirname)
end

"""
    pathof(m::Module)

Return the path of the `m.jl` file that was used to `import` module `m`,
or `nothing` if `m` was not imported from a package.

Use [`dirname`](@ref) to get the directory part and [`basename`](@ref)
to get the file name part of the path.

See also [`pkgdir`](@ref).
"""
function pathof(m::Module)
    @lock require_lock begin
    pkgid = PkgId(m)
    origin = get(pkgorigins, pkgid, nothing)
    origin === nothing && return nothing
    path = origin.path
    path === nothing && return nothing
    return fixup_stdlib_path(path)
    end
end

"""
    pkgdir(m::Module[, paths::String...])

Return the root directory of the package that declared module `m`,
or `nothing` if `m` was not declared in a package. Optionally further
path component strings can be provided to construct a path within the
package root.

To get the root directory of the package that implements the current module
the form `pkgdir(@__MODULE__)` can be used.

If an extension module is given, the root of the parent package is returned.

```julia-repl
julia> pkgdir(Foo)
"/path/to/Foo.jl"

julia> pkgdir(Foo, "src", "file.jl")
"/path/to/Foo.jl/src/file.jl"
```

See also [`pathof`](@ref).

!!! compat "Julia 1.7"
    The optional argument `paths` requires at least Julia 1.7.
"""
function pkgdir(m::Module, paths::String...)
    rootmodule = moduleroot(m)
    path = pathof(rootmodule)
    path === nothing && return nothing
    path, base = splitdir(dirname(path))
    if base == "src"
        # package source in `../src/Foo.jl`
    elseif base == "ext"
        # extension source in `../ext/FooExt.jl`
    elseif basename(path) == "ext"
        # extension source in `../ext/FooExt/FooExt.jl`
        path = dirname(path)
    else
        # not a recognized package layout, e.g. a bare `Foo.jl` in a load path entry
        return nothing
    end
    return joinpath(path, paths...)
end

"""
    pkgversion(m::Module)

If the module `m` belongs to a versioned package, return the
version number of that package. Otherwise return `nothing`.

The version is read from the package's Project.toml during package
load.

To get the version of the package that imported the current module
the form `pkgversion(@__MODULE__)` can be used.

!!! compat "Julia 1.9"
    This function was introduced in Julia 1.9.
"""
function pkgversion(m::Module)
    @lock require_lock begin
        pkgorigin = get(pkgorigins, PkgId(moduleroot(m)), nothing)
        if pkgorigin !== nothing && pkgorigin.version !== nothing
            return pkgorigin.version
        end
        path = pkgdir(m)
        path === nothing && return nothing
        v = get_pkgversion_from_path(path)
        if pkgorigin !== nothing
            pkgorigin.version = v
        end
        return v
    end
end

"""
    pkgrevision(m::Module)

If the module `m` belongs to a package that was added from a git repository at a
specific revision (e.g. with `Pkg.add(url=..., rev="main")`), return that revision
as recorded in the manifest of the environment the package was loaded from, at the
time it was loaded.
Otherwise return `nothing`.

The revision is returned as it was given when the package was added (a branch, tag
or commit), not resolved to the commit that is checked out.

!!! compat "Julia 1.15"
    This function was introduced in Julia 1.15.
"""
function pkgrevision(m::Module)
    @lock require_lock begin
        pkg = PkgId(moduleroot(m))
        triggers = get(EXT_PRIMED, pkg, nothing)
        triggers === nothing || (pkg = triggers[1])
        pkgorigin = get(pkgorigins, pkg, nothing)
        pkgorigin === nothing && return nothing
        return pkgorigin.revision
    end
end

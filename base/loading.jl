# This file is a part of Julia. License is MIT: https://julialang.org/license

# Base.require is the implementation for the `import` statement
const require_lock = ReentrantLock()

# Cross-platform case-sensitive path canonicalization

if Sys.isunix() && !Sys.isapple()
    # assume case-sensitive filesystems, don't have to do anything
    isfile_casesensitive(path) = isaccessiblefile(path)
elseif Sys.iswindows()
    # Compare against the case-preserved filename in the directory entry.
    function isfile_casesensitive(path)
        isaccessiblefile(path) || return false  # Fail fast
        name = basename(path)
        isempty(name) && return false # e.g. a trailing path separator, which `stat` ignores
        # Filesystem queries can block.
        # Not `Cwstring`, whose conversion calls `repr(::Vector{UInt16})` that `--trim` cannot verify.
        matches = @ccall gc_safe=true jl_win_filename_matches(cwstring(path)::Ptr{UInt16}, cwstring(name)::Ptr{UInt16})::Cint
        # Accept existing files if the directory entry cannot be read (e.g. permission denied).
        return matches != 0
    end
elseif Sys.isapple()
    # HFS+ filesystem is case-preserving. The getattrlist API returns
    # a case-preserved filename. In the rare event that HFS+ is operating
    # in case-sensitive mode, this will still work but will be redundant.

    # Constants from <sys/attr.h>
    const ATRATTR_BIT_MAP_COUNT = 5
    const ATTR_CMN_NAME = 1
    const BITMAPCOUNT = 1
    const COMMONATTR = 5
    const FSOPT_NOFOLLOW = 1  # Don't follow symbolic links

    const attr_list = zeros(UInt8, 24)
    attr_list[BITMAPCOUNT] = ATRATTR_BIT_MAP_COUNT
    attr_list[COMMONATTR] = ATTR_CMN_NAME

    # This essentially corresponds to the following C code:
    # attrlist attr_list;
    # memset(&attr_list, 0, sizeof(attr_list));
    # attr_list.bitmapcount = ATTR_BIT_MAP_COUNT;
    # attr_list.commonattr = ATTR_CMN_NAME;
    # struct Buffer {
    #    u_int32_t total_length;
    #    u_int32_t filename_offset;
    #    u_int32_t filename_length;
    #    char filename[max_filename_length];
    # };
    # Buffer buf;
    # getattrpath(path, &attr_list, &buf, sizeof(buf), FSOPT_NOFOLLOW);
    function isfile_casesensitive(path)
        isaccessiblefile(path) || return false
        path_basename = String(basename(path))
        local casepreserved_basename
        header_size = 12
        buf = Vector{UInt8}(undef, length(path_basename) + header_size + 1)
        while true
            ret = ccall(:getattrlist, Cint,
                        (Cstring, Ptr{Cvoid}, Ptr{Cvoid}, Csize_t, Culong),
                        path, attr_list, buf, sizeof(buf), FSOPT_NOFOLLOW)
            systemerror(:getattrlist, ret ≠ 0)
            filename_length = GC.@preserve buf unsafe_load(
              convert(Ptr{UInt32}, pointer(buf) + 8))
            if (filename_length + header_size) > length(buf)
                resize!(buf, filename_length + header_size)
                continue
            end
            casepreserved_basename =
              view(buf, (header_size+1):(header_size+filename_length-1))
            break
        end
        # Hack to compensate for inability to create a string from a subarray with no allocations.
        codeunits(path_basename) == casepreserved_basename && return true

        # If there is no match, it's possible that the file does exist but HFS+
        # performed unicode normalization. See  https://developer.apple.com/library/mac/qa/qa1235/_index.html.
        isascii(path_basename) && return false
        codeunits(Unicode.normalize(path_basename, :NFD)) == casepreserved_basename
    end
else
    # Generic fallback that performs a slow directory listing.
    function isfile_casesensitive(path)
        isaccessiblefile(path) || return false
        dir, filename = splitdir(path)
        any(readdir(dir) .== filename)
    end
end

# Check if the file is accessible. If stat fails return `false`

function isaccessibledir(dir)
    return try
        isdir(dir)
    catch err
        err isa IOError || rethrow()
        false
    end
end

function isaccessiblefile(file)
    return try
        isfile(file)
    catch err
        err isa IOError || rethrow()
        false
    end
end

function isaccessiblepath(path)
    return try
        ispath(path)
    catch err
        err isa IOError || rethrow()
        false
    end
end

## SHA1 and SHA256 ##
for (name, namestr, numbytes) in [(:SHA1, "SHA1", 20), (:SHA256, "SHA256", 32)]
    @eval begin
        struct $name
            bytes::NTuple{$numbytes, UInt8}
        end
        function $name(bytes::Vector{UInt8})
            length(bytes) == $numbytes ||
                throw(ArgumentError("wrong number of bytes for " * string($namestr) * ": Expected " * string($numbytes) * " bytes, got $(length(bytes))"))
            return $name(ntuple(i->bytes[i], Val($numbytes)))
        end
        $name(s::AbstractString) = $name(hex2bytes(s))
        parse(::Type{$name}, s::AbstractString) = $name(s)
        function tryparse(::Type{$name}, s::AbstractString)
            try
                return parse($name, s)
            catch e
                if isa(e, ArgumentError)
                    return nothing
                end
                rethrow(e)
            end
        end

        string(hash::$name) = bytes2hex(hash.bytes)
        print(io::IO, hash::$name) = bytes2hex(io, hash.bytes)
        show(io::IO, hash::$name) = print(io, $namestr * "(\"", hash, "\")")

        isless(a::$name, b::$name) = isless(a.bytes, b.bytes)
        hash(a::$name, h::UInt) = hash(($name, a.bytes), h)
        ==(a::$name, b::$name) = a.bytes == b.bytes
    end
end

# fake uuid5 function (for self-assigned UUIDs)
# TODO: delete and use real uuid5 once it's in stdlib

function uuid5(namespace::UUID, key::String)
    u::UInt128 = 0
    h = hash(namespace)
    for _ = 1:sizeof(u)÷sizeof(h)
        u <<= sizeof(h) << 3
        u |= (h = hash(key, h))
    end
    u &= 0xffffffffffff0fff3fffffffffffffff
    u |= 0x00000000000050008000000000000000
    return UUID(u)
end

const ns_dummy_uuid = UUID("fe0723d6-3a44-4c41-8065-ee0f42c8ceab")

function dummy_uuid(project_file::String)
    @lock require_lock begin
    cache = loading_cache()
    if cache !== nothing
        uuid = get(cache.dummy_uuid, project_file, nothing)
        uuid === nothing || return uuid
    end
    project_path = try
        realpath(project_file)
    catch ex
        ex isa IOError || rethrow()
        project_file
    end
    uuid = uuid5(ns_dummy_uuid, project_path)
    if cache !== nothing
        cache.dummy_uuid[project_file] = uuid
    end
    return uuid
    end
end

## package path slugs: turning UUID + SHA1 into a pair of 5-byte "slugs" ##

const slug_chars = String(['A':'Z'; 'a':'z'; '0':'9'])

function slug(x::UInt32, p::Int)
    sprint(sizehint=p) do io
        y = x
        n = UInt32(length(slug_chars))
        for i = 1:p
            y, d = divrem(y, n)
            write(io, slug_chars[1+d])
        end
    end
end

function package_slug(uuid::UUID, p::Int=5)
    crc = _crc32c(uuid)
    return slug(crc, p)
end

function version_slug(uuid::UUID, sha1::SHA1, p::Int=5)
    crc = _crc32c(uuid)
    crc = _crc32c(sha1.bytes, crc)
    return slug(crc, p)
end

mutable struct CachedTOMLDict
    path::String
    inode::UInt64
    mtime::Float64
    size::Int64
    hash::UInt32
    time::Float64 # when the file was read
    d::Dict{String, Any}
end

function CachedTOMLDict(p::TOML.Parser, path::String)
    t = time()
    s = stat(path)
    content = read(path)
    crc32 = _crc32c(content)
    TOML.reinit!(p, String(content); filepath=path)
    d = TOML.parse(p)
    return CachedTOMLDict(
        path,
        s.inode,
        s.mtime,
        s.size,
        crc32,
        t,
        d,
   )
end

function get_updated_dict(p::TOML.Parser, f::CachedTOMLDict)
    t = time()
    s = stat(f.path)
    # Some file systems store the time in units of up to 2 seconds. So if the file had just been
    # changed when it was read, it can have been changed again and still have the same `mtime`.
    if s.inode != f.inode || s.mtime != f.mtime || f.size != s.size || f.time - f.mtime < 2
        content = read(f.path)
        new_hash = _crc32c(content)
        if new_hash != f.hash
            TOML.reinit!(p, String(content); filepath=f.path)
            f.d = TOML.parse(p) # if this throws, the next call has to try again
            f.hash = new_hash
        end
        f.inode = s.inode
        f.mtime = s.mtime
        f.size = s.size
        f.time = t
    end
    return f.d
end

"""
    struct PkgLoadSpec

A PkgLoadSpec is the result of a `locate_package` operation and specifies how
and wherefrom to load a julia package.
"""
struct PkgLoadSpec
    path::String
    julia_edition::Tuple{Int, Int}

    function PkgLoadSpec(path::String, julia_edition::Tuple{Int, Int})
        @assert normalized_edition(julia_edition) == julia_edition
        new(path, julia_edition)
    end
end

struct LoadingCache
    load_path::Vector{String}
    active_project::Union{Nothing, String}
    dummy_uuid::Dict{String, UUID}
    env_project_file::Dict{String, Union{Bool, String}}
    project_file_manifest_path::Dict{String, Union{Nothing, String}}
    require_parsed::Set{String}
    identified_where::Dict{Tuple{PkgId, String}, Union{Nothing, Tuple{PkgId, String}}}
    identified::Dict{String, Union{Nothing, Tuple{PkgId, String}}}
    located::Dict{Tuple{PkgId, Union{String, Nothing}}, Union{Tuple{PkgLoadSpec, String}, Nothing}}
    task::Task # that made it
end
# The cache that a task installs while it loads a package. Another task can load one from another
# environment at the same time, because `require` releases `require_lock` while it waits.
# n.b.: `require_lock` protects what the caches contain, except for `load_path` and `active_project`,
# which don't change
struct LoadingCacheRef end
const LOADING_CACHE = LoadingCacheRef()
getindex(::LoadingCacheRef) = get(task_local_storage(), :loading_cache, nothing)::Union{LoadingCache, Nothing}
setindex!(::LoadingCacheRef, cache::Union{LoadingCache, Nothing}) = task_local_storage(:loading_cache, cache)
# for the environment of `parent`, or for the active one if that is `nothing`
LoadingCache(parent=loading_cache()) = LoadingCache(
    load_path(parent),
    parent === nothing ? active_project() : parent.active_project,
    Dict{String, UUID}(),
    Dict{String, Union{Bool, String}}(),
    Dict{String, Union{Nothing, String}}(),
    Set{String}(),
    Dict{Tuple{PkgId, String}, Union{Nothing, Tuple{PkgId, String}}}(),
    Dict{String, Union{Nothing, Tuple{PkgId, String}}}(),
    Dict{Tuple{PkgId, Union{String, Nothing}}, Union{Tuple{PkgLoadSpec, String}, Nothing}}(),
    current_task()
)
# the cache of a request to a precompile session, seen only by tasks of that session
const SESSION_LOADING_CACHE = ScopedValues.ScopedValue{Union{LoadingCache, Nothing}}(nothing)
function loading_cache()
    cache = SESSION_LOADING_CACHE[]
    cache === nothing || return cache
    return LOADING_CACHE[]
end


struct TOMLCache{Dates}
    p::TOML.Parser{Dates}
    d::Dict{String, CachedTOMLDict}
end
TOMLCache(p::TOML.Parser) = TOMLCache(p, Dict{String, CachedTOMLDict}())
TOMLCache(p::TOML.Parser, d::Dict{String, Dict{String, Any}}) = TOMLCache(p, convert(Dict{String, CachedTOMLDict}, d))

const TOML_CACHE = TOMLCache(TOML.Parser{nothing}())

function uninit_toml_cache()
    empty!(TOML_CACHE.d)
    TOML.reinit!(TOML_CACHE.p, "")
    nothing
end

parsed_toml(project_file::AbstractString) = parsed_toml(project_file, TOML_CACHE, require_lock)
function parsed_toml(project_file::AbstractString, toml_cache::TOMLCache, toml_lock::ReentrantLock)
    lock(toml_lock) do
        cache = loading_cache()
        dd = if !haskey(toml_cache.d, project_file)
            d = CachedTOMLDict(toml_cache.p, project_file)
            toml_cache.d[project_file] = d
            d.d
        else
            d = toml_cache.d[project_file]
            # We are in a require call and have already parsed this TOML file
            # assume that it is unchanged to avoid hitting disk
            if cache !== nothing && project_file in cache.require_parsed
                d.d
            else
                get_updated_dict(toml_cache.p, d)
            end
        end
        if cache !== nothing
            push!(cache.require_parsed, project_file)
        end
        return dd
    end
end

## package identification: determine unique identity of package to be loaded ##

# Used by Pkg but not used in loading itself
function find_package(arg) # ::Union{Nothing,String}
    @lock require_lock begin
    pkgenv = identify_package_env(arg)
    pkgenv === nothing && return nothing
    pkg, env = pkgenv
    return locate_package(pkg, env)
    end
end

# is there a better/faster ground truth?
function is_stdlib(pkgid::PkgId)
    pkgid.name in readdir(Sys.STDLIB) || return false
    stdlib_root = joinpath(Sys.STDLIB, pkgid.name)
    project_file = locate_project_file(stdlib_root)
    if project_file isa String
        d = parsed_toml(project_file)
        uuid = get(d, "uuid", nothing)::Union{String, Nothing}
        if uuid !== nothing
            return UUID(uuid) == pkgid.uuid
        end
    end
    return false
end

"""
    Base.identify_package_env(name::String)::Union{Tuple{PkgId, String}, Nothing}
    Base.identify_package_env(where::Union{Module,PkgId}, name::String)::Union{Tuple{PkgId, Union{String, Nothing}}, Nothing}

Same as [`Base.identify_package`](@ref) except that the path to the environment where the package is identified
is also returned, except when the identity is not identified.
"""
identify_package_env(where::Module, name::String) = identify_package_env(PkgId(where), name)
function identify_package_env(where::PkgId, name::String)
    # Special cases
    if where.name === name
        # Project tries to load itself
        return (where, nothing)
    elseif where.uuid === nothing
        # Project without Project.toml - treat as toplevel load
        return identify_package_env(nothing, name)
    end

    # Check if we have a cached answer for this
    assert_havelock(require_lock)
    cache = loading_cache()
    cache_key = (where, name)
    if cache !== nothing
        pkg_env = get(cache.identified_where, cache_key, missing)
        pkg_env === missing || return pkg_env
    end

    # Main part: Search through all environments in the load path to see if we have
    # a matching entry.
    pkg_env = nothing
    for env in load_path()
        pkgid = environment_deps_get(env, where, name)
        # If we didn't find `where` at all, keep looking through the environment stack
        pkgid === nothing && continue
        if pkgid.uuid !== nothing
            pkg_env = (pkgid, env)
        end
        # If we don't have pkgid.uuid, still break here - this is a sentinel that indicates
        # that we've found `where` but it did not have the required dependency. We terminate the search.
        break
    end
    if pkg_env === nothing
        # if not found it could be that manifests are from a different julia version/commit
        # where stdlib dependencies have changed, so look up deps based on the stdlib Project.toml
        # as a fallback
        if is_stdlib(where)
            pkg_env = identify_stdlib_project_dep(where, name)
        else
            # or that `where` is an extension of a stdlib that is not in the manifests
            triggers = get(EXT_PRIMED, where, nothing)
            if triggers !== nothing && is_stdlib(triggers[1])
                pkg_env = identify_stdlib_project_dep(triggers[1], name, #=ext=#true)
            end
        end
    end

    # Cache the result
    if cache !== nothing
        cache.identified_where[cache_key] = pkg_env
    end
    return pkg_env
end
function identify_package_env(where::Nothing, name::String)
    # Check if we have a cached answer for this
    assert_havelock(require_lock)
    cache = loading_cache()
    if cache !== nothing
        pkg_env = get(cache.identified, name, missing)
        pkg_env === missing || return pkg_env
    end

    # Main part: Search through all environments in the load path to see if we have
    # a matching entry.
    pkg_env = nothing
    for env in load_path()
        pkgid = environment_deps_get(env, nothing, name)
        # If we didn't find `where` at all, keep looking through the environment stack
        pkgid === nothing && continue
        pkg_env = (pkgid, env)
        break
    end

    # Cache the result
    if cache !== nothing
        cache.identified[name] = pkg_env
    end
    return pkg_env
end
identify_package_env(name::String) = identify_package_env(nothing, name)

function identify_stdlib_project_dep(stdlib::PkgId, depname::String, ext::Bool=false)
    @debug """
    Stdlib $(repr(MIME"text/plain"(), stdlib)) is trying to load `$depname`
    which is not listed as a dep in the load path manifests, so resorting to search
    in the stdlib Project.tomls for true deps"""
    stdlib_projfile = locate_project_file(joinpath(Sys.STDLIB, stdlib.name))
    stdlib_projfile === nothing && return nothing
    found = explicit_project_deps_get(stdlib_projfile, depname)
    if found === nothing && ext
        # an extension can also load the weak dependencies that trigger it
        weakdeps = get(parsed_toml(stdlib_projfile), "weakdeps", nothing)::Union{Dict{String, Any}, Nothing}
        uuid = weakdeps === nothing ? nothing : get(weakdeps, depname, nothing)::Union{String, Nothing}
        uuid === nothing || (found = UUID(uuid))
    end
    if found !== nothing
        @debug "$(repr(MIME"text/plain"(), stdlib)) indeed depends on $depname in project $stdlib_projfile"
        pkgid = PkgId(found, depname)
        return pkgid, stdlib_projfile
    end
    return nothing
end

_nothing_or_first(x) = x === nothing ? nothing : first(x)

"""
    Base.identify_package(name::String)::Union{PkgId, Nothing}
    Base.identify_package(where::Union{Module,PkgId}, name::String)::Union{PkgId, Nothing}

Identify the package by its name from the current environment stack, returning
its `PkgId`, or `nothing` if it cannot be found.

If only the `name` argument is provided, it searches each environment in the
stack and its named direct dependencies.

The `where` argument provides the context from where to search for the
package: in this case it first checks if the name matches the context itself,
otherwise it searches all recursive dependencies (from the resolved manifest of
each environment) until it locates the context `where`, and from there
identifies the dependency with the corresponding name.

```jldoctest
julia> Base.identify_package("Pkg") # Pkg is a dependency of the default environment
Pkg [44cfe95a-1eb2-52ea-b672-e2afdf69b78f]

julia> using LinearAlgebra

julia> Base.identify_package(LinearAlgebra, "Pkg") # Pkg is not a dependency of LinearAlgebra
```
"""
identify_package(where::Module, name::String) = @lock require_lock _nothing_or_first(identify_package_env(where, name))
identify_package(where::PkgId, name::String)  = @lock require_lock _nothing_or_first(identify_package_env(where, name))
identify_package(name::String)                = @lock require_lock _nothing_or_first(identify_package_env(name))

# With `require_file = false`, the result may name an entry-point file that does not exist.
function locate_package_env(pkg::PkgId, stopenv::Union{String, Nothing}=nothing, require_file::Bool=true)::Union{Nothing,Tuple{PkgLoadSpec, String}}
    assert_havelock(require_lock)
    cache = require_file ? loading_cache() : nothing
    if cache !== nothing
        specenv = get(cache.located, (pkg, stopenv), missing)
        specenv === missing || return specenv
    end
    (env′, spec) = @label found begin
        if pkg.uuid === nothing
            # The project we're looking for does not have a Project.toml (n.b. - present
            # `Project.toml` without UUID gets a path-based dummy UUID). It must have
            # come from an implicit manifest environment, so go through those only.
            # N.B.: Implicitly loaded packages do not participate in syntax versioning.
            for env in load_path()
                project_file = env_project_file(env)
                (project_file isa Bool && project_file) || continue
                found = implicit_manifest_pkgid(env, pkg.name)
                if found !== nothing && found.uuid === nothing
                    @assert found.name == pkg.name
                    break found (env, implicit_manifest_uuid_load_spec(env, pkg))
                end
                if !(loading_extension || precompiling_extension)
                    stopenv == env && break found (nothing, nothing)
                end
            end
        else
            for env in load_path()
                spec = manifest_uuid_load_spec(env, pkg)
                # missing is used as a sentinel to stop looking further down in envs
                if spec === missing
                    is_stdlib(pkg) && break
                    break found (nothing, nothing)
                end
                if spec !== nothing
                    break found (env, spec)
                end
                if !(loading_extension || precompiling_extension)
                    stopenv == env && break
                end
            end
            # Allow loading of stdlibs if the name/uuid are given
            # e.g. if they have been explicitly added to the project/manifest
            mbyspec = manifest_uuid_load_spec(Sys.STDLIB, pkg)
            if mbyspec isa PkgLoadSpec
                break found (Sys.STDLIB, mbyspec)
            end
        end
        (nothing, nothing)
    end
    if require_file && spec !== nothing && !isfile_casesensitive(spec.path)
        spec = nothing
    end
    if cache !== nothing
        cache.located[(pkg, stopenv)] = spec === nothing ? nothing : (spec, something(env′))
    end
    spec === nothing && return nothing
    return spec, something(env′)
end

"""
    Base.locate_package(pkg::PkgId)::Union{String, Nothing}

The path to the entry-point file for the package corresponding to the identifier
`pkg`, or `nothing` if not found. See also [`identify_package`](@ref).

```julia-repl
julia> pkg = Base.identify_package("Pkg")
Pkg [44cfe95a-1eb2-52ea-b672-e2afdf69b78f]

julia> Base.locate_package(pkg)
"/path/to/julia/stdlib/v$(VERSION.major).$(VERSION.minor)/Pkg/src/Pkg.jl"
```
"""
function locate_package(pkg::PkgId, stopenv::Union{String, Nothing}=nothing)::Union{Nothing,String}
    @lock require_lock begin
        specenv = locate_package_env(pkg, stopenv)
        specenv === nothing && return nothing
        specenv[1].path
    end
end

function locate_package_load_spec(pkg::PkgId, stopenv::Union{String, Nothing}=nothing)::Union{Nothing,PkgLoadSpec}
    @lock require_lock begin
        table = stopenv === nothing ? preresolved_table() : nothing
        if table !== nothing
            spec = get(table.specs, pkg, nothing)
            spec === nothing || return spec
        end
        specenv = locate_package_env(pkg, stopenv)
        specenv === nothing && return nothing
        specenv[1]
    end
end

# If `locate_package_env(pkg, stopenv)` found nothing, name the environment where the search ended,
# for use after "Run `Pkg.instantiate()`": the first one that records `pkg` without having its
# files, or else `stopenv`. Return an empty string if there is none with a project file.
function uninstantiated_env_hint(pkg::PkgId, stopenv::Union{String, Nothing})
    pkg.uuid === nothing && return "" # never in a manifest
    for env in load_path()
        if env == stopenv || manifest_uuid_load_spec(env, pkg) !== nothing
            project_file = env_project_file(env)
            return project_file isa String ? " in the environment $(repr(dirname(project_file)))" : ""
        end
    end
    return ""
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

function get_pkgversion_from_path(path)
    project_file = locate_project_file(path)
    if project_file isa String
        d = parsed_toml(project_file)
        v = get(d, "version", nothing)
        if v !== nothing
            return VersionNumber(v::String)
        end
    end
    return nothing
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

function get_pkgrevision_from_env(pkg::PkgId, path::String)
    pkg.uuid === nothing && return nothing
    haskey(EXT_PRIMED, pkg) && return nothing
    specenv = locate_package_env(pkg)
    specenv === nothing && return nothing
    spec, env = specenv
    # The package may have been loaded from a path other than the one the load path gives.
    spec.path == path || return nothing
    project_file = env_project_file(env)
    project_file isa String || return nothing
    entry = explicit_manifest_entry(project_file, pkg)
    entry === nothing && return nothing
    return get(entry, "repo-rev", nothing)::Union{Nothing, String}
end

## generic project & manifest API ##

const project_names = ("JuliaProject.toml", "Project.toml")
const manifest_names = (
    "JuliaManifest-v$(VERSION.major).$(VERSION.minor).toml",
    "Manifest-v$(VERSION.major).$(VERSION.minor).toml",
    "JuliaManifest.toml",
    "Manifest.toml",
)
const preferences_names = ("JuliaLocalPreferences.toml", "LocalPreferences.toml")

function locate_project_file(env::String)
    for proj in project_names
        project_file = joinpath(env, proj)
        if isfile_casesensitive(project_file)
            return project_file
        end
    end
    return true
end

# classify the LOAD_PATH entry to be one of:
#  - `false`: nonexistent or inaccessible / nothing to see here
#  - `true`: `env` is an implicit environment
#  - `path`: the path of an explicit project file
# Also called for directories that the user did not name, such as the parents of a project
# when looking for its workspace. Loading must not fail if access to them is denied.
function env_project_file(env::String)::Union{Bool,String}
    @lock require_lock begin
    cache = loading_cache()
    if cache !== nothing
        project_file = get(cache.env_project_file, env, nothing)
        project_file === nothing || return project_file
    end
    if isaccessibledir(env)
        project_file = locate_project_file(env)
    elseif basename(env) in project_names && isfile_casesensitive(env)
        project_file = env
    else
        project_file = false
    end
    if cache !== nothing
        cache.env_project_file[env] = project_file
    end
    return project_file
    end
end

function base_project(project_file)
    home_dir = abspath(homedir())
    project_dir = abspath(dirname(project_file))
    current_dir = project_dir
    # Only stop at home boundary if we started under home
    started_in_home = startswith(project_dir, home_dir)

    while true
        parent_dir = dirname(current_dir)
        # Stop if we've reached root
        if parent_dir == current_dir
            return nothing
        end
        # Stop if we started in home and have now left it
        if started_in_home && !startswith(parent_dir, home_dir)
            return nothing
        end

        base_project_file = env_project_file(parent_dir)
        if base_project_file isa String
            d = parsed_toml(base_project_file)
            workspace = get(d, "workspace", nothing)::Union{Dict{String, Any}, Nothing}
            if workspace !== nothing
                projects = get(workspace, "projects", nothing)::Union{Vector{String}, Nothing, String}
                if projects isa Vector
                    # Check if any project in the workspace matches the original project
                    workspace_root = dirname(base_project_file)
                    for project in projects
                        project_path = joinpath(workspace_root, project)
                        if isaccessibledir(project_path)
                            if samefile(project_path, project_dir)
                                return base_project_file
                            end
                        end
                    end
                end
            end
        end
        current_dir = parent_dir
    end
end

function package_get_here(project_file, name::String)
    # if `where` matches the project, use [deps] section as manifest, and stop searching
    pkg_uuid = explicit_project_deps_get(project_file, name)
    pkg_uuid === nothing && return PkgId(name)
    return PkgId(pkg_uuid, name)
end

function package_get(project_file, where::Union{Nothing, PkgId}, name::String)
    if where !== nothing
        proj = project_file_name_uuid(project_file, where.name)
        proj != where && return nothing
    end
    return package_get_here(project_file, name)
end

ext_may_load_weakdep(exts::String, name::String) = exts == name
ext_may_load_weakdep(exts::Vector{String}, name::String) = name in exts

function package_extension_get(project_file, where::PkgId, name::String)
    d = parsed_toml(project_file)
    exts = get(d, "extensions", nothing)::Union{Dict{String, Any}, Nothing}
    if exts !== nothing
        proj = project_file_name_uuid(project_file, where.name)
        # Check if `where` is an extension of the project
        if where.name in keys(exts) && where.uuid == uuid5(proj.uuid::UUID, where.name)
            # Extensions can load weak deps if they are an extension trigger
            if ext_may_load_weakdep(exts[where.name]::Union{String, Vector{String}}, name)
                weakdeps = get(d, "weakdeps", nothing)::Union{Dict{String, Any}, Nothing}
                if weakdeps !== nothing
                    wuuid = get(weakdeps, name, nothing)::Union{String, Nothing}
                    if wuuid !== nothing
                        return PkgId(UUID(wuuid), name)
                    end
                end
            end
            # ... and they can load same deps as the project itself
            return package_get_here(project_file, name)
        end
    end
    return nothing
end

function environment_deps_get(env::String, where::Union{Nothing,PkgId}, name::String)::Union{Nothing,PkgId}
    @assert where === nothing || where.uuid !== nothing
    project_file = env_project_file(env)
    implicit_manifest = !(project_file isa String)
    if implicit_manifest
        project_file || return nothing
        if where === nothing
            # Toplevel load with a directory (implicit manifest) - all we look for is the
            # existence of the package name in the directory.
            pkg = implicit_manifest_pkgid(env, name)
            return pkg
        end
        project_file = implicit_manifest_project(env, where)
        project_file === nothing && return nothing
    end

    # Are we
    #    a) loading into a top-level project itself
    #    b) loading into a non-top-level project that was part of an implicit
    #       manifest environment (and for which we found the project file above)
    #    c) performing a top-level load (where === nothing) - i.e. we're looking
    #       at an environment's project file.
    #
    # If so, we may load either:
    #   I: the project itself (if name matches where)
    #   II: a dependency from [deps] section of the project file
    #
    # N.B.: Here "top-level" includes package loaded from an implicit manifest, which
    #       uses the same code path. Otherwise this is the active project.
    pkg = package_get(project_file, where, name)
    if pkg !== nothing
        if where === nothing && pkg.uuid === nothing
            # This is a top-level load - even though we didn't find the dependency
            # here, we still want to keep looking through the top-level environment stack.
            return nothing
        end
        return pkg
    end

    @assert where !== nothing

    # Are we an extension of a project from cases a), b) above
    # If so, in addition to I, II above, we get:
    #   III: A dependency from [weakdeps] section of the project file as long
    #        as it is an extension trigger for `where` in the `extensions` section.
    pkg = package_extension_get(project_file, where, name)
    pkg === nothing || return pkg

    if implicit_manifest
        # With an implicit manifest, getting here means that our (implicit) environment
        # *has* the package `where`. If we don't find it, it just means that `where` doesn't
        # have `name` as a dependency - c.f. the analogous case in `explicit_manifest_deps_get`.
        return PkgId(name)
    end

    # All other cases, dependencies come from the (top-level) manifest
    return explicit_manifest_deps_get(project_file, where, name)
end

function manifest_uuid_load_spec(env::String, pkg::PkgId)::Union{Nothing,PkgLoadSpec,Missing}
    project_file = env_project_file(env)
    if project_file isa String
        proj = project_file_name_uuid(project_file, pkg.name)
        if proj == pkg
            # if `pkg` matches the project, return the project itself
            return project_file_load_spec(project_file, pkg.name)
        end
        mby_ext = project_file_ext_load_spec(project_file, pkg)
        mby_ext === nothing || return mby_ext
        # look for manifest file and `where` stanza
        return explicit_manifest_uuid_load_spec(project_file, pkg)
    elseif project_file
        # if env names a directory, search it
        proj = implicit_manifest_uuid_load_spec(env, pkg)
        proj === nothing || return proj
        # if not found, this might be an extension - first we fast path needing
        # to scan the whole directory for a matching extension by peeking at
        # EXT_PRIMED. However, this only works if the parent package was loaded.
        # This is usually the case, but not always, e.g. in precompilation.
        triggers = get(EXT_PRIMED, pkg, nothing)
        if triggers !== nothing
            parentid = triggers[1]
            _, parent_project_file = entry_point_and_project_file(env, parentid.name)
            if parent_project_file !== nothing
                parentproj = project_file_name_uuid(parent_project_file, parentid.name)
                if parentproj == parentid
                    mby_ext = project_file_ext_load_spec(parent_project_file, pkg)
                    mby_ext === nothing || return mby_ext
                end
            end
        else
            # We still need to scan the whole directory for extensions.
            ext_ls, ext_proj = implicit_env_project_file_extension(env, pkg)
            ext_ls === nothing || return ext_ls
        end
    end
    return nothing
end


function find_ext_path(project_path::String, extname::String)
    extfiledir = joinpath(project_path, "ext", extname, extname * ".jl")
    isfile(extfiledir) && return extfiledir
    return joinpath(project_path, "ext", extname * ".jl")
end

function project_file_ext_load_spec(project_file::String, ext::PkgId)
    d = parsed_toml(project_file)
    p = dirname(project_file)
    exts = get(d, "extensions", nothing)::Union{Dict{String, Any}, Nothing}
    if exts !== nothing
        if ext.name in keys(exts) && ext.uuid == uuid5(UUID(d["uuid"]::String), ext.name)
            # Edition of the main package applies to its extensions
            return PkgLoadSpec(find_ext_path(p, ext.name),
                               something(project_get_edition(d), OLDEST_EDITION))
        end
    end
    return nothing
end

# find project file's top-level UUID entry (or nothing)
function project_file_name_uuid(project_file::String, name::String)::PkgId
    d = parsed_toml(project_file)
    uuid′ = get(d, "uuid", nothing)::Union{String, Nothing}
    uuid = uuid′ === nothing ? dummy_uuid(project_file) : UUID(uuid′)
    name = get(d, "name", name)::String
    return PkgId(uuid, name)
end

supported_edition(v::Union{Tuple{Int, Int}, VersionNumber}) =
    min(normalized_edition(v), LATEST_EDITION)

"""
Return the edition corresponding to `s`.  If `s` is not a supported edition in
"major.minor" form, throw an ArgumentError.
"""
function parse_edition(s::String)
    valid_ed = LATEST_EDITION
    v = tryparse(VersionNumber, s)
    if v !== nothing
        valid_ed = supported_edition(v)
        s == edition_string(valid_ed) && return valid_ed
    end
    throw(ArgumentError("\"$s\" doesn't correspond to a known edition.  Closest supported edition: $(edition_string(valid_ed))"))
end

"""
The inverse of `parse_edition`.  If `ed` is not a supported edition, throw an
ArgumentError.
"""
function edition_string(ed::Tuple{Int, Int})
    ed == supported_edition(ed) || throw(ArgumentError("`$ed` doesn't correspond to a known edition.  Closest supported edition: $(supported_edition(ed))"))
    return string(ed[1], '.', ed[2])
end

function toml_get_edition(d::Dict)
    dj = get(d, "julia", nothing)::Union{Nothing, Dict{String, Any}}
    v = dj === nothing ? nothing : get(dj, "edition", nothing)::Union{Nothing, String}
    v === nothing || return parse_edition(v)
    # TODO: deprecate syntax.julia_version, as julia.edition is more consistent
    # terminology and its value is normalized
    ds = get(d, "syntax", nothing)::Union{Nothing, Dict{String, Any}}
    v = ds === nothing ? nothing : get(ds, "julia_version", nothing)::Union{Nothing, String}
    return v === nothing ? nothing : supported_edition(VersionNumber(v))
end

function project_get_edition(d::Dict)
    ed = toml_get_edition(d)
    ed === nothing || return ed
    # If not found, try minimum(compat["julia"])
    cs = get(d, "compat", nothing)::Union{Nothing, Dict{String, Any}}
    if cs !== nothing
        jv = get(cs, "julia", nothing)::Union{Nothing, String}
        if jv !== nothing
            return supported_edition(VersionNumber(minimum(semver_spec(jv)).t...))
        end
    end
    nothing
end

function project_file_load_spec(project_file::String, name::String)
    d = parsed_toml(project_file)
    entryfile = get(d, "path", nothing)::Union{String, Nothing}
    # "path" entry in project file is soft deprecated
    if entryfile === nothing
        entryfile = get(d, "entryfile", nothing)::Union{String, Nothing}
    end
    PkgLoadSpec(entry_path(dirname(project_file), name, entryfile),
                something(project_get_edition(d), OLDEST_EDITION))
end

function workspace_manifest(project_file)
    base = base_project(project_file)
    if base !== nothing
        return project_file_manifest_path(base)
    end
    return nothing
end

function edition_for_active_project(default)
    project = active_project()
    project !== nothing && isfile(project) || return default
    ed = default
    try
        ed = something(project_get_edition(parsed_toml(project)), ed)
    catch e
        @warn "Failed to read project $project - defaulting to edition $ed. err=$e"
    end
    ed
end

# find project file's corresponding manifest file
function project_file_manifest_path(project_file::String)::Union{Nothing,String}
    @lock require_lock begin
    cache = loading_cache()
    if cache !== nothing
        manifest_path = get(cache.project_file_manifest_path, project_file, missing)
        manifest_path === missing || return manifest_path
    end
    dir = abspath(dirname(project_file))
    isfile_casesensitive(project_file) || return nothing
    d = parsed_toml(project_file)
    base_manifest = workspace_manifest(project_file)
    if base_manifest !== nothing
        return base_manifest
    end
    explicit_manifest = get(d, "manifest", nothing)::Union{String, Nothing}
    manifest_path = nothing
    if explicit_manifest !== nothing
        manifest_file = normpath(joinpath(dir, explicit_manifest))
        if isfile_casesensitive(manifest_file)
            manifest_path = manifest_file
        end
    end
    if manifest_path === nothing
        for mfst in manifest_names
            manifest_file = joinpath(dir, mfst)
            if isfile_casesensitive(manifest_file)
                manifest_path = manifest_file
                break
            end
        end
    end
    if cache !== nothing
        cache.project_file_manifest_path[project_file] = manifest_path
    end
    return manifest_path
    end
end

# given a directory (implicit env from LOAD_PATH) and a name,
# check if it is an implicit package
function entry_point_and_project_file_inside(dir::String, name::String)::Union{Tuple{Nothing,Nothing},Tuple{String,Nothing},Tuple{String,String}}
    path = normpath(joinpath(dir, "src", "$name.jl"))
    isfile_casesensitive(path) || return nothing, nothing
    for proj in project_names
        project_file = normpath(joinpath(dir, proj))
        isfile_casesensitive(project_file) || continue
        return path, project_file
    end
    return path, nothing
end

# given a project directory (implicit env from LOAD_PATH) and a name,
# find an entry point for `name`, and see if it has an associated project file
function entry_point_and_project_file(dir::String, name::String)::Union{Tuple{Nothing,Nothing},Tuple{String,Nothing},Tuple{String,String}}
    dir_name = joinpath(dir, name)
    path, project_file = entry_point_and_project_file_inside(dir_name, name)
    path === nothing || return path, project_file
    dir_jl = dir_name * ".jl"
    path, project_file = entry_point_and_project_file_inside(dir_jl, name)
    path === nothing || return path, project_file
    # check for less likely case with a bare file and no src directory last to minimize stat calls
    path = normpath(joinpath(dir, "$name.jl"))
    isfile_casesensitive(path) && return path, nothing
    return nothing, nothing
end

# Find the project file for the extension `ext` in the implicit env `dir``
function implicit_env_project_file_extension(dir::String, ext::PkgId)
    for pkg in readdir(dir; join=true)
        project_file = env_project_file(pkg)
        project_file isa String || continue
        ls = project_file_ext_load_spec(project_file, ext)
        if ls !== nothing
            return ls, project_file
        end
    end
    return nothing, nothing
end

# given a path, name, and possibly an entryfile, return the entry point
function entry_path(path::String, name::String, entryfile::Union{Nothing,String})::String
    isfile_casesensitive(path) && return normpath(path)
    entrypoint = entryfile === nothing ? joinpath("src", "$name.jl") : entryfile
    return normpath(joinpath(path, entrypoint))
end

## explicit project & manifest API ##

# find project file root or deps `name => uuid` mapping
# `ext` is the name of the extension if `name` is loaded from one
# return `nothing` if `name` is not found
function explicit_project_deps_get(project_file::String, name::String)::Union{Nothing,UUID}
    d = parsed_toml(project_file)
    if get(d, "name", nothing)::Union{String, Nothing} === name
        root_uuid = dummy_uuid(project_file)
        uuid = get(d, "uuid", nothing)::Union{String, Nothing}
        return uuid === nothing ? root_uuid : UUID(uuid)
    end
    deps = get(d, "deps", nothing)::Union{Dict{String, Any}, Nothing}
    if deps !== nothing
        uuid = get(deps, name, nothing)::Union{String, Nothing}
        uuid === nothing || return UUID(uuid)
    end
    return nothing
end

is_v1_format_manifest(raw_manifest::Dict{String}) = !haskey(raw_manifest, "manifest_format")

# returns a deps list for both old and new manifest formats
function get_deps(raw_manifest::Dict)
    if is_v1_format_manifest(raw_manifest)
        return raw_manifest
    else
        # if the manifest has no deps, there won't be a `deps` field
        return get(Dict{String, Any}, raw_manifest, "deps")::Dict{String, Any}
    end
end

function dep_stanza_get(stanza::Dict{String, Any}, name::String)::Union{Nothing, PkgId}
    for (dep, uuid) in stanza
        uuid::String
        if dep === name
            return PkgId(UUID(uuid), name)
        end
    end
    return nothing
end

function dep_stanza_get(stanza::Vector{String}, name::String)::Union{Nothing, PkgId}
    name in stanza && return PkgId(name)
    return nothing
end

dep_stanza_get(stanza::Nothing, name::String) = nothing

# TOML reads an empty array as `Any[]`, but in a manifest it is an empty list of names
manifest_dep_names(names) = names isa Vector{Any} && isempty(names) ? String[] : names

function explicit_manifest_deps_get(project_file::String, where::PkgId, name::String)::Union{Nothing,PkgId}
    manifest_file = project_file_manifest_path(project_file)
    manifest_file === nothing && return nothing # manifest not found--keep searching LOAD_PATH
    d = get_deps(parsed_toml(manifest_file))
    for (dep_name, entries) in d
        entries = entries::Vector{Any}
        for entry in entries
            entry = entry::Dict{String, Any}
            uuid = get(entry, "uuid", nothing)::Union{String, Nothing}
            uuid === nothing && continue
            # deps is either a list of names (deps = ["DepA", "DepB"]) or
            # a table of entries (deps = {"DepA" = "6ea...", "DepB" = "55d..."}
            deps = manifest_dep_names(get(entry, "deps", nothing))::Union{Vector{String}, Dict{String, Any}, Nothing}
            local dep::Union{Nothing, PkgId}
            @label resolved begin
                if UUID(uuid) === where.uuid
                    dep = dep_stanza_get(deps, name)

                    # We found `where` in this environment, but it did not have a deps entry for
                    # `name`. This is likely because the dependency was modified without a corresponding
                    # change to dependency's Project or our Manifest. Return a sentinel here indicating
                    # that we know the package, but do not know its UUID. The caller will terminate the
                    # search and provide an appropriate error to the user.
                    dep === nothing && return PkgId(name)
                else
                    # Check if we're trying to load into an extension of this package
                    extensions = get(entry, "extensions", nothing)::Union{Nothing, Dict{String, Any}}
                    if extensions !== nothing
                        if haskey(extensions, where.name) && where.uuid == uuid5(UUID(uuid), where.name)
                            if name == dep_name
                                # Extension loads its base package
                                return PkgId(UUID(uuid), name)
                            end
                            exts = extensions[where.name]::Union{String, Vector{String}}
                            # Extensions are allowed to load:
                            # 1. Any ordinary dep of the parent package
                            # 2. Any weakdep of the parent package declared as an extension trigger
                            for deps′ in (ext_may_load_weakdep(exts, name) ?
                                    (manifest_dep_names(get(entry, "weakdeps", nothing))::Union{Vector{String}, Dict{String, Any}, Nothing}, deps) :
                                    (deps,))
                                dep = dep_stanza_get(deps′, name)
                                dep === nothing && continue
                                break resolved
                            end
                            return PkgId(name)
                        end
                    end
                    continue
                end
            end

            dep.uuid !== nothing && return dep

            # We have the dep, but it did not specify a UUID. In this case,
            # it must be that the name is unique in the manifest - so lookup
            # the UUID at the top level by name
            name_deps = get(d, name, nothing)::Union{Nothing, Vector{Any}}
            if name_deps === nothing || length(name_deps) != 1
                error("expected a single entry for $(repr(name)) in $(repr(project_file))")
            end
            entry = first(name_deps::Vector{Any})::Dict{String, Any}
            uuid = get(entry, "uuid", nothing)::Union{String, Nothing}
            uuid === nothing && return PkgId(name)
            return PkgId(UUID(uuid), name)
        end
    end

    # We did not find `where` in this environment, either as a package or as an extension.
    # The caller should continue searching the environment stack.
    return nothing
end

function manifest_deps_entry(d::Dict{String, Any}, pkg::PkgId)::Union{Nothing, Dict{String, Any}}
    entries = get(d, pkg.name, nothing)::Union{Nothing, Vector{Any}}
    entries === nothing && return nothing
    for entry in entries
        entry = entry::Dict{String, Any}
        uuid = get(entry, "uuid", nothing)::Union{Nothing, String}
        uuid !== nothing && UUID(uuid) === pkg.uuid && return entry
    end
    return nothing
end

function explicit_manifest_entry(project_file::String, pkg::PkgId)::Union{Nothing, Dict{String, Any}}
    manifest_file = project_file_manifest_path(project_file)
    manifest_file === nothing && return nothing
    return manifest_deps_entry(get_deps(parsed_toml(manifest_file)), pkg)
end

# find `uuid` stanza, return the corresponding path
function explicit_manifest_uuid_load_spec(project_file::String, pkg::PkgId)::Union{Nothing,PkgLoadSpec,Missing}
    manifest_file = project_file_manifest_path(project_file)
    manifest_file === nothing && return nothing # no manifest, skip env

    d = get_deps(parsed_toml(manifest_file))
    entry = manifest_deps_entry(d, pkg)
    entry === nothing || return explicit_manifest_entry_load_spec(manifest_file, pkg, entry)
    # Extensions
    for (name, entries) in d
        entries = entries::Vector{Any}
        for entry in entries
            entry = entry::Dict{String, Any}
            uuid = get(entry, "uuid", nothing)::Union{Nothing, String}
            extensions = get(entry, "extensions", nothing)::Union{Nothing, Dict{String, Any}}
            if extensions !== nothing && haskey(extensions, pkg.name) && uuid !== nothing && uuid5(UUID(uuid), pkg.name) == pkg.uuid
                parent_load_spec = explicit_manifest_entry_load_spec(manifest_file, PkgId(UUID(uuid), name), entry)
                if parent_load_spec === nothing || parent_load_spec === missing
                    error("failed to find source of parent package: \"$name\"")
                end
                parent_path = parent_load_spec.path
                p = normpath(dirname(parent_path), "..")
                return PkgLoadSpec(find_ext_path(p, pkg.name), parent_load_spec.julia_edition)
            end
        end
    end
    return nothing
end

function explicit_manifest_entry_load_spec(manifest_file::String, pkg::PkgId, entry::Dict{String,Any})::Union{Nothing, Missing, PkgLoadSpec}
    # Newer versions of Pkg will put edition in the manifest, even if absent
    # from the project file.  Default to OLDEST_EDITION if there's no manifest
    # entry.
    edition = something(toml_get_edition(entry), OLDEST_EDITION)
    path = get(entry, "path", nothing)::Union{Nothing, String}
    entryfile = get(entry, "entryfile", nothing)::Union{Nothing, String}
    if path !== nothing
        path = entry_path(normpath(abspath(dirname(manifest_file), path)), pkg.name, entryfile)
        return PkgLoadSpec(path, edition)
    end
    hash = get(entry, "git-tree-sha1", nothing)::Union{Nothing, String}
    if hash === nothing
        # stdlibs do not have a git-hash so cannot be loaded from depots. As
        # a special case, we allow loading these directly from the stdlib location
        # (treated as an implicit environment).
        mbyspec = manifest_uuid_load_spec(Sys.STDLIB, pkg)
        if mbyspec isa PkgLoadSpec && isfile(mbyspec.path)
            return mbyspec
        end
        return nothing
    end
    path = find_installed_tree(pkg, SHA1(hash))
    # no depot contains the package, return missing to stop looking
    path === nothing && return missing
    return PkgLoadSpec(entry_path(abspath(path), pkg.name, entryfile), edition)
end

# where the depots have the package with this tree, or `nothing`
function find_installed_tree(pkg::PkgId, hash::SHA1)
    # Keep the 4 since it used to be the default
    uuid = pkg.uuid::UUID # checked within `explicit_manifest_uuid_path`
    for slug in (version_slug(uuid, hash), version_slug(uuid, hash, 4))
        for depot in DEPOT_PATH
            path = joinpath(depot, "packages", pkg.name, slug)
            ispath(path) && return path
        end
    end
    return nothing
end

## implicit project & manifest API ##
function implicit_manifest_pkgid(dir::String, name::String)::Union{Nothing,PkgId}
    path, project_file = entry_point_and_project_file(dir, name)
    if project_file === nothing
        path === nothing && return nothing
        return PkgId(name)
    end
    proj = project_file_name_uuid(project_file, name)
    proj.name == name || return nothing
    return proj
end

function implicit_manifest_project(dir::String, pkg::PkgId)::Union{Nothing, String}
    @assert pkg.uuid !== nothing
    project_file = entry_point_and_project_file(dir, pkg.name)[2]
    if project_file === nothing
        # `where` could be an extension
        return implicit_env_project_file_extension(dir, pkg)[2]
    end
    proj = project_file_name_uuid(project_file, pkg.name)
    proj == pkg || return nothing
    return project_file
end

# look for an entry-point for `pkg` and return its path if UUID matches
function implicit_manifest_uuid_load_spec(dir::String, pkg::PkgId)::Union{Nothing, PkgLoadSpec}
    path, project_file = entry_point_and_project_file(dir, pkg.name)
    if project_file === nothing
        pkg.uuid === nothing || return nothing
        # Without a project file, treat as empty
        return PkgLoadSpec(path, OLDEST_EDITION)
    end
    proj = project_file_name_uuid(project_file, pkg.name)
    proj == pkg || return nothing
    PkgLoadSpec(path, something(project_get_edition(parsed_toml(project_file)),
                                OLDEST_EDITION))
end

## other code loading functionality ##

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

# Let codegen map the source paths recorded in the system image (see `find_source_file`
# and `fixup_stdlib_path`) onto the installed sources, so that the debug info of
# JIT-compiled code refers to files that exist on this machine.
function init_debuginfo_source_paths()
    share = joinpath(abspath(Sys.BINDIR, DATAROOTDIR, "julia"), "")
    paths = String[]
    build_share = joinpath(normpath(Sys.BUILD_STDLIB_PATH, "..", ".."), "")
    build_share == share || push!(paths, build_share, share)
    # the Compiler is included relative to `base` in the build tree
    isempty(DATAROOT) || push!(paths, DATAROOT * "julia/", share)
    push!(paths, "", joinpath(share, "base"))
    ccall(:jl_set_debuginfo_source_paths, Cvoid, (Any,), Core.svec(paths...))
end

function uninit_debuginfo_source_paths()
    ccall(:jl_set_debuginfo_source_paths, Cvoid, (Any,), Core.svec())
end

function cache_file_entry(pkg::PkgId)
    uuid = pkg.uuid
    return joinpath(
        "compiled",
        "v$(VERSION.major).$(VERSION.minor)",
        uuid === nothing ? ""       : pkg.name),
        uuid === nothing ? pkg.name : package_slug(uuid)
end

# Return the cache file candidates in `depot` and whether each has a pkgimage
# next to it, from a single directory listing without opening or stat'ing any
# entry; invalid entries are rejected during validation.
function cachefile_candidates_in_depot(pkg::PkgId, depot::String)
    entrypath, entryfile = cache_file_entry(pkg)
    dir = joinpath(depot, entrypath)
    paths = String[]
    pkgimages = Bool[]
    isdir(dir) || return paths, pkgimages
    entries = readdir(dir, sort = false)
    use_pkgimages = JLOptions().use_pkgimages != 0
    for file in entries
        if !((pkg.uuid === nothing && file == entryfile * ".ji") ||
             (pkg.uuid !== nothing && startswith(file, entryfile * "_") &&
              endswith(file, ".ji")))
             continue
        end
        push!(paths, joinpath(dir, file))
        push!(pkgimages, use_pkgimages && ocachefile_from_cachefile(file) in entries)
    end
    return paths, pkgimages
end

# Sort candidates best-first: those with a pkgimage before those without, and
# most recently modified first within each group, so that `touch`ing a cache
# file makes it the first one tried on the next load.
function sort_cachefile_candidates!(paths::Vector{String}, pkgimages::Vector{Bool})
    length(paths) > 1 || return paths
    sort_by(i) = (; pkgimage=pkgimages[i], mtime=mtime(paths[i]))
    function sort_lt(a, b)
        if a.pkgimage != b.pkgimage
            return a.pkgimage < b.pkgimage
        end
        return a.mtime < b.mtime
    end
    # allocating the sort vector is less expensive than using sort!(.. by=sort_by),
    # which would call the relatively slow mtime multiple times per path
    p = sortperm(sort_by.(eachindex(paths)), lt=sort_lt, rev=true)
    permute!(paths, p)
    return paths
end

# Mark a cache file as recently used, for the ordering above and for the eviction
# in `compilecache`. Only files in the directory `compilecache` writes to are
# touched: other depots may be shared, read-only, or part of a signed app bundle
# where even a failed write attempt makes macOS warn the user. For the same
# reason, the depot bundled with Julia is never touched, even when it comes first.
# The bundled depot is matched exactly: juliaup installs it inside the user depot.
function touch_cachefile(pkg::PkgId, path::String)
    isempty(DEPOT_PATH) && return
    startswith(path, joinpath(compilecache_dir(pkg), "")) || return
    startswith(path, joinpath(dirname(dirname(Sys.STDLIB)), "compiled", "")) && return
    try
        touch(path)
    catch
        # the file might still be read-only, which is fine
    end
    return
end

function sorted_cachefile_candidates_in_depot(pkg::PkgId, depot::String)
    return sort_cachefile_candidates!(cachefile_candidates_in_depot(pkg, depot)...)
end

# Search the depot containing Sys.STDLIB first for bundled stdlibs.
function cache_search_depots(sourcepath::String, DEPOT_PATH::typeof(DEPOT_PATH)=DEPOT_PATH)
    stdlib_dir = joinpath(Sys.STDLIB, "") # trailing separator for path-boundary matching
    startswith(sourcepath, stdlib_dir) || return DEPOT_PATH
    return sort(DEPOT_PATH, by = depot -> !startswith(stdlib_dir, joinpath(depot, "")))
end

# Search one depot at a time and stop enumerating once a candidate is accepted.
function lazy_cachefile_candidates(pkg::PkgId, sourcepath::String, DEPOT_PATH::typeof(DEPOT_PATH)=DEPOT_PATH)
    return Iterators.flatten(sorted_cachefile_candidates_in_depot(pkg, depot)
                             for depot in cache_search_depots(sourcepath, DEPOT_PATH))
end

function find_all_in_cache_path(pkg::PkgId, DEPOT_PATH::typeof(DEPOT_PATH)=DEPOT_PATH)
    paths = String[]
    pkgimages = Bool[]
    for depot in DEPOT_PATH
        depot_paths, depot_pkgimages = cachefile_candidates_in_depot(pkg, depot)
        append!(paths, depot_paths)
        append!(pkgimages, depot_pkgimages)
    end
    return sort_cachefile_candidates!(paths, pkgimages)
end

ocachefile_from_cachefile(cachefile) = string(chopsuffix(cachefile, ".ji"), ".", Libc.Libdl.dlext)
cachefile_from_ocachefile(cachefile) = string(chopsuffix(cachefile, ".$(Libc.Libdl.dlext)"), ".ji")


# use an Int counter so that nested @time_imports calls all remain open
const TIMING_IMPORTS = Threads.Atomic{Int}(0)

# loads a precompile cache file, ignoring stale_cachefile tests
# assuming all depmods are already loaded and everything is valid
# these return either the array of modules loaded from the path / content given
# or an Exception that describes why it couldn't be loaded
# and it reconnects the Base.Docs.META
function _include_from_serialized(pkg::PkgId, path::String, ocachepath::Union{Nothing, String}, depmods::Vector{Any}; register::Bool=true)
    assert_havelock(require_lock)
    timing_imports = TIMING_IMPORTS[] > 0
    try
        if timing_imports
            t_before = time_ns()
            cumulative_compile_timing(true)
            t_comp_before = cumulative_compile_time_ns()
        end

        for i in eachindex(depmods)
            dep = depmods[i]
            dep isa Module && continue
            _, depkey, depbuild_id = dep::Tuple{PkgLoadSpec, PkgId, UInt128}
            dep = something(maybe_loaded_precompile(depkey, depbuild_id))
            @assert PkgId(dep) == depkey && module_build_id(dep) === depbuild_id
            depmods[i] = dep
        end

        # held until exit, so other processes don't remove the file
        lockfile = cachefile_needs_lock(pkg, path) ? lock_cachefile_shared(path) : nothing
        lockfile === false && return ErrorException("Cache file $(repr(path)) is being removed.")
        ignore_native = false
        unlock(require_lock) # temporarily _unlock_ during these operations
        sv = try
            if ocachepath !== nothing
                @debug "Loading object cache file $ocachepath for $(repr(MIME"text/plain"(), pkg))"
                ccall(:jl_restore_package_image_from_file, Any, (Cstring, Cstring, Any, Cint, Cstring, Cint),
                    ocachepath, path, depmods, #=completeinfo=#false, pkg.name, ignore_native)
            else
                @debug "Loading cache file $path for $(repr(MIME"text/plain"(), pkg))"
                ccall(:jl_restore_incremental, Any, (Cstring, Any, Cint, Cstring),
                    path, depmods, #=completeinfo=#false, pkg.name)
            end
        finally
            # our callers release the lock, so we need it even if this task is cancelled
            lock(require_lock; cancel=nothing)
        end
        if isa(sv, Exception)
            lockfile isa Filesystem.File && release_cachefile_lock(lockfile)
            return sv
        end
        keep_cachefile_lock(path, lockfile)

        sv = sv::SimpleVector
        internal_methods = sv[3]::Vector{Any}
        Compiler.@zone "CC: INSERT_BACKEDGES" begin
            ReinferUtils.insert_backedges_typeinf(internal_methods)
        end
        # collect the `__init__` reports to print after this package's timing is taken, so
        # that any compilation for the printing isn't attributed to this package
        init_reports = timing_imports ? Tuple{Module, Int, UInt64, UInt64, UInt64}[] : nothing
        restored = register_restored_modules(sv, pkg, path; init_reports)

        for M in restored
            M = M::Module
            if is_root_module(M) && PkgId(M) == pkg
                register && register_root_module(M)
                if timing_imports
                    elapsed_time = time_ns() -% t_before
                    comp_time, recomp_time = map(-%, cumulative_compile_time_ns(), t_comp_before)
                    for report in init_reports
                        print_time_imports_report_init(report...)
                    end
                    print_time_imports_report(M, elapsed_time, comp_time, recomp_time)
                end
                return M
            end
        end
        return ErrorException("Required dependency $(repr(MIME"text/plain"(), pkg)) failed to load from a cache file.")

    finally
        timing_imports && cumulative_compile_timing(false)
    end
end

# printing functions for @time_imports
# note that the time inputs are UInt64 on all platforms. Give default values here so that we don't have
# confusing UInt64 types in generate_precompile.jl
function print_time_imports_report(
        mod::Module,
        elapsed_time::UInt64=UInt64(1),
        comp_time::UInt64=UInt64(1),
        recomp_time::UInt64=UInt64(1)
    )
    print(lpad(round(elapsed_time / 1e6, digits=1), 9), " ms  ")
    ext_parent = extension_parent_name(mod)
    if ext_parent !== nothing
        print(ext_parent::String, " → ")
    end
    print(string(mod))
    if comp_time > 0
        perc = Ryu.writefixed(Float64(100 * comp_time / (elapsed_time)), 2)
        printstyled(" $perc% compilation time", color = Base.info_color())
    end
    if recomp_time > 0
        perc = Float64(100 * recomp_time / comp_time)
        perc_show = perc < 1 ? "<1" : Ryu.writefixed(perc, 0)
        printstyled(" ($perc_show% recompilation)", color = Base.warn_color())
    end
    println()
end
function print_time_imports_report_init(
        mod::Module, i::Int=1,
        elapsed_time::UInt64=UInt64(1),
        comp_time::UInt64=UInt64(1),
        recomp_time::UInt64=UInt64(1)
    )
    connector = i > 1 ? "├" : "┌"
    printstyled("               $connector ", color = :light_black)
    print("$(round(elapsed_time / 1e6, digits=1)) ms $mod.__init__() ")
    if comp_time > 0
        perc = Ryu.writefixed(Float64(100 * (comp_time) / elapsed_time), 2)
        printstyled("$perc% compilation time", color = Base.info_color())
    end
    if recomp_time > 0
        perc = Float64(100 * recomp_time / comp_time)
        printstyled(" ($(perc < 1 ? "<1" : Ryu.writefixed(perc, 0))% recompilation)", color = Base.warn_color())
    end
    println()
end

# if M is an extension, return the string name of the parent. Otherwise return nothing
function extension_parent_name(M::Module)
    rootmodule = moduleroot(M)
    src_path = pathof(rootmodule)
    src_path === nothing && return nothing
    pkgdir_parts = splitpath(src_path)
    ext_pos = findlast(==("ext"), pkgdir_parts)
    if ext_pos !== nothing && ext_pos >= length(pkgdir_parts) - 2
        parent_package_root = joinpath(pkgdir_parts[1:ext_pos-1]...)
        parent_package_project_file = locate_project_file(parent_package_root)
        if parent_package_project_file isa String
            d = parsed_toml(parent_package_project_file)
            name = get(d, "name", nothing)
            if name !== nothing
                return name
            end
        end
    end
    return nothing
end

function register_restored_modules(sv::SimpleVector, pkg::PkgId, path::String; init_reports=nothing)
    # This function is also used by PkgCacheInspector.jl
    assert_havelock(require_lock)
    restored = sv[1]::Vector{Any}
    for M in restored
        M = M::Module
        if isdefinedglobal(M, Base.Docs.META)
            push!(Base.Docs.modules, M)
        end
        if is_root_module(M)
            push!(loaded_modules_order, M)
            push!(get!(Vector{Module}, loaded_precompiles, pkg), M)
        end
    end

    # Register this cache path now - If Requires.jl is loaded, Revise may end
    # up looking at the cache path during the init callback.
    get!(PkgOrigin, pkgorigins, pkg).cachepath = path

    inits = sv[2]::Vector{Any}
    if !isempty(inits)
        unlock(require_lock) # temporarily _unlock_ during these callbacks
        try
            for (i, mod) in pairs(inits)
                run_module_init(mod, i, init_reports)
            end
        finally
            lock(require_lock; cancel=nothing)
        end
    end
    return restored
end

function run_module_init(mod::Module, i::Int=1, init_reports=nothing)
    # `i` informs ordering for the `@time_imports` report formatting.
    # If `init_reports` is given, the report is pushed to it instead of printed.
    if TIMING_IMPORTS[] == 0
        ccall(:jl_init_restored_module, Cvoid, (Any,), mod)
    elseif isdefined(mod, :__init__)
        elapsed_time = time_ns()
        cumulative_compile_timing(true)
        compile_elapsedtimes = cumulative_compile_time_ns()

        ccall(:jl_init_restored_module, Cvoid, (Any,), mod)

        elapsed_time = time_ns() -% elapsed_time
        cumulative_compile_timing(false);
        comp_time, recomp_time = map(-%, cumulative_compile_time_ns(), compile_elapsedtimes)

        report = (mod, i, elapsed_time, comp_time, recomp_time)
        if init_reports === nothing
            print_time_imports_report_init(report...)
        else
            push!(init_reports, report)
        end
    end
end

function run_package_callbacks(modkey::PkgId)
    run_extension_callbacks(modkey)
    assert_havelock(require_lock)
    unlock(require_lock)
    # These callbacks are not run again for this package, so a cancellation from before must not
    # stop them
    tok = CANCEL_TOKEN[]
    tok !== nothing && iscancelled(tok) && (tok = nothing)
    try
        ScopedValues.@with CANCEL_TOKEN => tok for callback in package_callbacks
            invokelatest(callback, modkey)
        end
    catch
        # Try to continue loading if a callback errors
        errs = current_exceptions()
        # Printing can throw if the task is cancelled, and the caller may still have to register
        # other packages
        ScopedValues.@with CANCEL_TOKEN => nothing @error "Error during package callback" exception=errs
    finally
        lock(require_lock; cancel=nothing)
    end
    nothing
end

"""
    Base.CACHE_FETCH_HOOK

An optional callable that is consulted when `require` or precompilation has
determined that no valid compile cache exists for a package and it is about
to compile one. The hook is called as

    hook(pkg::PkgId, sourcepath::String)::Bool

A return value of `true` indicates that the hook may have placed a cachefile
in one of the `DEPOT_PATH` compile cache directories (e.g. by fetching it
from a cache server); the caller then rescans the cache candidates,
revalidates them through the normal staleness machinery, and falls back to
compiling if nothing valid appeared. Any other return value — or a thrown
error, which is caught and logged at debug level — proceeds directly to
compilation.

The hook is advisory and its output is untrusted: fetched files undergo the
same validation as any other cache candidate. Implementations must not load
non-sysimage code, and must be safe to call from concurrent tasks. The hook
is never invoked from output-generating (precompile worker) processes, nor
reentrantly.
"""
const CACHE_FETCH_HOOK = Ref{Any}(nothing)

"""
    Base.maybe_fetch_cache(pkg::PkgId, sourcepath::String) -> Bool

Invoke `CACHE_FETCH_HOOK` under its safety guards (never while generating
output, never reentrantly, errors demoted to `false`) and return whether
the caller should rescan the compile cache candidates.
"""
function maybe_fetch_cache(pkg::PkgId, sourcepath::String)
    h = CACHE_FETCH_HOOK[]
    h === nothing && return false
    generating_output() && return false
    tls = task_local_storage()
    haskey(tls, :in_cache_fetch_hook) && return false
    tls[:in_cache_fetch_hook] = true
    try
        return @invokelatest(h(pkg, sourcepath)) === true
    catch err
        @debug "CACHE_FETCH_HOOK failed" pkg exception=(err, catch_backtrace())
        return false
    finally
        delete!(tls, :in_cache_fetch_hook)
    end
end


##############
# Extensions #
##############

mutable struct ExtensionId
    const id::PkgId
    const parentid::PkgId # just need the name, for printing
    const n_total_triggers::Int
    ntriggers::Int # how many more packages must be defined until this is loaded
end

const EXT_PRIMED = Dict{PkgId,Vector{PkgId}}() # Extension -> Parent + Triggers (parent is always first)
const EXT_DORMITORY = Dict{PkgId,Vector{ExtensionId}}() # Trigger -> Extensions that can be triggered by it
const EXT_DORMITORY_FAILED = ExtensionId[]

function insert_extension_triggers(pkg::PkgId)
    pkg.uuid === nothing && return
    table = preresolved_table()
    exts = table === nothing ? nothing : get(table.exts, pkg, nothing)
    if exts !== nothing
        for (ext, triggers) in exts
            prime_extension(pkg, ext, triggers)
        end
        return
    end
    path_env_loc = locate_package_env(pkg)
    path_env_loc === nothing && return
    _, env_loc = path_env_loc
    insert_extension_triggers(env_loc, pkg)
end

function insert_extension_triggers(env::String, pkg::PkgId)::Union{Nothing,Missing}
    project_file = env_project_file(env)
    if project_file isa String || project_file
        implicit_project_file = project_file
        if !(implicit_project_file isa String)
            # if env names a directory, search it for an implicit project file (for stdlibs)
            path, implicit_project_file = entry_point_and_project_file(env, pkg.name)
            if !(implicit_project_file isa String)
                return nothing
            end
        end
        # Look in project for extensions to insert
        proj_pkg = project_file_name_uuid(implicit_project_file, pkg.name)
        if pkg == proj_pkg
            d_proj = parsed_toml(implicit_project_file)
            extensions = get(d_proj, "extensions", nothing)::Union{Nothing, Dict{String, Any}}
            extensions === nothing && return
            weakdeps = get(Dict{String, Any}, d_proj, "weakdeps")::Dict{String,Any}
            deps = get(Dict{String, Any}, d_proj, "deps")::Dict{String,Any}
            total_deps = merge(weakdeps, deps)
            return _insert_extension_triggers(pkg, extensions, total_deps)
        end

        # Now look in manifest
        project_file isa String || return nothing
        manifest_file = project_file_manifest_path(project_file)
        manifest_file === nothing && return
        d = get_deps(parsed_toml(manifest_file))
        for (dep_name, entries) in d
            entries = entries::Vector{Any}
            for entry in entries
                entry = entry::Dict{String, Any}
                uuid = get(entry, "uuid", nothing)::Union{String, Nothing}
                uuid === nothing && continue
                if UUID(uuid) == pkg.uuid
                    if get(entry, "path", nothing) === nothing && get(entry, "git-tree-sha1", nothing) === nothing
                        # a stdlib entry is loaded from Sys.STDLIB (see `explicit_manifest_uuid_path`), and
                        # the manifest may have been resolved by a Julia version whose copy of the stdlib
                        # had different extensions, so take them from the stdlib's own Project.toml
                        return insert_extension_triggers(Sys.STDLIB, pkg)
                    end
                    extensions = get(entry, "extensions", nothing)::Union{Nothing, Dict{String, Any}}
                    extensions === nothing && return
                    weakdeps = manifest_dep_names(get(Dict{String, Any}, entry, "weakdeps"))::Union{Vector{String}, Dict{String,Any}}
                    deps = manifest_dep_names(get(Dict{String, Any}, entry, "deps"))::Union{Vector{String}, Dict{String,Any}}

                    function expand_deps_list(deps′::Vector{String})
                        deps′_expanded = Dict{String, Any}()
                        for (dep_name, entries) in d
                            dep_name in deps′ || continue
                            entries = entries::Vector{Any}
                            if length(entries) != 1
                                error("expected a single entry for $(repr(dep_name)) in $(repr(project_file))")
                            end
                            local entry = first(entries)::Dict{String, Any}
                            local uuid = entry["uuid"]::String
                            deps′_expanded[dep_name] = uuid
                        end
                        return deps′_expanded
                    end

                    if weakdeps isa Vector{String}
                        weakdeps = expand_deps_list(weakdeps)
                    end
                    if deps isa Vector{String}
                        deps = expand_deps_list(deps)
                    end

                    total_deps = merge(weakdeps, deps)
                    return _insert_extension_triggers(pkg, extensions, total_deps)
                end
            end
        end
    end
    return nothing
end

function _insert_extension_triggers(parent::PkgId, extensions::Dict{String, Any}, totaldeps::Dict{String, Any})
    for (ext, triggers) in extensions
        triggers = triggers::Union{String, Vector{String}}
        triggers isa String && (triggers = [triggers])
        # TODO: Better error message if this lookup fails?
        prime_extension(parent, ext, PkgId[PkgId(UUID(totaldeps[trigger]::String), trigger) for trigger in triggers])
    end
end

function prime_extension(parent::PkgId, ext::String, triggers::Vector{PkgId})
    id = PkgId(uuid5(parent.uuid::UUID, ext), ext)
    if haskey(EXT_PRIMED, id) || haskey(Base.loaded_modules, id)
        return  # extension is already primed or loaded, don't add it again
    end
    EXT_PRIMED[id] = trigger_ids = PkgId[parent]
    gid = ExtensionId(id, parent, 1 + length(triggers), 1 + length(triggers))
    trigger1 = get!(Vector{ExtensionId}, EXT_DORMITORY, parent)
    push!(trigger1, gid)
    for trigger_id in triggers
        push!(trigger_ids, trigger_id)
        if !haskey(Base.loaded_modules, trigger_id) || haskey(package_locks, trigger_id)
            trigger1 = get!(Vector{ExtensionId}, EXT_DORMITORY, trigger_id)
            push!(trigger1, gid)
        else
            gid.ntriggers -= 1
        end
    end
    return
end

# The extensions that `ext` may load while it is precompiled, or `nothing` if it is not an extension.
# `Precompilation.build_dep_graph` has the same rule, but takes what a trigger loads from the
# manifest. Here, the triggers are loaded, and their cache files tell.
function loadable_extensions_for(ext::PkgId)
    triggers = get(EXT_PRIMED, ext, nothing)
    triggers === nothing && return nothing
    loadable = PkgId[ext′ for (ext′, triggers′) in EXT_PRIMED if triggers′ ⊊ triggers]
    for trigger in triggers
        origin = get(pkgorigins, trigger, nothing)
        cachepath = origin === nothing ? nothing : origin.cachepath
        (cachepath === nothing || !isfile(cachepath)) && continue
        loaded = Set{PkgId}(first(dep) for dep in parse_cache_header(cachepath)[3])
        push!(loaded, trigger)
        issubset(triggers, loaded) && continue
        for (ext′, triggers′) in EXT_PRIMED
            trigger in triggers′ && issubset(triggers′, loaded) && push!(loadable, ext′)
        end
    end
    return unique!(loadable)
end

loading_extension::Bool = false
loadable_extensions::Union{Nothing,Vector{PkgId}} = nothing
precompiling_extension::Bool = false
function run_extension_callbacks(extid::ExtensionId)
    assert_havelock(require_lock)
    succeeded = try
        # Used by Distributed to now load extensions in the package callback
        global loading_extension = true
        _require_prelocked(extid.id)
        @debug "Extension $(extid.id.name) of $(extid.parentid.name) loaded"
        true
    catch
        # Try to continue loading if loading an extension errors
        if JLOptions().incremental != 0
            # during incremental precompilation, this should be fail-fast
            rethrow()
        else
            errs = current_exceptions()
            # Printing can throw if the task is cancelled, and the caller would then not record the
            # failure
            ScopedValues.@with CANCEL_TOKEN => nothing @error "Error during loading of extension \
                $(extid.id.name) of $(extid.parentid.name), use `Base.retry_load_extensions()` to retry." exception=errs
        end
        false
    finally
        global loading_extension = false
    end
    return succeeded
end

function run_extension_callbacks(pkgid::PkgId)
    assert_havelock(require_lock)
    # take ownership of extids that depend on this pkgid
    extids = pop!(EXT_DORMITORY, pkgid, nothing)
    extids === nothing && return
    extids_to_load = Vector{ExtensionId}()
    for extid in extids
        @assert extid.ntriggers > 0
        extid.ntriggers -= 1
        if extid.ntriggers == 0 && (loadable_extensions === nothing || extid.id in loadable_extensions)
            push!(extids_to_load, extid)
        end
    end
    # Load extensions with the fewest triggers first
    sort!(extids_to_load, by=extid->extid.n_total_triggers)
    for extid in extids_to_load
        # actually load extid, now that all dependencies are met,
        succeeded = run_extension_callbacks(extid)
        succeeded || push!(EXT_DORMITORY_FAILED, extid)
    end

    return
end

"""
    retry_load_extensions()

Load all the (not yet loaded) extensions that have their extension-dependencies loaded.
This is used in cases where the automatic loading of an extension failed
due to some problem with the extension. Instead of restarting the Julia session,
the extension can be fixed, and this function run.
"""
function retry_load_extensions()
    @lock require_lock begin
    # this copy is desired since run_extension_callbacks will release this lock
    # so this can still mutate the list to drop successful ones
    failed = copy(EXT_DORMITORY_FAILED)
    empty!(EXT_DORMITORY_FAILED)
    filter!(failed) do extid
        return !run_extension_callbacks(extid)
    end
    prepend!(EXT_DORMITORY_FAILED, failed)
    end
    return
end

"""
    get_extension(parent::Module, extension::Symbol)

Return the module for `extension` of `parent` or return `nothing` if the extension is not loaded.
"""
get_extension(parent::Module, ext::Symbol) = get_extension(PkgId(parent), ext)
function get_extension(parentid::PkgId, ext::Symbol)
    parentid.uuid === nothing && return nothing
    extid = PkgId(uuid5(parentid.uuid, string(ext)), string(ext))
    return maybe_root_module(extid)
end

# End extensions


struct CacheFlags
    # MOOICCDDP - see jl_cache_flags
    use_pkgimages::Bool
    debug_level::Int
    check_bounds::Int
    inline::Bool
    opt_level::Int
    ieee_math::Bool # --math-mode=ieee
    # coverage instrumentation of the image (jl_image_coverage_config):
    # 0 none, 1 hit counters, 2 execution counters
    coverage::Int
    # Not part of the image's identity: the tracked path of a requested `@path`
    # coverage, for which plain images without code from that path are usable.
    # This lets a driver judge caches for a process collecting a different scope.
    coverage_path::Union{Nothing,String}
    # the value of `JULIA_LLVM_ARGS` for the process that compiles the image, "" if unset
    llvm_args::String
end
CacheFlags(use_pkgimages, debug_level, check_bounds, inline, opt_level, ieee_math, coverage) =
    CacheFlags(use_pkgimages, debug_level, check_bounds, inline, opt_level, ieee_math, coverage, nothing, "")
function CacheFlags(f::UInt16, coverage::Integer=0)
    use_pkgimages = Bool(f & 1)
    debug_level = Int((f >> 1) & 3)
    check_bounds = Int((f >> 3) & 3)
    inline = Bool((f >> 5) & 1)
    opt_level = Int((f >> 6) & 3) # define OPT_LEVEL in staticdata_utils
    ieee_math = Bool((f >> 8) & 1)
    CacheFlags(use_pkgimages, debug_level, check_bounds, inline, opt_level, ieee_math, Int(coverage))
end
CacheFlags(f::Int) = CacheFlags(UInt16(f))
function CacheFlags(cf::CacheFlags=CacheFlags(ccall(:jl_cache_flags, UInt16, ()), ccall(:jl_image_coverage_config, UInt8, ()), current_coverage_path(), get(ENV, "JULIA_LLVM_ARGS", ""));
            use_pkgimages::Union{Nothing,Bool}=nothing,
            debug_level::Union{Nothing,Int}=nothing,
            check_bounds::Union{Nothing,Int}=nothing,
            inline::Union{Nothing,Bool}=nothing,
            opt_level::Union{Nothing,Int}=nothing,
            ieee_math::Union{Nothing,Bool}=nothing,
            coverage::Union{Nothing,Int}=nothing,
            coverage_path::Union{Nothing,String}=cf.coverage_path,
            llvm_args::String=cf.llvm_args
        )
    coverage = coverage === nothing ? cf.coverage : coverage
    return CacheFlags(
        use_pkgimages === nothing ? cf.use_pkgimages : use_pkgimages,
        debug_level === nothing ? cf.debug_level : debug_level,
        check_bounds === nothing ? cf.check_bounds : check_bounds,
        inline === nothing ? cf.inline : inline,
        opt_level === nothing ? cf.opt_level : opt_level,
        ieee_math === nothing ? cf.ieee_math : ieee_math,
        coverage,
        coverage == 0 ? nothing : coverage_path,
        llvm_args
    )
end
CacheFlags(f::UInt16, coverage::Integer, coverage_path::Union{Nothing,String}, llvm_args::String) =
    CacheFlags(CacheFlags(f, coverage); coverage_path, llvm_args)

# The tracked paths if this process collects `@path` coverage with instrumented images.
function current_coverage_path()
    opts = JLOptions()
    opts.code_coverage == 3 && opts.malloc_log == 0 || return nothing
    return unsafe_string(opts.tracked_path)
end
# reflecting jloptions.c defaults
const DefaultCacheFlags = CacheFlags(use_pkgimages=true, debug_level=isdebugbuild() ? 2 : 1, check_bounds=0, inline=true, opt_level=2, ieee_math=false, coverage=0, llvm_args="")

function _cacheflag_to_uint16(cf::CacheFlags)::UInt16
    f = UInt16(0)
    f |= cf.use_pkgimages << 0
    f |= cf.debug_level << 1
    f |= cf.check_bounds << 3
    f |= cf.inline << 5
    f |= cf.opt_level << 6
    f |= cf.ieee_math << 8
    return f
end

# Read the flags that `jl_write_header_for_incremental` puts at the start of the header.
function read_cache_flags(f::IO)
    cf = CacheFlags(read(f, UInt16), read(f, UInt8))
    return CacheFlags(cf; llvm_args=String(read(f, read(f, Int32))))
end

function translate_cache_flags(cacheflags::CacheFlags, defaultflags::CacheFlags)
    opts = String[]
    cacheflags.use_pkgimages    != defaultflags.use_pkgimages   && push!(opts, cacheflags.use_pkgimages ? "--pkgimages=yes" : "--pkgimages=no")
    cacheflags.debug_level      != defaultflags.debug_level     && push!(opts, "-g$(cacheflags.debug_level)")
    cacheflags.check_bounds     != defaultflags.check_bounds    && push!(opts, ("--check-bounds=auto", "--check-bounds=yes", "--check-bounds=no")[cacheflags.check_bounds + 1])
    cacheflags.inline           != defaultflags.inline          && push!(opts, cacheflags.inline ? "--inline=yes" : "--inline=no")
    cacheflags.opt_level        != defaultflags.opt_level       && push!(opts, "-O$(cacheflags.opt_level)")
    cacheflags.ieee_math        != defaultflags.ieee_math       && push!(opts, cacheflags.ieee_math ? "--math-mode=ieee" : "--math-mode=user")
    (cacheflags.coverage != defaultflags.coverage ||
     cacheflags.coverage_path != defaultflags.coverage_path) && append!(opts, coverage_cache_options(cacheflags))
    return opts
end

# Image instrumentation is independent of the collecting process's scope, but a
# tracked path is kept so that workers accept the same plain dependency images.
function coverage_cache_options(cf::CacheFlags)
    cf.coverage == 0 && return ["--code-coverage=none"]
    mode = cf.coverage == 2 ? "count" : "hit"
    scope = cf.coverage_path === nothing ? "user" : "@" * cf.coverage_path
    return ["--code-coverage=" * scope, "--code-coverage-mode=" * mode]
end

# Whether a cache with instrumentation `actual` serves `requested`.
function match_cache_coverage(requested::CacheFlags, actual::CacheFlags)
    return @ccall(jl_match_cache_coverage(UInt8(requested.coverage)::UInt8, UInt8(actual.coverage)::UInt8)::Cint) != 0
end

# An image compiled with options from `JULIA_LLVM_ARGS` only serves processes with the same
# options, as they can change the code. An image compiled without options serves all processes:
# the variable is mostly set for debugging, and that should not compile every package again,
# including the standard libraries.
match_cache_llvm_args(requested::CacheFlags, actual::CacheFlags) =
    isempty(actual.llvm_args) || actual.llvm_args == requested.llvm_args

# Path coverage can use a plain cache whose own sources, dependencies (pinned by build
# id and checked the same way), and system image sources are all untracked. Source
# locations naming other files, e.g. through `include_string`, are not checked.
# With an instrumented system image, plain images may have been built against
# instrumented dependencies, so their dependency build ids prove nothing.
function can_use_plain_coverage_cache(requested::CacheFlags, actual::CacheFlags)
    tracked = requested.coverage_path
    return requested.coverage != 0 && actual.coverage == 0 && tracked !== nothing &&
           @ccall(jl_sysimage_coverage_config()::UInt8) == 0 &&
           !tracked_path_overlaps_sysimage(tracked)
end

# Whether this process collects coverage for `requested`, so that the runtime may
# load the plain caches accepted for it.
is_current_coverage_request(requested::CacheFlags) =
    requested.coverage_path !== nothing && requested.coverage_path == current_coverage_path() &&
    requested.coverage == @ccall(jl_image_coverage_config()::UInt8)

# The runtime only loads plain caches that were accepted for path coverage.
accept_plain_coverage_cache(build_id::UInt128) =
    @ccall jl_coverage_accept_plain_image(((build_id >> 64) % UInt64)::UInt64, (build_id % UInt64)::UInt64)::Cvoid
plain_coverage_cache_accepted(build_id::UInt128) =
    @ccall(jl_coverage_plain_image_accepted(((build_id >> 64) % UInt64)::UInt64, (build_id % UInt64)::UInt64)::Cint) != 0

# Whether `path` lies under `tracked`, as coverage selects files.
path_is_tracked(path::String, tracked::String) =
    @ccall(jl_path_is_tracked_by(path::Cstring, tracked::Cstring)::Cint) != 0

# The sources of the system image, whose code package images can inline: Base and
# the Compiler name their files relative to the installed sources, other modules as
# they were included. `nothing` if some package did not record its files.
const sysimage_sources = OncePerProcess{Union{Nothing,Tuple{Vector{String},Vector{String}}}}() do
    datadir = abspath(Sys.BINDIR, DATAROOTDIR, "julia")
    dirs = String[]
    for dir in (joinpath(datadir, "base"), joinpath(datadir, "Compiler"))
        push!(dirs, dir)
        ispath(dir) && push!(dirs, realpath(dir))
    end
    files = unique!(String[file for (_, file) in _included_files])
    included = Set(files)
    for pkg in _sysimage_modules
        pkg.uuid === nothing && continue # Base, Core and Main
        origin = get(pkgorigins, pkg, nothing)
        (origin === nothing || origin.path ∉ included) && return nothing
    end
    return dirs, files
end

function tracked_path_overlaps_sysimage(tracked::String)
    sources = sysimage_sources()
    sources === nothing && return true
    dirs, files = sources
    entries = split(tracked, Sys.iswindows() ? ';' : ':'; keepempty=false)
    return any(dir -> path_is_tracked(dir, tracked) || any(entry -> path_is_tracked(String(entry), dir), entries), dirs) ||
           any(file -> path_is_tracked(file, tracked), files)
end

function show(io::IO, cf::CacheFlags)
    print(io, "CacheFlags(")
    print(io, "; use_pkgimages=")
    print(io, cf.use_pkgimages)
    print(io, ", debug_level=")
    print(io, cf.debug_level)
    print(io, ", check_bounds=")
    print(io, cf.check_bounds)
    print(io, ", inline=")
    print(io, cf.inline)
    print(io, ", opt_level=")
    print(io, cf.opt_level)
    print(io, ", ieee_math=")
    print(io, cf.ieee_math)
    print(io, ", coverage=")
    print(io, cf.coverage)
    # explicit, as evaluating the output would otherwise take the current process's path
    if cf.coverage != 0
        print(io, ", coverage_path=")
        show(io, cf.coverage_path)
    end
    if !isempty(cf.llvm_args)
        print(io, ", llvm_args=")
        show(io, cf.llvm_args)
    end
    print(io, ")")
end

function Base.parse(::Type{CacheFlags}, s::AbstractString)
    e = Meta.parse(s)
    if !(e isa Expr && e.head === :call && length(e.args) == 2 &&
        e.args[1] === :CacheFlags &&
        e.args[2] isa Expr && e.args[2].head == :parameters &&
        all(p -> p isa Expr && p.head === :kw, e.args[2].args))
        throw(ArgumentError("Malformed CacheFlags string"))
    end
    params = Dict{Symbol, Any}(p.args[1] => p.args[2] for p in e.args[2].args)
    use_pkgimages = get(params, :use_pkgimages, nothing)
    debug_level = get(params, :debug_level, nothing)
    check_bounds = get(params, :check_bounds, nothing)
    inline = get(params, :inline, nothing)
    opt_level = get(params, :opt_level, nothing)
    ieee_math = get(params, :ieee_math, nothing)
    coverage = get(params, :coverage, nothing)
    # unlike the other flags, a missing path is not taken from the current process
    coverage_path = get(params, :coverage_path, nothing)
    coverage_path === :nothing && (coverage_path = nothing)
    coverage_path isa Union{Nothing,String} || throw(ArgumentError("Malformed CacheFlags string"))
    # nor are missing LLVM options
    llvm_args = get(params, :llvm_args, "")
    llvm_args isa String || throw(ArgumentError("Malformed CacheFlags string"))
    return CacheFlags(; use_pkgimages, debug_level, check_bounds, inline, opt_level, ieee_math, coverage, coverage_path, llvm_args)
end

struct ImageTarget
    name::String
    flags::Int32
    base::Int32
    ext_features::String
    features_en::String
    features_dis::String
end

function parse_image_target(io::IO)
    flags = read(io, Int32)
    base = read(io, Int32)
    nwords = read(io, Int32)  # number of uint64_t feature words
    feature_en_raw = read(io, 8*nwords)
    feature_dis_raw = read(io, 8*nwords)
    name_len = read(io, Int32)
    name = String(read(io, name_len))
    ext_features_len = read(io, Int32)
    ext_features = String(read(io, ext_features_len))
    features_en = @ccall jl_feature_bits_to_string(feature_en_raw::Ptr{UInt8}, nwords::Int32)::Ref{String}
    features_dis = @ccall jl_feature_bits_to_string(feature_dis_raw::Ptr{UInt8}, nwords::Int32)::Ref{String}
    ImageTarget(name, flags, base, ext_features, features_en, features_dis)
end

function parse_image_targets(targets::Vector{UInt8})
    io = IOBuffer(targets)
    ntargets = read(io, Int32)
    targets = Vector{ImageTarget}(undef, ntargets)
    for i in 1:ntargets
        targets[i] = parse_image_target(io)
    end
    return targets
end

function current_image_targets()
    targets = @ccall jl_reflect_clone_targets()::Vector{UInt8}
    return parse_image_targets(targets)
end

function show(io::IO, it::ImageTarget)
    print(io, it.name)
    if !isempty(it.ext_features)
        print(io, ",", it.ext_features)
    end
    if it.base >= 0
        print(io, "; base=", it.base)
    end
    print(io, "; flags=", it.flags)
    if !isempty(it.features_en)
        print(io, "; features_en=(", it.features_en, ")")
    end
    if !isempty(it.features_dis)
        print(io, "; features_dis=(", it.features_dis, ")")
    end
end

# should sync with the types of arguments of `stale_cachefile`
const StaleCacheKey = Tuple{PkgId, UInt128, PkgLoadSpec, String, Bool, CacheFlags}

# The cache files to try for `pkg`. With `remember`, a listing made here is kept in
# `cachepath_cache` for the next query of the same package.
function cachepaths_to_try(pkg::PkgId, cachepath_cache::Dict{PkgId, Vector{String}}, remember::Bool)
    remember && return get!(() -> find_all_in_cache_path(pkg), cachepath_cache, pkg)
    return get(() -> find_all_in_cache_path(pkg), cachepath_cache, pkg)
end

function compilecache_freshest_path(pkg::PkgId;
        ignore_loaded::Bool=false,
        stale_cache::Dict{StaleCacheKey,Bool}=Dict{StaleCacheKey, Bool}(),
        cachepath_cache::Dict{PkgId, Vector{String}}=Dict{PkgId, Vector{String}}(),
        remember_cachepaths::Bool=false,
        cachepaths::Vector{String}=cachepaths_to_try(pkg, cachepath_cache, remember_cachepaths),
        sourcespec::Union{PkgLoadSpec,Nothing}=Base.locate_package_load_spec(pkg),
        flags::CacheFlags=CacheFlags(),
        # skipping the full-file corruption checks is only safe for advisory
        # queries (e.g. `isprecompiled`): a caller whose verdict decides what
        # gets loaded without further validation (like the precompilation
        # driver) must keep them on, so that a corrupted cache is recompiled
        # rather than reported as loadable
        verify_checksums::Bool=true,
        unverified::Union{Nothing,Set{String}}=nothing,
        reasons::Union{Dict{Symbol,Int},Nothing}=nothing)
    isnothing(sourcespec) && error("Cannot locate source for $(repr(MIME"text/plain"(), pkg))")
    @lock require_lock begin
    set_cache = loading_cache() === nothing
    set_cache && (LOADING_CACHE[] = LoadingCache())
    try
    try_build_ids = UInt128[UInt128(0)]
    if !ignore_loaded
        let loaded = get(loaded_precompiles, pkg, nothing)
            if loaded !== nothing
                for mod in loaded # try these in reverse original load order to see if one is already valid
                    pushfirst!(try_build_ids, module_build_id(mod))
                end
            end
        end
    end
    tried = 0
    for build_id in try_build_ids
        @label next_path for path_to_try in cachepaths
            tried += 1
            # Checksums read the whole file, so check them after the deps.
            staledeps = stale_cachefile(pkg, build_id, sourcespec, path_to_try; ignore_loaded, requested_flags=flags, verify_checksums=false, reasons)
            if staledeps === true
                continue
            end
            staledeps, ocachefile, id_build = staledeps::Tuple{Vector{Any}, Union{Nothing, String}, UInt128}
            # finish checking staledeps module graph
            @label next_dep for dep in staledeps
                dep isa Module && continue
                modspec, modkey, modbuild_id = dep::Tuple{PkgLoadSpec, PkgId, UInt128}
                modpaths = cachepaths_to_try(modkey, cachepath_cache, remember_cachepaths)
                for modpath_to_try in modpaths
                    stale_cache_key = (modkey, modbuild_id, modspec, modpath_to_try, ignore_loaded, flags)::StaleCacheKey
                    if get!(() -> stale_cachefile(modkey, modbuild_id, modspec, modpath_to_try; ignore_loaded, requested_flags=flags, verify_checksums) === true,
                            stale_cache, stale_cache_key)
                        continue
                    end
                    continue next_dep
                end
                continue next_path
            end
            verify_checksums && checksums_invalid(path_to_try, ocachefile, id_build, reasons; unverified) && continue
            # Record the result so dependents don't check this file again.
            stale_cache[(pkg, id_build, sourcespec, path_to_try, ignore_loaded, flags)::StaleCacheKey] = false
            # The first candidate tried is already the one code loading prefers.
            tried > 1 && touch_cachefile(pkg, path_to_try)
            return path_to_try
        end
    end
    return nothing
    finally
        set_cache && (LOADING_CACHE[] = nothing)
    end
    end
end

"""
    Base.isprecompiled(pkg::PkgId; ignore_loaded::Bool=false)

Return whether a given PkgId within the active project is precompiled.

By default this check observes the same approach that code loading takes
with respect to when different versions of dependencies are currently loaded
to that which is expected. To ignore loaded modules and answer as if in a
fresh julia session specify `ignore_loaded=true`.

!!! compat "Julia 1.10"
    This function requires at least Julia 1.10.
"""
function isprecompiled(pkg::PkgId; ignore_loaded::Bool=false)
    in_sysimage(pkg) && return true
    path = compilecache_freshest_path(pkg; ignore_loaded, verify_checksums=false)
    return !isnothing(path)
end

"""
    Base.isprecompiled(pkgs::AbstractVector{PkgId}; ignore_loaded::Bool=false) -> Vector{Bool}

Return whether each of `pkgs` is precompiled, like `isprecompiled(pkg)` does for a single
package. A dependency that several of the packages share is only checked once, which makes
this much cheaper than asking about the packages one at a time.

A package whose source cannot be located is reported as not precompiled.

!!! compat "Julia 1.15"
    This method requires at least Julia 1.15.
"""
function isprecompiled(pkgs::AbstractVector{PkgId}; ignore_loaded::Bool=false)
    precompiled = Vector{Bool}(undef, length(pkgs))
    stale_cache = Dict{StaleCacheKey, Bool}()
    cachepath_cache = Dict{PkgId, Vector{String}}()
    @lock require_lock begin
        # one loading cache for all packages, so that each one is only located once
        set_cache = LOADING_CACHE[] === nothing
        set_cache && (LOADING_CACHE[] = LoadingCache())
        try
            for (i, pkg) in enumerate(pkgs)
                precompiled[i] = if in_sysimage(pkg)
                    true
                else
                    sourcespec = locate_package_load_spec(pkg)
                    sourcespec !== nothing &&
                        compilecache_freshest_path(pkg; ignore_loaded, stale_cache, cachepath_cache, sourcespec,
                                                   remember_cachepaths=true, verify_checksums=false) !== nothing
                end
            end
        finally
            set_cache && (LOADING_CACHE[] = nothing)
        end
    end
    return precompiled
end

"""
    Base.isrelocatable(pkg::PkgId)

Return whether a given PkgId within the active project is precompiled and the
associated cache is relocatable.

!!! compat "Julia 1.11"
    This function requires at least Julia 1.11.
"""
function isrelocatable(pkg::PkgId)
    path = compilecache_freshest_path(pkg; verify_checksums=false)
    isnothing(path) && return false
    io = open(path, "r")
    try
        isvalid_cache_header(io) === nothing && throw(ArgumentError("Incompatible header in cache file $path."))
        _, (includes, includes_srcfiles, _), _... = _parse_cache_header(io, path)
        for inc in includes
            !startswith(inc.filename, "@depot") && return false
            if inc ∉ includes_srcfiles
                # its an include_dependency
                track_content = inc.mtime == -1.0
                track_content || return false
            end
        end
    finally
        close(io)
    end
    return true
end

function parse_cache_buildid(cachepath::String)
    f = open(cachepath, "r")
    try
        checksum = isvalid_cache_header(f)
        checksum === nothing && throw(ArgumentError("Incompatible header in cache file $cachepath."))
        read_cache_flags(f)
        read(f, UInt8) # syntax_version
        n = read(f, Int32)
        n == 0 && error("no module defined in $cachepath")
        skip(f, n) # module name
        uuid = UUID((read(f, UInt64), read(f, UInt64))) # pkg UUID
        build_id = (UInt128(checksum) << 64) | read(f, UInt64)
        return build_id, uuid
    finally
        close(f)
    end
end

# loading a cache file failed, because it was made for another build of `pkg` than the loaded one
struct OtherBuildLoaded <: Exception
    pkg::PkgId
end
showerror(io::IO, e::OtherBuildLoaded) = print(io, "Another build of $(repr(MIME"text/plain"(), e.pkg)) is loaded.")

# search for a precompile cache file to load, after some various checks
function _tryrequire_from_serialized(modkey::PkgId, build_id::UInt128)
    assert_havelock(require_lock)
    loaded = start_loading(modkey, build_id, false)
    # another task may have loaded another build, also while this one waited for it or for another dependency
    root = maybe_root_module(modkey)
    if root isa Module && module_build_id(root) !== build_id
        loaded === nothing && end_loading(modkey, nothing)
        return OtherBuildLoaded(modkey)
    end
    if loaded === nothing
        try
            modspec = locate_package_load_spec(modkey)
            isnothing(modspec) && error("Cannot locate source for $(repr(MIME"text/plain"(), modkey))")
            set_pkgorigin_version_path(modkey, modspec.path)
            loaded = _require_search_from_serialized(modkey, modspec, build_id, true)
        finally
            end_loading(modkey, loaded)
        end
        if loaded isa Module
            insert_extension_triggers(modkey)
            run_package_callbacks(modkey)
        end
    elseif loaded isa Module && module_build_id(loaded) === build_id && register_reused_module(loaded)
        insert_extension_triggers(modkey)
        run_package_callbacks(modkey)
    end
    if loaded isa Module && PkgId(loaded) == modkey && module_build_id(loaded) === build_id
        return loaded
    end
    return ErrorException("Required dependency $modkey failed to load from a cache file.")
end

# loads a precompile cache file, ignoring stale_cachefile tests
# load all dependent modules first
function _tryrequire_from_serialized(pkg::PkgId, path::String, ocachepath::Union{Nothing, String})
    assert_havelock(require_lock)
    local depmodnames
    io = try
        open(path, "r")
    catch e
        # another process may have removed the file since it was found
        e isa SystemError || rethrow()
        return e
    end
    try
        h = read_cache_header(io)
        h === nothing && return ArgumentError("Incompatible header in cache file $path.")
        _, _, depmodnames, _, _, _, _ = _parse_cache_header(io, path)

        if h.flags & JI_FLAG_SPLIT != 0
            ocachepath !== nothing || return ArgumentError("Expected ocachepath to be provided")
            isfile(ocachepath) || return ArgumentError("Ocachepath $ocachepath is not a file.")
            ocachepath == ocachefile_from_cachefile(path) || return ArgumentError("$ocachepath is not the expected ocachefile")
            # TODO: Check for valid clone_targets?
        else
            # a .ji without a native image (including one without code written with
            # `--pkgimages=yes`) is restored from the .ji alone
            ocachepath = nothing
            isvalid_file_crc(io) || return ArgumentError("Invalid checksum in cache file $path.")
        end
    finally
        close(io)
    end
    ndeps = length(depmodnames)
    depmods = Vector{Any}(undef, ndeps)
    for i in 1:ndeps
        modkey, build_id = depmodnames[i]
        dep = _tryrequire_from_serialized(modkey, build_id)
        if !isa(dep, Module)
            return dep
        end
        depmods[i] = dep
    end
    # then load the file
    loaded = _include_from_serialized(pkg, path, ocachepath, depmods; register = true)
    return loaded
end

# returns `nothing` if require found a precompile cache for this sourcepath, but couldn't load it or it was stale
# returns the set of modules restored if the cache load succeeded
# if `env` is given, dependencies are looked up only there, and not in the load path
@constprop :none function _require_search_from_serialized(pkg::PkgId, sourcespec::PkgLoadSpec, build_id::UInt128, stalecheck::Bool; @nospecialize(reasons::Union{Dict{Symbol,Int},Nothing}=nothing), DEPOT_PATH::typeof(DEPOT_PATH)=DEPOT_PATH, env::Union{Nothing,String}=nothing)
    assert_havelock(require_lock)
    newdeps = PkgId[]
    try_build_ids = UInt128[build_id]
    if build_id == UInt128(0)
        let loaded = get(loaded_precompiles, pkg, nothing)
            if loaded !== nothing
                for mod in loaded # try these in reverse original load order to see if one is already valid
                    pushfirst!(try_build_ids, module_build_id(mod))
                end
            end
        end
    end
    # iterating the lazy candidates more than once would repeat directory listings
    paths = length(try_build_ids) == 1 ?
        lazy_cachefile_candidates(pkg, sourcespec.path, DEPOT_PATH) :
        find_all_in_cache_path(pkg, DEPOT_PATH)
    # Try the driver's validated cache first; fall back to the normal search.
    table = preresolved_table()
    pre = table === nothing ? nothing : get(table.cachefiles, pkg, nothing)
    pre !== nothing && (paths = Iterators.flatten(((pre,), paths)))
    tried = 0
    for build_id in try_build_ids
        @label next_path for path_to_try in paths
            tried += 1
            trusted = path_to_try === pre
            # Checksums read the whole file, so check them after the deps.
            staledeps = stale_cachefile(pkg, build_id, sourcespec, path_to_try; reasons, env,
                                        stalecheck = stalecheck && !trusted, verify_checksums = false, check_prefs = !trusted)
            if staledeps === true
                continue
            end
            staledeps, ocachefile, newbuild_id = staledeps::Tuple{Vector{Any}, Union{Nothing, String}, UInt128}
            startedloading = length(staledeps) + 1
            try # any exit from here (goto, break, continue, return) will end_loading
                # finish checking staledeps module graph, while acquiring all start_loading locks
                # so that concurrent require calls won't make any different decisions that might conflict with the decisions here
                # note that start_loading will drop the loading lock if necessary
                let i = 0
                    # start_loading here has a deadlock problem if we try to load `A,B,C` and `B,A,D` at the same time:
                    # it will claim A,B have a cycle, but really they just have an ambiguous order and need to be batch-acquired rather than singly
                    # solve that by making sure we can start_loading everything before allocating each of those and doing all the stale checks
                    while i < length(staledeps)
                        i += 1
                        dep = staledeps[i]
                        dep isa Module && continue
                        _, modkey, modbuild_id = dep::Tuple{PkgLoadSpec, PkgId, UInt128}
                        dep = canstart_loading(modkey, modbuild_id, stalecheck)
                        if dep isa Module
                            if PkgId(dep) == modkey && module_build_id(dep) === modbuild_id
                                staledeps[i] = dep
                                continue
                            else
                                @debug "Rejecting cache file $path_to_try because module $modkey got loaded at a different version than expected."
                                continue next_path
                            end
                            continue
                        elseif dep === nothing
                            continue
                        end
                        wait(dep) # releases require_lock, so requires restarting this loop
                        i = 0
                    end
                end
                @label next_dep for i in reverse(eachindex(staledeps))
                    dep = staledeps[i]
                    dep isa Module && continue
                    modspec, modkey, modbuild_id = dep::Tuple{PkgLoadSpec, PkgId, UInt128}
                    # inline a call to start_loading here
                    @assert canstart_loading(modkey, modbuild_id, stalecheck) === nothing
                    package_locks[modkey] = (current_task(), Threads.Condition(require_lock), modbuild_id)
                    startedloading = i
                    mpre = table === nothing ? nothing : get(table.cachefiles, modkey, nothing)
                    modpaths = lazy_cachefile_candidates(modkey, modspec.path, DEPOT_PATH)
                    mpre !== nothing && (modpaths = Iterators.flatten(((mpre,), modpaths)))
                    # a private load, such as a stdlib loaded by the REPL, still needs its cache checked against this environment
                    privatedep = maybe_loaded_precompile(modkey, modbuild_id)
                    for modpath_to_try in modpaths
                        modtrusted = modpath_to_try === mpre
                        modstaledeps = stale_cachefile(modkey, modbuild_id, modspec, modpath_to_try; env,
                                                       stalecheck = stalecheck && !modtrusted, verify_checksums = !modtrusted && privatedep === nothing, split_checksums = false,
                                                       check_prefs = !modtrusted)
                        if modstaledeps === true
                            continue
                        end
                        if privatedep isa Module
                            end_loading(modkey, privatedep)
                            staledeps[i] = privatedep
                            stalecheck && register_reused_module(privatedep) && push!(newdeps, modkey)
                            continue next_dep
                        end
                        modstaledeps, modocachepath, _ = modstaledeps::Tuple{Vector{Any}, Union{Nothing, String}, UInt128}
                        staledeps[i] = (modspec, modkey, modbuild_id, modpath_to_try, modstaledeps, modocachepath)
                        continue next_dep
                    end
                    @debug "Rejecting cache file $path_to_try because required dependency $modkey with build ID $(UUID(modbuild_id)) is missing from the cache."
                    continue next_path
                end
                M = maybe_loaded_precompile(pkg, newbuild_id)
                if isa(M, Module)
                    stalecheck && register_root_module(M)
                    return M
                end
                !trusted && checksums_invalid(path_to_try, ocachefile, newbuild_id, reasons; split_checksums = false) && continue next_path
                stalecheck && tried > 1 && touch_cachefile(pkg, path_to_try)
                # finish loading module graph into staledeps
                # n.b. this runs __init__ methods too early, so it is very unwise to have those, as they may see inconsistent loading state, causing them to fail unpredictably here
                for i in eachindex(staledeps)
                    dep = staledeps[i]
                    dep isa Module && continue
                    modspec, modkey, modbuild_id, modcachepath, modstaledeps, modocachepath = dep::Tuple{PkgLoadSpec, PkgId, UInt128, String, Vector{Any}, Union{Nothing, String}}
                    # if another copy is loaded publicly, `pathof` must keep describing that one
                    if env === nothing || maybe_root_module(modkey) === nothing
                        set_pkgorigin_version_path(modkey, modspec.path, env)
                    end
                    dep = _include_from_serialized(modkey, modcachepath, modocachepath, modstaledeps; register = stalecheck)
                    if !isa(dep, Module)
                        @debug "Rejecting cache file $path_to_try because required dependency $modkey failed to load from cache file for $modcachepath." exception=dep
                        continue next_path
                    else
                        startedloading = i + 1
                        end_loading(modkey, dep)
                        staledeps[i] = dep
                        push!(newdeps, modkey)
                    end
                end
                restored = maybe_loaded_precompile(pkg, newbuild_id)
                if !isa(restored, Module)
                    restored = _include_from_serialized(pkg, path_to_try, ocachefile, staledeps; register = stalecheck)
                end
                isa(restored, Module) && return restored
                @debug "Deserialization checks failed while attempting to load cache from $path_to_try" exception=restored
            finally
                # cancel all start_loading locks that were taken but not fulfilled before failing
                for i in startedloading:length(staledeps)
                    dep = staledeps[i]
                    dep isa Module && continue
                    if dep isa Tuple{PkgLoadSpec, PkgId, UInt128}
                        _, modkey, _ = dep
                    else
                        _, modkey, _ = dep::Tuple{PkgLoadSpec, PkgId, UInt128, String, Vector{Any}, Union{Nothing, String}}
                    end
                    end_loading(modkey, nothing)
                end
                for modkey in newdeps
                    # a private copy gets its extension triggers once it is loaded publicly
                    stalecheck || continue
                    insert_extension_triggers(modkey)
                    run_package_callbacks(modkey)
                end
                empty!(newdeps)
            end
        end
    end
    return nothing
end

# to synchronize multiple tasks trying to import/using something
const package_locks = Dict{PkgId,Tuple{Task,Threads.Condition,UInt128}}()

debug_loading_deadlocks::Bool = true # Enable a slightly more expensive, but more complete algorithm that can handle simultaneous tasks.
                               # This only triggers if you have multiple tasks trying to load the same package at the same time,
                               # so it is unlikely to make a performance difference normally.

function canstart_loading(modkey::PkgId, build_id::UInt128, stalecheck::Bool)
    assert_havelock(require_lock)
    require_lock.reentrancy_cnt == 1 || throw(ConcurrencyViolationError("recursive call to start_loading"))
    loading = get(package_locks, modkey, nothing)
    if loading === nothing
        loaded = stalecheck ? maybe_root_module(modkey) : nothing
        loaded isa Module && return loaded
        if !stalecheck && build_id != UInt128(0)
            loaded = maybe_loaded_precompile(modkey, build_id)
            loaded isa Module && return loaded
        end
        return nothing
    end
    if !stalecheck && build_id != UInt128(0) && loading[3] != build_id
        # don't block using an existing specific loaded module on needing a different concurrently loaded one
        loaded = maybe_loaded_precompile(modkey, build_id)
        loaded isa Module && return loaded
    end
    # load already in progress for this module on the task
    task, cond = loading
    deps = String[modkey.name]
    assert_havelock(cond.lock)
    if debug_loading_deadlocks && current_task() !== task
        waiters = Dict{Task,Pair{Task,PkgId}}() # invert to track waiting tasks => loading tasks
        for each in package_locks
            cond2 = each[2][2]
            assert_havelock(cond2.lock)
            w = cond2.waitq.head
            while w !== nothing
                w = w::WaitEntry
                waiting = @atomic :monotonic w.task
                waiting isa Task && push!(waiters, waiting => (each[2][1] => each[1]))
                w = _next_on(w, cond2)
            end
        end
        while true
            running = get(waiters, task, nothing)
            running === nothing && break
            task, pkgid = running
            push!(deps, pkgid.name)
            task === current_task() && break
        end
    end
    if current_task() === task
        push!(deps, modkey.name) # repeat this to emphasize the cycle here
        others = Set{String}()
        for each in package_locks # list the rest of the packages being loaded too
            if each[2][1] === task
                other = each[1].name
                other == modkey.name || push!(others, other)
            end
        end
        # remove duplicates from others already in deps
        for dep in deps
            delete!(others, dep)
        end
        msg = sprint(deps, others) do io, deps, others
            print(io, "deadlock detected in loading ")
            join(io, deps, " using ")
            if !isempty(others)
                print(io, " (while loading ")
                join(io, others, " and ")
                print(io, ")")
            end
        end
        throw(ConcurrencyViolationError(msg))
    end
    return cond
end

function start_loading(modkey::PkgId, build_id::UInt128, stalecheck::Bool)
    # handle recursive and concurrent calls to require
    while true
        loaded = canstart_loading(modkey, build_id, stalecheck)
        if loaded === nothing
            package_locks[modkey] = (current_task(), Threads.Condition(require_lock), build_id)
            return nothing
        elseif loaded isa Module
            return loaded
        end
        loaded = wait(loaded)
        loaded isa Module && return loaded
    end
end

function end_loading(modkey::PkgId, @nospecialize loaded)
    assert_havelock(require_lock)
    loading = pop!(package_locks, modkey)
    notify(loading[2], loaded, all=true)
    nothing
end

# to notify downstream consumers that a module was successfully loaded
# Callbacks take the form (mod::Base.PkgId) -> nothing.
# WARNING: This is an experimental feature and might change later, without deprecation.
const package_callbacks = Any[]
# to notify downstream consumers that a file has been included into a particular module
# Callbacks take the form (mod::Module, filename::String) -> nothing
# For a file that is evaluated in a module from `new_toplevel_module`, `mod` is `__toplevel__` instead.
# WARNING: This is an experimental feature and might change later, without deprecation.
const include_callbacks = Any[]

# What the parent precompile driver resolved for one package that this process may load.
struct PreresolvedPkg
    pkg::PkgId
    deps::Vector{PkgId} # what `pkg` may load by name
    spec::Union{Nothing,PkgLoadSpec}
    cachefile::Union{Nothing,String} # validated by the driver
    build_id::UInt128 # nonzero if the parent has `pkg` loaded, and then no other build may be loaded
    exts::Union{Nothing,Vector{Pair{String,Vector{PkgId}}}} # extension => triggers; `nothing` if unknown
    unprecompilable::Bool # the parent found that `pkg` cannot be precompiled, as with `__precompile__(false)`
end

# Lookups try this table first, and anything it lacks takes the normal path.
struct PreresolvedTable
    entries::Vector{PreresolvedPkg}
    # the driver resolved against these, so the table is unused once they change
    load_path::Vector{String}
    depot_path::Vector{String}
    names::Dict{Tuple{PkgId,String},PkgId}
    specs::Dict{PkgId,PkgLoadSpec}
    cachefiles::Dict{PkgId,String}
    exts::Dict{PkgId,Vector{Pair{String,Vector{PkgId}}}}
    # these two hold whatever the load path is
    pinned::Vector{Pair{PkgId,UInt128}}
    unprecompilable::Set{PkgId}
end

function PreresolvedTable(entries::Vector{PreresolvedPkg})
    names = Dict{Tuple{PkgId,String},PkgId}()
    specs = Dict{PkgId,PkgLoadSpec}()
    cachefiles = Dict{PkgId,String}()
    exts = Dict{PkgId,Vector{Pair{String,Vector{PkgId}}}}()
    pinned = Pair{PkgId,UInt128}[]
    unprecompilable = Set{PkgId}()
    for e in entries
        for dep in e.deps
            names[(e.pkg, dep.name)] = dep
        end
        e.spec === nothing || (specs[e.pkg] = e.spec)
        e.cachefile === nothing || (cachefiles[e.pkg] = e.cachefile)
        e.exts === nothing || (exts[e.pkg] = e.exts)
        e.build_id == 0 || push!(pinned, e.pkg => e.build_id)
        e.unprecompilable && push!(unprecompilable, e.pkg)
    end
    return PreresolvedTable(entries, copy(LOAD_PATH), copy(DEPOT_PATH), names, specs, cachefiles, exts, pinned, unprecompilable)
end

const PRERESOLVED = Ref{Union{Nothing,PreresolvedTable}}(nothing) # protected by require_lock

function preresolved_table()
    table = PRERESOLVED[]
    table === nothing && return nothing
    (LOAD_PATH == table.load_path && DEPOT_PATH == table.depot_path) || return nothing
    return table
end

const NO_PINNED_BUILDS = Pair{PkgId,UInt128}[]

# The builds the parent has loaded, which are "set in stone": a cache file is used only if
# it agrees with them.
function pinned_builds()
    table = PRERESOLVED[]
    return table === nothing ? NO_PINNED_BUILDS : table.pinned
end

function known_unprecompilable(pkg::PkgId)
    table = PRERESOLVED[]
    return table !== nothing && pkg in table.unprecompilable
end

# What a precompile process started from here inherits.
function preresolved_entries()
    @lock require_lock begin
        table = PRERESOLVED[]
        table === nothing && return PreresolvedPkg[]
        preresolved_table() === nothing || return table.entries
        return PreresolvedPkg[PreresolvedPkg(pkg, PkgId[], nothing, nothing, build_id, nothing, false) for (pkg, build_id) in table.pinned]
    end
end

# The builds loaded here are the only ones the process may load, as are those the parent of
# this process pinned, unless the process is to ignore them.
function pin_loaded_modules(entries::Vector{PreresolvedPkg}, keep_loaded_modules::Bool)
    pins = Dict{PkgId,UInt128}()
    keep_loaded_modules && @lock require_lock for (pkg, mod) in loaded_modules
        pins[pkg] = module_build_id(mod)
    end
    entries = PreresolvedPkg[
        PreresolvedPkg(e.pkg, e.deps, e.spec, e.cachefile, pop!(pins, e.pkg, keep_loaded_modules ? e.build_id : UInt128(0)), e.exts, e.unprecompilable)
        for e in entries]
    for (pkg, build_id) in pins
        push!(entries, PreresolvedPkg(pkg, PkgId[], nothing, nothing, build_id, nothing, false))
    end
    return entries
end

# used to optionally track dependencies when requiring a module:
const _require_dependencies = Any[] # a list of (mod::Module, abspath::String, fsize::UInt64, hash::UInt32, mtime::Float64) tuples that are the file dependencies of the module currently being precompiled
const _track_dependencies = Ref(false) # set this to true to track the list of file dependencies

function _include_dependency(mod::Module, _path::AbstractString; track_content::Bool=true,
                             path_may_be_dir::Bool=false)
    _include_dependency!(_require_dependencies, _track_dependencies[], mod, _path, track_content, path_may_be_dir)
end

function _include_dependency!(dep_list::Vector{Any}, track_dependencies::Bool,
                              mod::Module, _path::AbstractString,
                              track_content::Bool, path_may_be_dir::Bool)
    prev = source_path(nothing)
    if prev === nothing
        path = abspath(_path)
    else
        path = normpath(joinpath(dirname(prev), _path))
    end
    if !track_dependencies[]
        if !path_may_be_dir
            # Do not require a regular file: code can also come from a pipe or a device.
            st = stat(path)
            if !ispath(st)
                throw(SystemError("opening file $(repr(path))", Libc.ENOENT))
            elseif isdir(st)
                throw(SystemError("opening file $(repr(path))", Libc.EISDIR))
            end
        else
            # the check of `Filesystem.isreadable`, which does not tell why it fails
            R_OK = 0x04
            err = ccall(:jl_fs_access, Cint, (Cstring, Cint), path, R_OK)
            if err != 0
                # libuv's error codes are `-errno`, except on Windows
                errnum = !Sys.iswindows() ? -err :
                         err in (UV_EACCES, UV_EPERM) ? Libc.EACCES : Libc.ENOENT
                throw(SystemError("opening file or folder $(repr(path))", errnum))
            end
        end
    else
        @lock require_lock begin
            if track_content
                hash = (isdir(path) ? _crc32c(join(readdir(path))) : open(_crc32c, path, "r"))::UInt32
                # use mtime=-1.0 here so that fsize==0 && mtime==0.0 corresponds to a missing include_dependency
                push!(dep_list, (mod, path, UInt64(filesize(path)), hash, -1.0))
            else
                push!(dep_list, (mod, path, UInt64(0), UInt32(0), mtime(path)))
            end
        end
    end
    return path, prev
end

# Hidden binding, written into a package's own root module, holding the non-identity `mapexpr`
# functions passed to `include(mapexpr, mod, path)` while the package loaded. Stored inside the
# module so it is serialized into the package image during precompilation and is therefore
# retrievable after load (e.g. by revision tools) without re-parsing or re-executing any source.
const _include_mapexprs_name = Symbol("#include_mapexprs#")

# Keyed by `(including_module, absolute_path)`. A plain `Dict` (not `IdDict`): the path component
# is a `String`, so keys must compare by value rather than by `===`.
const IncludeMapexprs = Dict{Tuple{Module,String},Any}

function _record_include_mapexpr!(mod::Module, path::AbstractString, @nospecialize(mapexpr))
    # `identity` includes are reconstructible from the source snapshot alone, so the overwhelmingly
    # common case stays zero-overhead and never allocates the table.
    mapexpr === identity && return nothing
    root = moduleroot(mod)
    @lock require_lock begin
        if isdefined(root, _include_mapexprs_name)
            # The binding was created in an earlier world, so reading it now is safe.
            table = getglobal(root, _include_mapexprs_name)::IncludeMapexprs
        else
            # First non-identity include for this root: create the table. `Core.eval` defines the
            # binding because `setglobal!` cannot create one that does not yet exist (#56933). The
            # rest of this call must use the local `table`, not look the binding back up: within the
            # call that defines it, the binding lives in a world the call cannot yet observe.
            table = IncludeMapexprs()
            Core.eval(root, Expr(:const, Expr(:(=), _include_mapexprs_name, table)))
        end
        table[(mod, String(path))] = mapexpr
    end
    return nothing
end

"""
    Base.include_mapexprs(mod::Module) -> Union{Nothing,Dict{Tuple{Module,String},Any}}

Return the `mapexpr` functions used by `include(mapexpr, …)` calls (with `mapexpr !== identity`)
while loading the package rooted at `mod`, keyed by `(including_module, absolute_path)`. Return
`nothing` when no such includes occurred — the common case, so that querying every loaded package
allocates nothing.

This lets revision tools (e.g. Revise) re-apply the original transform when an edited file is
re-evaluated: the table records the exact function object used at load/precompile time, which a
`mapexpr` that captures runtime state could not be reconstructed by re-parsing.

!!! compat "Julia 1.14"
    This function requires at least Julia 1.14.
"""
function include_mapexprs(mod::Module)
    root = moduleroot(mod)
    isdefined(root, _include_mapexprs_name) || return nothing
    return getglobal(root, _include_mapexprs_name)::IncludeMapexprs
end
public include_mapexprs

"""
    include_dependency(path::AbstractString; track_content::Bool=true)

In a module, declare that the file, directory, or symbolic link specified by `path`
(relative or absolute) is a dependency for precompilation; that is, if `track_content=true`
the module will need to be recompiled if the content of `path` changes
(if `path` is a directory the content equals `join(readdir(path))`).
If `track_content=false` recompilation is triggered when the modification time `mtime` of `path` changes.

This is only needed if your module depends on a path that is not used via [`include`](@ref). It has
no effect outside of compilation.

!!! compat "Julia 1.11"
    Keyword argument `track_content` requires at least Julia 1.11.
    An error is now thrown if `path` is not readable.
"""
function include_dependency(path::AbstractString; track_content::Bool=true)
    _include_dependency(Main, path, track_content=track_content, path_may_be_dir=true)
    return nothing
end

# we throw PrecompilableError when a module doesn't want to be precompiled
import Core: PrecompilableError
function show(io::IO, ex::PrecompilableError)
    print(io, "Error when precompiling module, potentially caused by a __precompile__(false) declaration in the module.")
end
precompilableerror(ex::PrecompilableError) = true
precompilableerror(ex::WrappedException) = precompilableerror(ex.error)
precompilableerror(@nospecialize ex) = false

# Call __precompile__(false) at the top of a file to prevent it from being precompiled (false)
"""
    __precompile__(isprecompilable::Bool)

Specify whether the file calling this function is precompilable, defaulting to `true`.
If a module or file is *not* safely precompilable, it should call `__precompile__(false)` in
order to throw an error if Julia attempts to precompile it.
"""
@noinline function __precompile__(isprecompilable::Bool=true)
    if !isprecompilable && generating_output()
        throw(PrecompilableError())
    end
    nothing
end

# require always works in Main scope and loads files from node 1
# XXX: (this is deprecated, but still used by Distributed)
const toplevel_load = Ref(true)

const _require_world_age = Ref{UInt}(typemax(UInt))

"""
    Base.TRACE_EVAL

Global control for expression tracing during top-level evaluation. This setting takes priority
over the `--trace-eval` command-line option.

Set to:
- `nothing` - use the command-line `--trace-eval` setting (default)
- `:no` - disable expression tracing
- `:loc` - show only location information during evaluation
- `:full` - show full expressions being evaluated

# Examples
```julia
# Enable full expression tracing
Base.TRACE_EVAL = :full

# Show only locations
Base.TRACE_EVAL = :loc

# Disable tracing (overrides command-line setting)
Base.TRACE_EVAL = :no

# Reset to use command-line setting
Base.TRACE_EVAL = nothing
```

See also: [Command-line Interface](@ref cli) for the `--trace-eval` option.
"""
TRACE_EVAL::Union{Symbol,Nothing} = nothing

function require(into::Module, mod::Symbol)
    world = _require_world_age[]
    if world == typemax(UInt)
        world = get_world_counter()
    end
    return Compiler.@zone "LOAD_Require" invoke_in_world(world, __require, into, mod)
end

function check_for_hint(into, mod)
    return begin
        if isdefined(into, mod) && getfield(into, mod) isa Module
            true, "."
        elseif isdefined(parentmodule(into), mod) && getfield(parentmodule(into), mod) isa Module
            true, ".."
        else
            false, ""
        end
    end
end

function __require(into::Module, mod::Symbol)
    if is_toplevel_module(into) && generating_output(#=incremental=#true)
        error("`using/import $mod` outside of a Module detected. Importing a package outside of a module \
         is not allowed during package precompilation.")
    end
    topmod = moduleroot(into)
    if nameof(topmod) === mod
        return topmod
    end
    @lock require_lock begin
    table = preresolved_table()
    uuidkey = table === nothing ? nothing : get(table.names, (PkgId(into), String(mod)), nothing)
    if uuidkey !== nothing
        if _track_dependencies[]
            path = binpack(uuidkey)
            push!(_require_dependencies, (into, path, UInt64(0), UInt32(0), 0.0))
        end
        return _require_prelocked(uuidkey)
    end
    outer = LOADING_CACHE[] # a package that is loaded from source runs its `using` in the task that loads it
    LOADING_CACHE[] = LoadingCache()
    try
        uuidkey_env = identify_package_env(into, String(mod))
        # Core.println("require($(PkgId(into)), $mod) -> $uuidkey_env")
        if uuidkey_env === nothing
            where = PkgId(into)
            pkg = package_of_toplevel_module(where)
            if pkg != where
                if identify_package_env(pkg, String(mod)) !== nothing
                    throw(ArgumentError("""
                    Cannot load (`using/import`) module $mod into module $into
                    because package `$(pkg.name)` is expected to load its dependencies in the module `$(pkg.name)`:
                    check for typos in package module name"""))
                end
                where = pkg
            end
            if where.uuid === nothing
                hint, dots = invokelatest(check_for_hint, into, mod)
                hint_message = hint ? ", maybe you meant `import/using $(dots)$(mod)`" : ""
                misnamed = misnamed_entry_point_message(PkgId(String(mod)))
                misnamed_message = misnamed === nothing ? "" : "\n- $misnamed"
                install_message = if mod != :Pkg
                    start_sentence = hint || misnamed !== nothing ? "Otherwise, run" : "Run"
                    "\n- $start_sentence `import Pkg; Pkg.add($(repr(String(mod))))` to install the $mod package."
                else  # for some reason Pkg itself isn't availability so do not tell them to use Pkg to install it.
                    ""
                end

                throw(ArgumentError("Package $mod not found in current path$hint_message.$misnamed_message$install_message"))
            else
                manifest_warnings = collect_manifest_warnings()
                throw(ArgumentError("""
                Cannot load (`using/import`) module $mod into module $into in package $(where.name)
                because package $(where.name) does not have $mod in its dependencies:
                $manifest_warnings- You may have a partially installed environment. Try `Pkg.instantiate()`
                  to ensure all packages in the environment are installed.
                - Or, if you have $(where.name) checked out for development and have
                  added $mod as a dependency but haven't updated your primary
                  environment's manifest file, try `Pkg.resolve()`.
                - Otherwise you may need to report an issue with $(where.name)"""))
            end
        end
        uuidkey, env = uuidkey_env
        if _track_dependencies[]
            path = binpack(uuidkey)
            push!(_require_dependencies, (into, path, UInt64(0), UInt32(0), 0.0))
        end
        return _require_prelocked(uuidkey, env)
    finally
        LOADING_CACHE[] = outer
    end
    end
end

# While a package is loaded, all modules that its code defines at top level get the UUID of the
# package, whatever their names are. Return the package that is being loaded if `where` identifies
# such a module, and otherwise `where`.
function package_of_toplevel_module(where::PkgId)
    assert_havelock(require_lock)
    (where.uuid === nothing || haskey(package_locks, where)) && return where
    for pkg in keys(package_locks)
        pkg.uuid === where.uuid && return pkg
    end
    return where
end

function find_unsuitable_manifests_versions()
    unsuitable_manifests = String[]
    dev_manifests = String[]
    for env in load_path()
        project_file = env_project_file(env)
        project_file isa String || continue # no project file
        manifest_file = project_file_manifest_path(project_file)
        manifest_file isa String || continue # no manifest file
        m = parsed_toml(manifest_file)
        man_julia_version = get(m, "julia_version", nothing)
        @label check begin
            man_julia_version isa String || break check
            man_julia_version = VersionNumber(man_julia_version)
            thispatch(man_julia_version) != thispatch(VERSION) && break check
            isempty(man_julia_version.prerelease) != isempty(VERSION.prerelease) && break check
            isempty(man_julia_version.prerelease) && continue
            man_julia_version.prerelease[1] != VERSION.prerelease[1] && break check
            if VERSION.prerelease[1] == "DEV"
                # manifests don't store the 2nd part of prerelease, so cannot check further
                # so treat them specially in the warning
                push!(dev_manifests, manifest_file)
            end
            continue
        end
        # a manifest without a julia version was most likely written before Julia 1.7
        version_str = man_julia_version isa VersionNumber ? "v$man_julia_version" : "julia version not recorded"
        push!(unsuitable_manifests, string(manifest_file, " (", version_str, ")"))
    end
    return unsuitable_manifests, dev_manifests
end

function collect_manifest_warnings()
    unsuitable_manifests, dev_manifests = find_unsuitable_manifests_versions()
    msg = ""
    if !isempty(unsuitable_manifests)
        msg *= """
        - Note that the following manifests in the load path were resolved with a different
          julia version, which may be the cause of the error. Try to re-resolve them in the
          current version, or consider deleting them if that fails:
            $(join(unsuitable_manifests, "\n    "))
        """
    end
    if !isempty(dev_manifests)
        msg *= """
        - Note that the following manifests in the load path were resolved with a potentially
          different DEV version of the current version, which may be the cause of the error.
          Try to re-resolve them in the current version, or consider deleting them if that fails:
            $(join(dev_manifests, "\n    "))
        """
    end
    return msg
end

function require(uuidkey::PkgId)
    world = _require_world_age[]
    if world == typemax(UInt)
        world = get_world_counter()
    end
    return invoke_in_world(world, __require, uuidkey)
end
function __require(uuidkey::PkgId)
    @lock require_lock begin
    # Keep the cache of an outer `require` of this task, which uses it after this one. But replace the
    # cache of another task, which can end while `__require_prelocked` waits. After the wait, the cache
    # is put back, and no task would remove it.
    cache = LOADING_CACHE[]
    set_cache = SESSION_LOADING_CACHE[] === nothing && (cache === nothing || cache.task !== current_task())
    set_cache && (LOADING_CACHE[] = LoadingCache())
    try
        return _require_prelocked(uuidkey)
    finally
        set_cache && (LOADING_CACHE[] = nothing)
    end
    end
end
# Enabled by `include_package_for_output` so the precompile worker can attribute
# wall-clock time spent loading dependencies from disk. Only outermost (depth==0)
# calls accumulate to avoid double-counting transitive `require`s.
const _precompile_track_dep_load = Ref{Bool}(false)
const _precompile_dep_load_ns = Ref{UInt64}(0)
const _precompile_dep_load_depth = Ref{Int}(0)
function _require_prelocked(uuidkey::PkgId, env=nothing)
    assert_havelock(require_lock)
    track = _precompile_track_dep_load[]
    t0 = UInt64(0)
    if track
        _precompile_dep_load_depth[] == 0 && (t0 = time_ns())
        _precompile_dep_load_depth[] += 1
    end
    try
        m = start_loading(uuidkey, UInt128(0), true)
        if m === nothing
            last = toplevel_load[]
            try
                toplevel_load[] = false
                m = __require_prelocked(uuidkey, env)
                m isa Module || check_package_module_loaded_error(uuidkey)
            finally
                toplevel_load[] = last
                end_loading(uuidkey, m)
            end
            insert_extension_triggers(uuidkey)
            # After successfully loading, notify downstream consumers
            run_package_callbacks(uuidkey)
        end
        return m
    finally
        if track
            _precompile_dep_load_depth[] -= 1
            _precompile_dep_load_depth[] == 0 && (_precompile_dep_load_ns[] = _precompile_dep_load_ns[] +% (time_ns() -% t0))
        end
    end
end

mutable struct PkgOrigin
    path::Union{String,Nothing}
    cachepath::Union{String,Nothing}
    version::Union{VersionNumber,Nothing}
    revision::Union{String,Nothing}
end
PkgOrigin() = PkgOrigin(nothing, nothing, nothing, nothing)
const pkgorigins = Dict{PkgId,PkgOrigin}()

const loaded_modules = Dict{PkgId,Module}() # available to be explicitly loaded
const loaded_precompiles = Dict{PkgId,Vector{Module}}() # extended (complete) list of modules, available to be loaded
const loaded_modules_order = Vector{Module}()

root_module_key(m::Module) = PkgId(m)

function maybe_loaded_precompile(key::PkgId, buildid::UInt128)
    @lock require_lock begin
    mods = get(loaded_precompiles, key, nothing)
    mods === nothing && return
    for mod in mods
        module_build_id(mod) == buildid && return mod
    end
    end
end

function module_build_id(m::Module)
    hi, lo = ccall(:jl_module_build_id, NTuple{2,UInt64}, (Any,), m)
    return (UInt128(hi) << 64) | lo
end

@constprop :none function register_root_module(m::Module)
    # n.b. This is called from C after creating a new module in a `__toplevel__` module,
    # instead of adding them to the binding table there.
    @lock require_lock begin
    key = PkgId(m, String(nameof(m)))
    if haskey(loaded_modules, key)
        oldm = loaded_modules[key]
        if oldm !== m
            if generating_output(#=incremental=#true)
                error("Replacing module `$(key.name)`")
            else
                @warn "Replacing module `$(key.name)`"
            end
        end
    end
    maybe_loaded_precompile(key, module_build_id(m)) === nothing && push!(loaded_modules_order, m)
    loaded_modules[key] = m
    end
    nothing
end

# A public load can reuse a module that was loaded privately, such as a stdlib loaded by the REPL.
# Register it, so that it counts as loaded and extensions that it triggers can load.
function register_reused_module(m::Module)
    maybe_root_module(PkgId(m)) === nothing || return false
    register_root_module(m)
    return true
end

register_root_module(Core)
register_root_module(Base)
register_root_module(Main)

# This is used as the current module when precompiling a package.
# It has the special behavior that modules evaluated in it get added
# to the loaded_modules table instead of getting bindings.
baremodule __toplevel__
using Base

# Used for version checking of precompiled cache files only
global _internal_syntax_version::UInt8 = 0
end

# Create the module that is used instead of `__toplevel__` when loading `pkg` from source, with the
# same special behavior. A root module gets its UUID and edition from the module in which it is
# evaluated, so loads that overlap need one each. The runtime recognizes these modules by their
# name and parent, see `jl_is__toplevel__mod`.
function new_toplevel_module(pkg::PkgId, edition::Tuple{Int, Int})
    m = ccall(:jl_new_module, Ref{Module}, (Any, Any), :__toplevel__, Base)
    Core._using(m, Base)
    uuid = pkg.uuid
    if uuid !== nothing
        ccall(:jl_set_module_uuid, Cvoid, (Any, NTuple{2, UInt64}), m, convert(NTuple{2, UInt64}, uuid))
    end
    Core.set_edition(m, edition)
    return m
end
is_toplevel_module(m::Module) = nameof(m) === :__toplevel__ && parentmodule(m) === Base

# get a top-level Module from the given key
# this is similar to `require`, but worse in almost every possible way
root_module(key::PkgId) = @lock require_lock loaded_modules[key]
function root_module(where::Module, name::Symbol)
    key = identify_package(where, String(name))
    key isa PkgId || throw(KeyError(name))
    return root_module(key)
end
root_module_exists(key::PkgId) = @lock require_lock haskey(loaded_modules, key)
maybe_root_module(key::PkgId) = @lock require_lock get(loaded_modules, key, nothing)

loaded_modules_array() = @lock require_lock copy(loaded_modules_order)

# after unreference_module, a subsequent require call will try to load a new copy of it, if stale
# reload(m) = (unreference_module(m); require(m))
function unreference_module(key::PkgId)
    @lock require_lock begin
    if haskey(loaded_modules, key)
        m = pop!(loaded_modules, key)
        # need to ensure all modules are GC rooted; will still be referenced
        # in loaded_modules_order
    end
    end
end

# whoever takes the package_locks[pkg] must call this function immediately
# give `env` if `path` was found there, and not through the load path
function set_pkgorigin_version_path(pkg::PkgId, path::String, env::Union{Nothing,String}=nothing)
    assert_havelock(require_lock)
    pkgorigin = get!(PkgOrigin, pkgorigins, pkg)
    # Pkg needs access to the version of packages in the sysimage.
    if generating_output(#=incremental=#false)
        pkgorigin.version = get_pkgversion_from_path(joinpath(dirname(path), ".."))
    end
    pkgorigin.path = path
    pkgorigin.revision = env === nothing ? get_pkgrevision_from_env(pkg, path) : nothing
    nothing
end

disable_parallel_precompile::Bool = false

# If there is no file `path`, find one next to it whose name differs only in case
function find_file_with_other_case(path::String)::Union{Nothing,String}
    dir, name = splitdir(path)
    files = try
        readdir(dir)
    catch err
        err isa IOError || rethrow()
        return nothing
    end
    name in files && return nothing
    for file in files
        # `lowercase` throws if the name is not valid
        isvalid(file) && isvalid(name) && lowercase(file) == lowercase(name) || continue
        file = joinpath(dir, file)
        isaccessiblefile(file) && return file
    end
    return nothing
end

# Look for a misnamed file where `entry_point_and_project_file` looks for the entry point of `pkg`
function find_misnamed_implicit_entry_point(dir::String, pkg::PkgId)::Union{Nothing,String}
    name = "$(pkg.name).jl"
    for pkgdir in (joinpath(dir, pkg.name), joinpath(dir, name))
        file = find_file_with_other_case(joinpath(pkgdir, "src", name))
        file === nothing && continue
        project_file = locate_project_file(pkgdir)
        proj = project_file isa String ? project_file_name_uuid(project_file, pkg.name) : PkgId(pkg.name)
        # a `pkg` without UUID stands for any package of that name
        proj.name == pkg.name && (pkg.uuid === nothing || proj.uuid == pkg.uuid) && return file
    end
    # a file without a project has no UUID
    return pkg.uuid === nothing ? find_file_with_other_case(joinpath(dir, name)) : nothing
end

# If `pkg` cannot be located because the name of its entry-point file has the wrong case, such as
# `src/foo.jl` for the package `Foo`, return a message that says so. `stopenv` is as in `locate_package_env`.
function misnamed_entry_point_message(pkg::PkgId, stopenv::Union{String, Nothing}=nothing)::Union{Nothing,String}
    for env in load_path()
        spec = pkg.uuid === nothing ? nothing : manifest_uuid_load_spec(env, pkg)
        spec === missing && break
        name = "$(pkg.name).jl"
        file = nothing
        if spec !== nothing
            name = basename(spec.path)
            file = find_file_with_other_case(spec.path)
        elseif env_project_file(env) === true
            file = find_misnamed_implicit_entry_point(env, pkg)
        end
        if file !== nothing
            return "The file $(repr(file)) was ignored, because its name differs in case from $(repr(name))."
        end
        (spec !== nothing || env == stopenv) && break
    end
    return nothing
end

# The error message for when `locate_package_load_spec(pkg, stopenv)` finds nothing.
# `parent` is the package that `pkg` is an extension of, if it is one.
function package_not_found_message(pkg::PkgId, stopenv::Union{String, Nothing}, parent::Union{PkgId, Nothing})
    pkgstr = repr(MIME"text/plain"(), pkg)
    what = parent === nothing ? "Package $pkgstr" : "Extension $pkgstr of $(parent.name)"
    misnamed = @lock require_lock misnamed_entry_point_message(pkg, stopenv)
    misnamed === nothing || return """
        $what is required but its entry-point file was not found:
         - $misnamed
        """
    specenv = @lock require_lock locate_package_env(pkg, stopenv, false)
    if specenv === nothing
        env_hint = @lock require_lock uninstantiated_env_hint(pkg, stopenv)
        return """
            Package $pkgstr is required but does not seem to be installed:
             - Run `Pkg.instantiate()`$env_hint to install all recorded dependencies.
            """
    end
    # An environment says where the file should be, and `Pkg.instantiate()` would not add it.
    path = specenv[1].path
    paths = String[path]
    if parent !== nothing
        # `find_ext_path` looks in two places. If `path` exists, its name differs in case, and is all that matters.
        isaccessiblefile(path) || push!(paths, joinpath(dirname(path), pkg.name, pkg.name * ".jl"))
    end
    return """
        $what is required but its source file was not found. Searched for (upper and lower case matter):
         - $(join(paths, "\n - "))
        """
end

# Returns `nothing` or the new(ish) module
function __require_prelocked(pkg::PkgId, env)
    assert_havelock(require_lock)

    # perform the search operation to select the module file require intends to load
    spec = locate_package_load_spec(pkg, env)
    if spec === nothing
        # `let`, because a closure below has a variable `triggers` of its own
        parent = let triggers = get(EXT_PRIMED, pkg, nothing)
            triggers === nothing ? nothing : triggers[1]
        end
        throw(ArgumentError(package_not_found_message(pkg, env, parent)))
    end
    path = spec.path
    set_pkgorigin_version_path(pkg, path)

    parallel_precompile_attempted = Ref(false) # being safe to avoid getting stuck in a precompilepkgs loop
    cache_fetch_attempted = Ref(false)         # the cache-fetch hook gets one shot, then we compile
    reasons = Dict{Symbol,Int}()
    # attempt to load the module file via the precompile cache locations
    if JLOptions().use_compiled_modules != 0
        @label load_from_cache
        loaded = _require_search_from_serialized(pkg, spec, UInt128(0), true; reasons)
        if loaded isa Module
            return loaded
        end
    end

    # if the module being required was supposed to have a particular version
    # but it was not handled by the precompile loader, complain. This runs before
    # the strict-mode check: the pinned build id is the one the parent session has
    # loaded, and once its cache file is gone nothing a worker can do will produce
    # it again, so the dependent has to be loaded from source in that session
    # rather than reported as a precompilation failure.
    for (concrete_pkg, concrete_build_id) in pinned_builds()
        if pkg == concrete_pkg
            @warn """Module $(pkg.name) with build ID $((UUID(concrete_build_id))) is missing from the cache.
                 This may mean $(repr(MIME"text/plain"(), pkg)) does not support precompilation but is imported by a module that does."""
            if JLOptions().incremental != 0
                # during incremental precompilation, this should be fail-fast
                throw(PrecompilableError())
            end
        end
    end

    if JLOptions().use_compiled_modules == 3
        # What loads a package that cannot be precompiled cannot be precompiled either. That is
        # not a failure: the session that wants it loads it from source.
        known_unprecompilable(pkg) && throw(PrecompilableError())
        error("Precompiled image $pkg not available with flags $(CacheFlags())$(list_reasons(reasons; full=true))")
    end

    if JLOptions().use_compiled_modules == 1
        if !generating_output(#=incremental=#false)
            # If a background precompile task is working on this package,
            # temporarily monitor it until done, then retry from cache.
            if Precompilation.is_package_pending(pkg)
                # Temporarily _unlock_, as the background task needs the lock to finish. It may have
                # been started in another environment, so don't leave it the cache for this one.
                cache = LOADING_CACHE[]
                LOADING_CACHE[] = nothing
                unlock(require_lock)
                try
                    # the monitor needs a clean line and the terminal in its normal mode
                    undo_early_prompt()
                    Precompilation.wait_for_pending_package(pkg)
                finally
                    lock(require_lock; cancel=nothing)
                    LOADING_CACHE[] = cache
                end
                @goto load_from_cache
            end
            # spawn off a new incremental pre-compile task for recursive `require` calls
            loaded = let spec = spec, reasons = reasons, parallel_precompile_attempted = parallel_precompile_attempted,
                         cache_fetch_attempted = cache_fetch_attempted
                maybe_cachefile_lock(pkg, spec.path) do
                    # double-check the search now that we have lock
                    m = _require_search_from_serialized(pkg, spec, UInt128(0), true)
                    m isa Module && return m

                    unlock(require_lock)
                    try
                        # precompile output and its key handling need a clean line and the terminal in its normal mode
                        undo_early_prompt()
                        # a cache-fetch hook gets one chance to materialize a
                        # cachefile before we spend time compiling; returning
                        # `nothing` retries the cache search from the top
                        if !cache_fetch_attempted[] && CACHE_FETCH_HOOK[] !== nothing
                            cache_fetch_attempted[] = true
                            maybe_fetch_cache(pkg, spec.path) && return nothing
                        end
                        if !generating_output() && !parallel_precompile_attempted[] && !disable_parallel_precompile && @isdefined(Precompilation)
                            return missing # call the driver below, when the lock file is released
                        end
                        loadable_exts = loadable_extensions_for(pkg)
                        # no precompile session will report this build, so announce it here
                        local verbosity = isinteractive() ? CoreLogging.Info : CoreLogging.Debug
                        @logmsg verbosity "Precompiling $(pkg_log_name(pkg))$(list_reasons(reasons))"
                        return compilecache(pkg, spec; loadable_exts)
                    finally
                        lock(require_lock; cancel=nothing)
                    end
                end
            end
            if ismissing(loaded)
                parallel_precompile_attempted[] = true
                # the precompile driver explains the actionable reasons to the user;
                # this is the full record for `JULIA_DEBUG=loading`
                @debug "Precompiling $(pkg_log_name(pkg))$(list_reasons(reasons; full=true))"
                # This waits for the driver, so it must not hold the lock file of `pkg`: the driver takes
                # it to compile `pkg`. The driver may also have a job for another task, which waits for a
                # process that needs this lock file.
                unlock(require_lock)
                loaded = try
                    # Note that we use @invokelatest here to avoid world
                    # age issues when printing, see:
                    # https://github.com/JuliaLang/julia/issues/60223
                    precompiled = @invokelatest Precompilation.precompilepkgs([pkg]; _from_loading=true, ignore_loaded=false,
                                                                                 _reasons=reasons)
                    # precompiled returns either nothing, indicating that the cache should be searched
                    # again, and that it needs serial precompile if that doesn't find a usable file,
                    # or the entry(ies) that it found would be best to load (possibly because it just created it)
                    # or an empty set of entries (indicating the precompile should be skipped)
                    if precompiled === nothing
                        nothing
                    elseif isempty(precompiled)
                        PrecompilableError() # oops, Precompilation forgot to report what this might actually be
                    else
                        local cachefile = precompiled[1]::String
                        local ocachefile = nothing
                        if JLOptions().use_pkgimages == 1
                            ocachefile = ocachefile_from_cachefile(cachefile)
                        end
                        (cachefile, ocachefile)
                    end
                finally
                    lock(require_lock; cancel=nothing)
                end
            end
            loaded isa Module && return loaded
            if isnothing(loaded) # there may be a usable cache file now
                @goto load_from_cache # the new cachefile will have the newest mtime so will come first in the search
            elseif isa(loaded, Exception)
                if precompilableerror(loaded)
                    # Intentionally not logging - __precompile__(false) is not an error
                else
                    @warn "The call to compilecache failed to create a usable precompiled cache file for $(repr(MIME"text/plain"(), pkg))" exception=loaded
                end
                # fall-through to loading the file locally if not incremental
            else
                cachefile, ocachefile = loaded::Tuple{String, Union{Nothing, String}}
                loaded = _tryrequire_from_serialized(pkg, cachefile, ocachefile)
                # Another process building the same slot may have replaced this build with its own, or another
                # task may have loaded another build of a dependency. The search looks for a file that fits.
                !isa(loaded, Module) && (!isfile(cachefile) || loaded isa OtherBuildLoaded) && @goto load_from_cache
                if !isa(loaded, Module)
                    @warn "The call to compilecache failed to create a usable precompiled cache file for $(repr(MIME"text/plain"(), pkg))" exception=loaded
                else
                    return loaded
                end
            end
            if JLOptions().incremental != 0
                # during incremental precompilation, this should be fail-fast
                throw(PrecompilableError())
            end
        end
    end

    # just load the file normally via include
    # for unknown dependencies
    toplevel = new_toplevel_module(pkg, spec.julia_edition)
    # While this task evaluates the file, `include_string` replaces `__toplevel__` by `toplevel`. So the
    # file can use `Base.include(Base.__toplevel__, path)` as it can when the package is precompiled.
    tls = task_local_storage()
    old_toplevel = get(tls, :TOPLEVEL_MODULE, nothing) # set by an outer load, if any
    tls[:TOPLEVEL_MODULE] = toplevel
    unlock(require_lock)
    try
        include(__toplevel__, path)
        loaded = maybe_root_module(pkg)
    finally
        if old_toplevel === nothing
            delete!(tls, :TOPLEVEL_MODULE)
        else
            tls[:TOPLEVEL_MODULE] = old_toplevel
        end
        lock(require_lock; cancel=nothing)
    end
    return loaded
end

# load a serialized file directly, including dependencies (without checking staleness except for immediate conflicts)
# this does not call start_loading / end_loading, so can lead to some odd behaviors
function _require_from_serialized(uuidkey::PkgId, path::String, ocachepath::Union{String, Nothing}, sourcepath::String)
    @lock require_lock begin
    set_pkgorigin_version_path(uuidkey, sourcepath)
    newm = _tryrequire_from_serialized(uuidkey, path, ocachepath)
    newm isa Module || throw(newm)
    insert_extension_triggers(uuidkey)
    # After successfully loading, notify downstream consumers
    run_package_callbacks(uuidkey)
    return newm
    end
end

# load a serialized file directly from append_bundled_depot_path for uuidkey without stalechecks
"""
    require_stdlib(package_uuidkey::PkgId, [ext::String, from::Module])

Load a standard library package from the bundled Julia depot, loading precompiled cache
files without requiring source files to be present. This function is designed to load
stdlib packages even when `JULIA_DEPOT_PATH` doesn't include the bundled depot directory,
enabling stdlib usage in isolated or restricted environments.

Unlike `require`, this function loads `.ji` cache files directly from the bundled depot
without source staleness checks (since stdlibs are immutable for a given Julia version).
If the bundled depot cache is unavailable, it falls back to normal package loading.

!!! warning "May load duplicate copies of stdlib packages."

    This requires that all stdlib packages loaded are compatible with having concurrent
    copies of themselves loaded into memory. It also places additional restrictions on
    the kinds of type-piracy that are allowed in stdlibs, since type-piracy can cause the
    dispatch table to become visibly "torn" across multiple different packages.

    The specific requirements are:

      The import side (caller of `require_stdlib`) must not leak any stdlib types, esp.
      to any context that may have a conflicting copy of the stdlib(s) (or vice-versa).
         - e.g., if an output is forwarded to user code, it must contain only Base types.
         - e.g., if an output contains types from the stdlib, it must be consumed "internally"
                 before reaching user code.

      The imported code (loaded stdlibs) must be very careful about type piracy:
         - It must not access any global state that may differ between stdlib copies in
           type-pirated methods.
         - It must not return any stdlib types from any type-pirated public methods (since
           a loaded duplicate would overwrite the Base method again, returning different
           types that don't correspond to the user-accessible copy of the stdlib).
         - It must not pass / discriminate stdlib types in type-pirated methods, except
           indirectly via methods defined in Base and implemented (w/o type-piracy) in
           all copies of the stdlib over their respective types.

      The idea behind the above restrictions is that any type-pirated methods in the stdlib
      must return a result that is simultaneously correct for all of the stdlib's loaded
      copies, including accounting for global state differences and split type identities.

      Furthermore, any imported code must not leak any stdlib types to globals and containers
      (e.g. Vectors and mutable structs) in upstream Modules, since this will also lead to
      type-confusion when the type is later pulled out in user / stdlib code.

    For examples of issues like the above, see:
      [1] https://github.com/JuliaLang/Pkg.jl/issues/4017#issuecomment-2377589989
      [2] https://github.com/JuliaLang/StyledStrings.jl/issues/91#issuecomment-2379602914
"""
require_stdlib(package_uuidkey::PkgId) = require_stdlib(package_uuidkey, nothing, Base)
function require_stdlib(package_uuidkey::PkgId, ext::Union{Nothing, String}, from::Module)
    world = _require_world_age[]
    if world == typemax(UInt)
        world = get_world_counter()
    end
    return invoke_in_world(world, __require_stdlib, package_uuidkey, ext, from)
end
function __require_stdlib(package_uuidkey::PkgId, ext::Union{Nothing, String}, from::Module)
    if generating_output(#=incremental=#true)
        # Otherwise this would lead to awkward dependency issues by loading a package that isn't in the Project/Manifest
        error("This interactive function requires a stdlib to be loaded, and package code should instead use it directly from that stdlib.")
    end
    @lock require_lock begin
    # the PkgId of the ext, or package if not an ext
    this_uuidkey = ext isa String ? PkgId(uuid5(package_uuidkey.uuid, ext), ext) : package_uuidkey
    env = Sys.STDLIB
    # the environment may not have the parent, whose project file then gives the extension's deps
    ext isa String && get!(EXT_PRIMED, this_uuidkey, PkgId[package_uuidkey])
    newm = start_loading(this_uuidkey, UInt128(0), true)
    newm === nothing || return newm
    try
        depot_path = append_bundled_depot_path!(empty(DEPOT_PATH))
        from_stdlib = true # set to false if `from` is a normal package so we do not want the internal loader for the extension either
        if ext isa String
            from_uuid = PkgId(from)
            from_m = get(loaded_modules, from_uuid, nothing)
            if from_m === from
                # if from_uuid is either nothing or points to something else, assume we should use require_stdlib
                # otherwise check cachepath for from to see if it looks like it is from depot_path, since try_build_ids
                cachepath = get(PkgOrigin, pkgorigins, from_uuid).cachepath
                entrypath, entryfile = cache_file_entry(from_uuid)
                from_stdlib = any(x -> startswith(entrypath, x), depot_path)
            end
        end
        if from_stdlib
            # first since this is a stdlib, try to look there directly first
            if ext === nothing
                sourcepath = normpath(env, this_uuidkey.name, "src", this_uuidkey.name * ".jl")
            else
                sourcepath = find_ext_path(normpath(joinpath(env, package_uuidkey.name)), ext)
            end
            set_pkgorigin_version_path(this_uuidkey, sourcepath, env)
            newm = _require_search_from_serialized(this_uuidkey, PkgLoadSpec(sourcepath, LATEST_EDITION), UInt128(0), false; DEPOT_PATH=depot_path, env)
        end
    finally
        end_loading(this_uuidkey, newm)
    end
    if newm isa Module
        # After successfully loading, notify downstream consumers
        insert_extension_triggers(env, this_uuidkey)
        run_package_callbacks(this_uuidkey)
    else
        # if the user deleted their bundled depot, next try to load it completely normally
        newm = _require_prelocked(this_uuidkey)
    end
    return newm
    end # release lock
end

# Check global TRACE_EVAL first, fall back to command line option
function current_trace_eval_level()
    if TRACE_EVAL in (:no, :loc, :full)
        TRACE_EVAL
    elseif TRACE_EVAL === nothing
        x = JLOptions().trace_eval
        x == 1 ? :loc : x == 2 ? :full : :no
    else
        error("Invalid TRACE_EVAL value: $TRACE_EVAL. Must be :no, :loc, or :full")
    end
end

"""
    include_string([mapexpr::Function,] m::Module, code::AbstractString, filename::AbstractString="string")

Like [`include`](@ref), except reads code from the given string rather than from a file.

The optional first argument `mapexpr` can be used to transform the included code before
it is evaluated: for each parsed expression `expr` in `code`, the `include_string` function
actually evaluates `mapexpr(expr)`.  If it is omitted, `mapexpr` defaults to [`identity`](@ref).

!!! compat "Julia 1.5"
    Julia 1.5 is required for passing the `mapexpr` argument.
"""
function include_string(mapexpr::Function, mod::Module, code::AbstractString,
                        filename::AbstractString="string")
    if mod === __toplevel__
        mod = get(task_local_storage(), :TOPLEVEL_MODULE, mod)::Module # see `__require_prelocked`
    end
    loc = LineNumberNode(1, filename)
    try
        s = Meta.parseall(code; filename, mod, type=Syntax)
        isnothing(s) && return
        s::Syntax
        result = nothing
        for c in children(s)
            loc = first_linenode(c)
            if mapexpr !== identity
                c = expr_to_syntax(mapexpr(syntax_to_expr(c)),
                                   first_linenode(c), c.context)
            end
            if (tel = current_trace_eval_level(); tel !== :no)
                c_ex = syntax_to_expr(c)
                tel === :full && println(stderr, "eval: ", Expr(:toplevel, loc, c_ex))
                tel === :loc && println(stderr, "eval: ", loc)
            end
            result = Core.eval(mod, c)
        end
        return result
    catch exc
        # TODO: Now that stacktraces are more reliable we should remove
        # LoadError and expose the real error type directly.
        rethrow(LoadError(filename, loc.line, exc))
    end
end
include_string(m::Module, txt::AbstractString, fname::AbstractString="string") =
    include_string(identity, m, txt, fname)

function source_path(default::Union{AbstractString,Nothing}="")
    s = current_task().storage
    if s !== nothing
        s = s::IdDict{Any,Any}
        if haskey(s, :SOURCE_PATH)
            return s[:SOURCE_PATH]::Union{Nothing,String}
        end
    end
    return default
end

function source_dir()
    p = source_path(nothing)
    return p === nothing ? pwd() : dirname(p)
end

"""
    Base.include([mapexpr::Function,] m::Module, path::AbstractString)

Evaluate the contents of the input source file in the global scope of module `m`.
Every module (except those defined with [`baremodule`](@ref)) has its own
definition of `include` omitting the `m` argument, which evaluates the file in that module.
Return the result of the last evaluated expression of the input file. During including,
a task-local include path is set to the directory containing the file. Nested calls to
`include` will search relative to that path. This function is typically used to load source
interactively, or to combine files in packages that are broken into multiple source files.

The optional first argument `mapexpr` can be used to transform the included code before
it is evaluated: for each parsed expression `expr` in `path`, the `include` function
actually evaluates `mapexpr(expr)`.  If it is omitted, `mapexpr` defaults to [`identity`](@ref).

!!! compat "Julia 1.5"
    Julia 1.5 is required for passing the `mapexpr` argument.
"""
Base.include # defined in Base.jl

# Full include() implementation which is used after bootstrap
function _include(mapexpr::Function, mod::Module, _path::AbstractString)
    @noinline # Workaround for module availability in _simplify_include_frames
    # tools such as Revise compare with `__toplevel__` to recognize the file of a root module
    reported_mod = is_toplevel_module(mod) ? __toplevel__ : mod
    path, prev = _include_dependency(reported_mod, _path)
    # Record a non-identity transform so it survives precompilation and can be re-applied on revision.
    _record_include_mapexpr!(reported_mod, path, mapexpr)
    for callback in include_callbacks # to preserve order, must come before eval in include_string
        invokelatest(callback, reported_mod, path)
    end
    code = read(path, String)
    tls = task_local_storage()
    tls[:SOURCE_PATH] = path
    try
        return include_string(mapexpr, mod, code, path)
    finally
        if prev === nothing
            delete!(tls, :SOURCE_PATH)
        else
            tls[:SOURCE_PATH] = prev
        end
    end
end

"""
    evalfile(path::AbstractString, args::Vector{String}=String[])

Load the file into an anonymous module using [`include`](@ref), evaluate all expressions,
and return the value of the last expression.
The optional `args` argument can be used to set the input arguments of the script (i.e. the global `ARGS` variable).
Note that definitions (e.g. methods, globals) are evaluated in the anonymous module and do not affect the current module.

# Examples

```jldoctest
julia> write("testfile.jl", \"\"\"
           @show ARGS
           1 + 1
       \"\"\");

julia> x = evalfile("testfile.jl", ["ARG1", "ARG2"]);
ARGS = ["ARG1", "ARG2"]

julia> x
2

julia> rm("testfile.jl")
```
"""
function evalfile(path::AbstractString, args::Vector{String}=String[])
    m = Module(:__anon__)
    return Core.eval(m,
        Expr(:toplevel, :(const ARGS = $args), :(include($path))))
end
evalfile(path::AbstractString, args::Vector) = evalfile(path, String[args...])

function load_path_setup_code(load_path::Bool=true)
    code = """
    append!(empty!(Base.DEPOT_PATH), $(repr(map(abspath, DEPOT_PATH))))
    append!(empty!(Base.DL_LOAD_PATH), $(repr(map(abspath, DL_LOAD_PATH))))
    """
    if load_path
        load_path = map(abspath, Base.load_path())
        path_sep = Filesystem.path_list_separator
        any(path -> path_sep in path, load_path) &&
            error("LOAD_PATH entries cannot contain $(repr(path_sep))")
        code *= """
        append!(empty!(Base.LOAD_PATH), $(repr(load_path)))
        ENV["JULIA_LOAD_PATH"] = $(repr(join(load_path, Filesystem.path_list_separator)))
        Base.set_active_project(nothing)
        """
    end
    return code
end

# Const global for GC root
const newly_inferred = []

# this is called in the external process that generates precompiled package files
function include_package_for_output(pkg::PkgId, input::String, edition::Tuple{Int, Int}, depot_path::Vector{String}, dl_load_path::Vector{String}, load_path::Vector{String},
                                    source::Union{Nothing,String}, preresolved::Vector{PreresolvedPkg}=PreresolvedPkg[])

    @lock require_lock begin
    m = start_loading(pkg, UInt128(0), false)
    @assert m === nothing
    append!(empty!(Base.DEPOT_PATH), depot_path)
    append!(empty!(Base.DL_LOAD_PATH), dl_load_path)
    append!(empty!(Base.LOAD_PATH), load_path)
    ENV["JULIA_LOAD_PATH"] = join(load_path, Filesystem.path_list_separator)
    set_active_project(nothing)
    Base._track_dependencies[] = true
    get!(Base.PkgOrigin, Base.pkgorigins, pkg).path = input
    isempty(preresolved) || (PRERESOLVED[] = PreresolvedTable(preresolved))
    end

    uuid_tuple = pkg.uuid === nothing ? (UInt64(0), UInt64(0)) : convert(NTuple{2, UInt64}, pkg.uuid)

    ccall(:jl_set_module_uuid, Cvoid, (Any, NTuple{2, UInt64}), Base.__toplevel__, uuid_tuple)
    if source !== nothing
        task_local_storage()[:SOURCE_PATH] = source
    end

    ccall(:jl_set_newly_inferred, Cvoid, (Any,), newly_inferred)
    # This one changes the parser behavior
    Core.set_edition(__toplevel__, edition)
    # This one is the compatibility marker for cache loading
    __toplevel__._internal_syntax_version = cache_edition(edition)
    cumulative_compile_timing(true)
    _precompile_dep_load_ns[] = 0
    _precompile_dep_load_depth[] = 0
    _precompile_track_dep_load[] = true
    t_include_start = time_ns()
    t_comp_before, _ = cumulative_compile_time_ns()
    try
        Compiler.@zone "PRECOMPILE_INCLUDE" Base.include(Base.__toplevel__, input)
    catch ex
        precompilableerror(ex) || rethrow()
        @debug "Aborting `create_expr_cache'" exception=(ErrorException("Declaration of __precompile__(false) not allowed"), catch_backtrace())
        exit(125) # we define status = 125 means PrecompileableError
    finally
        t_comp_after, _ = cumulative_compile_time_ns()
        t_include_end = time_ns()
        cumulative_compile_timing(false)
        _precompile_track_dep_load[] = false
        if Base.get_bool_env("JULIA_PRECOMP_REPORT_TIMING", false) === true
            println(stderr, PRECOMPILE_VERBOSE_TIMING_MARKER,
                    " include_ns=", t_include_end -% t_include_start,
                    " deps_ns=", _precompile_dep_load_ns[],
                    " compilation_ns=", t_comp_after -% t_comp_before,
                    " methods=", length(newly_inferred))
        end
        ccall(:jl_set_newly_inferred, Cvoid, (Any,), nothing)
    end
    # check that the package defined the expected module so we can give a nice error message if not
    m = maybe_root_module(pkg)
    m isa Module || check_package_module_loaded_error(pkg)

    # Re-populate the runtime's newly-inferred array, which will be included
    # in the output. We removed it above to avoid including any code we may
    # have compiled for error handling and validation.
    ccall(:jl_set_newly_inferred, Cvoid, (Any,), newly_inferred)
    @lock require_lock end_loading(pkg, m)
    # insert_extension_triggers(pkg)
    # run_package_callbacks(pkg)
end

function check_package_module_loaded_error(pkg)
    # match compilecache error type for non-125 errors
    error("package `$(pkg.name)` did not define the expected \
          module `$(pkg.name)`, check for typos in package module name")
end

# protects against PkgId and UUID being imported and losing Base prefix
_pkg_str(_pkg::PkgId) = (_pkg.uuid === nothing) ? "Base.PkgId($(repr(_pkg.name)))" : "Base.PkgId(Base.UUID(\"$(_pkg.uuid)\"), $(repr(_pkg.name)))"
_pkg_str(_pkg::Vector) = sprint(show, eltype(_pkg); context = :module=>nothing) * "[" * join(map(_pkg_str, _pkg), ",") * "]"
_pkg_str(_pkg::Pair{PkgId}) = _pkg_str(_pkg.first) * " => " * repr(_pkg.second)
_pkg_str(_pkg::Nothing) = "nothing"

# Every PkgId is spelled once and referred to by index, which keeps this short to parse.
function _preresolved_str(entries::Vector{PreresolvedPkg})
    isempty(entries) && return "Base.PreresolvedPkg[]"
    ids = PkgId[]
    index = Dict{PkgId,Int}()
    idx(pkg) = get!(() -> length(push!(ids, pkg)), index, pkg)
    idxs(pkgs) = "P[Int[" * join(map(idx, pkgs), ",") * "]]"
    io = IOBuffer()
    for e in entries
        print(io, "Base.PreresolvedPkg(P[", idx(e.pkg), "],", idxs(e.deps), ",")
        spec = e.spec
        spec === nothing ? print(io, "nothing") : print(io, "Base.PkgLoadSpec(", repr(spec.path), ",", repr(spec.julia_edition), ")")
        print(io, ",", repr(e.cachefile), ",", e.build_id == 0 ? "0" : repr(e.build_id), ",")
        exts = e.exts
        if exts === nothing
            print(io, "nothing")
        else
            print(io, "Base.Pair{String,Vector{Base.PkgId}}[")
            for (ext, triggers) in exts
                print(io, repr(ext), "=>", idxs(triggers), ",")
            end
            print(io, "]")
        end
        print(io, ",", e.unprecompilable, "),\n")
    end
    return "let P = " * _pkg_str(ids) * "\nBase.PreresolvedPkg[\n" * String(take!(io)) * "]\nend"
end

const PRECOMPILE_TRACE_COMPILE = Ref{String}()
# Marker prefix used by the precompile subprocess to report per-package timing
# buckets back to the parent process; the parent surfaces them in verbose mode.
const PRECOMPILE_VERBOSE_TIMING_MARKER = "__JL_PRECOMP_VERBOSE_TIMING__"
function create_expr_cache(pkg::PkgId, input::PkgLoadSpec, output::String, output_o::Union{Nothing, String},
                           flags::Cmd=``, cacheflags::CacheFlags=CacheFlags(),
                           internal_stderr::Redirectable = stderr, internal_stdout::Redirectable = stdout, loadable_exts::Union{Vector{PkgId},Nothing}=nothing;
                           report_timing::Bool=false,
                           preresolved::Vector{PreresolvedPkg} = preresolved_entries())
    @nospecialize internal_stderr internal_stdout
    depot_path = String[abspath(x) for x in DEPOT_PATH]
    dl_load_path = String[abspath(x) for x in DL_LOAD_PATH]
    load_path = String[abspath(x) for x in Base.load_path()]
    # if pkg is a stdlib, append its parent Project.toml to the load path
    triggers = get(EXT_PRIMED, pkg, nothing)
    if triggers !== nothing
        parentid = triggers[1]
        for env in load_path
            project_file = env_project_file(env)
            if project_file === true
                _, parent_project_file = entry_point_and_project_file(env, parentid.name)
                if parent_project_file !== nothing
                    parentproj = project_file_name_uuid(parent_project_file, parentid.name)
                    if parentproj == parentid
                        push!(load_path, parent_project_file)
                    end
                end
            end
        end
    end
    path_sep = Sys.iswindows() ? ';' : ':'
    any(path -> path_sep in path, load_path) &&
        error("LOAD_PATH entries cannot contain $(repr(path_sep))")

    if output_o === nothing
        # remove options that make no difference given the other cache options
        cacheflags = CacheFlags(cacheflags, opt_level=0)
    end
    # julia_cmd is generated for the running system, and must be fixed if running for precompile instead
    # (it does not forward --math-mode)
    opts = translate_cache_flags(cacheflags, CacheFlags(; ieee_math=false))
    # julia_cmd forwards --code-coverage only for pid-dependent output paths,
    # so request the image's instrumentation explicitly (later options win)
    append!(opts, coverage_cache_options(cacheflags))
    if output_o !== nothing
        @debug "Generating object cache file for $(repr(MIME"text/plain"(), pkg))"
        cpu_target = get(ENV, "JULIA_CPU_TARGET", nothing)
        push!(opts, "--output-o", output_o)
    else
        @debug "Generating cache file for $(repr(MIME"text/plain"(), pkg))"
        cpu_target = nothing
    end
    push!(opts, "--output-ji", output)
    if isassigned(PRECOMPILE_TRACE_COMPILE)
        push!(opts, "--trace-compile=$(PRECOMPILE_TRACE_COMPILE[])")
        push!(opts, "--trace-compile-timing")
    end

    cmd = `$(julia_cmd(;cpu_target)::Cmd)
           $(flags)
           $(opts)
           --output-incremental=yes
           --startup-file=no --history-file=no --warn-overwrite=yes
           $(have_color === nothing ? "--color=auto" : have_color ? "--color=yes" : "--color=no")
           -`
    cmd = addenv(cmd, "OPENBLAS_NUM_THREADS" => 1, "JULIA_NUM_THREADS" => 1,
                 "JULIA_LLVM_ARGS" => isempty(cacheflags.llvm_args) ? nothing : cacheflags.llvm_args,
                 # don't let the worker outlive us if we get killed
                 "JULIA_EXIT_WITH_PARENT_PID" => Int(getpid()))
    # Only request per-package timing reports when explicitly asked for (e.g. by
    # precompilepkgs), so that the marker lines don't leak into normal load logs.
    report_timing && (cmd = addenv(cmd, "JULIA_PRECOMP_REPORT_TIMING" => 1))
    io = open(pipeline(cmd, stderr = internal_stderr, stdout = internal_stdout),
              "w", stdout)
    try
        # write data over stdin to avoid the (unlikely) case of exceeding max command line size
        write(io.in, """
            empty!(Base.EXT_DORMITORY) # If we have a custom sysimage with `EXT_DORMITORY` prepopulated
            Base.track_nested_precomp($(_pkg_str(push!(copy(precompilation_stack), pkg))))
            Base.loadable_extensions = $(_pkg_str(loadable_exts))
            Base.precompiling_extension = $(loading_extension)
            Base.include_package_for_output($(_pkg_str(pkg)), $(repr(abspath(input.path))), $(repr(input.julia_edition)), $(repr(depot_path)), $(repr(dl_load_path)),
                $(repr(load_path)), $(repr(source_path(nothing))), $(_preresolved_str(preresolved)))
            """)
        close(io.in)
    catch
        # the caller doesn't get the process, so end it here
        kill(io, SIGKILL)
        wait(io, false; cancel=nothing)
        rethrow()
    end
    return io
end

const precompilation_stack = Vector{PkgId}()
# Helpful for debugging when precompilation is unexpectedly nested.
# Enable with `JULIA_DEBUG=nested_precomp`. Note that it expected to be nested in classical code-load precompilation
# TODO: Add detection if extension precompilation is nested and error / return early?
function track_nested_precomp(pkgs::Vector{PkgId})
    append!(precompilation_stack, pkgs)
    if length(precompilation_stack) > 1
        list() = join(map(p->p.name, precompilation_stack), " > ")
        @debug "Nested precompilation: $(list())" _group=:nested_precomp
    end
end

# The `environment_id` Pkg records in the manifest of `project_file`: the project uuid,
# or a generated one. Empty when there is no manifest or it predates the entry.
function project_environment_id(project_file::String)::String
    isempty(project_file) && return ""
    manifest_file = project_file_manifest_path(project_file)
    manifest_file === nothing && return ""
    id = get(parsed_toml(manifest_file), "environment_id", nothing)
    return id isa String ? id : ""
end

function compilecache_dir(pkg::PkgId)
    entrypath, entryfile = cache_file_entry(pkg)
    return joinpath(DEPOT_PATH[1], entrypath)
end

function compilecache_path(pkg::PkgId, prefs_blob::String; flags::CacheFlags=CacheFlags(), project::String=something(Base.active_project(), ""),
                           environment_id::String=project_environment_id(project))::String
    entrypath, entryfile = cache_file_entry(pkg)
    cachepath = joinpath(DEPOT_PATH[1], entrypath)
    isdir(cachepath) || mkpath(cachepath)
    if pkg.uuid === nothing
        abspath(cachepath, entryfile) * ".ji"
    else
        crc = _crc32c(project)
        # environments sharing a depot can sit at the same project path (containers mounting
        # different projects at /work), so the manifest's environment id also keys the name (#63268)
        isempty(environment_id) || (crc = _crc32c(environment_id, crc))
        crc = _crc32c(unsafe_string(JLOptions().image_file), crc)
        crc = _crc32c(unsafe_string(JLOptions().julia_bin), crc)
        crc = _crc32c(_cacheflag_to_uint16(flags), crc)
        crc = _crc32c(UInt8(flags.coverage), crc)
        crc = _crc32c(flags.llvm_args, crc)

        cpu_target = get(ENV, "JULIA_CPU_TARGET", nothing)
        if cpu_target === nothing
            cpu_target = unsafe_string(JLOptions().cpu_target)
        end
        crc = _crc32c(cpu_target, crc)
        crc = _crc32c(prefs_blob, crc)
        project_precompile_slug = slug(crc, 5)
        abspath(cachepath, string(entryfile, "_", project_precompile_slug, ".ji"))
    end
end

"""
    Base.compilecache(module::PkgId)

Create a precompiled cache file for a module and all of its dependencies.
This can be used to reduce package load times. Cache files are stored in
`DEPOT_PATH[1]/compiled`. See [Module initialization and precompilation](@ref)
for important notes.
"""
function compilecache(pkg::PkgId, internal_stderr::Redirectable = stderr, internal_stdout::Redirectable = stdout; flags::Cmd=``, cacheflags::CacheFlags=CacheFlags(), loadable_exts::Union{Vector{PkgId},Nothing}=nothing, signal_channel::Union{Channel{Int32},Nothing}=nothing, report_timing::Bool=false)
    @nospecialize internal_stderr internal_stdout
    spec = locate_package_load_spec(pkg)
    spec === nothing && throw(ArgumentError("$(repr(MIME"text/plain"(), pkg)) not found during precompilation"))
    return compilecache(pkg, spec, internal_stderr, internal_stdout; flags, cacheflags, loadable_exts, signal_channel, report_timing)
end

const MAX_NUM_PRECOMPILE_FILES = Ref(10)

function compilecache(pkg::PkgId, spec::PkgLoadSpec, internal_stderr::Redirectable = stderr, internal_stdout::Redirectable = stdout,
                      keep_loaded_modules::Bool = true; flags::Cmd=``, cacheflags::CacheFlags=CacheFlags(),
                      loadable_exts::Union{Vector{PkgId},Nothing}=nothing, signal_channel::Union{Channel{Int32},Nothing}=nothing,
                      pid_channel::Union{Channel{Int32},Nothing}=nothing, report_timing::Bool=false,
                      preresolved::Vector{PreresolvedPkg} = preresolved_entries(),
                      # set if other jobs need the older cache files in the slot, possibly during the compilation
                      keep_old_builds::Threads.Atomic{Bool}=Threads.Atomic{Bool}(false))

    @nospecialize internal_stderr internal_stdout
    # decide where to put the resulting cache file
    cachepath = compilecache_dir(pkg)
    # The name of that file contains a hash of the project. Another one can be activated while the package
    # is compiled, and `prune_cachefiles` would then delete the files of that one.
    project = @lock require_lock begin
        cache = loading_cache()
        something(cache === nothing ? active_project() : cache.active_project, "")
    end

    # the modules that we want the precompile process to preserve
    preresolved = pin_loaded_modules(preresolved, keep_loaded_modules)
    # run the expression and cache the result

    # create a temporary file in `cachepath` directory, write the cache in it,
    # write the checksum, _and then_ atomically move the file to `cachefile`.
    mkpath(cachepath)
    cache_objects = cacheflags.use_pkgimages
    tmppath, tmpio = mktemp(cachepath)

    if cache_objects
        tmppath_o, tmpio_o = mktemp(cachepath)
        tmppath_so, tmpio_so = mktemp(cachepath)
    else
        tmppath_o = nothing
    end
    local p::Base.Process
    try
        close(tmpio)
        if cache_objects
            close(tmpio_o)
            close(tmpio_so)
        end
        p = create_expr_cache(pkg, spec, tmppath, tmppath_o, flags, cacheflags, internal_stderr, internal_stdout, loadable_exts; report_timing, preresolved)

        # Report the PID of the compilation subprocess
        if pid_channel !== nothing
            try; put!(pid_channel, Int32(getpid(p))); catch; end
        end

        # Forward signals from the channel to the subprocess
        if signal_channel !== nothing
            cancelled = @lock Precompilation.BG begin
                push!(Precompilation.worker_processes, p)
                Precompilation.BG.cancel_requested
            end
            # the atexit hook may have run before the worker was in the list
            cancelled && kill(p, SIGKILL)
            let p = p
                # not cancellable, as it ends when the channel is closed below
                ScopedValues.@with CANCEL_TOKEN => nothing Base.errormonitor(Threads.@spawn :samepool begin
                    for sig in signal_channel
                        process_running(p) || break
                        try
                            kill(p, sig)
                        catch e
                            e isa IOError && break
                            rethrow()
                        end
                    end
                end)
            end
        end

        local result
        try
            result = success(p)
        catch
            # Nobody needs the result any more, but the worker would go on compiling. Wait until it is
            # gone, as it could still write to the files that are deleted below.
            kill(p, SIGKILL)
            wait(p, false; cancel=nothing)
            rethrow()
        finally
            if signal_channel !== nothing
                @lock Precompilation.BG filter!(!=(p), Precompilation.worker_processes)
                close(signal_channel)
            end
        end

        if result
            # Read preferences blob back from .ji file (we can't precompute because we don't
            # actually know what the list of compile-time preferences are without compiling)
            header_flags = Ref{UInt32}()
            modules, _, required_modules, _, prefs_blob = parse_cache_header(tmppath, header_flags)
            slot_cachefile = compilecache_path(pkg, prefs_blob; flags=cacheflags, project)

            # an image with no native code is not split, and gets no object to link
            has_native = header_flags[] & JI_FLAG_SPLIT != 0
            if has_native
                # Run linker over tmppath_o
                # (not cancellable, as the linker would go on and write to the deleted file)
                Compiler.@zone "PRECOMPILE_LINK" ScopedValues.@with CANCEL_TOKEN => nothing Linking.link_image(tmppath_o, tmppath_so)
            end

            # append checksum for so to the end of the .ji file:
            crc_so = if has_native
                open(_crc32c, tmppath_so, "r")
            else
                UInt32(0)
            end

            # append extra crc to the end of the .ji file:
            open(tmppath, "r+") do f
                if isvalid_cache_header(f) === nothing
                    error("Incompatible header for $(repr(MIME"text/plain"(), pkg)) in new cache file $(repr(tmppath)).")
                end
                seekend(f)
                write(f, crc_so)
                seekstart(f)
                write(f, _crc32c(f))
            end

            # inherit permission from the source file, but keep it readable and writable
            # (`filemode` is 0 if the source has disappeared in the meantime)
            chmod(tmppath, filemode(spec.path) & 0o777 | 0o600)

            cachefile = slot_cachefile
            session_only = false
            if pkg.uuid !== nothing
                # never replace an older build, as another session or job may use it; the prune below,
                # or a later one, removes it
                cachefile = cachefile_with_build_id(slot_cachefile, last(first(modules)) % UInt64)
                session_only = built_against_other_sources(required_modules)
                session_only && keep_session_build_lock(pkg, slot_cachefile, cachefile, lock_cachefile_shared(tmppath);
                                                        keep_old=keep_old_builds[])
            end
            ocachefile = has_native ? ocachefile_from_cachefile(cachefile) : nothing

            if has_native
                ocachefile_new = rename_unique_ocachefile(tmppath_so, ocachefile)
                if ocachefile_new != ocachefile
                    cachefile = cachefile_from_ocachefile(ocachefile_new)
                    ocachefile = ocachefile_new
                end
                @static if Sys.isapple()
                    run(`$(Linking.dsymutil()) $ocachefile`, Base.DevNull(), Base.DevNull(), Base.DevNull())
                    # Only dsymutil itself reads these back (to relink mergeable libraries)
                    rm(joinpath(ocachefile * ".dSYM", "Contents", "Resources", "Relocations"); force=true, recursive=true)
                end
            end
            if !has_native
                # A loaded image keeps its .ji mapped, which Windows will not replace,
                # so fall back to a new name as for a loaded native image.
                cachefile = rename_unique_ocachefile(tmppath, cachefile)
            else
                move_cachefile(tmppath, cachefile)
            end
            pkg.uuid === nothing || prune_cachefiles(pkg, slot_cachefile, cachefile; keep_slot = session_only || keep_old_builds[])
            return cachefile, ocachefile
        end
    finally
        if signal_channel !== nothing
            close(signal_channel)
        end
        # Windows can refuse to remove a file that another program, such as a virus scanner, has open.
        # This must not change the result of the build. `mktemp` has registered these files, so what
        # is left of them is removed at exit.
        for path in (cache_objects ? (tmppath, tmppath_o::String, tmppath_so) : (tmppath,))
            try
                rm(path; force=true)
            catch e
                e isa IOError || rethrow()
                @debug "Could not remove a temporary cache file" path exception=e
            end
        end
    end
    if p.exitcode == 125
        return PrecompilableError()
    else
        error("Failed to precompile $(repr(MIME"text/plain"(), pkg)) to $(repr(tmppath)) ($(Base.process_status(p))).")
    end
end

# Move a new cache file to its final name. Unlike `mv`, this does not fail if it had to copy the file
# and cannot remove `tmppath`, as on Windows while another program, such as a virus scanner, has it
# open: the copy is complete, and the caller removes `tmppath`.
function move_cachefile(tmppath::String, cachefile::String)
    try
        rename(tmppath, cachefile) # atomic on POSIX, but not on Windows
    catch e
        e isa IOError || rethrow()
        e.code == UV_ENOENT && rethrow()
        cp(tmppath, cachefile; force=true)
    end
    return cachefile
end

function rename_unique_ocachefile(tmppath_so::String, ocachefile_orig::String, ocachefile::String = ocachefile_orig, num = 0)
    try
        move_cachefile(tmppath_so, ocachefile)
    catch e
        e isa IOError || rethrow()
        # If `rm` was called on a dir containing a loaded DLL, we moved it to temp for cleanup
        # on restart. However the old path cannot be used (UV_EACCES) while the DLL is loaded
        if !isfile(ocachefile) && e.code != Base.UV_EACCES
            rethrow()
        end
        # Windows prevents renaming a file that is in use so if there is a Julia session started
        # with a package image loaded, we cannot rename that file.
        # The code below appends a `_i` to the name of the cache file where `i` is the smallest number such that
        # that cache file does not exist.
        ocachename, ocacheext = splitext(ocachefile_orig)
        ocachefile_unique = ocachename * "_$num" * ocacheext
        ocachefile = rename_unique_ocachefile(tmppath_so, ocachefile_orig, ocachefile_unique, num + 1)
    end
    return ocachefile
end

function object_build_id(obj)
    mod = ccall(:jl_object_top_module, Any, (Any,), obj)
    if mod === nothing
        return nothing
    end
    return module_build_id(mod::Module)
end

const JI_FLAG_INCREMENTAL::UInt32 = 1 << 0
const JI_FLAG_SPLIT::UInt32 = 1 << 1

struct JIImageSection
    offset::UInt64
    size::UInt64
end

# NOTE: This struct must be kept in sync with jl_ji_header_t in src/staticdata_utils.c
struct JIHeader
    magic::NTuple{8, UInt8}
    format_version::UInt16
    bom::UInt16
    pointer_size::UInt8
    reserved::UInt8
    header_size::UInt16
    flags::UInt32
    checksum::UInt32
    compat::NTuple{128, UInt8}
    preferred_base::UInt64
    payload_start::UInt64
    payload_size::UInt64
    heap_size::UInt64
    pointer_free_offset::UInt64
    gvar_objects::UInt64
    world::UInt64
    typeinf_world::UInt64
    gensym_counter::UInt64
    imports::JIImageSection
    auxdata::JIImageSection
    strtab::JIImageSection
    binds::JIImageSection
    slides::JIImageSection
    specials::JIImageSection
    gvars::JIImageSection
    fixup_types::JIImageSection
    fixup_objs::JIImageSection
    fptrs::JIImageSection
end

function read_cache_header(f::IOStream)
    h = Ref{JIHeader}()
    ok = ccall(:jl_read_verify_incremental_header, Cint, (Ptr{Cvoid}, Ref{JIHeader}), f.ios, h)
    return ok != 0 ? h[] : nothing
end

function isvalid_cache_header(f::IOStream, flags::Ref{UInt32}=Ref{UInt32}())
    h = read_cache_header(f)
    h === nothing && return nothing
    flags[] = h.flags
    return h.checksum
end
isvalid_file_crc(f::IOStream) = (_crc32c(seekstart(f), filesize(f) - 4) == read(f, UInt32))

function isvalid_pkgimage_crc(f::IOStream, ocachefile::String)
    seekstart(f) # TODO necessary
    seek(f, filesize(f) - 8)
    expected_crc_so = read(f, UInt32)
    crc_so = open(_crc32c, ocachefile, "r")
    expected_crc_so == crc_so
end

# Cache files whose checksums passed in this process; a replaced file gets a new key.
# Only the precompile driver's freshness scan uses it; loading checks only .ji-only caches.
const checksums_valid = Set{NTuple{2, NTuple{5, UInt64}}}() # protected by require_lock

# All bits of each number, since a `Float64` can't tell large inode numbers apart
file_identity(st::StatStruct) = (UInt64(st.device), UInt64(st.inode), UInt64(st.size),
                                 reinterpret(UInt64, st.mtime), reinterpret(UInt64, st.ctime))

function checksum_key(io::IOStream, ocachefile::Union{Nothing, String})
    oid = ocachefile === nothing ? ntuple(_ -> UInt64(0), 5) : file_identity(stat(ocachefile))
    return (file_identity(stat(io)), oid)
end

# With `split_checksums = false` a package image with a .so is not checksummed: the loader
# matches the .ji to its .so through the heap checksum embedded in the .so.
function checksums_invalid(io::IOStream, cachefile::String, ocachefile::Union{Nothing, String}, reasons; split_checksums::Bool=true)
    split_checksums || ocachefile === nothing || return false
    if !isvalid_file_crc(io)
        @debug "Rejecting cache file $cachefile because it has an invalid checksum"
        record_reason(reasons, :checksum_invalid)
        return true
    end
    if ocachefile !== nothing && !isvalid_pkgimage_crc(io, ocachefile)
        @debug "Rejecting cache file $cachefile because $ocachefile has an invalid checksum"
        record_reason(reasons, :ocache_checksum_invalid)
        return true
    end
    return false
end

# With `unverified`, a file already in the record passes without being read and is added to `unverified`.
function checksums_invalid(cachefile::String, ocachefile::Union{Nothing, String}, id_build::UInt128, reasons;
                           unverified::Union{Nothing, Set{String}}=nothing, split_checksums::Bool=true)
    io = try
        open(cachefile, "r")
    catch ex
        ex isa IOError || ex isa SystemError || rethrow()
        @debug "Rejecting cache file $cachefile because it could not be opened" isfile(cachefile)
        return true
    end
    try
        # The file may have been replaced since its header was checked.
        checksum = isvalid_cache_header(io)
        if checksum === nothing || UInt128(checksum) != id_build >> 64
            @debug "Rejecting cache file $cachefile because it changed while being checked"
            return true
        end
        unverified === nothing && return checksums_invalid(io, cachefile, ocachefile, reasons; split_checksums)
        assert_havelock(require_lock)
        key = checksum_key(io, ocachefile)
        if key in checksums_valid
            push!(unverified, cachefile)
            return false
        end
        invalid = checksums_invalid(io, cachefile, ocachefile, reasons)
        # a saved image must not carry file identities from this machine
        invalid || generating_output() || push!(checksums_valid, key)
        return invalid
    finally
        close(io)
    end
end

# Checksum a file the driver accepted from the record, before it is trusted without checks.
function checksums_valid_now(cachefile::String)
    try
        open(cachefile, "r") do io
            h = read_cache_header(io)
            h === nothing && return false
            opath = ocachefile_from_cachefile(cachefile)
            # a sibling .so of a .ji that is not split is left over from another build
            ocachefile = h.flags & JI_FLAG_SPLIT != 0 && isfile(opath) ? opath : nothing
            key = checksum_key(io, ocachefile)
            invalid = checksums_invalid(io, cachefile, ocachefile, nothing)
            invalid && @lock require_lock delete!(checksums_valid, key)
            return !invalid
        end
    catch ex
        ex isa IOError || ex isa SystemError || rethrow()
        return false
    end
end

mutable struct CacheHeaderIncludes
    const id::PkgId
    filename::String
    const fsize::UInt64
    const hash::UInt32
    const mtime::Float64
    const modpath::Vector{String}   # seemingly not needed in Base, but used by Revise
    # Depot lookup stat, consumed by any_includes_stale.
    stat::Union{Nothing, StatStruct}
end

function CacheHeaderIncludes(dep_tuple::Tuple{Module, String, UInt64, UInt32, Float64})
    return CacheHeaderIncludes(PkgId(dep_tuple[1]), dep_tuple[2:end]..., String[], nothing)
end

function replace_depot_path(path::AbstractString, depots::Vector{String}=normalize_depots_for_relocation())
    for depot in depots
        if startswith(path, string(depot, Filesystem.pathsep())) || path == depot
            path = replace(path, depot => "@depot"; count=1)
            break
        end
    end
    return path
end

function normalize_depots_for_relocation()
    depots = String[]
    sizehint!(depots, length(DEPOT_PATH))
    for d in DEPOT_PATH
        isdir(d) || continue
        if isdirpath(d)
            d = dirname(d)
        end
        push!(depots, abspath(d))
    end
    return depots
end

function restore_depot_path(path::AbstractString, depot::AbstractString)
    replace(path, r"^@depot" => depot; count=1)
end

resolve_depot(inc::AbstractString, hint::Union{String, Nothing}=nothing) = resolve_depot_stat(inc, hint)[1]

# Return the depot and file stat for reuse by the caller.
function resolve_depot_stat(inc::AbstractString, hint::Union{String, Nothing}=nothing)
    startswith(inc, string("@depot", Filesystem.pathsep())) || return :not_relocatable, nothing
    # include_dependency() files usually live in the same depot as the source
    # files of their cache, so try that depot first.
    if hint !== nothing
        st = stat(restore_depot_path(inc, hint))
        ispath(st) && return hint, st
    end
    for depot in DEPOT_PATH
        st = stat(restore_depot_path(inc, depot))
        ispath(st) && return depot, st
    end
    return :no_depot_found, nothing
end

function read_module_list(f::IO, has_buildid_hi::Bool)
    modules = Vector{Pair{PkgId, UInt128}}()
    while true
        n = read(f, Int32)
        n == 0 && break
        sym = String(read(f, n)) # module name
        uuid = UUID((read(f, UInt64), read(f, UInt64))) # pkg UUID
        build_id_hi = UInt128(has_buildid_hi ? read(f, UInt64) : UInt64(0)) << 64
        build_id = (build_id_hi | read(f, UInt64)) # build id (checksum + time - not a UUID)
        push!(modules, PkgId(uuid, sym) => build_id)
    end
    return modules
end

function _parse_cache_header(f::IO, cachefile::AbstractString)
    flags = read_cache_flags(f)
    syntax_version = read(f, UInt8)
    modules = read_module_list(f, false)
    totbytes = Int64(read(f, UInt64)) - 8 # total bytes for file dependencies + preferences
    # read the list of requirements
    # and split the list into include and requires statements
    includes = CacheHeaderIncludes[]
    requires = Pair{PkgId, PkgId}[]
    while true
        n2 = read(f, Int32)
        totbytes -= 4
        if n2 == 0
            break
        end
        depname = String(read(f, n2))
        totbytes -= n2
        fsize = read(f, UInt64)
        totbytes -= 8
        hash = read(f, UInt32)
        totbytes -= 4
        mtime = read(f, Float64)
        totbytes -= 8
        n1 = read(f, Int32)
        totbytes -= 4
        # map ids to keys
        modkey = (n1 == 0) ? PkgId("") : modules[n1].first
        modpath = String[]
        if n1 != 0
            # determine the complete module path
            while true
                n1 = read(f, Int32)
                totbytes -= 4
                if n1 == 0
                    break
                end
                push!(modpath, String(read(f, n1)))
                totbytes -= n1
            end
        end
        if depname[1] == '\0'
            push!(requires, modkey => binunpack(depname))
        else
            push!(includes, CacheHeaderIncludes(modkey, depname, fsize, hash, mtime, modpath, nothing))
        end
    end
    n2 = read(f, Int32)
    totbytes -= 4
    prefs_blob = String(read(f, n2))
    totbytes -= n2
    @assert totbytes == 0 "header of cache file appears to be corrupt (totbytes == $(totbytes))"
    # read the list of modules that are required to be present during loading
    required_modules = read_module_list(f, true)
    l = read(f, UInt32)
    clone_targets = read(f, l)
    # the source text follows the payload
    pos = position(f)
    h = read!(seekstart(f), Ref{JIHeader}())[]
    srctextpos = Int64(h.payload_start + h.payload_size)
    seek(f, pos)

    srcfiles = srctext_files(f, srctextpos, includes)

    return modules, (includes, srcfiles, requires), required_modules, srctextpos, prefs_blob, clone_targets, flags, syntax_version
end

# `entry_path` is the package's entry file, if the caller has located it.
function parse_cache_header(f::IO, cachefile::AbstractString; entry_path::Union{Nothing,String}=nothing)
    modules, (includes, srcfiles, requires), required_modules,
        srctextpos, prefs_blob, clone_targets, flags, syntax_version = _parse_cache_header(f, cachefile)

    includes_srcfiles = CacheHeaderIncludes[]
    includes_depfiles = CacheHeaderIncludes[]
    for inc in includes
        if inc.filename ∈ srcfiles
            push!(includes_srcfiles, inc)
        else
            push!(includes_depfiles, inc)
        end
    end


    # The @depot resolution logic for include() files:
    # 1. If the cache is not relocatable because of an absolute path,
    #    we ignore that path for the depot search.
    #    Recompilation will be triggered by stale_cachefile() if that absolute path does not exist.
    # 2. We require that a single depot contains all relocatable paths, and pick the first such
    #    depot in DEPOT_PATH order. This choice does not depend on the iteration order of
    #    `srcfiles`: with a depot missing some of the files ("depot_incomplete") and a depot
    #    containing all of them ("depot_complete") on DEPOT_PATH, depot_complete is picked
    #    regardless of their relative order. Probing a depot stops at its first missing file,
    #    so files of a cache belonging to a later depot (e.g. bundled stdlib caches) do not
    #    pay one miss per file on each depot preceding theirs.
    # 3. Several depots may contain all of them, e.g. if a package is developed in two depots.
    #    If the caller has located the entry file, the depot of that file goes first, since
    #    stale_cachefile() rejects a cache that resolves to another copy.
    # 4. If no depot contains all relocatable paths, we scan the files individually, only to
    #    provide logs distinguishing files missing from every depot from files spread over
    #    several. The paths keep their @depot tag and stale_cachefile() will trigger
    #    recompilation.
    any_not_relocatable = false
    any_no_depot_found = false
    multiple_depots_found = false
    depot_tag = string("@depot", Filesystem.pathsep())
    relocatable_srcfiles = String[]
    for src in srcfiles
        if startswith(src, depot_tag)
            push!(relocatable_srcfiles, src)
        else
            any_not_relocatable = true
        end
    end
    srcdepot = nothing
    srcstats = Dict{String, StatStruct}() # keyed by @depot path
    if !isempty(relocatable_srcfiles)
        depots = DEPOT_PATH
        if entry_path !== nothing
            src = includes[1].filename
            # the paths are usually spelled the same, and `abspath` is slow
            i = findfirst(depot -> restore_depot_path(src, depot) == entry_path, depots)
            if i === nothing
                entry_abspath = abspath(entry_path)
                i = findfirst(depot -> abspath(restore_depot_path(src, depot)) == entry_abspath, depots)
            end
            i === nothing || i == 1 || (depots = pushfirst!(copy(depots), depots[i]))
        end
        for depot in depots
            empty!(srcstats)
            found = all(relocatable_srcfiles) do src
                st = stat(restore_depot_path(src, depot))
                ispath(st) || return false
                srcstats[src] = st
                return true
            end
            if found
                srcdepot = depot
                break
            end
        end
        if srcdepot === nothing
            founddepot = nothing
            for src in relocatable_srcfiles
                depot = resolve_depot(src)
                if depot === :no_depot_found
                    any_no_depot_found = true
                elseif founddepot === nothing
                    founddepot = depot
                elseif depot != founddepot
                    multiple_depots_found = true
                end
            end
        end
    end
    if any_no_depot_found
        @debug("Unable to resolve @depot tag for at least one include() file from cache file $cachefile", srcfiles, _group=:relocatable)
    end
    if any_not_relocatable
        @debug("At least one include() file from $cachefile is not relocatable", srcfiles, _group=:relocatable)
    end
    if multiple_depots_found
        @debug("Some include() files from $cachefile are distributed over multiple depots", srcfiles, _group=:relocatable)
    elseif !isnothing(srcdepot)
        for inc in includes_srcfiles
            inc.stat = get(srcstats, inc.filename, nothing)
            inc.filename = restore_depot_path(inc.filename, srcdepot)
        end
    end

    # unlike include() files, we allow each relocatable include_dependency() file to resolve
    # to a separate depot, #52161
    for inc in includes_depfiles
        depot, st = resolve_depot_stat(inc.filename, srcdepot)
        if depot === :no_depot_found
            @debug("Unable to resolve @depot tag for include_dependency() file $(inc.filename) from cache file $cachefile", _group=:relocatable)
        elseif depot === :not_relocatable
            @debug("include_dependency() file $(inc.filename) from $cachefile is not relocatable", _group=:relocatable)
        else
            inc.filename = restore_depot_path(inc.filename, depot)
            inc.stat = st
        end
    end

    return modules, (includes, includes_srcfiles, requires), required_modules, srctextpos, prefs_blob, clone_targets, flags, syntax_version
end

function parse_cache_header(cachefile::String, flags::Ref{UInt32}=Ref{UInt32}(); entry_path::Union{Nothing,String}=nothing)
    io = open(cachefile, "r")
    try
        isvalid_cache_header(io, flags) === nothing && throw(ArgumentError("Incompatible header in cache file $cachefile."))
        ret = parse_cache_header(io, cachefile; entry_path)
        return ret
    finally
        close(io)
    end
end

preferences_blob(f::IO, cachefile::AbstractString) = parse_cache_header(f, cachefile)[5]
function preferences_blob(cachefile::String)
    io = open(cachefile, "r")
    try
        if isvalid_cache_header(io) === nothing
            throw(ArgumentError("Incompatible header in cache file $cachefile."))
        end
        return preferences_blob(io, cachefile)
    finally
        close(io)
    end
end

function cache_dependencies(f::IO, cachefile::AbstractString)
    _, (includes, _, _), modules, _... = parse_cache_header(f, cachefile)
    return modules, map(chi -> chi.filename, includes)  # return just filename
end

function cache_dependencies(cachefile::String)
    io = open(cachefile, "r")
    try
        isvalid_cache_header(io) === nothing && throw(ArgumentError("Incompatible header in cache file $cachefile."))
        return cache_dependencies(io, cachefile)
    finally
        close(io)
    end
end

function read_dependency_src(io::IO, cachefile::AbstractString, filename::AbstractString)
    _, (includes, _, _), _, srctextpos, _, _, _ = parse_cache_header(io, cachefile)
    seek(io, srctextpos)
    return _read_dependency_src(io, filename, includes)
end

function _read_dependency_src(io::IO, filename::AbstractString, includes::Vector{CacheHeaderIncludes}=CacheHeaderIncludes[])
    while !eof(io)
        filenamelen = read(io, Int32)
        filenamelen == 0 && break
        depotfn = String(read(io, filenamelen))
        len = read(io, UInt64)
        fn = if !startswith(depotfn, string("@depot", Filesystem.pathsep()))
            depotfn
        else
            basefn = restore_depot_path(depotfn, "")
            idx = findfirst(includes) do inc
                endswith(inc.filename, basefn)
            end
            isnothing(idx) ? depotfn : includes[idx].filename
        end
        if fn == filename
            return String(read(io, len))
        end
        seek(io, position(io) + len)
    end
    error(filename, " is not stored in the source-text cache")
end

function read_dependency_src(cachefile::String, filename::AbstractString)
    io = open(cachefile, "r")
    try
        isvalid_cache_header(io) === nothing && throw(ArgumentError("Incompatible header in cache file $cachefile."))
        return read_dependency_src(io, cachefile, filename)
    finally
        close(io)
    end
end

function srctext_files(f::IO, srctextpos::Int64, includes::Vector{CacheHeaderIncludes})
    files = Set{String}()
    seek(f, srctextpos)
    while !eof(f)
        filenamelen = read(f, Int32)
        filenamelen == 0 && break
        filename = String(read(f, filenamelen))
        len = read(f, UInt64)
        push!(files, filename)
        seek(f, position(f) + len)
    end
    return files
end

# Test to see if this UUID is mentioned in this `Project.toml`; either as
# the top-level UUID (e.g. that of the project itself), as a dependency,
# or as an extra/weakdep for Preferences.
function get_uuid_name(project::Dict{String, Any}, uuid::UUID)
    uuid_p = get(project, "uuid", nothing)::Union{Nothing, String}
    name = get(project, "name", nothing)::Union{Nothing, String}
    if name !== nothing && uuid_p !== nothing && UUID(uuid_p) == uuid
        return name
    end
    deps = get(project, "deps", nothing)::Union{Nothing, Dict{String, Any}}
    if deps !== nothing
        for (k, v) in deps
            if uuid == UUID(v::String)
                return k
            end
        end
    end
    for subkey in ("deps", "extras", "weakdeps")
        subsection = get(project, subkey, nothing)::Union{Nothing, Dict{String, Any}}
        if subsection !== nothing
            for (k, v) in subsection
                if uuid == UUID(v::String)
                    return k
                end
            end
        end
    end
    return nothing
end

function get_uuid_name(project_toml::String, uuid::UUID)
    project = parsed_toml(project_toml)
    return get_uuid_name(project, uuid)
end

# If we've asked for a specific UUID, this function will extract the prefs
# for that particular UUID.  Otherwise, it returns all preferences.
function filter_preferences(prefs::Dict{String, Any}, pkg_name)
    if pkg_name === nothing
        return prefs
    else
        return get(Dict{String, Any}, prefs, pkg_name)::Dict{String, Any}
    end
end

function collect_preferences(project_toml::String, uuid::Union{UUID,Nothing})
    # We'll return a list of dicts to be merged
    dicts = Dict{String, Any}[]

    project = parsed_toml(project_toml)
    pkg_name = nothing
    if uuid !== nothing
        # If we've been given a UUID, map that to the name of the package as
        # recorded in the preferences section.  If we can't find that mapping,
        # exit out, as it means there's no way preferences can be set for that
        # UUID, as we only allow actual dependencies to have preferences set.
        pkg_name = get_uuid_name(project, uuid)
        if pkg_name === nothing
            return dicts
        end
    end

    # Look first inside of `Project.toml` to see we have preferences embedded within there
    proj_preferences = get(Dict{String, Any}, project, "preferences")::Dict{String, Any}
    push!(dicts, filter_preferences(proj_preferences, pkg_name))

    # Next, look for `(Julia)LocalPreferences.toml` files next to this `Project.toml`
    project_dir = dirname(project_toml)
    for name in preferences_names
        toml_path = joinpath(project_dir, name)
        if isfile(toml_path)
            prefs = parsed_toml(toml_path)
            push!(dicts, filter_preferences(prefs, pkg_name))

            # If we find `JuliaLocalPreferences.toml`, don't look for `LocalPreferences.toml`
            break
        end
    end

    return dicts
end

"""
    recursive_prefs_merge(base::Dict{String, Any}, overrides::Vector{Dict{String, Any}})

Helper function to merge preference dicts recursively, honoring overrides in nested
dictionaries properly.
"""
function recursive_prefs_merge(base::Dict{String, Any}, overrides::Vector{Dict{String, Any}})
    merged = copy(base)

    for override in overrides
        # Clear entries are keys that should be deleted from any previous setting.
        override_clear = get(override, "__clear__", nothing)
        if override_clear isa Vector{String}
            for k in override_clear
                delete!(merged, k)
            end
        end

        for (k, override_k) in override
            # Note that if `base` has a mapping that is _not_ a `Dict`, and `override`
            merged_k = get(merged, k, nothing)
            if merged_k isa Dict{String, Any} && override_k isa Dict{String, Any}
                merged[k] = recursive_prefs_merge(merged_k, Dict{String,Any}[override_k])
            else
                merged[k] = override_k
            end
        end
    end
    return merged
end

function get_projects_workspace_to_root(project_file)
    projects = String[project_file]
    while true
        project_file = base_project(project_file)
        if project_file === nothing
            return projects
        end
        push!(projects, project_file)
    end
end

function get_preferences(uuid::Union{UUID,Nothing} = nothing)
    merged_prefs = Dict{String,Any}()
    loadpath = load_path()
    projects_to_merge_prefs = String[]
    append!(projects_to_merge_prefs, Iterators.drop(loadpath, 1))
    if length(loadpath) >= 1
        prepend!(projects_to_merge_prefs, get_projects_workspace_to_root(first(loadpath)))
    end

    for env in reverse(projects_to_merge_prefs)
        project_toml = env_project_file(env)
        if !isa(project_toml, String)
            continue
        end

        # Collect all dictionaries from the current point in the load path, then merge them in
        dicts = collect_preferences(project_toml, uuid)
        merged_prefs = recursive_prefs_merge(merged_prefs, dicts)
    end
    return merged_prefs
end

# This is how we keep track of who is using what preferences at compile-time
const COMPILETIME_PREFERENCES = Dict{UUID,Set{String}}()

# This is used by `Preferences.load_preference` to record any (pre)compile-time preference
# queries, which the resulting pkgimage will be keyed on to detect preference changes.
function record_compiletime_preference(uuid::UUID, key::String)
    pref = get!(Set{String}, COMPILETIME_PREFERENCES, uuid)
    push!(pref, key)
    return nothing
end

# Return a serialized "blob" of all observed (at compile-time) preferences.
# This is called at pkgimage write time (.ji generation).
function get_preferences_blob()
    isempty(COMPILETIME_PREFERENCES) && return ""
    observed = Dict{String, Any}()
    unset = Dict{String, Any}()
    for (uuid, pref_keys) in COMPILETIME_PREFERENCES
        uuid_prefs = get_preferences(uuid)
        uuid_str = string(uuid)
        for key in pref_keys
            if haskey(uuid_prefs, key)
                uuid_observed = get!(Dict{String, Any}, observed, uuid_str)
                uuid_observed[key] = uuid_prefs[key]
            else
                # preferences that were not set are tracked in a
                # separate table to prevent name / value collisions
                uuid_unset = get!(Set{Any}, unset, uuid_str)
                push!(uuid_unset, key)
            end
        end
    end
    for (uuid, uuid_unset) in pairs(unset)
        unset[uuid] = sort!(collect(uuid_unset))
    end
    if !isempty(unset)
        observed["unset"] = unset
    end
    buf = IOBuffer()
    TOML.Printer.print(buf, observed; sorted=true)
    return String(take!(buf))
end

function check_clone_targets(clone_targets)
    rejection_reason = ccall(:jl_check_pkgimage_clones, Any, (Ptr{Cchar},), clone_targets)
    if rejection_reason !== nothing
        return rejection_reason
    end
end

# Set by FileWatching.__init__()
global mkpidlock_hook::Any
global trymkpidlock_hook::Any
global parse_pidfile_hook::Any

# The preferences blob is only known after precompilation so just assume no preferences.
# Also ignore the active project, which means that if all other conditions are equal,
# the same package cannot be precompiled from different projects and/or different preferences at the same time.
compilecache_pidfile_path(pkg::PkgId; flags::CacheFlags=CacheFlags()) = compilecache_path(pkg, ""; project="", environment_id="", flags) * ".pidfile"

const compilecache_pidlock_stale_age = 10

# Allows processes to wait if another process is precompiling a given source already.
# The lock file mtime will be updated when held at most every `stale_age/2` seconds, with expected
# variance of 10 seconds or more being infrequent but not unusual.
# After `stale_age` seconds beyond the mtime of the lock file, the lock file is deleted and
# precompilation will proceed if the locking process no longer exists or after `stale_age * 5`
# seconds if the process does still exist.
# If the lock is held by another host, it will conservatively wait `stale_age * 5`
# seconds since processes cannot be checked remotely
function maybe_cachefile_lock(f, pkg::PkgId, srcpath::String; stale_age=compilecache_pidlock_stale_age)
    if @isdefined(mkpidlock_hook) && @isdefined(trymkpidlock_hook) && @isdefined(parse_pidfile_hook)
        pidfile = compilecache_pidfile_path(pkg)
        cachefile = @invokelatest trymkpidlock_hook(f, pidfile; stale_age)
        if cachefile === false
            pid, hostname, age = @invokelatest parse_pidfile_hook(pidfile)
            verbosity = isinteractive() ? CoreLogging.Info : CoreLogging.Debug
            if isempty(hostname) || hostname == gethostname()
                @logmsg verbosity "Waiting for another process (pid: $pid) to finish precompiling $(repr(MIME"text/plain"(), pkg)). Pidfile: $pidfile"
            else
                @logmsg verbosity "Waiting for another machine (hostname: $hostname, pid: $pid) to finish precompiling $(repr(MIME"text/plain"(), pkg)). Pidfile: $pidfile"
            end
            # `require` holds `require_lock` here, SparseArrays doesn't. Release it, since the other
            # process may in turn wait for a package that this process is precompiling in the
            # background, which needs the lock. That may be for another environment than the one
            # that `LOADING_CACHE` describes, so remove the cache meanwhile.
            havelock = require_lock.locked_by === current_task()
            if havelock
                cache = LOADING_CACHE[]
                LOADING_CACHE[] = nothing
                unlock(require_lock)
            end
            try
                # wait until the lock is available, but don't actually acquire it
                # returning nothing indicates a process waited for another
                return @invokelatest mkpidlock_hook(Returns(nothing), pidfile; stale_age)
            finally
                if havelock
                    lock(require_lock; cancel=nothing)
                    LOADING_CACHE[] = cache
                end
            end
        end
        return cachefile
    else
        # for packages loaded before FileWatching.__init__()
        f()
    end
end

function record_reason(reasons::Dict{Symbol,Int}, reason::Symbol)
    reasons[reason] = get(reasons, reason, 0) + 1
end
record_reason(::Nothing, ::Symbol) = nothing

# Reasons why a candidate cache file may be rejected, mapped to a category and a
# human-readable description for the loading log message.
#   :actionable  — an otherwise-usable cache was rejected, so the details are useful
#   :wrong_julia — the cache was built by a different version or build of Julia, which
#                  is expected when switching versions, so it is collapsed into a single
#                  generic message and only reported if nothing actionable was seen
#   :internal    — the candidate simply wasn't the cache being searched for; not reported
const CACHE_REJECT_REASONS = Dict{Symbol,Pair{Symbol,String}}(
    :unresolved_depot        => :actionable  => "file location uses unresolved depot path",
    :source_missing          => :actionable  => "source file not found",
    :mtime_changed           => :actionable  => "file modification time changed",
    :fsize_changed           => :actionable  => "file size changed",
    :content_changed         => :actionable  => "file content changed",
    :flags_mismatch          => :actionable  => "different compilation options",
    :pkgimages_disabled      => :actionable  => "native code caching disabled",
    :cpu_target              => :actionable  => "different system or CPU target",
    :ocachefile_missing      => :actionable  => "native code cache file not found",
    :dep_loaded_incompatible => :actionable  => "a dependency is already loaded at a different version",
    :dep_missing             => :actionable  => "dependency source file not found",
    :source_path_changed     => :actionable  => "different source file path",
    :dep_identity_changed    => :actionable  => "dependency identifier changed",
    :checksum_invalid        => :actionable  => "cache file checksum is invalid",
    :ocache_checksum_invalid => :actionable  => "native code cache checksum is invalid",
    :preferences_changed     => :actionable  => "package preferences changed",
    :incompatible_header     => :wrong_julia => "incompatible cache header",
    :julia_version           => :wrong_julia => "different Julia version",
    :syntax_version          => :wrong_julia => "different Julia edition",
    :pkgid_mismatch          => :internal    => "different package identifier",
    :buildid_mismatch        => :internal    => "different build identifier",
    :dep_buildid_mismatch    => :internal    => "different dependency build identifier",
)

# `:dep_loaded_incompatible` is recorded with the dependency's name appended, so the
# message can say which package is loaded at a different version than the cache expects.
const DEP_LOADED_INCOMPATIBLE_PREFIX = "dep_loaded_incompatible:"

function reject_reason(key::Symbol)
    reason = get(CACHE_REJECT_REASONS, key, nothing)
    reason === nothing || return reason
    keystr = String(key)
    if startswith(keystr, DEP_LOADED_INCOMPATIBLE_PREFIX)
        name = keystr[length(DEP_LOADED_INCOMPATIBLE_PREFIX)+1:end]
        return :actionable => "$name is already loaded at a different version"
    end
    return :actionable => keystr
end

function list_reasons(reasons::Dict{Symbol,Int}; full::Bool=false)
    isempty(reasons) && return ""
    actionable = String[]
    wrong_julia = false
    verbose = String[]
    for (key, count) in reasons
        category, desc = reject_reason(key)
        push!(verbose, "$count for $desc")
        if category === :actionable
            push!(actionable, desc)
        elseif category === :wrong_julia
            wrong_julia = true
        end
    end
    @debug "Caches not reused: $(join(verbose, ", "))"
    full && return " (cache not reused: $(join(sort!(verbose), ", ")))"
    if !isempty(actionable)
        return " (cache not reused: $(join(sort!(actionable), ", ")))"
    elseif wrong_julia
        return " (no compatible cache for this version of Julia)"
    else
        return ""
    end
end
list_reasons(::Nothing; full::Bool=false) = ""

# How a package is named in loading log messages: the bare name when the load path's
# manifests map it to no other uuid, otherwise name and uuid. An extension is named
# by its parent, as the precompile driver does.
function pkg_log_name(pkg::PkgId)
    triggers = get(EXT_PRIMED, pkg, nothing)
    triggers === nothing || return pkg_log_name(pkg, triggers[1])
    uuid = pkg.uuid
    uuid === nothing && return pkg.name
    @lock require_lock begin
        for env in load_path()
            project_file = env_project_file(env)
            project_file isa String || continue
            manifest_file = project_file_manifest_path(project_file)
            manifest_file === nothing && continue
            for entry in get(Vector{Any}, get_deps(parsed_toml(manifest_file)), pkg.name)
                entry_uuid = get(entry::Dict{String, Any}, "uuid", nothing)::Union{String, Nothing}
                entry_uuid === nothing || UUID(entry_uuid) == uuid || return repr(MIME"text/plain"(), pkg)
            end
        end
    end
    return pkg.name
end
pkg_log_name(ext::PkgId, parent::PkgId) = "$(pkg_log_name(parent)) → $(ext.name)"

function in_package_store(path::String)
    for depot in DEPOT_PATH
        prefix = joinpath(depot, "packages", "")
        startswith(path, prefix) && return true
    end
    return false
end

# Check for stdlibs bundled with this Julia build.
in_stdlib(path::String) = startswith(path, joinpath(Sys.STDLIB, ""))

function any_includes_stale(includes::Vector{CacheHeaderIncludes}, cachefile::String, reasons::Union{Dict{Symbol,Int},Nothing}=nothing)
    for chi in includes
        f, fsize_req, hash_req, ftime_req = chi.filename, chi.fsize, chi.hash, chi.mtime
        if startswith(f, string("@depot", Filesystem.pathsep()))
            @debug("Rejecting stale cache file $cachefile because its depot could not be resolved")
            record_reason(reasons, :unresolved_depot)
            return true
        end
        # Reuse the depot lookup stat once; subsequent checks need a fresh stat.
        fstat = chi.stat
        if fstat === nothing
            fstat = stat(f)
        else
            chi.stat = nothing
        end
        if !ispath(fstat)
            _f = fixup_stdlib_path(f)
            if _f != f && isfile(_f) && startswith(_f, Sys.STDLIB)
                continue
            end
            @debug "Rejecting stale cache file $cachefile because file $f does not exist"
            record_reason(reasons, :source_missing)
            return true
        end
        if ftime_req >= 0.0
            # this is an include_dependency for which we only recorded the mtime
            ftime = mtime(fstat)
            is_stale = ( ftime != ftime_req ) &&
                       ( ftime != floor(ftime_req) ) &&           # Issue #13606, PR #13613: compensate for Docker images rounding mtimes
                       ( ftime != ceil(ftime_req) ) &&            # PR: #47433 Compensate for CirceCI's truncating of timestamps in its caching
                       ( ftime != trunc(ftime_req, digits=6) ) && # Issue #20837, PR #20840: compensate for GlusterFS truncating mtimes to microseconds
                       ( ftime != 1.0 )  &&                       # PR #43090: provide compatibility with Nix mtime.
                       !( 0 < (ftime_req - ftime) < 1e-6 )        # PR #45552: Compensate for Windows tar giving mtimes that may be incorrect by up to one microsecond
            if is_stale
                @debug "Rejecting stale cache file $cachefile because mtime of include_dependency $f has changed (mtime $ftime, before $ftime_req)"
                record_reason(reasons, :mtime_changed)
                return true
            end
        else
            fsize = filesize(fstat)
            # a directory's size depends on the file system, not on its listing
            if !isdir(fstat) && fsize != fsize_req
                @debug "Rejecting stale cache file $cachefile because file size of $f has changed (file size $fsize, before $fsize_req)"
                record_reason(reasons, :fsize_changed)
                return true
            end
            # Trust read-only package and stdlib sources. Cache headers already
            # exclude other Julia builds.
            if !isdir(fstat) && filemode(fstat) & 0o222 == 0 && (in_package_store(f) || in_stdlib(f))
                continue
            end
            hash = isdir(fstat) ? _crc32c(join(readdir(f))) : open(_crc32c, f, "r")
            if hash != hash_req
                @debug "Rejecting stale cache file $cachefile because hash of $f has changed (hash $hash, before $hash_req)"
                record_reason(reasons, :content_changed)
                return true
            end
        end
    end
    return false
end

function cache_edition(ver::Tuple{Int, Int})
    UInt8(clamp(ver[2] - 13, 0, 255))
end

# This custom equality predicate is analogous to `===`, except that it also
# compares mutable containers structurally. This allows us to differentiate
# `1.0` / `1` / `true` in Preferences, despite these being normally `isequal`
toml_egal(@nospecialize(A), @nospecialize(B)) = A === B
toml_egal(A::BigInt, B::BigInt) = A == B # a large integer is parsed to a new object each time

# Restrict these methods to the container types produced by the TOML parser, so that
# methods added by packages cannot invalidate the loading code through them.
function toml_egal(A::Vector, B::Vector)
    length(A) != length(B) && return false
    for i in eachindex(A, B)
        !toml_egal(A[i], B[i]) && return false
    end
    return true
end

function toml_egal(A::Dict{String,Any}, B::Dict{String,Any})
    length(A) != length(B) && return false
    for (k, v) in A
        haskey(B, k) || return false
        !toml_egal(v, B[k]) && return false
    end
    return true
end

function stale_prefs(prefs_blob::String)
    # ensure any preferences observed match their precompile-time values
    prefs_blob == "" && return false # no observed preferences (fast-path)
    prefs_data = TOML.parse(TOML.Parser{nothing}(prefs_blob))

    for (uuid, observed) in prefs_data
        uuid == "unset" && continue
        curr = get_preferences(UUID(uuid))
        for (key, val) in observed::Dict{String,Any}
            # any set preferences should have the same value
            !haskey(curr, key) && return true
            !toml_egal(curr[key], val) && return true
        end
    end
    if haskey(prefs_data, "unset")
        for (uuid, observed) in prefs_data["unset"]::Dict{String,Any}
            curr = get_preferences(UUID(uuid))
            for key in observed::Vector{String}
                # any unset preferences should still be unset
                haskey(curr, key) && return true
            end
        end
    end
    return false
end

# returns true if it "cachefile.ji" is stale relative to "modpath.jl" and build_id for modkey
# otherwise returns the list of dependencies to also check
@constprop :none function stale_cachefile(modpath::String, cachefile::String; kwargs...)
    return stale_cachefile(PkgLoadSpec(modpath, OLDEST_EDITION), cachefile; kwargs...)
end
@constprop :none function stale_cachefile(modspec::PkgLoadSpec, cachefile::String; ignore_loaded::Bool = false, requested_flags::CacheFlags=CacheFlags(), reasons=nothing, verify_checksums::Bool=true)
    return stale_cachefile(PkgId(""), UInt128(0), modspec, cachefile; ignore_loaded, requested_flags, reasons, verify_checksums)
end
@constprop :none function stale_cachefile(modkey::PkgId, build_id::UInt128, modspec::PkgLoadSpec, cachefile::String;
                                          ignore_loaded::Bool=false, requested_flags::CacheFlags=CacheFlags(),
                                          reasons::Union{Dict{Symbol,Int},Nothing}=nothing, stalecheck::Bool=true,
                                          verify_checksums::Bool=true, split_checksums::Bool=true, check_prefs::Bool=true,
                                          env::Union{Nothing,String}=nothing)
    # n.b.: this function does nearly all of the file validation, not just those checks related to stale, so the name is potentially unclear
    io = try
        open(cachefile, "r")
    catch ex
        ex isa IOError || ex isa SystemError || rethrow()
        @debug "Rejecting cache file $cachefile for $modkey because it could not be opened" isfile(cachefile)
        return true
    end
    try
        header = read_cache_header(io)
        if header === nothing
            @debug "Rejecting cache file $cachefile due to it containing an incompatible cache header"
            record_reason(reasons, :incompatible_header)
            return true # incompatible cache file
        end
        checksum = header.checksum
        # Check the flags, which come first, before parsing the rest of the header.
        # A depot often holds caches of the same package for different flags (e.g.
        # the bundled stdlibs, with and without `--check-bounds=yes`), and which one
        # is tried first depends on file modification times, so rejecting the wrong
        # one should be cheap.
        header_start = position(io)
        actual_flags = read_cache_flags(io)
        coverage_mismatch = !match_cache_coverage(requested_flags, actual_flags)
        current_request = coverage_mismatch && is_current_coverage_request(requested_flags)
        if @ccall(jl_match_cache_flags(_cacheflag_to_uint16(requested_flags)::UInt16, _cacheflag_to_uint16(actual_flags)::UInt16)::UInt8) == 0 ||
           !match_cache_llvm_args(requested_flags, actual_flags) ||
           (coverage_mismatch && !can_use_plain_coverage_cache(requested_flags, actual_flags))
            @debug """
            Rejecting cache file $cachefile for $modkey since the flags are mismatched
              requested flags: $(requested_flags) [$(_cacheflag_to_uint16(requested_flags))]
              cache file:      $(actual_flags) [$(_cacheflag_to_uint16(actual_flags))]
            """
            record_reason(reasons, :flags_mismatch)
            return true
        end
        seek(io, header_start)
        # only the source checks below need the include paths resolved against the depots
        modules, (includes, _, requires), required_modules, srctextpos, prefs_blob, clone_targets, _, syntax_version =
            stalecheck || coverage_mismatch ? parse_cache_header(io, cachefile; entry_path=modspec.path) : _parse_cache_header(io, cachefile)
        if isempty(modules)
            return true # ignore empty file
        end
        if coverage_mismatch
            for inc in includes
                # an unresolved `@depot` path cannot be checked
                if startswith(inc.filename, "@depot") || path_is_tracked(inc.filename, requested_flags.coverage_path::String)
                    @debug "Rejecting cache file $cachefile for $modkey since it lacks coverage counters for $(inc.filename)"
                    record_reason(reasons, :flags_mismatch)
                    return true
                end
            end
        end
        if stalecheck && syntax_version != cache_edition(modspec.julia_edition)
            @debug "Rejecting cache file $cachefile for $modkey since it was parsed for a different Julia edition"
            record_reason(reasons, :syntax_version)
            return true
        end
        if header.flags & JI_FLAG_SPLIT != 0 && JLOptions().use_pkgimages == 0
            @debug "Rejecting cache file $cachefile for $modkey since it would require usage of pkgimage"
            record_reason(reasons, :pkgimages_disabled)
            return true
        end
        # a cache written with `--pkgimages=yes` records its CPU target even if it has no
        # code, since its heap may depend on it
        if !isempty(clone_targets)
            rejection_reasons = check_clone_targets(clone_targets)
            if !isnothing(rejection_reasons)
                @debug("Rejecting cache file $cachefile for $modkey:",
                    Reasons=rejection_reasons,
                    var"Image Targets"=parse_image_targets(clone_targets),
                    var"Current Targets"=current_image_targets())
                record_reason(reasons, :cpu_target)
                return true
            end
        end
        if header.flags & JI_FLAG_SPLIT != 0
            ocachefile = ocachefile_from_cachefile(cachefile)
            if !isfile(ocachefile)
                @debug "Rejecting cache file $cachefile for $modkey since pkgimage $ocachefile was not found"
                record_reason(reasons, :ocachefile_missing)
                return true
            end
        else
            ocachefile = nothing
        end
        id = first(modules)
        if id.first != modkey && modkey != PkgId("")
            @debug "Rejecting cache file $cachefile for $modkey since it is for $id instead"
            record_reason(reasons, :pkgid_mismatch)
            return true
        end
        id_build = id.second
        id_build = (UInt128(checksum) << 64) | (id_build % UInt64)
        if build_id != UInt128(0)
            if id_build != build_id
                @debug "Ignoring cache file $cachefile for $modkey ($(UUID(id_build))) since it does not provide desired build_id ($((UUID(build_id))))"
                record_reason(reasons, :buildid_mismatch)
                return true
            end
        end
        id = id.first
        modules = Dict{PkgId, UInt64}(modules)

        # Check if transitive dependencies can be fulfilled
        ndeps = length(required_modules)
        depmods = Vector{Any}(undef, ndeps)
        for i in 1:ndeps
            req_key, req_build_id = required_modules[i]
            # Check if module is already loaded
            M = stalecheck ? nothing : maybe_loaded_precompile(req_key, req_build_id)
            if M !== nothing
                @assert PkgId(M) == req_key && module_build_id(M) === req_build_id
                depmods[i] = M
                continue
            end
            M = maybe_root_module(req_key)
            if M isa Module
                # With `ignore_loaded` the verdict has to reflect the environment rather than the
                # session: a dependency loaded at the version this cache was built against says
                # nothing about the version the manifest resolves now, so only sysimage modules,
                # which cannot differ, are accepted on that basis; everything else is checked below
                # against its located source and on-disk cache.
                if PkgId(M) == req_key && module_build_id(M) === req_build_id && (!ignore_loaded || in_sysimage(req_key))
                    depmods[i] = M
                    continue
                elseif M == Core
                    @debug "Rejecting cache file $cachefile because it was made with a different julia version"
                    record_reason(reasons, :julia_version)
                    return true # Won't be able to fulfill dependency
                elseif ignore_loaded || !stalecheck
                    # Used by Pkg.precompile given that there it's ok to precompile different versions of loaded packages
                else
                    @debug "Rejecting cache file $cachefile because module $req_key is already loaded and incompatible."
                    record_reason(reasons, Symbol(DEP_LOADED_INCOMPATIBLE_PREFIX, req_key.name))
                    return true # Won't be able to fulfill dependency
                end
            end
            spec = env === nothing ? locate_package_load_spec(req_key) : manifest_uuid_load_spec(env, req_key)
            if !(spec isa PkgLoadSpec)
                @debug "Rejecting cache file $cachefile because dependency $req_key not found."
                record_reason(reasons, :dep_missing)
                return true # Won't be able to fulfill dependency
            end
            depmods[i] = (spec, req_key, req_build_id)
        end

        # dependencies that are already loaded must be plain caches accepted the same
        # way, which only this process's own coverage request has recorded
        if coverage_mismatch
            for i in 1:ndeps
                req_key, req_build_id = required_modules[i]
                if depmods[i] isa Module && !in_sysimage(req_key) &&
                   !(current_request && plain_coverage_cache_accepted(req_build_id))
                    @debug "Rejecting cache file $cachefile for $modkey since dependency $req_key may lack coverage counters"
                    record_reason(reasons, :flags_mismatch)
                    return true
                end
            end
        end

        # check if this file is going to provide one of the pinned builds
        # or if it provides a version that conflicts with them
        # or neither. This is not skipped for a trusted (driver-validated) file:
        # the driver only checks that the file is fresh, not that it carries the
        # build id the parent session pinned.
        for (req_key, req_build_id) in pinned_builds()
            build_id = get(modules, req_key, UInt64(0))
            if build_id !== UInt64(0)
                build_id |= UInt128(checksum) << 64
                if build_id === req_build_id
                    stalecheck = false
                    break
                end
                @debug "Rejecting cache file $cachefile because it provides the wrong build_id (got $((UUID(build_id)))) for $req_key (want $(UUID(req_build_id)))"
                record_reason(reasons, :dep_buildid_mismatch)
                return true # cachefile doesn't provide the required version of the dependency
            end
        end

        # now check if this file's content hash has changed relative to its source files
        if stalecheck
            # Do not accept a lexically different path in place of the one requested:
            # only the exact path spelling is sure to execute to produce the same cache result.
            # A link in the path may arrive at the same file content, but `@__DIR__` and
            # `include` would give different answers when run from it.
            entry_path = abspath(modspec.path)
            if abspath(includes[1].filename) != entry_path &&
               abspath(fixup_stdlib_path(includes[1].filename)) != entry_path
                @debug "Rejecting cache file $cachefile because it is for file $(includes[1].filename) not file $(modspec.path)"
                record_reason(reasons, :source_path_changed)
                return true # cache file was compiled from a different path
            end
            for (modkey, req_modkey) in requires
                # verify that `require(modkey, name(req_modkey))` ==> `req_modkey`
                pkg = identify_package(modkey, req_modkey.name)
                if pkg != req_modkey
                    @debug "Rejecting cache file $cachefile because uuid mapping for $modkey => $req_modkey has changed, expected $modkey => $(repr(MIME"text/plain"(), pkg))"
                    record_reason(reasons, :dep_identity_changed)
                    return true
                end
            end
            if any_includes_stale(includes, cachefile, reasons)
                return true
            end
        end

        if verify_checksums && checksums_invalid(io, cachefile, ocachefile, reasons; split_checksums)
            return true
        end

        if check_prefs && stale_prefs(prefs_blob)
            @debug "Rejecting cache file $cachefile because preferences have changed"
            record_reason(reasons, :preferences_changed)
            return true
        end

        coverage_mismatch && current_request && accept_plain_coverage_cache(id_build)
        return depmods, ocachefile, id_build # fresh cachefile
    finally
        close(io)
    end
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

function prepare_compiler_stub_image!()
    ccall(:jl_add_to_module_init_list, Cvoid, (Any,), Compiler)
    register_root_module(Compiler)
    filter!(mod->mod !== Compiler, loaded_modules_order)
end

function expand_compiler_path(tup)
    (tup[1], joinpath(Sys.BINDIR, DATAROOTDIR, tup[2]), tup[3:end]...)
end
compiler_chi(tup::Tuple) = CacheHeaderIncludes(expand_compiler_path(tup))

"""
    isprecompilable(f, argtypes::Tuple{Vararg{Any}})

Check, as far as is possible without actually compiling, if the given
function `f` can be compiled for the argument tuple (of types) `argtypes`.
"""
function isprecompilable(@nospecialize(f), @nospecialize(argtypes::Tuple))
    isprecompilable(Tuple{Core.Typeof(f), argtypes...})
end

function isprecompilable(@nospecialize(argt::Type))
    ccall(:jl_is_compilable, Int32, (Any,), hint_call_signature(argt)) != 0
end

"""
    precompile(f, argtypes::Tuple{Vararg{Any}})

Compile the given function `f` for the argument tuple (of types) `argtypes`, but do not execute it.
"""
function precompile(@nospecialize(f), @nospecialize(argtypes::Tuple))
    precompile(Tuple{Core.Typeof(f), argtypes...})
end

const ENABLE_PRECOMPILE_WARNINGS = Ref(false)
function precompile(@nospecialize(argt::Type))
    ret = ccall(:jl_compile_hint, Int32, (Any,), hint_call_signature(argt)) != 0
    if !ret && ENABLE_PRECOMPILE_WARNINGS[]
        @warn "Inactive precompile statement" maxlog=100 form=argt _module=nothing _file=nothing _line=0
    end
    return ret
end

# Variants that work for `invoke`d calls for which the signature may not be sufficient
precompile(mi::MethodInstance, world::UInt=get_world_counter()) =
    (ccall(:jl_compile_method_instance, Cvoid, (Any, Ptr{Cvoid}, UInt), mi, C_NULL, world); return true)

"""
    precompile(f, argtypes::Tuple{Vararg{Any}}, m::Method)

Precompile a specific method for the given argument types. This may be used to precompile
a different method than the one that would ordinarily be chosen by dispatch, thus
mimicking `invoke`.
"""
function precompile(@nospecialize(f), @nospecialize(argtypes::Tuple), m::Method)
    precompile(Tuple{Core.Typeof(f), argtypes...}, m)
end

function precompile(@nospecialize(argt::Type), m::Method)
    atype, sparams = typeintersect_env(hint_call_signature(argt), m.sig)
    mi = Base.Compiler.specialize_method(m, atype, sparams)
    return precompile(mi)
end

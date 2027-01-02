# This file is a part of Julia. License is MIT: https://julialang.org/license

# Parsing and resolving environments
# See the "Code Loading" chapter of the manual for more info.

################
# TOML caching #
################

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
        # A file is checked for changes once during a load or a precompile session.
        stack = cached_env_stack()
        checked = stack !== nothing && project_file in stack.parsed_toml
        d = get(toml_cache.d, project_file, nothing)
        if d === nothing
            d = CachedTOMLDict(toml_cache.p, project_file)
            toml_cache.d[project_file] = d
        elseif !checked
            get_updated_dict(toml_cache.p, d)
        end
        # only now, as a file that can't be parsed has to throw each time
        stack === nothing || checked || push!(stack.parsed_toml, project_file)
        return d.d
    end
end


##################################
# generic project & manifest API #
##################################

const project_names = ("JuliaProject.toml", "Project.toml")
const manifest_names = (
    "JuliaManifest-v$(VERSION.major).$(VERSION.minor).toml",
    "Manifest-v$(VERSION.major).$(VERSION.minor).toml",
    "JuliaManifest.toml",
    "Manifest.toml",
)
const preferences_names = ("JuliaLocalPreferences.toml", "LocalPreferences.toml")

# The UUID of a project that does not give one, from the path of its project file.
const ns_dummy_uuid = UUID("fe0723d6-3a44-4c41-8065-ee0f42c8ceab")

function dummy_uuid(project_file::String)
    project_path = try
        realpath(project_file)
    catch ex
        ex isa IOError || rethrow()
        project_file
    end
    return uuid5(ns_dummy_uuid, project_path)
end

function locate_project_file(env::String)
    for proj in project_names
        project_file = joinpath(env, proj)
        if isfile_casesensitive(project_file)
            return project_file
        end
    end
    return true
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

# classify the LOAD_PATH entry to be one of:
#  - `false`: nonexistent or inaccessible / nothing to see here
#  - `true`: `env` is an implicit environment
#  - `path`: the path of an explicit project file
# Also called for directories that the user did not name, such as the members of a workspace.
# Loading must not fail if access to them is denied.
function env_project_file(env::String)::Union{Bool,String}
    if isaccessibledir(env)
        return locate_project_file(env)
    elseif basename(env) in project_names && isfile_casesensitive(env)
        return env
    else
        return false
    end
end

# The project file of the workspace that `project_file` is a member of, if any.
function base_project(project_file)
    @lock require_lock begin
        # looked for once during a load or a precompile session
        stack = cached_env_stack()
        stack === nothing && return find_base_project(project_file)
        return get!(() -> find_base_project(project_file), stack.base_projects, project_file)
    end
end

function find_base_project(project_file)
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

        base_project_file = locate_project_file(parent_dir)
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

# find project file's corresponding manifest file
function project_file_manifest_path(project_file::String)::Union{Nothing,String}
    isfile_casesensitive(project_file) || return nothing
    return project_file_manifest_path(project_file, parsed_toml(project_file))
end
function project_file_manifest_path(project_file::String, d::Dict{String, Any})::Union{Nothing,String}
    # a workspace member uses the manifest of the workspace
    base = base_project(project_file)
    if base !== nothing
        manifest_file = project_file_manifest_path(base)
        manifest_file === nothing || return manifest_file
    end
    dir = abspath(dirname(project_file))
    explicit_manifest = get(d, "manifest", nothing)::Union{String, Nothing}
    if explicit_manifest !== nothing
        manifest_file = normpath(joinpath(dir, explicit_manifest))
        isfile_casesensitive(manifest_file) && return manifest_file
    end
    for mfst in manifest_names
        manifest_file = joinpath(dir, mfst)
        isfile_casesensitive(manifest_file) && return manifest_file
    end
    return nothing
end


############
# Editions #
############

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

#########################
# Explicit environments #
#########################

function project_uuids(project_d::Dict{String, Any}, section::String)
    uuids = Dict{String, UUID}()
    for (name, uuid) in get(Dict{String, Any}, project_d, section)::Dict{String, Any}
        uuids[name] = UUID(uuid::String)
    end
    return uuids
end

# The [deps] and [weakdeps] of a project file. A package in both is only a weak dependency.
function project_deps_weakdeps(project_d::Dict{String, Any})
    deps = project_uuids(project_d, "deps")
    weakdeps = project_uuids(project_d, "weakdeps")
    for (name, uuid) in weakdeps
        get(deps, name, nothing) == uuid && delete!(deps, name)
    end
    return deps, weakdeps
end

function find_dep(names::Dict{UUID, String}, deps::Vector{UUID}, name::String)
    for uuid in deps
        names[uuid] == name && return uuid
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

# TOML reads an empty array as `Any[]`, but in a manifest it is an empty list of names
manifest_dep_names(names) = names isa Vector{Any} && isempty(names) ? String[] : names

# A project file and its manifest.
struct ExplicitEnv
    path::String                         # the project file
    manifest_path::Union{Nothing, String}
    manifest_julia_version::Union{Nothing, String}
    project_deps::Dict{String, UUID}     # [deps], and the project itself if it is a package
    # What follows is keyed by the packages of the manifest, and the project if it is a package.
    deps::Dict{UUID, Vector{UUID}}
    weakdeps::Dict{UUID, Vector{UUID}}
    extensions::Dict{UUID, Dict{String, Vector{UUID}}} # extension => triggers
    extension_parents::Dict{PkgId, UUID}
    names::Dict{UUID, String}
    lookup_strategy::Dict{UUID, Union{
        SHA1,     # `git-tree-sha1` entry
        String,   # `path` entry, as an absolute path
        Nothing,  # stdlib (no `path` nor `git-tree-sha1`)
        Missing,  # a dependency of the project that is not in the manifest
    }}
    entryfile::Dict{UUID, String}        # `entryfile` entry, if any
    edition::Dict{UUID, Tuple{Int, Int}} # if not `OLDEST_EDITION`
    revision::Dict{UUID, String}         # `repo-rev` entry, if any
end

ExplicitEnv() = ExplicitEnv(active_project())
function ExplicitEnv(::Nothing, envpath::String="")
    ExplicitEnv(envpath, nothing, nothing, Dict{String, UUID}(),
        Dict{UUID, Vector{UUID}}(), Dict{UUID, Vector{UUID}}(),
        Dict{UUID, Dict{String, Vector{UUID}}}(), Dict{PkgId, UUID}(), Dict{UUID, String}(),
        Dict{UUID, Union{SHA1, String, Nothing, Missing}}(),
        Dict{UUID, String}(), Dict{UUID, Tuple{Int, Int}}(), Dict{UUID, String}())
end
function ExplicitEnv(envpath::String)
    envpath = abspath(envpath)
    isfile(envpath) || return ExplicitEnv(nothing, envpath)
    project_d = parsed_toml(envpath)
    manifest = project_file_manifest_path(envpath, project_d)
    return ExplicitEnv(envpath, project_d, manifest, manifest === nothing ? nothing : parsed_toml(manifest))
end

function ExplicitEnv(envpath::String, project_d::Dict{String, Any},
                     manifest::Union{Nothing, String}, manifest_d::Union{Nothing, Dict{String, Any}})
    names = Dict{UUID, String}()
    project_deps, project_weakdeps = project_deps_weakdeps(project_d)
    for section in (project_deps, project_weakdeps), (name, uuid) in section
        names[uuid] = name
    end

    deps = Dict{UUID, Vector{UUID}}()
    weakdeps = Dict{UUID, Vector{UUID}}()
    extension_triggers = Dict{UUID, Dict{String, Any}}() # with the triggers still as names
    lookup_strategy = Dict{UUID, Union{SHA1, String, Nothing, Missing}}()
    entryfile = Dict{UUID, String}()
    edition = Dict{UUID, Tuple{Int, Int}}()
    revision = Dict{UUID, String}()

    manifest_julia_version = nothing
    if manifest_d !== nothing
        manifest = manifest::String
        manifest_dir = dirname(manifest)
        julia_version = get(manifest_d, "julia_version", nothing)
        julia_version isa String && (manifest_julia_version = julia_version)
        manifest_deps = get_deps(manifest_d)
        sizehint!(names, length(manifest_deps))
        sizehint!(deps, length(manifest_deps))
        sizehint!(weakdeps, length(manifest_deps))
        sizehint!(lookup_strategy, length(manifest_deps))

        # A manifest lists dependencies by name alone (`deps = ["A", "B"]`) when no two of
        # its packages share a name, and with their uuids (`[deps.Pkg.deps]`) otherwise.
        name_to_uuid = Dict{String, UUID}()
        ambiguous = Set{String}()
        by_name = Tuple{Vector{UUID}, Vector{String}}[]
        for (name, entries) in manifest_deps, entry in entries::Vector{Any}
            entry = entry::Dict{String, Any}
            uuid = get(entry, "uuid", nothing)::Union{Nothing, String}
            uuid === nothing && continue
            uuid = UUID(uuid)
            names[uuid] = name
            haskey(name_to_uuid, name) ? push!(ambiguous, name) : (name_to_uuid[name] = uuid)

            for (key, graph) in (("deps", deps), ("weakdeps", weakdeps))
                uuids = graph[uuid] = UUID[]
                listed = manifest_dep_names(get(entry, key, nothing))::Union{Nothing, Vector{String}, Dict{String, Any}}
                if listed isa Vector{String}
                    push!(by_name, (uuids, listed))
                elseif listed !== nothing
                    for (dep_name, dep_uuid) in listed
                        dep_uuid = UUID(dep_uuid::String)
                        push!(uuids, dep_uuid)
                        names[dep_uuid] = dep_name
                    end
                end
            end
            exts = get(entry, "extensions", nothing)::Union{Nothing, Dict{String, Any}}
            exts === nothing || (extension_triggers[uuid] = exts)

            path = get(entry, "path", nothing)::Union{Nothing, String}
            hash = get(entry, "git-tree-sha1", nothing)::Union{Nothing, String}
            lookup_strategy[uuid] = path !== nothing ? normpath(abspath(manifest_dir, path)) :
                                    hash !== nothing ? SHA1(hash) : nothing
            file = get(entry, "entryfile", nothing)::Union{Nothing, String}
            file === nothing || (entryfile[uuid] = file)
            # Newer versions of Pkg put the edition in the manifest, even if absent from the
            # project file.
            ed = toml_get_edition(entry)
            (ed === nothing || ed == OLDEST_EDITION) || (edition[uuid] = ed)
            rev = get(entry, "repo-rev", nothing)::Union{Nothing, String}
            rev === nothing || (revision[uuid] = rev)
        end
        for (uuids, listed) in by_name, dep in listed
            uuid = get(name_to_uuid, dep, nothing)
            (uuid === nothing || dep in ambiguous) &&
                error("expected a single entry for $(repr(dep)) in $(repr(manifest))")
            push!(uuids, uuid)
        end
    end

    # Without a uuid, a package gets one from where its project file is.
    proj_name = get(project_d, "name", nothing)::Union{Nothing, String}
    proj_uuid = get(project_d, "uuid", nothing)::Union{Nothing, String}
    proj_uuid = proj_uuid !== nothing ? UUID(proj_uuid) :
                proj_name !== nothing ? dummy_uuid(envpath) : nothing
    if proj_name !== nothing
        # The project file says what the package is, also when the manifest has an entry for
        # it, as it does for a workspace member.
        proj_uuid = proj_uuid::UUID
        names[proj_uuid] = proj_name
        deps[proj_uuid] = collect(values(project_deps))
        weakdeps[proj_uuid] = collect(values(project_weakdeps))
        delete!(extension_triggers, proj_uuid)
        exts = get(project_d, "extensions", nothing)::Union{Nothing, Dict{String, Any}}
        exts === nothing || (extension_triggers[proj_uuid] = exts)
        lookup_strategy[proj_uuid] = dirname(envpath)
        delete!(entryfile, proj_uuid)
        # the "path" entry of a project file is soft deprecated
        file = get(project_d, "path", get(project_d, "entryfile", nothing))::Union{Nothing, String}
        file === nothing || (entryfile[proj_uuid] = file)
        delete!(edition, proj_uuid)
        ed = project_get_edition(project_d)
        (ed === nothing || ed == OLDEST_EDITION) || (edition[proj_uuid] = ed)
        delete!(revision, proj_uuid)
        project_deps[proj_name] = proj_uuid
    end
    for uuid in values(project_deps)
        get!(lookup_strategy, uuid, missing)
    end

    # A trigger is one of the package's own dependencies, which matters when a name is not unique.
    extensions = Dict{UUID, Dict{String, Vector{UUID}}}()
    extension_parents = Dict{PkgId, UUID}()
    for (uuid, exts) in extension_triggers
        pkg_exts = extensions[uuid] = Dict{String, Vector{UUID}}()
        for (ext, triggers) in exts
            triggers = triggers isa String ? String[triggers] : triggers::Vector{String}
            uuids = pkg_exts[ext] = UUID[]
            for trigger in triggers
                trigger_uuid = find_dep(names, weakdeps[uuid], trigger)
                trigger_uuid === nothing && (trigger_uuid = find_dep(names, deps[uuid], trigger))
                trigger_uuid === nothing &&
                    error("trigger $(repr(trigger)) of extension $(repr(ext)) is not a dependency of $(names[uuid]) in $(repr(something(manifest, envpath)))")
                push!(uuids, trigger_uuid)
            end
            extension_parents[PkgId(uuid5(uuid, ext), ext)] = uuid
        end
    end

    return ExplicitEnv(envpath, manifest, manifest_julia_version, project_deps, deps, weakdeps,
                       extensions, extension_parents, names, lookup_strategy, entryfile, edition,
                       revision)
end

# Explicit environments are kept between loads, and read again when their files change.
struct CachedExplicitEnv
    env::ExplicitEnv
    # what `parsed_toml` gave when `env` was read
    project_d::Dict{String, Any}
    manifest_d::Union{Nothing, Dict{String, Any}}
end
const EXPLICIT_ENVS = Dict{String, CachedExplicitEnv}() # project file => env; protected by require_lock

function explicit_env(project_file::String)
    assert_havelock(require_lock)
    project_file = abspath(project_file)
    project_d = parsed_toml(project_file)
    manifest = project_file_manifest_path(project_file, project_d)
    manifest_d = manifest === nothing ? nothing : parsed_toml(manifest)
    cached = get(EXPLICIT_ENVS, project_file, nothing)
    if cached !== nothing && cached.project_d === project_d && cached.manifest_d === manifest_d &&
            cached.env.manifest_path == manifest
        return cached.env
    end
    env = ExplicitEnv(project_file, project_d, manifest, manifest_d)
    EXPLICIT_ENVS[project_file] = CachedExplicitEnv(env, project_d, manifest_d)
    return env
end

#################
# Source layout #
#################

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

function find_ext_path(project_path::String, extname::String)
    extfiledir = joinpath(project_path, "ext", extname, extname * ".jl")
    isfile(extfiledir) && return extfiledir
    return joinpath(project_path, "ext", extname * ".jl")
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

# given a path, name, and possibly an entryfile, return the entry point
function entry_path(path::String, name::String, entryfile::Union{Nothing,String})::String
    isfile_casesensitive(path) && return normpath(path)
    return entry_path_inside(path, name, entryfile)
end
function entry_path_inside(dir::String, name::String, entryfile::Union{Nothing,String})::String
    entrypoint = entryfile === nothing ? joinpath("src", "$name.jl") : entryfile
    return normpath(joinpath(dir, entrypoint))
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

#########################
# Implicit environments #
#########################

# A package of a package directory.
struct ImplicitEnvPkg
    name::String
    uuid::Union{Nothing, UUID} # `nothing` without a project file
    path::String               # entry point
    project_file::Union{Nothing, String}
    deps::Dict{String, UUID}
    weakdeps::Dict{String, UUID}
    extensions::Dict{String, Vector{String}} # extension => triggers
    edition::Tuple{Int, Int}
end

# A package directory: a load path entry without a project file.
mutable struct ImplicitEnv
    const path::String
    # the stdlib directory may hold the project files of its packages without their sources
    const allow_missing_source::Bool
    names::Union{Nothing, Set{String}} # the package names the directory can have, once listed
    const pkgs::Dict{String, Union{Nothing, ImplicitEnvPkg}} # the packages looked up so far
    # extension => its parent, for the packages looked up so far, or all of them once listed
    const extension_parents::Dict{PkgId, String}
    extensions_listed::Bool
end
ImplicitEnv(path::String; allow_missing_source::Bool=false) =
    ImplicitEnv(path, allow_missing_source, nothing,
                Dict{String, Union{Nothing, ImplicitEnvPkg}}(), Dict{PkgId, String}(), false)

# The names that the packages of the directory can have, or `nothing` if it cannot be listed.
function package_names(env::ImplicitEnv)
    names = env.names
    names === nothing || return names
    entries = try
        readdir(env.path)
    catch err
        err isa IOError || rethrow()
        return nothing
    end
    names = Set{String}()
    for entry in entries
        name, ext = splitext(entry)
        (ext == ".jl" || ext == "") && push!(names, name)
    end
    return env.names = names
end

function implicit_env_pkg(env::ImplicitEnv, name::String)::Union{Nothing, ImplicitEnvPkg}
    haskey(env.pkgs, name) && return env.pkgs[name]
    names = env.names
    pkg = env.pkgs[name] = names === nothing || name in names ? read_implicit_pkg(env, name) : nothing
    # the directory is listed once a package is not found, as looking for one takes several stats
    pkg === nothing && names === nothing && package_names(env)
    if pkg !== nothing && pkg.uuid !== nothing
        for ext in keys(pkg.extensions)
            env.extension_parents[PkgId(uuid5(pkg.uuid, ext), ext)] = name
        end
    end
    return pkg
end

function read_implicit_pkg(env::ImplicitEnv, name::String)
    path, project_file = entry_point_and_project_file(env.path, name)
    if path === nothing
        env.allow_missing_source || return nothing
        project_file = locate_project_file(joinpath(env.path, name))
        project_file isa String || return nothing
        path = joinpath(env.path, name, "src", name * ".jl")
    end
    if project_file === nothing
        return ImplicitEnvPkg(name, nothing, path, nothing, Dict{String, UUID}(), Dict{String, UUID}(),
                              Dict{String, Vector{String}}(), OLDEST_EDITION)
    end
    d = parsed_toml(project_file)
    get(d, "name", name)::String == name || return nothing
    uuid = get(d, "uuid", nothing)::Union{Nothing, String}
    uuid = uuid === nothing ? dummy_uuid(project_file) : UUID(uuid)
    extensions = Dict{String, Vector{String}}()
    for (ext, triggers) in get(Dict{String, Any}, d, "extensions")::Dict{String, Any}
        extensions[ext] = triggers isa String ? String[triggers] : triggers::Vector{String}
    end
    deps, weakdeps = project_deps_weakdeps(d)
    return ImplicitEnvPkg(name, uuid, path, project_file, deps, weakdeps, extensions,
                          something(project_get_edition(d), OLDEST_EDITION))
end

# The package of `env` that `ext` is an extension of, if any.
function extension_parent(env::ImplicitEnv, ext::PkgId)::Union{Nothing, ImplicitEnvPkg}
    ext.uuid === nothing && return nothing
    parent = get(env.extension_parents, ext, nothing)
    if parent === nothing && !env.extensions_listed
        # this is rare, as a parent is usually looked up before its extensions
        list_extensions(env)
        parent = get(env.extension_parents, ext, nothing)
    end
    return parent === nothing ? nothing : implicit_env_pkg(env, parent)
end

function list_extensions(env::ImplicitEnv)
    env.extensions_listed = true
    names = package_names(env)
    names === nothing && return
    for name in names
        haskey(env.pkgs, name) && continue
        project_file = entry_point_and_project_file(env.path, name)[2]
        project_file === nothing && continue
        # read only what is needed, as an unrelated package may have a malformed project
        d = parsed_toml(project_file)
        exts = get(d, "extensions", nothing)
        exts isa Dict{String, Any} && get(d, "name", name) == name || continue
        uuid = get(d, "uuid", nothing)
        uuid = uuid isa String ? tryparse(UUID, uuid) : dummy_uuid(project_file)
        uuid === nothing && continue
        for ext in keys(exts)
            env.extension_parents[PkgId(uuid5(uuid, ext), ext)] = name
        end
    end
    return
end

function dep_uuid(pkg::ImplicitEnvPkg, name::String, ext::Union{Nothing, String}=nothing)
    if ext !== nothing && name in pkg.extensions[ext]
        # an extension can also load the weak dependencies that trigger it
        uuid = get(pkg.weakdeps, name, nothing)
        uuid === nothing || return uuid
    end
    return get(pkg.deps, name, nothing)
end

# The standard library is a package directory that is known when it is not in the load path too.
const STDLIB_ENV = Ref{Union{Nothing, ImplicitEnv}}(nothing) # protected by require_lock
function stdlib_env()
    env = STDLIB_ENV[]
    if env === nothing || env.path != Sys.STDLIB
        env = STDLIB_ENV[] = ImplicitEnv(Sys.STDLIB; allow_missing_source=true)
    end
    return env
end

function is_stdlib(pkgid::PkgId)
    @lock require_lock begin
        pkg = implicit_env_pkg(stdlib_env(), pkgid.name)
        return pkg !== nothing && pkg.uuid == pkgid.uuid
    end
end

#####################
# Environment stack #
#####################

# The source of a package and the environment that has it.
struct LocatedPackage
    spec::PkgLoadSpec
    env::Union{ExplicitEnv, ImplicitEnv}
end

# The environments of the load path. Each one is read when a search first gets to it.
struct EnvironmentStack
    load_path::Vector{String}
    active_project::Union{Nothing, String}
    # For each load path entry: `missing` until it is looked at, `nothing` if it is not an
    # environment, and the project file of an explicit environment until its manifest is read.
    envs::Vector{Union{Missing, Nothing, String, ExplicitEnv, ImplicitEnv}}
    # The sources of packages that were found. A package that is not found is searched for
    # again, as it can get installed without any environment changing.
    located::Dict{Tuple{PkgId, Union{Nothing, String}}, LocatedPackage}
    parsed_toml::Set{String} # the TOML files that were checked for changes
    base_projects::Dict{String, Union{Nothing, String}} # project file => that of its workspace
    # what the stack was made from, to tell when it is out of date
    LOAD_PATH::Vector{String}
    ACTIVE_PROJECT::Union{Nothing, String}
    DEPOT_PATH::Vector{String}
end

function EnvironmentStack()
    paths = load_path(nothing)
    envs = Union{Missing, Nothing, String, ExplicitEnv, ImplicitEnv}[missing for _ in paths]
    located = Dict{Tuple{PkgId, Union{Nothing, String}}, LocatedPackage}()
    return EnvironmentStack(paths, active_project(), envs, located, Set{String}(), Dict{String, Union{Nothing, String}}(),
                            copy(LOAD_PATH), ACTIVE_PROJECT[], copy(DEPOT_PATH))
end

is_current(stack::EnvironmentStack) =
    stack.LOAD_PATH == LOAD_PATH && stack.ACTIVE_PROJECT == ACTIVE_PROJECT[] && stack.DEPOT_PATH == DEPOT_PATH

# The environment of a load path entry, or its project file if it is an explicit one that
# has not been read.
function env_or_project_file(stack::EnvironmentStack, i::Int)
    env = stack.envs[i]
    env === missing || return env
    root = stack.load_path[i]
    project_file = env_project_file(root)
    return stack.envs[i] = project_file isa String ? project_file :
                           !project_file ? nothing :
                           root == Sys.STDLIB ? stdlib_env() : ImplicitEnv(root)
end

# The environment of a load path entry, or `nothing` if it is not one.
function read_env(stack::EnvironmentStack, i::Int)
    env = env_or_project_file(stack, i)
    env isa String && (env = stack.envs[i] = explicit_env(env))
    return env
end

# Iterates the environments of the stack with their load path entries.
function iterate(stack::EnvironmentStack, i::Int=1)
    while i <= length(stack.envs)
        env = read_env(stack, i)
        env === nothing || return ((env, stack.load_path[i]), i + 1)
        i += 1
    end
    return nothing
end
IteratorSize(::Type{EnvironmentStack}) = SizeUnknown()

# `require` resolves packages against one stack from when a top-level load starts until it
# is done, and a precompile process against one stack throughout, as what code does to the
# environment while it is loaded cannot be redone when it is loaded from a cache file.
# The stack of a load is in the storage of its task. Another task can load a package from another
# environment at the same time, because `require` releases `require_lock` while it waits. It is not
# a scoped value, which the tasks that a package starts in `__init__` would inherit.
# n.b.: `require_lock` protects what the stacks contain, except for `load_path` and `active_project`,
# which don't change
const ENV_STACK = Ref{Union{Nothing, EnvironmentStack}}(nothing) # that of a precompile process
function pinned_env_stack()
    stack = ENV_STACK[]
    stack === nothing || return stack
    return get(task_local_storage(), :env_stack, nothing)::Union{Nothing, EnvironmentStack}
end
# A stack for the lookups of some tasks, such as those for one request to a precompile session.
# It takes precedence, as the request can be for another environment than the load in progress.
const SESSION_ENV_STACK = ScopedValues.ScopedValue{Union{Nothing, EnvironmentStack}}(nothing)

# The stack of the request to a precompile session, or that of the load in progress, unless the
# environment has changed since. A request keeps its environment if another one is activated.
function cached_env_stack()
    stack = SESSION_ENV_STACK[]
    stack === nothing || return stack
    stack = pinned_env_stack()
    stack !== nothing && is_current(stack) && return stack
    return nothing
end

# The environment as it is now, which is what a query sees.
current_env_stack() = @something cached_env_stack() EnvironmentStack()

# What `require` resolves against.
loading_env_stack() = @something SESSION_ENV_STACK[] pinned_env_stack() EnvironmentStack()

# Pins the stack that `require` resolves against in this task to the environment as it is now.
# Returns whether this call pinned it, and so whether the caller is the one to unpin it.
function pin_env_stack()
    pinned_env_stack() === nothing || return false
    task_local_storage(:env_stack, current_env_stack())
    return true
end
unpin_env_stack() = (delete!(task_local_storage(), :env_stack); nothing)

# Forget what was read, so that none of it is stored in a system image.
function uninit_environments()
    empty!(EXPLICIT_ENVS)
    STDLIB_ENV[] = nothing
    ENV_STACK[] = nothing
    nothing
end


############################
# Identify (name -> pkgid) #
############################

# For a package `where` and the name of one of its dependencies, an environment gives
# - the dependency,
# - `missing` if `where` has no such dependency, which ends the search, or
# - `nothing` if it does not have `where`, in which case the next environment is searched.
function _identify_package(env::ExplicitEnv, where::PkgId, name::String)::Union{Nothing, Missing, PkgId}
    where_uuid = where.uuid::UUID
    deps = get(env.deps, where_uuid, nothing)
    if deps === nothing
        # An extension can load its parent, the dependencies of its parent, and its triggers.
        parent = get(env.extension_parents, where, nothing)
        parent === nothing && return nothing
        env.names[parent] == name && return PkgId(parent, name)
        uuid = find_dep(env.names, env.extensions[parent][where.name], name)
        uuid === nothing || return PkgId(uuid, name)
        deps = env.deps[parent]
    end
    uuid = find_dep(env.names, deps, name)
    return uuid === nothing ? missing : PkgId(uuid, name)
end

function _identify_package(env::ImplicitEnv, where::PkgId, name::String)::Union{Nothing, Missing, PkgId}
    pkg = implicit_env_pkg(env, where.name)
    ext = nothing
    if pkg === nothing || pkg.uuid != where.uuid
        pkg = extension_parent(env, where)
        pkg === nothing && return nothing
        pkg.name == name && return PkgId(pkg.uuid, name)
        ext = where.name
    end
    uuid = dep_uuid(pkg, name, ext)
    return uuid === nothing ? missing : PkgId(uuid, name)
end

# The packages that can be loaded by name from the top level.
function _identify_package(env::ExplicitEnv, name::String)::Union{Nothing, PkgId}
    uuid = get(env.project_deps, name, nothing)
    return uuid === nothing ? nothing : PkgId(uuid, name)
end

# The same from the project file alone, which saves reading the manifest of an environment
# that nothing gets loaded from.
function _identify_package(project_file::String, name::String)::Union{Nothing, PkgId}
    d = parsed_toml(project_file)
    if get(d, "name", nothing)::Union{Nothing, String} == name
        uuid = get(d, "uuid", nothing)::Union{Nothing, String}
        return PkgId(uuid === nothing ? dummy_uuid(project_file) : UUID(uuid), name)
    end
    uuid = get(get(Dict{String, Any}, d, "deps")::Dict{String, Any}, name, nothing)::Union{Nothing, String}
    uuid === nothing && return nothing
    uuid = UUID(uuid)
    # as in `project_deps_weakdeps`
    weak = get(get(Dict{String, Any}, d, "weakdeps")::Dict{String, Any}, name, nothing)::Union{Nothing, String}
    weak !== nothing && UUID(weak) == uuid && return nothing
    return PkgId(uuid, name)
end

function _identify_package(env::ImplicitEnv, name::String)::Union{Nothing, PkgId}
    pkg = implicit_env_pkg(env, name)
    return pkg === nothing ? nothing : PkgId(pkg.uuid, name)
end

function _identify_package_env(stack::EnvironmentStack, where::PkgId, name::String)::Union{Nothing, Tuple{PkgId, Union{Nothing, String}}}
    assert_havelock(require_lock)
    # a package can load itself
    where.name == name && return (where, nothing)
    # a package without a project file loads what the top level does
    where.uuid === nothing && return _identify_package_env(stack, name)
    for (env, root) in stack
        pkg = _identify_package(env, where, name)
        pkg === nothing && continue
        pkg === missing && break
        return (pkg, root)
    end
    # A manifest of another version of Julia can lack what a stdlib depends on now, and the
    # environments need not have the stdlib that an extension is of.
    pkg = _identify_package(stdlib_env(), where, name)
    return pkg isa PkgId ? (pkg, Sys.STDLIB) : nothing
end

function _identify_package_env(stack::EnvironmentStack, name::String)::Union{Nothing, Tuple{PkgId, String}}
    assert_havelock(require_lock)
    for (i, root) in enumerate(stack.load_path)
        env = env_or_project_file(stack, i)
        env === nothing && continue
        pkg = _identify_package(env, name)
        pkg === nothing || return (pkg, root)
    end
    return nothing
end


#################################
# Locate (pkgid -> PkgLoadSpec) #
#################################

# For a package, an environment gives
# - where its source is,
# - `missing` if it has the package but its source is not installed, which ends the search, or
# - `nothing` if it does not have the package, in which case the next environment is searched.
function _locate_package(env::ExplicitEnv, pkg::PkgId)::Union{Nothing, Missing, PkgLoadSpec}
    uuid = pkg.uuid
    uuid === nothing && return nothing
    # the source of an extension is in the tree of its parent
    source = get(env.names, uuid, nothing) == pkg.name ? uuid : get(env.extension_parents, pkg, nothing)
    source === nothing && return nothing
    strategy = get(env.lookup_strategy, source, missing)
    # a dependency without a manifest entry may be in a later environment
    strategy === missing && return nothing
    # a stdlib is loaded from the stdlib directory, whatever the manifest says about it
    strategy === nothing && return _locate_package(stdlib_env(), pkg)
    if strategy isa SHA1
        root = find_installed_tree(PkgId(source, env.names[source]), strategy)
        root === nothing && return missing
        root = abspath(root)
    else
        root = strategy
    end
    # a `path` entry can be the entry file of the package, which a tree is not
    if source == uuid
        entryfile = get(env.entryfile, uuid, nothing)
        path = strategy isa SHA1 ? entry_path_inside(root, pkg.name, entryfile) :
                                   entry_path(root, pkg.name, entryfile)
    else
        strategy isa String && isfile_casesensitive(root) && (root = dirname(dirname(root)))
        path = find_ext_path(root, pkg.name)
    end
    return PkgLoadSpec(path, get(env.edition, source, OLDEST_EDITION))
end

function _locate_package(env::ImplicitEnv, pkg::PkgId)::Union{Nothing, PkgLoadSpec}
    p = implicit_env_pkg(env, pkg.name)
    p !== nothing && p.uuid == pkg.uuid && return PkgLoadSpec(p.path, p.edition)
    p = extension_parent(env, pkg)
    p === nothing && return nothing
    # the edition of a package applies to its extensions
    return PkgLoadSpec(find_ext_path(dirname(p.project_file::String), pkg.name), p.edition)
end

function _search_package(stack::EnvironmentStack, pkg::PkgId, stopenv::Union{Nothing, String})
    for (i, root) in enumerate(stack.load_path)
        # a package without a uuid is not in a manifest, so none is read for it
        env = pkg.uuid === nothing ? env_or_project_file(stack, i) : read_env(stack, i)
        if env isa Union{ExplicitEnv, ImplicitEnv}
            spec = _locate_package(env, pkg)
            spec isa PkgLoadSpec && return LocatedPackage(spec, env)
            spec === missing && break
        end
        root == stopenv && break
    end
    # a stdlib and its extensions can be loaded whatever the environments have
    env = stdlib_env()
    spec = _locate_package(env, pkg)
    return spec === nothing ? nothing : LocatedPackage(spec, env)
end

# The source of `pkg` and the environment that has it. The search ends at the load path
# entry `stopenv`, which is where `pkg` was identified.
function _locate_package(stack::EnvironmentStack, pkg::PkgId, stopenv::Union{Nothing, String}=nothing)
    assert_havelock(require_lock)
    key = (pkg, stopenv)
    found = get(stack.located, key, nothing)
    found === nothing || return found
    found = _search_package(stack, pkg, stopenv)
    (found === nothing || !isfile_casesensitive(found.spec.path)) && return nothing
    return stack.located[key] = found
end


###############
# Preferences #
###############

# Test to see if this UUID is mentioned in this `Project.toml`; either as
# the top-level UUID (e.g. that of the project itself), as a dependency,
# or as an extra/weakdep for Preferences.
function get_uuid_name(project::Dict{String, Any}, uuid::UUID)
    uuid_p = get(project, "uuid", nothing)::Union{Nothing, String}
    name = get(project, "name", nothing)::Union{Nothing, String}
    if name !== nothing && uuid_p !== nothing && UUID(uuid_p) == uuid
        return name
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
    @lock require_lock begin
    stack = current_env_stack()
    project_files = String[]
    for (i, root) in enumerate(stack.load_path)
        project_file = env_or_project_file(stack, i)
        project_file isa ExplicitEnv && (project_file = project_file.path)
        project_file isa String && push!(project_files, project_file)
        # the workspaces that the active project is in also set its preferences
        i == 1 && append!(project_files, Iterators.drop(get_projects_workspace_to_root(root), 1))
    end
    merged_prefs = Dict{String,Any}()
    for project_file in Iterators.reverse(project_files)
        # Collect all dictionaries from the current point in the load path, then merge them in
        merged_prefs = recursive_prefs_merge(merged_prefs, collect_preferences(project_file, uuid))
    end
    return merged_prefs
    end
end

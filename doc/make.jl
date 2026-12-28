# Get the buildroot and stdlibdir from the make environment to make sure we're
# generating docs for the current julia source tree, regardless of what julia
# executable we're using. If these arguments are not passed, fall back to
# assuming that we're running a just-built version of julia and generating docs
# in tree.
let r = r"buildroot=(.+)", i = findfirst(x -> occursin(r, x), ARGS)
    if i === nothing
        global const buildrootdoc = @__DIR__
        global const buildroot = abspath(joinpath(buildrootdoc, ".."))
    else
        global const buildroot = first(match(r, ARGS[i]).captures)
        global const buildrootdoc = joinpath(buildroot, "doc")
    end
end

let r = r"stdlibdir=(.+)", i = findfirst(x -> occursin(r, x), ARGS)
    if i === nothing
        global const STDLIB_DIR = Sys.STDLIB
    else
        global const STDLIB_DIR = first(match(r, ARGS[i]).captures)
    end
end

# Install dependencies needed to build the documentation.
documenter_project_dir = joinpath(@__DIR__, "..", "deps", "jlutilities", "documenter")
empty!(DEPOT_PATH)
push!(DEPOT_PATH, joinpath(buildroot, "deps", "jlutilities", "depot"))
push!(DEPOT_PATH, abspath(Sys.BINDIR, Base.DATAROOTDIR, "julia"))
using Pkg
Pkg.activate(documenter_project_dir)
Pkg.instantiate()

include("cdnjs.jl")

if "deps" in ARGS
    foreach(CDNJS.cached, keys(CDNJS.checksums()))
    exit()
end

using Documenter
import LibGit2
using Logging: with_logger, NullLogger

baremodule GenStdLib end

# Documenter Setup.

symlink_q(tgt, link) = isfile(link) || symlink(tgt, link)
cp_q(src, dest) = isfile(dest) || cp(src, dest)

# make links for stdlib package docs, this is needed until #552 in Documenter.jl is finished
link_stdlib_doc(src, dest) = Sys.iswindows() ? cp_q(src, dest) : symlink_q(src, dest)
const STDLIB_DOCS = []
const EXT_STDLIB_DOCS = ["Pkg"]
cd(joinpath(buildrootdoc, "src")) do
    Base.rm("stdlib"; recursive=true, force=true)
    mkdir("stdlib")
    for dir in readdir(STDLIB_DIR)
        # The page documents the solvers, which a build without GPL libraries leaves out
        dir == "SuiteSparse" && !Base.USE_GPL_LIBS && continue
        sourcefile = joinpath(STDLIB_DIR, dir, "docs", "src")
        if dir in EXT_STDLIB_DOCS
            sourcefile = joinpath(sourcefile, "basedocs.md")
        else
            sourcefile = joinpath(sourcefile, "index.md")
        end
        if isfile(sourcefile)
            targetfile = joinpath("stdlib", dir * ".md")
            push!(STDLIB_DOCS, (stdlib = Symbol(dir), targetfile = targetfile))
            link_stdlib_doc(sourcefile, targetfile)
        end
    end
end

# Because we have standard libraries that are hosted outside of the julia repo,
# but their docs are included in the manual, we need to populate the remotes argument
# of makedocs(), to make sure that Documenter knows how to resolve the directories
# in STDLIB_DIR to the correct remote Git repositories (for source and edit links).
#
# This function parses the *.version files in stdlib/, returning a dictionary with
# all the key-value pairs from those files. *_GIT_URL and *_SHA1 fields are the ones
# we will actually be interested in.
function parse_stdlib_version_file(path)
    values = Dict{String,String}()
    for line in readlines(path)
        m = match(r"^([A-Z0-9_]+)\s+:?=\s+(\S+)$", line)
        if isnothing(m)
            @warn "Unable to parse line in $(path)" line
        else
            values[m[1]] = m[2]
        end
    end
    return values
end

# The stdlib/ directory of the julia repo. Documenter passes `filename` relative to STDLIB_DIR.
struct JuliaStdlibRemote <: Documenter.Remotes.Remote
    julia::Documenter.Remotes.GitHub
end
Documenter.Remotes.repourl(remote::JuliaStdlibRemote) = Documenter.Remotes.repourl(remote.julia)
Documenter.Remotes.fileurl(remote::JuliaStdlibRemote, ref, filename, linerange) =
    Documenter.Remotes.fileurl(remote.julia, ref, "stdlib/$filename", linerange)

# This generates the value that will be passed to the `remotes` argument of makedocs(),
# by looking through all *.version files in stdlib/.
documenter_stdlib_remotes = let stdlib_dir = realpath(joinpath(@__DIR__, "..", "stdlib")),
                                julia_remote = Documenter.Remotes.GitHub("JuliaLang", "julia"),
                                julia_sha = Base.GIT_VERSION_INFO.commit
    # Get a list of all *.version files in stdlib/..
    version_files = filter(readdir(stdlib_dir)) do fname
        isfile(joinpath(stdlib_dir, fname)) && endswith(fname, ".version")
    end
    # .. and then parse them, each becoming an entry for makedocs's remotes.
    # The values for each are of the form path => (remote, sha1), where
    #  - path: the path to the stdlib package's root directory, i.e. "$STDLIB_DIR/$PACKAGE"
    #  - remote: a Documenter.Remote object, pointing to the Git repository where package is hosted
    #  - sha1: the SHA1 of the commit that is included with the current Julia version
    remotes_list = map(version_files) do version_fname
        package = match(r"(.+)\.version", version_fname)[1]
        versionfile = parse_stdlib_version_file(joinpath(stdlib_dir, version_fname))
        # From the (all uppercase) $(package)_GIT_URL and $(package)_SHA1 fields, we'll determine
        # the necessary information. If this logic happens to fail for some reason for any of the
        # standard libraries, we'll crash the documentation build, so that it could be fixed.
        remote = let git_url_key = "$(uppercase(package))_GIT_URL"
            haskey(versionfile, git_url_key) || error("Missing $(git_url_key) in $version_fname")
            m = match(LibGit2.GITHUB_REGEX, versionfile[git_url_key])
            isnothing(m) && error("Unable to parse $(git_url_key)='$(versionfile[git_url_key])' in $version_fname")
            Documenter.Remotes.GitHub(m[2], m[3])
        end
        package_sha = let sha_key = "$(uppercase(package))_SHA1"
            haskey(versionfile, sha_key) || error("Missing $(sha_key) in $version_fname")
            versionfile[sha_key]
        end
        # In a normal build, this is a symlink to stdlib/$PACKAGE-$SHA1, which Documenter resolves. On CI,
        # we build the docs in a clean worktree with an installed Julia in usr/, where it is a directory.
        joinpath(STDLIB_DIR, package) => (remote, package_sha)
    end
    Dict(
        # We also add the root of the repository to `remotes`, because we do not always build the docs in a
        # checked out JuliaLang/julia repository. In particular, when building Julia from tarballs, there is no
        # Git information available. And also the way the BuildKite CI is configured to check out the code means
        # that in some circumstances the Git repository information is incorrect / no available via Git.
        dirname(@__DIR__) => (julia_remote, julia_sha),
        # The other standard libraries. This only matters if they are not symlinks into stdlib/, see above.
        STDLIB_DIR => (JuliaStdlibRemote(julia_remote), julia_sha),
        remotes_list...
    )
end

# Check if we are building a PDF
const render_pdf = "pdf" in ARGS

# Generate a suitable markdown file from NEWS.md and put it in src
function generate_markdown(basename)
    str = read(joinpath(@__DIR__, "..", "$basename.md"), String)
    splitted = split(str, "<!--- generated by $basename-update.jl: -->")
    @assert length(splitted) == 2
    replaced_links = replace(splitted[1], r"\[\#([0-9]*?)\]" => s"[#\g<1>](https://github.com/JuliaLang/julia/issues/\g<1>)")
    write(
        joinpath(buildrootdoc, "src", "$basename.md"),
        """
        ```@meta
        EditURL = "https://github.com/JuliaLang/julia/blob/master/$basename.md"
        ```
        """ * replaced_links)
end
generate_markdown("NEWS")

function split_skill_markdown(path)
    lines = split(read(path, String), '\n'; keepempty=true)
    if isempty(lines) || strip(lines[1]) != "---"
        error("Agent Skill $path does not start with YAML frontmatter")
    end
    closing = nothing
    for i in 2:length(lines)
        if strip(lines[i]) == "---"
            closing = i
            break
        end
    end
    closing === nothing && error("Agent Skill $path has no closing frontmatter delimiter")
    frontmatter = join(lines[2:closing-1], "\n")
    body = join(lines[closing+1:end], "\n")
    return frontmatter, replace(body, r"^(\r?\n)+" => "")
end

function parse_skill_frontmatter(frontmatter, path)
    metadata = Pair{String,String}[]
    for line in split(frontmatter, '\n')
        isempty(strip(line)) && continue
        parts = split(line, ':'; limit=2)
        length(parts) == 2 || error("Unable to parse frontmatter line in $path: $line")
        push!(metadata, strip(parts[1]) => strip(parts[2]))
    end
    return metadata
end

function skill_metadata_value(metadata, key, path)
    i = findfirst(pair -> first(pair) == key, metadata)
    i === nothing && error("Agent Skill $path is missing required frontmatter field: $key")
    return last(metadata[i])
end

function render_skill_metadata(metadata)
    lines = ["!!! note \"Agent Skill metadata\""]
    for (key, value) in metadata
        rendered = key == "name" ? "`$value`" : value
        rendered = replace(rendered, "\n" => "\n      ")
        push!(lines, "    - `$key`: $rendered")
    end
    return join(lines, "\n")
end

function insert_skill_metadata(body, metadata)
    lines = split(body, '\n'; keepempty=true)
    if !isempty(lines) && startswith(lines[1], "# ")
        return string(lines[1], "\n\n", metadata, "\n\n", join(lines[2:end], "\n"))
    else
        return string(metadata, "\n\n", body)
    end
end

function generate_agent_skill_docs()
    skills_dir = joinpath(buildrootdoc, "src", "devdocs", "agents", "skills")
    pages = String[]
    isdir(skills_dir) || return pages
    for skill in sort(readdir(skills_dir))
        skill_dir = joinpath(skills_dir, skill)
        path = joinpath(skill_dir, "SKILL.md")
        isfile(path) || continue
        frontmatter, body = split_skill_markdown(path)
        metadata = parse_skill_frontmatter(frontmatter, path)
        name = skill_metadata_value(metadata, "name", path)
        name == skill || error("Agent Skill $path has name '$name' but its directory is '$skill'")
        source_rel = "doc/src/devdocs/agents/skills/$skill/SKILL.md"
        write(
            joinpath(skill_dir, "index.md"),
            """
            ```@meta
            EditURL = "https://github.com/JuliaLang/julia/blob/master/$source_rel"
            ```

            """ * insert_skill_metadata(body, render_skill_metadata(metadata)))
        push!(pages, "devdocs/agents/skills/$skill/index.md")
    end
    return pages
end
AgentSkillDocs = generate_agent_skill_docs()

# Shared machinery for the generated tab-completion tables in
# `manual/unicode-input.md` and `manual/emoji-input.md`. The LaTeX and emoji
# tables are each large enough that rendering both on one page takes the
# generated HTML past Documenter's `size_threshold`, so they live on separate
# pages and both call into this module.
module UnicodeTables

import Markdown

const NBSP = '\u00A0'

# Invert the completion tables: map each completed string to every tab
# completion sequence that produces it.
function tab_completions(symbols...)
    completions = Dict{String, Vector{String}}()
    for each in symbols, (k, v) in each
        completions[v] = push!(get!(completions, v, String[]), k)
    end
    return completions
end

# `UnicodeData.txt` is downloaded into the build root by `doc/Makefile`, which
# is not the directory this file lives in for out-of-tree builds.
unicode_data_file() = joinpath(Main.buildrootdoc, "UnicodeData.txt")

# Parsed once and shared by every page that renders a table.
const UNICODE_NAMES = Dict{UInt32, String}()

function unicode_data()
    isempty(UNICODE_NAMES) || return UNICODE_NAMES
    open(unicode_data_file()) do unidata
        for line in readlines(unidata)
            id, name, desc = split(line, ";")[[1, 2, 11]]
            codepoint = parse(UInt32, "0x$id")
            UNICODE_NAMES[codepoint] = titlecase(lowercase(
                name == "" ? desc : desc == "" ? name : "$name / $desc"))
        end
    end
    return UNICODE_NAMES
end

# Surround combining characters with no-break spaces (i.e '\u00A0'). Follows the same format
# for how unicode is displayed on the unicode.org website:
# https://util.unicode.org/UnicodeJsps/character.jsp?a=0300
function fix_combining_chars(char)
    cat = Base.Unicode.category_code(char)
    return cat == 6 || cat == 8 ? "$NBSP$char$NBSP" : "$char"
end

function table_entries(completions, unicode_dict)
    entries = Any[Any[
        ["Code point(s)"],
        ["Character(s)"],
        ["Tab completion sequence(s)"],
        ["Unicode name(s)"],
    ]]
    for (chars, inputs) in sort!(collect(completions), by = first)
        code_points, unicode_names, characters = String[], String[], String[]
        for char in chars
            push!(code_points, "U+$(uppercase(string(UInt32(char), base = 16, pad = 5)))")
            push!(unicode_names, get(unicode_dict, UInt32(char), "(No Unicode name)"))
            push!(characters, isempty(characters) ? fix_combining_chars(char) : "$char")
        end
        inputs_md = []
        for (i, input) in enumerate(inputs)
            i > 1 && push!(inputs_md, ", ")
            push!(inputs_md, Markdown.Code("", input))
        end
        push!(entries, [
            [join(code_points, " + ")],
            [join(characters)],
            inputs_md,
            [join(unicode_names, " + ")],
        ])
    end
    table = Markdown.Table(entries, [:l, :c, :l, :l])
    # We also need to wrap the Table in a Markdown.MD "document"
    return Markdown.MD([table])
end

"""
    symbol_table(symbols...)

Render the tab completions in `symbols` (dictionaries mapping a completion
sequence to the string it expands to, such as `REPL.REPLCompletions.latex_symbols`)
as a Markdown table, annotated with the code points and Unicode names of each
completed character.
"""
symbol_table(symbols...) = table_entries(tab_completions(symbols...), unicode_data())

end # module UnicodeTables

Manual = [
    "manual/getting-started.md",
    "manual/installation.md",
    "manual/variables.md",
    "manual/integers-and-floating-point-numbers.md",
    "manual/mathematical-operations.md",
    "manual/complex-and-rational-numbers.md",
    "manual/strings.md",
    "manual/functions.md",
    "manual/control-flow.md",
    "manual/variables-and-scoping.md",
    "manual/types.md",
    "manual/methods.md",
    "manual/constructors.md",
    "manual/conversion-and-promotion.md",
    "manual/interfaces.md",
    "manual/modules.md",
    "manual/documentation.md",
    "manual/metaprogramming.md",
    "manual/arrays.md",
    "manual/missing.md",
    "manual/networking-and-streams.md",
    "manual/parallel-computing.md",
    "manual/asynchronous-programming.md",
    "manual/multi-threading.md",
    "manual/distributed-computing.md",
    "manual/running-external-programs.md",
    "manual/calling-c-and-fortran-code.md",
    "manual/handling-operating-system-variation.md",
    "manual/environment-variables.md",
    "manual/embedding.md",
    "manual/code-loading.md",
    "manual/editions.md",
    "manual/profile.md",
    "manual/stacktraces.md",
    "manual/memory-management.md",
    "manual/performance-tips.md",
    "manual/workflow-tips.md",
    "manual/style-guide.md",
    "manual/faq.md",
    "manual/noteworthy-differences.md",
    "manual/unicode-input.md",
    "manual/emoji-input.md",
    "manual/command-line-interface.md",
    "manual/worldage.md",
]

BaseDocs = [
    "base/base.md",
    "base/collections.md",
    "base/math.md",
    "base/numbers.md",
    "base/strings.md",
    "base/arrays.md",
    "base/parallel.md",
    "base/multi-threading.md",
    "base/scopedvalues.md",
    "base/constants.md",
    "base/file.md",
    "base/io-network.md",
    "base/punctuation.md",
    "base/sort.md",
    "base/iterators.md",
    "base/reflection.md",
    "base/c.md",
    "base/libc.md",
    "base/stacktraces.md",
    "base/simd-types.md",
]

StdlibDocs = [stdlib.targetfile for stdlib in STDLIB_DOCS]

# HACK: get nicer sorting here, even though we don't have the header
# of the .md files at hand.
sort!(StdlibDocs, by=function(x)
    x = chopsuffix(replace(x, "stdlib/" => ""), ".md")
    startswith(x, "Libdl") && return lowercase("Dynamic Linker")
    startswith(x, "Test") && return lowercase("Unit Testing")
    return lowercase(x)
end)

DevDocs = [
    "Documentation of Julia's Internals" => [
        "devdocs/init.md",
        "devdocs/ast.md",
        "devdocs/types.md",
        "devdocs/ub.md",
        "devdocs/object.md",
        "devdocs/eval.md",
        "devdocs/callconv.md",
        "devdocs/compiler.md",
        "devdocs/functions.md",
        "devdocs/cartesian.md",
        "devdocs/meta.md",
        "devdocs/subarrays.md",
        "devdocs/isbitsunionarrays.md",
        "devdocs/sysimg.md",
        "devdocs/pkgimg.md",
        "devdocs/trim.md",
        "devdocs/llvm-passes.md",
        "devdocs/llvm.md",
        "devdocs/stdio.md",
        "devdocs/boundscheck.md",
        "devdocs/locks.md",
        "devdocs/scheduler-wakeup.md",
        "devdocs/offset-arrays.md",
        "devdocs/require.md",
        "devdocs/inference.md",
        "devdocs/ssair.md",
        "devdocs/EscapeAnalysis.md",
        "devdocs/aot.md",
        "devdocs/gc-sa.md",
        "devdocs/gc.md",
        "devdocs/gc-mmtk.md",
        "devdocs/jit.md",
        "devdocs/builtins.md",
        "devdocs/precompile_hang.md",
        "devdocs/compiler_changes.md",
    ],
    "Developing/debugging Julia's C code" => [
        "devdocs/backtraces.md",
        "devdocs/debuggingtips.md",
        "devdocs/valgrind.md",
        "devdocs/gc-debug.md",
        "devdocs/external_profilers.md",
        "devdocs/sanitizers.md",
        "devdocs/probes.md",
    ],
    "Building Julia" => [
        "devdocs/build/build.md",
        "devdocs/build/linux.md",
        "devdocs/build/macos.md",
        "devdocs/build/windows.md",
        "devdocs/build/freebsd.md",
        "devdocs/build/arm.md",
        "devdocs/build/riscv.md",
        "devdocs/build/distributing.md",
    ],
    "Contributor's Guide" => [
        "devdocs/contributing/code-changes.md",
        "devdocs/contributing/tests.md",
        "devdocs/contributing/documentation.md",
        "devdocs/contributing/jldoctests.md",
        "devdocs/contributing/patch-releases.md",
        "devdocs/contributing/formatting.md",
        "devdocs/contributing/git-workflow.md",
        "devdocs/contributing/aiagents.md"
    ],
    "Agentic Devdocs" => [
        "Index" => "devdocs/agents/README.md",
        "Agent Skills" => AgentSkillDocs,
    ]
]


if render_pdf
const PAGES = [
    "Manual" => ["index.md", Manual...],
    "Base" => BaseDocs,
    "Standard Library" => StdlibDocs,
    # Add "Release Notes" to devdocs
    "Developer Documentation" => [DevDocs..., hide("NEWS.md")],
]
else
const PAGES = [
    "Julia Documentation" => "index.md",
    hide("NEWS.md"),
    "Manual" => Manual,
    "Base" => BaseDocs,
    "Standard Library" => StdlibDocs,
    "Developer Documentation" => DevDocs,
]
end

const use_revise = "revise=true" in ARGS
if use_revise
    Pkg.activate(joinpath(@__DIR__, "..", "deps", "jlutilities", "revise"))
    Pkg.instantiate()
end
function maybe_revise(ex)
    use_revise || return ex
    STDLIBS = filter!(x -> isfile(joinpath(STDLIB_DIR, x, "src", "$(x).jl")), readdir(STDLIB_DIR))
    return quote
        $ex
        using Revise
        const STDLIBS = $STDLIBS
        union!(Revise.stdlib_names, Symbol.(STDLIBS))
        Revise.track(Core.Compiler)
        Revise.track(Base)
        for (id, mod) in Base.loaded_modules
            if id.name in STDLIBS
                Revise.track(mod)
            end
        end
        Revise.revise()
    end
end

for stdlib in STDLIB_DOCS
    @eval using $(stdlib.stdlib)
    # All standard library modules get `using $STDLIB` as their global
    DocMeta.setdocmeta!(
        Base.root_module(Base, stdlib.stdlib),
        :DocTestSetup,
        maybe_revise(:(using $(stdlib.stdlib)));
        recursive=true,
    )
end
# Docstrings record where their source file was when Julia was built. An installed Julia is usually
# somewhere else, and Documenter leaves out the source link if the file does not exist. The julia that
# runs this may also have its own standard libraries, but the remotes above are those of STDLIB_DIR.
for stdlib in STDLIB_DOCS, mod in Documenter.submodules(Base.root_module(Base, stdlib.stdlib))
    for multidoc in values(Docs.meta(mod)), docstr in values(multidoc.docs)
        path = Base.fixup_stdlib_path(docstr.data[:path])
        docstr.data[:path] = normpath(replace(path, Sys.STDLIB => STDLIB_DIR))
    end
end
# A few standard libraries need more than just the module itself in the DocTestSetup.
# This overwrites the existing ones from above though, hence the warn=false.
DocMeta.setdocmeta!(
    Dates,
    :DocTestSetup,
    maybe_revise(:(using Dates; using Dates: Timestamp));
    recursive=true, warn=false,
)
DocMeta.setdocmeta!(
    SparseArrays,
    :DocTestSetup,
    maybe_revise(:(using SparseArrays, LinearAlgebra));
    recursive=true, warn=false,
)
if Base.USE_GPL_LIBS
    DocMeta.setdocmeta!(
        SuiteSparse,
        :DocTestSetup,
        maybe_revise(:(using SuiteSparse, SparseArrays, LinearAlgebra));
        recursive=true, warn=false,
    )
end
DocMeta.setdocmeta!(
    UUIDs,
    :DocTestSetup,
    maybe_revise(:(using UUIDs, Random));
    recursive=true, warn=false,
)
DocMeta.setdocmeta!(
    Pkg,
    :DocTestSetup,
    maybe_revise(:(using Pkg, Pkg.Artifacts));
    recursive=true, warn=false,
)
DocMeta.setdocmeta!(
    Base,
    :DocTestSetup,
    maybe_revise(:(;;));
    recursive=true,
)
DocMeta.setdocmeta!(
    Base.BinaryPlatforms,
    :DocTestSetup,
    maybe_revise(:(using Base.BinaryPlatforms));
    recursive=true, warn=false,
)

const format = if render_pdf
    Documenter.LaTeX(
        platform = "texplatform=docker" in ARGS ? "docker" : "native"
    )
else
    Documenter.HTML(
        prettyurls = ("deploy" in ARGS),
        canonical = ("deploy" in ARGS) ? "https://docs.julialang.org/en/v1/" : nothing,
        assets = [
            "assets/julia-manual.css",
            "assets/julia.ico",
        ],
        analytics = ("deploy" in ARGS) ? "UA-28835595-6" : "",
        collapselevel = 1,
        sidebar_sitename = false,
        ansicolor = true,
        size_threshold = 800 * 2^10, # 800 KiB
        size_threshold_warn = 200 * 2^10, # the manual has quite a few large pages, so we warn at 200+ KiB only
        inventory_version = VERSION,
    )
end

# Pkg has its own manual.
const CHECKDOCS_IGNORED_MODULES = Module[Pkg]

const output_path = joinpath(buildrootdoc, "_build", (render_pdf ? "pdf" : "html"), "en")
doc = makedocs(
    source    = joinpath(buildrootdoc, "src"),
    build     = output_path,
    modules   = [Main, Base, Core, [Base.root_module(Base, stdlib.stdlib) for stdlib in STDLIB_DOCS]...],
    clean     = true,
    doctest   = ("doctest=fix" in ARGS) ? (:fix) : ("doctest=only" in ARGS) ? (:only) : ("doctest=true" in ARGS) ? true : false,
    linkcheck = "linkcheck=true" in ARGS,
    linkcheck_ignore = ["https://bugs.kde.org/show_bug.cgi?id=136779"], # fails to load from nanosoldier?
    checkdocs = :public,
    checkdocs_ignored_modules = CHECKDOCS_IGNORED_MODULES,
    warnonly  = :missing_docs, # the count is checked below instead
    format    = format,
    sitename  = "The Julia Language",
    authors   = "The Julia Project",
    pages     = PAGES,
    remotes   = documenter_stdlib_remotes,
    meta      = Dict(:DocTestSyntax => VERSION),
    debug     = true, # makes makedocs return the Document for the check below
)

# Let the manual that comes with Julia work without a network (JuliaLang/julia#19354)
if !render_pdf && doc.user.doctest ∉ (:fix, :only)
    try
        CDNJS.bundle(output_path; deploy = "deploy" in ARGS, fix = "cdnjs=fix" in ARGS)
    catch
        # `make install` takes the manual for finished if this file exists
        Base.rm(joinpath(output_path, "index.html"))
        rethrow()
    end
end

# Update this when the number of public docstrings missing from the manual changes.
const known_missing_from_manual = 318

# Documenter skips a docstring if its name is not public in the module where the docstring is
# written. Find the public names that are missing from the manual, but skipped because they are
# only documented in another module, for example in `Base.BaseDocs` (base/docs/basedocs.jl).
function missing_names_documented_elsewhere(doc)
    modules = setdiff(doc.blueprint.modules, Documenter.submodules(CHECKDOCS_IGNORED_MODULES))
    public = Set(Docs.Binding(mod, name) for mod in modules for name in names(mod))
    documented = Set(binding for mod in modules for binding in keys(Docs.meta(mod)))
    checked = keys(Documenter.allbindings(:public, modules))
    in_manual = Set(object.binding for object in keys(doc.internal.objects) if Documenter.is_canonical(object))
    return setdiff(intersect(public, documented), checked, in_manual)
end

# Documenter skips the document checks when only running doctests.
if doc.user.doctest ∉ (:fix, :only)
    # The list was already logged during `makedocs`; only the count is needed here.
    missing_from_manual = with_logger(NullLogger()) do
        Documenter.missingdocs(doc)
    end
    documented_elsewhere = missing_names_documented_elsewhere(doc)
    if !isempty(documented_elsewhere)
        @warn "$(length(documented_elsewhere)) public names that are documented in another module \
            are not included in the manual:\n\n    $(join(sort!(string.(documented_elsewhere)), "\n    "))"
        missing_from_manual += length(documented_elsewhere)
    end
    if missing_from_manual > known_missing_from_manual
        error("""
            $(missing_from_manual - known_missing_from_manual) public docstring(s) are not included in the manual \
            (expected $known_missing_from_manual, found $missing_from_manual). See the warnings above \
            for the full list, and add the new ones to the manual.""")
    elseif missing_from_manual < known_missing_from_manual
        error("""
            The number of public docstrings missing from the manual has decreased from \
            $known_missing_from_manual to $missing_from_manual. Update `known_missing_from_manual` \
            in doc/make.jl to $missing_from_manual.""")
    end
end

# Update URLs to external stdlibs (JuliaLang/julia#43199)
for (root, _, files) in walkdir(output_path), file in joinpath.(root, files)
    endswith(file, ".html") || continue
    local str
    str = read(file, String)
    # Index page links, update
    #   https://github.com/JuliaLang/julia/blob/master/stdlib/${STDLIB_NAME}-${STDLIB_COMMIT}/path/to.md
    # to
    #   https://github.com/JuliaLang/${STDLIB_NAME}.jl/blob/master/docs/src/index.md
    str = replace(str, r"https://github.com/JuliaLang/julia/blob/master/stdlib/(.*)-\w{40}/(.*\.md)" =>
                       s"https://github.com/JuliaLang/\1.jl/blob/master/\2")
    # Link to source links, update
    #   https://github.com/JuliaLang/julia/blob/${JULIA_COMMIT}/stdlib/${STDLIB_NAME}-${STDLIB_COMMIT}/path/to.jl#${LINES}
    # to
    #   https://github.com/JuliaLang/${STDLIB_NAME}.jl/blob/${STDLIB_COMMIT}/path/to.jl#${LINES}
    str = replace(str, r"https://github\.com/JuliaLang/julia/blob/\w{40}/stdlib/(.*)-(\w{40})/(.*\.jl#L\d+(?:-L\d+)?)" =>
                       s"https://github.com/JuliaLang/\1.jl/blob/\2/\3")
    # Some stdlibs are not hosted by JuliaLang
    str = replace(str, r"(https://github\.com)/JuliaLang/(ArgTools\.jl/blob)" => s"\1/JuliaIO/\2")
    str = replace(str, r"(https://github\.com)/JuliaLang/(LibCURL\.jl/blob)" => s"\1/JuliaWeb/\2")
    str = replace(str, r"(https://github\.com)/JuliaLang/(SHA\.jl/blob)" => s"\1/JuliaCrypto/\2")
    str = replace(str, r"(https://github\.com)/JuliaLang/(Tar\.jl/blob)" => s"\1/JuliaIO/\2")
    # Write back to the file
    write(file, str)
end

# Define our own DeployConfig
struct BuildBotConfig <: Documenter.DeployConfig end
Documenter.authentication_method(::BuildBotConfig) = Documenter.HTTPS
Documenter.authenticated_repo_url(::BuildBotConfig) = "https://github.com/JuliaLang/docs.julialang.org.git"
function Documenter.deploy_folder(::BuildBotConfig; devurl, repo, branch, kwargs...)
    if !haskey(ENV, "DOCUMENTER_KEY")
        @info "Unable to deploy the documentation: DOCUMENTER_KEY missing"
        return Documenter.DeployDecision(; all_ok=false)
    end
    release = match(r"^release-([0-9]+\.[0-9]+)$", Base.GIT_VERSION_INFO.branch)
    if Base.GIT_VERSION_INFO.tagged_commit
        # Strip extra pre-release info (1.5.0-rc2.0 -> 1.5.0-rc2)
        ver = VersionNumber(VERSION.major, VERSION.minor, VERSION.patch,
            isempty(VERSION.prerelease) ? () : (VERSION.prerelease[1],))
        subfolder = "v$(ver)"
        return Documenter.DeployDecision(; all_ok=true, repo, branch, subfolder)
    elseif Base.GIT_VERSION_INFO.branch == "master"
        return Documenter.DeployDecision(; all_ok=true, repo, branch, subfolder=devurl)
    elseif !isnothing(release)
        # If this is a non-tag build from a release-* branch, we deploy them as dev docs into the
        # appropriate vX.Y-dev subdirectory.
        return Documenter.DeployDecision(; all_ok=true, repo, branch, subfolder="v$(release[1])-dev")
    end
    @info """
    Unable to deploy the documentation: invalid GIT_VERSION_INFO
    GIT_VERSION_INFO.tagged_commit: $(Base.GIT_VERSION_INFO.tagged_commit)
    GIT_VERSION_INFO.branch: $(Base.GIT_VERSION_INFO.branch)
    """
    return Documenter.DeployDecision(; all_ok=false)
end

const devurl = "v$(VERSION.major).$(VERSION.minor)-dev"

# Hack to make rc docs visible in the version selector
struct Versions versions end
Documenter.determine_deploy_subfolder(deploy_decision, ::Versions) = deploy_decision.subfolder
function Documenter.Writers.HTMLWriter.expand_versions(dir::String, v::Versions)
    # Find all available docs
    available_folders = readdir(dir)
    cd(() -> filter!(!islink, available_folders), dir)
    filter!(x -> occursin(Base.VERSION_REGEX, x), available_folders)

    versions = copy(v.versions)

    # `versions.js` is regenerated by every deployment, including tagged builds and
    # builds from `release-*` branches, so the development entry must not be derived
    # from the version that happens to be building (that would make e.g. a 1.13.0-rc
    # build replace the `v1.14-dev` entry with `v1.13-dev`). Instead, always point it
    # at the highest `-dev` folder available, i.e. the docs built from master.
    isdev(x) = (p = VersionNumber(x).prerelease; !isempty(p) && p[1] == "dev")
    dev_folders = filter(isdev, available_folders)
    master_version = if isempty(dev_folders)
        maximum(VersionNumber, available_folders)
    else
        master_folder = argmax(VersionNumber, dev_folders)
        versions[end] = master_folder => master_folder
        VersionNumber(master_folder)
    end

    # Look for docs for an "active" prerelease and insert it. It is enough to look at the
    # previous minor release family: if the maximum there still carries prerelease data,
    # then the corresponding release has not happened yet. The `-dev` folders are excluded,
    # as those hold the development docs of a release branch rather than a prerelease.
    prereleases = filter(available_folders) do x
        ver = VersionNumber(x)
        !isdev(x) && ver.major == master_version.major && ver.minor == master_version.minor-1
    end
    if !isempty(prereleases)
        src = argmax(VersionNumber, prereleases)
        if !isempty(VersionNumber(src).prerelease)
            insert!(versions, lastindex(versions), src => src)
        end
    end

    return Documenter.Writers.HTMLWriter.expand_versions(dir, versions)
end

if "deploy" in ARGS
    deploydocs(
        repo = "github.com/JuliaLang/docs.julialang.org.git",
        deploy_config = BuildBotConfig(),
        target = joinpath(buildrootdoc, "_build", "html", "en"),
        dirname = "en",
        devurl = devurl,
        versions = Versions(["v#.#", devurl => devurl]),
        archive = get(ENV, "DOCUMENTER_ARCHIVE", nothing),
    )
else
    @info "Skipping deployment ('deploy' not passed)"
end

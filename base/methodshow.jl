# This file is a part of Julia. License is MIT: https://julialang.org/license

# Method and method table pretty-printing

const empty_sym = Symbol("")
function strip_gensym(sym)
    if sym === :var"#self#" || sym === :var"#unused#"
        return empty_sym
    end
    return Symbol(replace(String(sym), r"^(.*)#(.*#)?\d+$"sa => s"\1"))
end

function argtype_decl(env, n, @nospecialize(sig::DataType), i::Int, nargs, isva::Bool) # -> (argname, argtype)
    t = unwrapva(sig.parameters[min(i, end)])
    if i == nargs && isva
        va = sig.parameters[end]
        if isvarargtype(va) && (!isdefined(va, :N) || !isa(va.N, Int))
            t = va
        else
            ntotal = length(sig.parameters)
            isvarargtype(va) && (ntotal += va.N - 1)
            t = Vararg{t,ntotal-nargs+1}
        end
    end
    if isa(n,Expr)
        n = n.args[1]  # handle n::T in arg list
    end
    n = strip_gensym(n)
    local s
    if n === empty_sym
        s = ""
    else
        s = sprint(show_sym, n)
        t === Any && return s, ""
    end
    if isvarargtype(t)
        if !isdefined(t, :N)
            if unwrapva(t) === Any
                return string(s, "..."), ""
            else
                return s, string_with_env(env, unwrapva(t)) * "..."
            end
        end
        return s, string_with_env(env, "Vararg{", t.T, ", ", t.N, "}")
    end
    return s, string_with_env(env, t)
end

function method_argnames(m::Method)
    argnames = ccall(:jl_uncompress_argnames, Vector{Symbol}, (Any,), m.slot_syms)
    isempty(argnames) && return argnames
    return argnames[1:m.nargs]
end

# `callee` is the index of the argument that is called: 3 for a method of `Core.kwcall` that is
# shown as `f(args...)` instead of `kwcall(kws, f, args...)`
function arg_decl_parts(m::Method, html=false, callee::Int=1)
    tv = Any[]
    sig = move_constructor_wheres(m.sig)
    while isa(sig, UnionAll)
        push!(tv, sig.var)
        sig = sig.body
    end
    file, line = updated_methodloc(m)
    argnames = method_argnames(m)
    if length(argnames) >= m.nargs
        show_env = ImmutableDict{Symbol, Any}()
        for t in tv
            show_env = ImmutableDict(show_env, :unionall_env => t)
        end
        decls = Tuple{String,String}[argtype_decl(show_env, argnames[i], sig, i, m.nargs, m.isva)
                    for i = callee:m.nargs]
        decls[1] = ("", sprint(show_signature_function, unwrapva(sig.parameters[callee]), false, decls[1][1], html,
                               context = show_env))
    else
        decls = Tuple{String,String}[("", "") for _ = callee:length(sig.parameters::SimpleVector)]
    end
    return tv, decls, file, line
end

# NOTE: second argument is deprecated and is no longer used
function kwarg_decl(m::Method, kwtype = nothing; world::UInt=get_world_counter())
    if !(m.sig === Tuple || m.sig <: Tuple{Core.Builtin, Vararg}) # OpaqueClosure or Builtin
        kwtype = typeof(Core.kwcall)
        sig_params = (unwrap_unionall(m.sig)::DataType).parameters
        sig = rewrap_unionall(Tuple{kwtype, NamedTuple, sig_params...}, m.sig)
        kwli = ccall(:jl_methtable_lookup, Any, (Any, UInt), sig, world)
        if kwli === nothing
            # a compiled keyword sorter is specialized on the dispatch (egality)
            # spelling of closed type-valued slots, so retry the lookup with
            # `Type{X}` slots as `Core.TypeEgal{X}`
            new_params = Any[kwtype, NamedTuple]
            changed = false
            for p in sig_params
                if p isa TypeEq
                    tp = type_parameter(p)
                    if tp isa Type && !has_free_typevars(tp)
                        p = Core.TypeEgal{tp}
                        changed = true
                    end
                end
                push!(new_params, p)
            end
            if changed
                sig = rewrap_unionall(Tuple{new_params...}, m.sig)
                kwli = ccall(:jl_methtable_lookup, Any, (Any, UInt), sig, world)
            end
        end
        if kwli !== nothing
            return kwcall_kwarg_decl(kwli::Method)
        end
    end
    return Symbol[]
end

# Whether `sig` is the signature of a call `Core.kwcall(kws, f, args...)`, to which
# `f(args...; kws...)` is lowered, or of a method for such calls
is_kwcall_signature(@nospecialize(sig::Type)) =
    sig <: Tuple{typeof(Core.kwcall), NamedTuple, Any, Vararg}

# The names of the keyword arguments that `kwli`, a method of `Core.kwcall`, accepts
function kwcall_kwarg_decl(kwli::Method)
    slotnames = ccall(:jl_uncompress_argnames, Vector{Symbol}, (Any,), kwli.slot_syms)
    kws = filter(x -> !(x === empty_sym || '#' in string(x)), slotnames[(kwli.nargs + 1):end])
    # ensure the kwarg... is always printed last. The order of the arguments are not
    # necessarily the same as defined in the function
    i = findfirst(x -> endswith(string(x)::String, "..."), kws)
    if i !== nothing
        push!(kws, kws[i])
        deleteat!(kws, i)
    end
    isempty(kws) && push!(kws,  :var"...")
    return kws
end

function show_method_params(io::IO, tv)
    if !isempty(tv)
        print(io, " where ")
        if length(tv) == 1
            show(io, tv[1])
        else
            print(io, "{")
            for i = 1:length(tv)
                if i > 1
                    print(io, ", ")
                end
                x = tv[i]
                show(io, x)
                io = IOContext(io, :unionall_env => x)
            end
            print(io, "}")
        end
    end
end

# In case the line numbers in the source code have changed since the code was compiled,
# allow packages to set a callback function that corrects them.
# (Used by Revise and perhaps other packages.)
# Any function `f` stored here must be consistent with the signature
#    f(m::Method)::Tuple{Union{Symbol,String}, Union{Int32,Int64}}
const methodloc_callback = Ref{Union{Function, Nothing}}(nothing)

# The Compiler, JuliaSyntax and JuliaLowering are included from this data directory of the
# build tree. Like `DATAROOT`, it is relative to the `base` directory there.
const BUILD_SHARE_PATH = normpath(DATAROOT, "julia", "")

function fixup_stdlib_path(path::String)
    # The file defining Base.Sys gets included after this file is included so make sure
    # this function is valid even in this intermediary state
    if isdefined(@__MODULE__, :Sys)
        npath = normpath(path)
        if Sys.BUILD_STDLIB_PATH != Sys.STDLIB
            # BUILD_STDLIB_PATH gets defined in sysinfo.jl
            npath′ = replace(npath, normpath(Sys.BUILD_STDLIB_PATH) => normpath(Sys.STDLIB))
            if npath != npath′
                path = npath′
                npath = normpath(path)
            end
        end
        if startswith(npath, BUILD_SHARE_PATH)
            return abspath(Sys.BINDIR, DATAROOTDIR, "julia", chopprefix(npath, BUILD_SHARE_PATH))
        end
    end
    return path
end

# This function does the method location updating
function updated_methodloc(m::Method)::Tuple{String, Int32}
    file, line = m.file, m.line
    if methodloc_callback[] !== nothing
        try
            file, line = invokelatest(methodloc_callback[], m)::Tuple{Union{Symbol,String}, Union{Int32,Int64}}
        catch
        end
    end
    file = fixup_stdlib_path(string(file))
    return file, Int32(line)
end

functionloc(m::Core.MethodInstance) = functionloc(m.def)

"""
    functionloc(m::Method)

Return a tuple `(filename,line)` giving the location of a `Method` definition.
"""
function functionloc(m::Method)
    file, ln = updated_methodloc(m)
    if ln <= 0
        error("could not determine location of method definition")
    end
    return (find_source_file(file, m.module), ln)
end

"""
    functionloc(f::Function, types)

Return a tuple `(filename,line)` giving the location of a generic `Function` definition.
"""
functionloc(@nospecialize(f), @nospecialize(types)) = functionloc(which(f,types))
functionloc(@nospecialize(argtypes::Union{Tuple, Type{<:Tuple}})) = functionloc(which(argtypes))

function functionloc(@nospecialize(f))
    mt = methods(f)
    if isempty(mt)
        if isa(f, Function)
            error("function has no definitions")
        else
            error("object is not callable")
        end
    end
    if length(mt) > 1
        error("function has multiple methods; please specify a type signature")
    end
    return functionloc(first(mt))
end

function sym_to_string(sym)
    if sym === :var"..."
        return "..."
    end
    s = String(sym)
    if endswith(s, "...")
        return string(sprint(show_sym, Symbol(s[1:end-3])), "...")
    else
        return sprint(show_sym, sym)
    end
end

# default compact view
show(io::IO, m::Method; kwargs...) = show_method(IOContext(io, :compact=>true), m; kwargs...)

show(io::IO, ::MIME"text/plain", m::Method; kwargs...) = show_method(io, m; kwargs...)

# With `unwrap_kwcall`, a method of `Core.kwcall` is shown like the method with keyword arguments
# that it belongs to: as `f(x; a)` instead of `kwcall(::NamedTuple, ::typeof(f), x)`.
function show_method(io::IO, m::Method;
                     modulecolor = :light_black, digit_align_width = 1,
                     print_signature_only::Bool = get(io, :print_method_signature_only, false)::Bool,
                     unwrap_kwcall::Bool = false)
    unwrap_kwcall = unwrap_kwcall && is_kwcall_signature(m.sig)
    tv, decls, file, line = arg_decl_parts(m, false, unwrap_kwcall ? 3 : 1)
    if m.sig <: Tuple{Core.Builtin, Vararg}
        # Builtin
        print(io, m.name, "(...)")
        file = "none"
        line = 0
    else
        print(io, decls[1][2], "(")

        # arguments
        for (i,d) in enumerate(decls[2:end])
            printstyled(io, d[1], color=:light_black)
            if !isempty(d[2])
                print(io, "::")
                print_type_bicolor(io, d[2], color=:bold, inner_color=:normal)
            end
            i < length(decls)-1 && print(io, ", ")
        end

        kwargs = unwrap_kwcall ? kwcall_kwarg_decl(m) : kwarg_decl(m)
        if !isempty(kwargs)
            print(io, "; ")
            for kw in kwargs
                skw = sym_to_string(kw)
                print(io, skw)
                if kw != last(kwargs)
                    print(io, ", ")
                end
            end
        end
        print(io, ")")
        show_method_params(io, tv)
    end

    if !print_signature_only
        if !(get(io, :compact, false)::Bool) # single-line mode
            println(io)
            digit_align_width += 4
        end
        # module & file, re-using function from errorshow.jl
        print_module_path_file(io, parentmodule(m), string(file), line; modulecolor, digit_align_width)
    end
end

function show_method_list_header(io::IO, ms::MethodList, namefmt::Function, modulefmt::Function=identity)
    tn = ms.tn
    name = tn.singletonname
    hasname = isdefined(tn.module, name) &&
              typeof(getfield(tn.module, name)) <: Function
    n = length(ms)
    m = n==1 ? "method" : "methods"
    print(io, "# $n $m")
    sname = string(name)
    namedisplay = namefmt(sname)
    if hasname
        what = (startswith(sname, '@') ?
                    "macro"
               : tn.module === Core && tn.wrapper <: Core.Builtin ?
                    "builtin function"
               : # else
                    "generic function")
        print(io, " for ", what, " ", namedisplay, " from ")

        col = get_stacktrace_color(parentmodule_before_main(tn.module))

        printstyled(io, modulefmt(tn.module), color=col)
    elseif '#' in sname
        print(io, " for anonymous function ", namedisplay)
    elseif iskindtype(tn.wrapper)
        print(io, " for type constructor")
    else
        print(io, " for callable object")
    end
    !iszero(n) && print(io, ":")
end

# Determine the `modulecolor` value to pass to `show_method`
function _modulecolor(method::Method)
    mmt = get_methodtable(method)
    # TODO: this looks like a buggy bit of internal hacking, so disable for now
    return nothing
    if mmt === nothing || mmt.module === parentmodule(method)
        return nothing
    end
    # `mmt` is only particularly relevant for external method tables. Since the primary
    # method table is shared, we now need to distinguish "primary" methods by trying to
    # check if there is a primary `DataType` to identify it with. c.f. how `jl_method_def`
    # would derive this same information (for the name).
    ft = argument_datatypename((unwrap_unionall(method.sig)::DataType).parameters[1])
    if ft === nothing || parentmodule(method) === ft.module !== Core
        return nothing
    end
    m = parentmodule_before_main(method)
    return get_stacktrace_color(m)
end

function show_method_table(io::IO, ms::MethodList, max::Int=-1, header::Bool=true)
    tn = ms.tn
    name = tn.singletonname
    hasname = isdefined(tn.module, name) &&
              typeof(getfield(tn.module, name)) <: Function
    if header
        show_method_list_header(io, ms, str -> "\""*str*"\"")
    end
    n = rest = 0

    last_shown_line_infos = get(io, :last_shown_line_infos, nothing)
    last_shown_line_infos === nothing || empty!(last_shown_line_infos)

    # Showing one hidden method takes no more room than saying that it is hidden.
    max >= 0 && length(ms) == max + 1 && (max += 1)
    digit_align_width = length(string(max > 0 ? max : length(ms)))

    for meth in ms
        if max == -1 || n < max
            n += 1
            println(io)

            print(io, " ", lpad("[$n]", digit_align_width + 2), " ")

            show_method(io, meth; modulecolor=_modulecolor(meth))

            file, line = updated_methodloc(meth)
            if last_shown_line_infos !== nothing
                push!(last_shown_line_infos, (something(find_source_file(file, meth.module), file), line))
            end
        else
            rest += 1
        end
    end
    if rest > 0
        println(io)
        print(io, "... $rest methods not shown")
        if hasname
            print(io, " (use methods($name) to see them all)")
        end
    end
    nothing
end

show(io::IO, ms::MethodList) = show_method_table(io, ms)
show(io::IO, ::MIME"text/plain", ms::MethodList) = show_method_table(io, ms)
show(io::IO, mt::Core.MethodTable) = print(io, mt.module, ".", mt.name, " is a Core.MethodTable with ", length(mt), " methods.")

function inbase(m::Module)
    if m == Base
        true
    else
        parent = parentmodule(m)
        parent === m ? false : inbase(parent)
    end
end
fileurl(file, m=nothing) = let f = find_source_file(file, m); f === nothing ? "" : "file://"*f; end

# The url of a line in a file of the Julia repository
function julia_repo_url(path::AbstractString, line)
    commit = GIT_VERSION_INFO.commit
    # without a commit, this url will only work if we're on a tagged release
    ref = isempty(commit) ? "v$VERSION" : commit
    return "https://github.com/JuliaLang/julia/tree/$ref/$path#L$line"
end

# The url of a line in a file of a standard library, given its path relative to `Sys.STDLIB`
function stdlib_url(path::AbstractString, line)
    Sys.iswindows() && (path = replace(path, '\\' => '/'))
    name = first(eachsplit(path, '/'))
    for (external, repo, commit) in EXTERNAL_STDLIBS
        name == external && return "$repo/tree/$commit$(chopprefix(path, name))#L$line"
    end
    return julia_repo_url("stdlib/$path", line)
end

function url(m::Method)
    M = parentmodule(m)
    (m.file === :null || m.file === :string) && return ""
    file = string(m.file)
    line = m.line
    (line <= 0 || occursin(r"In\[[0-9]+\]"a, file)) && return ""
    Sys.iswindows() && (file = replace(file, '\\' => '/'))
    if inbase(M) || M === Core
        # Files are relative to base/, but the Compiler, JuliaSyntax and JuliaLowering
        # were included from the build's copy of their directories in the repository.
        datadir = DATAROOT * "julia/"
        startswith(file, datadir) && return julia_repo_url(chopprefix(file, datadir), line)
        # An absolute path is that of other code, which was evaluated into this module.
        isabspath(file) || return julia_repo_url("base/$file", line)
    end
    stdlib_dir = joinpath(Sys.STDLIB, "")
    stdlib_file = normpath(fixup_stdlib_path(file))
    if startswith(stdlib_file, stdlib_dir)
        return stdlib_url(chopprefix(stdlib_file, stdlib_dir), line)
    end
    libgit2_id = PkgId(UUID((0x76f85450_5226_5b5a,0x8eaa_529ad045b433)), "LibGit2")
    LibGit2 = maybe_root_module(libgit2_id)
    if LibGit2 isa Module
        try
            d = dirname(file)
            return let file = file
                LibGit2.with(LibGit2.GitRepoExt(d)) do repo
                    LibGit2.with(LibGit2.GitConfig(repo)) do cfg
                        u = LibGit2.get(cfg, "remote.origin.url", "")
                        u = (match(LibGit2.GITHUB_REGEX,u)::AbstractMatch).captures[1]
                        commit = string(LibGit2.head_oid(repo))
                        root = LibGit2.path(repo)
                        path = startswith(file, root) ? file : realpath(file)
                        if startswith(path, root)
                            "https://github.com/$u/tree/$commit"*chopprefix(path, root)*"#L$line"
                        else
                            fileurl(file, M)
                        end
                    end
                end
            end::String
        catch
            # oops, this was a bad idea
        end
    end
    return fileurl(file, M)
end

# Escape text for the content of an HTML element (in an attribute value, `"` has to be escaped too)
htmlescape(s::AbstractString) = replace(s, '&' => "&amp;", '<' => "&lt;", '>' => "&gt;")

function show(io::IO, ::MIME"text/html", m::Method)
    io = nocolor(io) # ANSI escape sequences mean nothing in HTML
    tv, decls, _file, line = arg_decl_parts(m, true)
    sig = unwrap_unionall(m.sig)
    if sig <: Tuple{Core.Builtin, Vararg}
        print(io, htmlescape(string(m.name)), "(...) in ", htmlescape(string(parentmodule(m))))
        return
    end
    print(io, decls[1][2], "(")
    join(
        io,
        String[
            isempty(d[2]) ? htmlescape(d[1]) : string(htmlescape(d[1]), "::<b>", htmlescape(d[2]), "</b>")
            for d in decls[2:end]
        ],
        ", ",
        ", ",
    )
    kwargs = kwarg_decl(m)
    if !isempty(kwargs)
        print(io, "; <i>")
        join(io, map(htmlescape ∘ sym_to_string, kwargs), ", ", ", ")
        print(io, "</i>")
    end
    print(io, ")")
    if !isempty(tv)
        print(io, "<i>", htmlescape(sprint(show_method_params, tv, context=io)), "</i>")
    end
    print(io, " in ", htmlescape(string(parentmodule(m))))
    if line > 0
        file, line = updated_methodloc(m)
        file = htmlescape(file)
        u = replace(htmlescape(url(m)), '"' => "&quot;")
        if isempty(u)
            print(io, " at ", file, ":", line)
        else
            print(io, """ at <a href="$u" target="_blank">""",
                  file, ":", line, "</a>")
        end
    end
end

function show(io::IO, mime::MIME"text/html", ms::MethodList)
    io = nocolor(io)
    show_method_list_header(io, ms, str -> "<b>"*htmlescape(str)*"</b>", htmlescape ∘ string)
    print(io, "<ul>")
    for meth in ms
        print(io, "<li> ")
        show(io, mime, meth)
        print(io, "</li> ")
    end
    print(io, "</ul>")
end

# pretty-printing of AbstractVector{Method}
function show(io::IO, mime::MIME"text/plain", mt::AbstractVector{Method})
    last_shown_line_infos = get(io, :last_shown_line_infos, nothing)
    last_shown_line_infos === nothing || empty!(last_shown_line_infos)
    first = true
    for (i, m) in enumerate(mt)
        first || println(io)
        first = false
        print(io, "[$(i)] ")
        show(io, m)
        file, line = updated_methodloc(m)
        if last_shown_line_infos !== nothing
            push!(last_shown_line_infos, (something(find_source_file(file, m.module), file), line))
        end
    end
    first && summary(io, mt)
    nothing
end

function show(io::IO, mime::MIME"text/html", mt::AbstractVector{Method})
    print(io, htmlescape(sprint(summary, mt, context=io)))
    if !isempty(mt)
        print(io, ":<ul>")
        for d in mt
            print(io, "<li> ")
            show(io, mime, d)
        end
        print(io, "</ul>")
    end
    nothing
end

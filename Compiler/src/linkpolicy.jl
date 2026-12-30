# This file is a part of Julia. License is MIT: https://julialang.org/license

"""
    Compiler.ForeignCallID

The [ID](@ref foreign-call-id) `(owner, k)` of a `ccall`, `cglobal` or `llvmcall` in an
image's code.
"""
struct ForeignCallID
    owner::Union{Method,MethodInstance}
    k::Int
end

# ID of `foreigncall` / `foreignglobal` (if any) or else `nothing`
function foreign_call_id(@nospecialize(x))
    meta = isexpr(x, :foreigncall) ? (x.args[5]::QuoteNode).value :
           isexpr(x, :foreignglobal) && length(x.args) == 2 ? (x.args[2]::QuoteNode).value :
           nothing
    meta isa SimpleVector || return nothing
    return ForeignCallID(meta[1]::Union{Method,MethodInstance}, meta[2]::Int)
end

# `:ccall`, `:cglobal` or `:llvmcall` for a foreign call, or `nothing` for another statement
function foreign_call_kind(@nospecialize(x))
    if isexpr(x, :foreigncall)
        cc = (x.args[5]::QuoteNode).value
        cc isa SimpleVector && (cc = cc[3]) # svec(owner, k, convention)
        cc isa Tuple && (cc = cc[1]) # (cconv, effects, gc_safe[, cancel_guard])
        return cc === :llvmcall ? :llvmcall : :ccall
    end
    isexpr(x, :foreignglobal) && return :cglobal
    return nothing
end

"""
    Compiler.JuliaRuntimeLibrary(name::Symbol)

The library resolved for a `ccall` / `cglobal` access with no explicit library
object. The `name` is a runtime library (`:libjulia_internal` or `:libjulia`)
or else `:executable` or `:default` (as in RTLD_DEFAULT).
"""
struct JuliaRuntimeLibrary
    name::Symbol # :libjulia / :libjulia_internal / :executable / :default
end

"""
    Compiler.ForeignCallInfo(kind, pointer, symbol, library, in_callback = false)

What is known at build time about the symbol of a foreign call(s) matching a given ID,
before any override / redirect by a [`Compiler.LinkPolicy`](@ref).

- `kind`: `:ccall`, `:cglobal` or `:llvmcall`.
- `pointer`: true if a function pointer (non-symbol) `ccall` / `cglobal` form
- `symbol`: the symbol name, or `nothing` if it is only known at runtime
- `library`: if a `Const`, the compile-time-known library object; if a `GlobalRef`,
  the global the library is read from at runtime; a [`Compiler.JuliaRuntimeLibrary`](@ref)
  for foreign symbol targets with no explicit library; or `nothing` if there is no
  library (an `llvmcall` or a function pointer) or the calls with the ID disagree
- `in_callback`: true if the calls with the ID are only in the code that `--trim` compiled for
  the on-load callbacks of `LazyLibrary`s (which run only if their library is loaded)
"""
struct ForeignCallInfo
    kind::Symbol
    pointer::Bool
    symbol::Union{Symbol,Nothing}
    library::Union{Const,GlobalRef,JuliaRuntimeLibrary,Nothing}
    in_callback::Bool
end
ForeignCallInfo(kind::Symbol, pointer::Bool, symbol, library) =
    ForeignCallInfo(kind, pointer, symbol, library, false)

merge(old::ForeignCallInfo, new::ForeignCallInfo) =
    ForeignCallInfo(old.kind, old.pointer, old.symbol === new.symbol ? old.symbol : nothing,
                    old.library === new.library ? old.library : nothing,
                    old.in_callback && new.in_callback)

"""
    Compiler.foreign_calls(code::ImageCode) -> IdDict{Compiler.ForeignCallID,Compiler.ForeignCallInfo}

Map the ID of each `ccall`, `cglobal` and `llvmcall` in `code` to its
[`Compiler.ForeignCallInfo`](@ref).
"""
function foreign_calls(code)
    calls = IdDict{ForeignCallID,ForeignCallInfo}()
    codeinfos = code.codeinfos
    for i = 1:length(codeinfos)
        codeinfos[i] isa CodeInstance || continue # a CodeInfo, or an svec for a ccallable
        in_callback = codeinfos[i] in code.on_load_callback_cis
        src = codeinfos[i + 1]::CodeInfo
        for x in src.code
            kind = foreign_call_kind(x)
            kind === nothing && continue
            id = foreign_call_id(x)
            id === nothing && continue
            info = foreign_call_info(src, x::Expr, in_callback)
            prev = get(calls, id, nothing)
            calls[id] = prev === nothing ? info : merge(prev, info)
        end
    end
    return calls
end

# The ForeignCallInfo of a statement `x` of `src`
function foreign_call_info(src::CodeInfo, x::Expr, in_callback::Bool)
    (spec, kind) = (x.args[1], foreign_call_kind(x))
    if !(spec isa Expr && spec.head === :tuple)
        # function pointer ccall / cglobal
        return ForeignCallInfo(kind, true, nothing, nothing, in_callback)
    end
    name = foreignsymbol_argextype(spec, 1, src)
    symbol = name isa Const && name.val isa Union{Symbol,String} ? Symbol(name.val) : nothing
    if kind === :llvmcall
        if symbol !== nothing
            symbol = Symbol(chopprefix(String(symbol), "extern "))
        end
        return ForeignCallInfo(kind, false, symbol, nothing, in_callback)
    end
    if length(spec.args) == 1 # no explicit library
        library = JuliaRuntimeLibrary(symbol === nothing ? :default :
                      ccall(:jl_foreignsymbol_library, Any, (Any,), symbol)::Symbol)
    else
        lib = foreignsymbol_argextype(spec, 2, src)
        if lib isa Const
            library = lib.val isa Symbol ? Const(String(lib.val)) : lib
        else # a global, which the optimizer may have resolved to its partition
            x = spec.args[2]
            x isa Core.BindingPartition && (x = partition_owner(x).globalref)
            library = x isa GlobalRef ? x : nothing
        end
    end
    return ForeignCallInfo(kind, false, symbol, library, in_callback)
end

"""
    Compiler.LinkPolicy(mode::Symbol, symbol::Union{Symbol,Nothing} = nothing)

Choose how to resolve the symbol of a [`Compiler.ForeignCallID`](@ref). Use `:lazy` for
lookup on first use, `:dynamic` to link against a shared library, or `:static` to link
against a static library. For `:dynamic` and `:static`, pass `symbol` to redirect the
foreign call to another symbol.
"""
struct LinkPolicy
    mode::Symbol
    symbol::Union{Symbol,Nothing}
    function LinkPolicy(mode::Symbol, symbol::Union{Symbol,Nothing} = nothing)
        if !(mode === :lazy || mode === :dynamic || mode === :static)
            throw(ArgumentError("link mode must be `:lazy`, `:dynamic` or `:static`, not $(Base.repr(mode))"))
        end
        if mode === :lazy && symbol !== nothing
            throw(ArgumentError("a `:lazy` link cannot redirect the symbol, to `$symbol`"))
        end
        return new(mode, symbol)
    end
end

function link_symbol(info::ForeignCallInfo, policy::LinkPolicy)
    policy.mode === :lazy && return nothing
    policy.symbol !== nothing && return policy.symbol # override
    return info.symbol
end

# Use `invokelatest`, so that methods of `show` that packages add cannot invalidate the caller
show_id(id::ForeignCallID) = invokelatest(Base.repr, id)::String

# Throw an `ArgumentError` if `link_policy` is invalid for the provided foreign calls
function validate_link_policy(calls::IdDict{ForeignCallID,ForeignCallInfo},
                              link_policy::Vector{Pair{ForeignCallID,LinkPolicy}})
    seen = IdSet{ForeignCallID}()
    modes = IdDict{Symbol,Symbol}()
    for (id, policy) in link_policy
        # Count explicit `:lazy` policies when checking for duplicates.
        if in!(id, seen)
            throw(ArgumentError("`link_policy` has the same foreign call twice: $(show_id(id))"))
        end
        info = get(calls, id, nothing)
        info === nothing && throw(ArgumentError("not a foreign call of the code: $(show_id(id))"))
        if info.kind === :llvmcall
            throw(ArgumentError("`link_policy` cannot link $(show_id(id)): an `llvmcall` is linked by LLVM"))
        end
        if info.pointer
            throw(ArgumentError("`link_policy` cannot link $(show_id(id)): it calls through a pointer"))
        end
        policy.mode === :lazy && continue
        symbol = link_symbol(info, policy)
        if symbol === nothing
            throw(ArgumentError("`link_policy` requires a redirect for $(show_id(id)) because its symbol is only known at runtime"))
        end
        # Check the mode after redirects: two names may redirect to the same symbol.
        mode = get!(modes, symbol, policy.mode)
        if mode !== policy.mode
            throw(ArgumentError("`link_policy` links `$symbol` both `:$mode` and `:$(policy.mode)`"))
        end
    end
    return nothing
end

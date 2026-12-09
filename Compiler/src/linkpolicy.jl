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
    Compiler.ForeignCallInfo(kind, pointer, symbol, library)

What is known at build time about the symbol of a foreign call(s) matching a given ID,
before any override / redirect.

- `kind`: `:ccall`, `:cglobal` or `:llvmcall`.
- `pointer`: true if a function pointer (non-symbol) `ccall` / `cglobal` form
- `symbol`: the symbol name, or `nothing` if it is only known at runtime
- `library`: if a `Const`, the compile-time-known library object; if a `GlobalRef`,
  the global the library is read from at runtime; a [`Compiler.JuliaRuntimeLibrary`](@ref)
  for foreign symbol targets with no explicit library; or `nothing` if there is no
  library (an `llvmcall` or a function pointer) or the calls with the ID disagree
"""
struct ForeignCallInfo
    kind::Symbol
    pointer::Bool
    symbol::Union{Symbol,Nothing}
    library::Union{Const,GlobalRef,JuliaRuntimeLibrary,Nothing}
end

merge(old::ForeignCallInfo, new::ForeignCallInfo) =
    ForeignCallInfo(old.kind, old.pointer, old.symbol === new.symbol ? old.symbol : nothing,
                    old.library === new.library ? old.library : nothing)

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
        src = codeinfos[i + 1]::CodeInfo
        for x in src.code
            kind = foreign_call_kind(x)
            kind === nothing && continue
            id = foreign_call_id(x)
            id === nothing && continue
            info = foreign_call_info(src, x::Expr)
            prev = get(calls, id, nothing)
            calls[id] = prev === nothing ? info : merge(prev, info)
        end
    end
    return calls
end

# The ForeignCallInfo of a statement `x` of `src`
function foreign_call_info(src::CodeInfo, x::Expr)
    (spec, kind) = (x.args[1], foreign_call_kind(x))
    if !(spec isa Expr && spec.head === :tuple)
        # function pointer ccall / cglobal
        return ForeignCallInfo(kind, true, nothing, nothing)
    end
    name = foreignsymbol_argextype(spec, 1, src)
    symbol = name isa Const && name.val isa Union{Symbol,String} ? Symbol(name.val) : nothing
    if kind === :llvmcall
        if symbol !== nothing
            symbol = Symbol(chopprefix(String(symbol), "extern "))
        end
        return ForeignCallInfo(kind, false, symbol, nothing)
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
    return ForeignCallInfo(kind, false, symbol, library)
end

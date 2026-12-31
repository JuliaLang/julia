# This file is a part of Julia. License is MIT: https://julialang.org/license

# The `ccall` function
#
# The signature is turned into the type of a `ForeignSignature`, for which `foreigncall` generates
# the call. Inference does this ahead of time if the signature is constant.

struct ForeignSignature{rettype,argtypes<:Tuple,nreq,cconv} end

function foreign_signature(@nospecialize(cconv), @nospecialize(rettype), @nospecialize(argtypes), nargs::Int)
    @assume_effects :foldable
    isa(argtypes, Tuple) || throw(ArgumentError(isa(rettype, Tuple) ?
        "ccall argument types must be a tuple; try `(T,)` and check if you specified a correct return type" :
        "ccall argument types must be a tuple; try `(T,)`"))
    isa(rettype, Type) || throw(TypeError(:ccall, "return type", Type, rettype))
    has_free_typevars(rettype) && throw(ArgumentError("ccall: return type doesn't correspond to a C type"))
    nreq = 0
    if isa(cconv, Tuple) # from `Expr(:cconv)`
        nreq = cconv[2]::Int
        cconv = cconv[1]
    end
    name = isa(cconv, Tuple) ? cconv[1] : cconv
    (name === :ccall || name === :cdecl || name === :stdcall || name === :fastcall ||
     name === :thiscall || name === :llvmcall) ||
        throw(ArgumentError(LazyString("ccall: invalid calling convention ", name)))
    ntypes = nfields(argtypes)
    va = nothing
    if ntypes > 0 && isvarargtype(argtypes[ntypes])
        va = argtypes[ntypes]
        isdefined(va, :N) && throw(ArgumentError("ccall: the number of variadic arguments cannot be part of the signature"))
        nreq = ntypes -= 1
        nreq == 0 && throw(ArgumentError("C ABI prohibits vararg without one required argument"))
    end
    nargs < ntypes && throw(ArgumentError("more types than arguments for ccall"))
    nargs > ntypes && va === nothing && throw(ArgumentError("more arguments than types for ccall"))
    types = Any[]
    for i in 1:nargs
        T = i <= ntypes ? argtypes[i] : unwrapva(va)
        isvarargtype(T) && throw(ArgumentError("ccall: Vararg not allowed for argument list"))
        isa(T, Type) || throw(TypeError(:ccall, "argument type", Type, T))
        has_free_typevars(T) && throw(ArgumentError(LazyString("ccall: argument ", i, " type doesn't correspond to a C type")))
        push!(types, T)
    end
    return ForeignSignature{rettype,Tuple{types...},nreq,cconv}()
end

# A function's name and library in a form that can be a type parameter, or `nothing` for a
# pointer, or for a library that is some other object
foreign_name(@nospecialize(target)) = nothing
foreign_name(name::Union{Symbol,String}) = foreign_name((name,))
function foreign_name(name::Union{Tuple{Union{Symbol,String}}, Tuple{Union{Symbol,String},Union{Symbol,String}}})
    @assume_effects :foldable
    return length(name) == 1 ? (Symbol(name[1]),) : (Symbol(name[1]), Symbol(name[2]))
end

# The type of the result, for when inference knows the signature but not the name
foreign_result_type(::Type{T}) where {T} = T
foreign_result_type(::Type{Ref{T}}) where {T} = T

# Generates the body of `foreigncall`. This builds the IR directly since lowering may itself call
# `ccall`, for which it would then need to be generated first. For the same reason, nothing here
# may use the `ccall` function.
struct ForeignCallGenerator end
function (::ForeignCallGenerator)(world::UInt, source::Method, @nospecialize(rettype), @nospecialize(argtypes),
                                  @nospecialize(nreq), @nospecialize(cconv), @nospecialize(name), @nospecialize(N),
                                  @nospecialize(types...))
    code = Any[]
    stmt!(@nospecialize(ex)) = (push!(code, ex); Core.SSAValue(length(code)))
    values, roots = Any[], Any[]
    for i in 1:N::Int
        T = fieldtype(argtypes, i)
        arg = stmt!(Expr(:call, GlobalRef(Core, :getfield), Core.SlotNumber(5), i))
        if T !== Any
            arg = stmt!(Expr(:call, GlobalRef(Base, :cconvert), T, arg))
            push!(roots, arg)
        end
        push!(values, arg)
    end
    k = 0
    for i in 1:N::Int
        T = fieldtype(argtypes, i)
        T === Any && continue
        values[i] = stmt!(Expr(:call, GlobalRef(Base, :unsafe_convert), T, roots[k += 1]))
    end
    target = name === nothing ? Core.SlotNumber(4) : Expr(:tuple, Any[QuoteNode(x) for x in name::Tuple]...)
    call = stmt!(Expr(:foreigncall, target, rettype, argtypes.parameters, nreq, QuoteNode(cconv), values..., roots...))
    push!(code, Core.ReturnNode(call))
    ci = @_ccall jl_new_code_info_uninit()::Ref{CodeInfo}
    ci.code = code
    ci.ssavaluetypes = length(code)
    ci.ssaflags = fill(zero(UInt32), length(code))
    ci.debuginfo = Core.DebugInfo(:ccall)
    ci.slotnames = Symbol[Symbol("#self#"), :signature, :name, :ptr, :args]
    ci.slotflags = fill(zero(UInt8), 5)
    ci.nargs = 5
    ci.isva = true
    ci.has_fcall = true
    ci.inlining = 0x01 # `@inline`
    return ci
end

@eval function foreigncall(::ForeignSignature{rettype,argtypes,nreq,cconv}, ::Val{name}, ptr::Ptr{Cvoid},
                           args::Vararg{Any,N}) where {rettype,argtypes,nreq,cconv,name,N}
    $(Expr(:meta, :generated, ForeignCallGenerator()))
    $(Expr(:meta, :generated_only))
end

@constprop :aggressive @inline function foreigncall_dynamic(target, cconv, rettype, argtypes, args::Vararg{Any,N}) where {N}
    sig = foreign_signature(cconv, rettype, argtypes, N)
    name = foreign_name(target)
    name === nothing || return foreigncall(sig, Val(name), C_NULL, args...)::foreign_result_type(rettype)
    cconv === :llvmcall && throw(TypeError(:ccall, "function name", Symbol, target))
    ptr = isa(target, Ptr) ? Ptr{Cvoid}(target) : Core.Intrinsics.cglobal(target, Cvoid)
    return foreigncall(sig, Val(nothing), ptr, args...)
end

@constprop :aggressive @inline Core.ccall(target, rettype, argtypes, args::Vararg{Any,N}) where {N} =
    foreigncall_dynamic(target, :ccall, rettype, argtypes, args...)
@constprop :aggressive @inline Core.ccall(target, cconv::Union{Symbol,Tuple{Any,Int}}, rettype, argtypes, args::Vararg{Any,N}) where {N} =
    foreigncall_dynamic(target, cconv, rettype, argtypes, args...)
@constprop :aggressive @inline Core.ccall(target, ::typeof(llvmcall), rettype, argtypes, args::Vararg{Any,N}) where {N} =
    foreigncall_dynamic(target, :llvmcall, rettype, argtypes, args...)

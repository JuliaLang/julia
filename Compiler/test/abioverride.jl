# This file is a part of Julia. License is MIT: https://julialang.org/license

using Base.Meta
include("irutils.jl")

# In this test, we will manually construct a CodeInstance that specializes the `myplus`
# method on a constant for the second argument and test various interfaces surrounding
# CodeInstances with ABI overrides.
myplus(x::Int, y::Int) = x + y

struct SecondArgConstOverride
    arg2::Int
end

function is_known_call(@nospecialize(x), @nospecialize(func), src::Core.CodeInfo)
    isexpr(x, :call) || return false
    ft = Compiler.argextype(x.args[1], src, Compiler.VarState[])
    return Compiler.singleton_type(ft) === func
end


# Construct a CodeInstance with an ABI override
let world = Base.tls_world_age()
    # Get some inferred source code to give to the compiler
    # Do not look at a CodeInstance here, since those fields are only valid to
    # use while attached to a cache, and are thus invalid to make copies of
    # (since you'd have to have made the copy to insert into the cache before
    # making the original CodeInstance to copy from, which is obviously
    # rather temporally-challenged)
    new_source = only(code_typed(myplus, (Int, Int)))[1]
    mi = new_source.parent
    ## Sanity check
    @assert length(new_source.code) == 2
    add = new_source.code[1]
    @assert is_known_call(add, Core.Intrinsics.add_int, new_source) && add.args[3] == Core.Argument(3)

    ## Replace x + y by x + 1
    add.args[3] = 1

    ## Remove the argument
    resize!(new_source.slotnames, 2)
    resize!(new_source.slotflags, 2)
    new_source.nargs = 2

    # Construct the CodeInstance from the modified CodeInfo data
    global new_ci = Core.CodeInstance(Core.ABIOverride(Tuple{typeof(myplus), Int}, mi),
        #=owner=#SecondArgConstOverride(1), new_source.rettype, Any#=new_source.exctype is missing=#,
        #=inferred_const=#nothing, #=code=#nothing, #=const_flags=#Int32(0),
        new_source.min_world, typemax(UInt), Compiler.encode_effects(Compiler.EFFECTS_TOTAL),
        #=analysis_results=#nothing, new_source.debuginfo, new_source.edges)

    # Poke the CI into the global cache
    # This isn't necessary, but does conveniently give it the mandatory permanent GC-root before calling `invoke`
    ccall(:jl_mi_cache_insert, Cvoid, (Any, Any), mi, new_ci)

    # Poke the source code into the JIT for it
    ccall(:jl_add_codeinsts_to_jit, Cvoid, (Any, Any), Any[new_ci], Any[new_source])

    interp = Compiler.NativeInterpreter(world)
    argtypes = Any[Const(myplus), Const(10)]
    parent = Compiler.IRInterpretationState(interp, new_ci, mi, argtypes, new_source)
    @test first(Compiler.concrete_eval_invoke(interp, new_ci, argtypes, parent)) === nothing
end

@test contains(repr(new_ci), "ABI Overridden")
@test invoke(myplus, new_ci, 10) == 11

# Self-invoking an ABIOverride CodeInstance must call using the overridden ABI,
# and a native-owned ABIOverride invoking its underlying MethodInstance must not
# treat it as a self-invoke.
@noinline abirec(x::Int, y::Int) = x <= 0 ? y : 1 + abirec(x - 1, y)
@noinline abirec_src(x::Int) = x <= 0 ? 10 : 1 + abirec(x - 1, 10)
let
    mi = only(Base.method_instances(abirec, (Int, Int), Base.get_world_counter()))
    src = only(code_typed(abirec_src, (Int,)))[1]
    rec_ci = Core.CodeInstance(Core.ABIOverride(Tuple{typeof(abirec), Int}, mi),
        SecondArgConstOverride(10), src.rettype, Any, nothing, nothing, Int32(0),
        src.min_world, typemax(UInt), UInt32(0), nothing, src.debuginfo, src.edges)
    idx = findfirst(s -> isexpr(s, :invoke), src.code)
    @assert idx !== nothing
    src.code[idx] = Expr(:invoke, rec_ci, abirec, src.code[idx].args[3])
    ccall(:jl_mi_cache_insert, Cvoid, (Any, Any), mi, rec_ci)
    ccall(:jl_add_codeinsts_to_jit, Cvoid, (Any, Any), Any[rec_ci], Any[src])
    @test invoke(abirec, rec_ci, 3) == 13
end

@noinline abinative(x::Int, y::Int) = x + y
@noinline abinative_src(x::Int) = abinative(x, 10)
let
    mi = only(Base.method_instances(abinative, (Int, Int), Base.get_world_counter()))
    src = only(code_typed(abinative_src, (Int,)))[1]
    idx = findfirst(s -> isexpr(s, :invoke), src.code)
    @assert idx !== nothing
    src.code[idx] = Expr(:invoke, mi, abinative, Core.Argument(2), 10)
    global nat_ci = Core.CodeInstance(Core.ABIOverride(Tuple{typeof(abinative), Int}, mi),
        nothing, src.rettype, Any, nothing, nothing, Int32(0),
        src.min_world, typemax(UInt), UInt32(0), nothing, src.debuginfo, src.edges)
    ccall(:jl_add_codeinsts_to_jit, Cvoid, (Any, Any), Any[nat_ci], Any[src])
    @test invoke(abinative, nat_ci, 5) == 15
end

# Invoking a native-owned ABIOverride that needs static parameters at run time
# must dispatch through the CodeInstance rather than its underlying MethodInstance.
@noinline abisp(@nospecialize(x::Vector{T}), y::Int) where {T} = length(x) + y
@noinline abisp_src(@nospecialize(x::Vector{T})) where {T} = length(x) + 10
@noinline abisp_caller(x::Vector) = abisp_src(x)
let
    mi = only(Base.method_instances(abisp, (Vector, Int), Base.get_world_counter()))
    src = only(code_typed(abisp_src, (Vector,)))[1]
    global nat_sp_ci = Core.CodeInstance(Core.ABIOverride(Tuple{typeof(abisp), Vector}, mi),
        nothing, src.rettype, Any, nothing, nothing, Int32(0),
        src.min_world, typemax(UInt), UInt32(0), nothing, src.debuginfo, src.edges)
    ccall(:jl_add_codeinsts_to_jit, Cvoid, (Any, Any), Any[nat_sp_ci], Any[src])
    ir, _ = only(Base.code_ircode(abisp_caller, (Vector,)))
    idx = findfirst(s -> isexpr(s, (:invoke, :call)), ir.stmts.stmt)
    @assert idx !== nothing
    ir.stmts.stmt[idx] = Expr(:invoke, nat_sp_ci, abisp, Core.Argument(2))
    ir.argtypes[1] = Tuple{}
    oc = Core.OpaqueClosure(ir)
    @test oc([1, 2, 3]) == 13
end

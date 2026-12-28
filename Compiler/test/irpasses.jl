# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test
using Base.Meta
using Core.IR

include("setup_Compiler.jl")
include("irutils.jl")

# domsort
# =======

## Test that domsort doesn't mangle single-argument phis (#29262)
let code = Any[
        # block 1
        Expr(:call, :opaque),
        GotoIfNot(Core.SSAValue(1), 10),
        # block 2
        Core.PhiNode(Int32[8], Any[Core.SSAValue(7)]), # <- This phi must not get replaced by %7
        Core.PhiNode(Int32[2, 8], Any[true, false]),
        GotoIfNot(Core.SSAValue(1), 7),
        # block 3
        Expr(:call, :+, Core.SSAValue(3), 1),
        # block 4
        Core.PhiNode(Int32[5, 6], Any[0, Core.SSAValue(6)]),
        Expr(:call, >, Core.SSAValue(7), 10),
        GotoIfNot(Core.SSAValue(8), 3),
        # block 5
        Core.PhiNode(Int32[2, 8], Any[0, Core.SSAValue(7)]),
        ReturnNode(Core.SSAValue(10)),
    ]
    ir = make_ircode(code)
    domtree = Compiler.construct_domtree(ir)
    ir = Compiler.domsort_ssa!(ir, domtree)
    Compiler.verify_ir(ir)
    phi = ir.stmts.stmt[3]
    @test isa(phi, Core.PhiNode) && length(phi.edges) == 1
end

# test that we don't stack-overflow in SNCA with large functions.
let code = Any[]
    N = 2^15
    for i in 1:2:N
        push!(code, Expr(:call, :opaque))
        push!(code, GotoIfNot(Core.SSAValue(i), N+2)) # skip one block
    end
    # all goto here
    push!(code, Expr(:call, :opaque))
    push!(code, ReturnNode(nothing))
    ir = make_ircode(code)
    domtree = Compiler.construct_domtree(ir)
    ir = Compiler.domsort_ssa!(ir, domtree)
    Compiler.verify_ir(ir)
end

# SROA
# ====

using .Compiler: widenconst

is_load_forwarded(src::CodeInfo) = !any(iscall((src, getfield)), src.code)
is_scalar_replaced(src::CodeInfo) =
    is_load_forwarded(src) && !any(iscall((src, setfield!)), src.code) && !any(isnew, src.code)

function is_load_forwarded(@nospecialize(T), src::CodeInfo)
    for i in 1:length(src.code)
        x = src.code[i]
        if iscall((src, getfield), x)
            widenconst(argextype(x.args[1], src)) <: T && return false
        end
    end
    return true
end
function is_scalar_replaced(@nospecialize(T), src::CodeInfo)
    is_load_forwarded(T, src) || return false
    for i in 1:length(src.code)
        x = src.code[i]
        if iscall((src, setfield!), x)
            widenconst(argextype(x.args[1], src)) <: T && return false
        elseif isnew(x)
            widenconst(argextype(SSAValue(i), src)) <: T && return false
        end
    end
    return true
end

struct ImmutableXYZ; x; y; z; end
mutable struct MutableXYZ; x; y; z; end
struct ImmutableOuter{T}; x::T; y::T; z::T; end
mutable struct MutableOuter{T}; x::T; y::T; z::T; end
struct ImmutableRef{T}; x::T; end
Base.getindex(r::ImmutableRef) = r.x
mutable struct SafeRef{T}; x::T; end
Base.getindex(s::SafeRef) = getfield(s, 1)
Base.setindex!(s::SafeRef, x) = setfield!(s, 1, x)

# simple immutability
# -------------------

let src = code_typed1((Any,Any,Any)) do x, y, z
        xyz = ImmutableXYZ(x, y, z)
        xyz.x, xyz.y, xyz.z
    end
    @test is_scalar_replaced(src)
    @test any(src.code) do @nospecialize x
        iscall((src, tuple), x) &&
        x.args[2:end] == Any[#=x=# Core.Argument(2), #=y=# Core.Argument(3), #=z=# Core.Argument(4)]
    end
end
let src = code_typed1((Any,Any,Any)) do x, y, z
        xyz = (x, y, z)
        xyz[1], xyz[2], xyz[3]
    end
    @test is_scalar_replaced(src)
    @test any(src.code) do @nospecialize x
        iscall((src, tuple), x) &&
        x.args[2:end] == Any[#=x=# Core.Argument(2), #=y=# Core.Argument(3), #=z=# Core.Argument(4)]
    end
end

# simple mutability
# -----------------

let src = code_typed1((Any,Any,Any)) do x, y, z
        xyz = MutableXYZ(x, y, z)
        xyz.x, xyz.y, xyz.z
    end
    @test is_scalar_replaced(src)
    @test any(src.code) do @nospecialize x
        iscall((src, tuple), x) &&
        x.args[2:end] == Any[#=x=# Core.Argument(2), #=y=# Core.Argument(3), #=z=# Core.Argument(4)]
    end
end
let src = code_typed1((Any,Any,Any)) do x, y, z
        xyz = MutableXYZ(x, y, z)
        xyz.y = 42
        xyz.x, xyz.y, xyz.z
    end
    @test is_scalar_replaced(src)
    @test any(src.code) do @nospecialize x
        iscall((src, tuple), x) &&
        x.args[2:end] == Any[#=x=# Core.Argument(2), 42, #=x=# Core.Argument(4)]
    end
end
let src = code_typed1((Any,Any,Any)) do x, y, z
        xyz = MutableXYZ(x, y, z)
        xyz.x, xyz.z = xyz.z, xyz.x
        xyz.x, xyz.y, xyz.z
    end
    @test is_scalar_replaced(src)
    @test any(src.code) do @nospecialize x
        iscall((src, tuple), x) &&
        x.args[2:end] == Any[#=z=# Core.Argument(4), #=y=# Core.Argument(3), #=x=# Core.Argument(2)]
    end
end

# uninitialized fields
# --------------------

# safe cases
let src = code_typed1() do
        r = Ref{Any}()
        r[] = 42
        return r[]
    end
    @test is_scalar_replaced(src)
end
let src = code_typed1((Bool,)) do cond
        r = Ref{Any}()
        if cond
            r[] = 42
            return r[]
        else
            r[] = 32
            return r[]
        end
    end
    @test is_scalar_replaced(src)
end
let src = code_typed1((Bool,)) do cond
        r = Ref{Any}()
        if cond
            r[] = 42
        else
            r[] = 32
        end
        return r[]
    end
    @test is_scalar_replaced(src)
end
let src = code_typed1((Bool,Bool,Any,Any,Any)) do c1, c2, x, y, z
        r = Ref{Any}()
        if c1
            if c2
                r[] = x
            else
                r[] = y
            end
        else
            r[] = z
        end
        return r[]
    end
    @test is_scalar_replaced(src)
end

# unsafe cases
let src = code_typed1() do
        r = Ref{Any}()
        return r[]
    end
    @test count(isnew, src.code) == 1
    @test count(iscall((src, getfield)), src.code) == 1
end
let src = code_typed1((Bool,)) do cond
        r = Ref{Any}()
        if cond
            r[] = 42
        end
        return r[]
    end
    # N.B. `r` should be allocated since `cond` might be `false` and then it will be thrown
    @test count(isnew, src.code) == 1
    @test count(iscall((src, setfield!)), src.code) == 1
    @test count(iscall((src, getfield)), src.code) == 1
end
let src = code_typed1((Bool,Bool,Any,Any)) do c1, c2, x, y
        r = Ref{Any}()
        if c1
            if c2
                r[] = x
            end
        else
            r[] = y
        end
        return r[]
    end
    # N.B. `r` should be allocated since `c2` might be `false` and then it will be thrown
    @test count(isnew, src.code) == 1
    @test count(iscall((src, setfield!)), src.code) == 2
    @test count(iscall((src, getfield)), src.code) == 1
end

# aliased load forwarding
# -----------------------
# TODO fix broken examples with EscapeAnalysis

# OK: immutable(immutable(...)) case
let src = code_typed1((Any,Any,Any)) do x, y, z
        xyz = ImmutableXYZ(x, y, z)
        outer = ImmutableOuter(xyz, xyz, xyz)
        outer.x.x, outer.y.y, outer.z.z
    end
    @test !any(src.code) do @nospecialize x
        Meta.isexpr(x, :new)
    end
    @test any(src.code) do @nospecialize x
        iscall((src, tuple), x) &&
        x.args[2:end] == Any[#=x=# Core.Argument(2), #=y=# Core.Argument(3), #=y=# Core.Argument(4)]
    end
end
let src = code_typed1((Any,Any,Any)) do x, y, z
        xyz = ImmutableXYZ(x, y, z)
        # #42831 forms ::PartialStruct(ImmutableOuter{Any}, Any[ImmutableXYZ, ImmutableXYZ, ImmutableXYZ])
        # so the succeeding `getproperty`s are type stable and inlined
        outer = ImmutableOuter{Any}(xyz, xyz, xyz)
        outer.x.x, outer.y.y, outer.z.z
    end
    @test !any(isnew, src.code)
    @test any(src.code) do @nospecialize x
        iscall((src, tuple), x) &&
        x.args[2:end] == Any[#=x=# Core.Argument(2), #=y=# Core.Argument(3), #=y=# Core.Argument(4)]
    end
end

# OK (mostly): immutable(mutable(...)) case
let src = code_typed1((Any,Any,Any)) do x, y, z
        xyz = MutableXYZ(x, y, z)
        t   = (xyz,)
        v = t[1].x
        v, v, v
    end
    @test is_scalar_replaced(src)
end
let src = code_typed1((Any,Any,Any)) do x, y, z
        xyz = MutableXYZ(x, y, z)
        outer = ImmutableOuter(xyz, xyz, xyz)
        outer.x.x, outer.y.y, outer.z.z
    end
    @test is_scalar_replaced(src)
    @test any(src.code) do @nospecialize x
        iscall((src, tuple), x) &&
        x.args[2:end] == Any[#=x=# Core.Argument(2), #=y=# Core.Argument(3), #=y=# Core.Argument(4)]
    end
end
let # this is a simple end to end test case, which demonstrates allocation elimination
    # by handling `mutable[RefValue{String}](immutable[Tuple](...))` case correctly
    # NOTE this test case isn't so robust and might be subject to future changes of the broadcasting implementation,
    # in that case you don't really need to stick to keeping this test case around
    simple_sroa(s) = broadcast(identity, Ref(s))
    let src = code_typed1(simple_sroa, (String,))
        @test is_scalar_replaced(src)
    end
    s = Base.inferencebarrier("julia")::String
    simple_sroa(s)
    # NOTE don't hard-code `"julia"` in `@allocated` clause and make sure to execute the
    # compiled code for `simple_sroa`, otherwise everything can be folded even without SROA
    @test @allocated(simple_sroa(s)) == 0
end
let # FIXME: some nested example
    src = code_typed1((Int,)) do x
        Ref(Ref(x))[][]
    end
    @test_broken is_scalar_replaced(src)

    src = code_typed1((Int,)) do x
        Ref(Ref(Ref(Ref(Ref(Ref(Ref(Ref(Ref(Ref((x)))))))))))[][][][][][][][][][]
    end
    @test_broken is_scalar_replaced(src)
end

# FIXME: immutable(mutable(...)) case
let src = code_typed1((Any,Any,Any)) do x, y, z
        xyz = ImmutableXYZ(x, y, z)
        outer = MutableOuter(xyz, xyz, xyz)
        outer.x.x, outer.y.y, outer.z.z
    end
    @test_broken !any(isnew, src.code)
end
# FIXME: mutable(mutable(...)) case
let src = code_typed1((Any,Any,Any)) do x, y, z
        xyz = MutableXYZ(x, y, z)
        outer = MutableOuter(xyz, xyz, xyz)
        outer.x.x, outer.y.y, outer.z.z
    end
    @test_broken !any(isnew, src.code)
end

# A field that `new` has no value for throws only if it contains a reference
struct MissingField{T}
    x
    y::T
    z::Type{Union{}} # stored inline, but neither a `Union` nor a `DataType`
    MissingField{T}(x) where T = new{T}(x)
end
let throws(args...) = any(x -> isexpr(x, :throw_undef_if_not), get_code(args...))
    y(::Type{T}, x) where T = MissingField{T}(x).y
    z(x) = MissingField{Int}(x).z
    @test throws(y, (Type{Any}, Any))
    @test throws(y, (Type{Some{Any}}, Any))
    @test !throws(y, (Type{Union{Nothing,Int}}, Any))
    @test !throws(y, (Type{Some{Union{Nothing,Int}}}, Any))
    @test !throws(y, (Type, Any)) # the type of the field is only known at run time
    @test !throws(z, (Any,))
end

let # should work with constant globals
    # immutable case
    # --------------
    src = @eval Module() begin
        const REF_FLD = :x
        struct ImmutableRef{T}
            x::T
        end

        code_typed((Int,)) do x
            r = ImmutableRef{Int}(x) # should be eliminated
            x = getfield(r, REF_FLD) # should be eliminated
            return sin(x)
        end |> only |> first
    end
    @test count(iscall((src, getfield)), src.code) == 0
    @test count(isnew, src.code) == 0

    # mutable case
    # ------------
    src = @eval Module() begin
        const REF_FLD = :x
        code_typed() do
            r = Ref{Int}(42) # should be eliminated
            x = getfield(r, REF_FLD) # should be eliminated
            return sin(x)
        end |> only |> first
    end
    @test count(iscall((src, getfield)), src.code) == 0
    @test count(isnew, src.code) == 0
end

# don't SROA statement that may throw
# https://github.com/JuliaLang/julia/issues/48067
function issue48067(a::Int, b)
   r = Ref(a)
   try
       setfield!(r, :x, b)
       nothing
   catch err
       getfield(r, :x)
   end
end
let src = code_typed1(issue48067, (Int,String))
    @test any(iscall((src, setfield!)), src.code)
end
@test issue48067(42, "julia") == 42

# should work nicely with inlining to optimize away a complicated case
# adapted from http://wiki.luajit.org/Allocation-Sinking-Optimization#implementation%5B
struct Point
    x::Float64
    y::Float64
end
#=@inline=# add(a::Point, b::Point) = Point(a.x + b.x, a.y + b.y)
function compute_points()
    a = Point(1.5, 2.5)
    b = Point(2.25, 4.75)
    for i in 0:(100000000-1)
        a = add(add(a, b), b)
    end
    a.x, a.y
end
let src = code_typed1(compute_points)
    @test !any(isnew, src.code)
end

# preserve elimination
# --------------------

function ispreserved(@nospecialize(x))
    return function (@nospecialize(stmt),)
        if Meta.isexpr(stmt, :foreigncall)
            nccallargs = length(stmt.args[3]::Core.SimpleVector)
            for pidx = (6+nccallargs):length(stmt.args)
                if stmt.args[pidx] === x
                    return true
                end
            end
        end
        return false
    end
end

let src = code_typed1((String,)) do s
        ccall(:some_ccall, Cint, (Ptr{String},), Ref(s))
    end
    @test count(isnew, src.code) == 0
    @test any(ispreserved(#=s=#Core.Argument(2)), src.code)
end

# if the mutable struct is directly used, we shouldn't eliminate it
let src = code_typed1() do
        a = MutableXYZ(-512275808,882558299,-2133022131)
        b = Int32(42)
        ccall(:some_ccall, Cvoid, (MutableXYZ, Int32), a, b)
        return a.x
    end
    @test count(isnew, src.code) == 1
end

# should eliminate allocation whose address isn't taken even if it has uninitialized field(s)
mutable struct BadRef
    x::String
    y::String
    BadRef(x) = new(x)
end
Base.cconvert(::Type{Ptr{BadRef}}, a::String) = BadRef(a)
Base.unsafe_convert(::Type{Ptr{BadRef}}, ar::BadRef) = Ptr{BadRef}(pointer_from_objref(ar.x))
let src = code_typed1((String,)) do s
        ccall(:jl_breakpoint, Cvoid, (Ptr{BadRef},), s)
    end
    @test count(isnew, src.code) == 0
    @test any(ispreserved(#=s=#Core.Argument(2)), src.code)
end

# isdefined elimination
# ---------------------

let src = code_typed1((Any,)) do a
        r = Ref{Any}()
        r[] = a
        if isassigned(r)
            return r[]
        end
        return nothing
    end
    @test is_scalar_replaced(src)
end

let src = code_typed1((Bool, Any,)) do cnd, a
        r = Ref{Any}()
        if cnd
            r[] = a # this `setfield!` shouldn't be eliminated
        end
        return isassigned(r)
    end
    @test count(isnew, src.code) == 1
    @test count(iscall((src, setfield!)), src.code) == 1
end

callit(f, args...) = f(args...)
function isdefined_elim()
    local arr::Vector{Any}
    callit() do
        arr = Any[]
    end
    return arr
end
let src = code_typed1(isdefined_elim)
    @test count(isisdefined, src.code) == 0
end
@test isdefined_elim() == Any[]

function abmult(r::Int, x0)
    if r < 0
        r = -r
    end
    f = x -> x * r
    return @inline f(x0)
end
let src = code_typed1(abmult, (Int,Int))
    @test is_scalar_replaced(src)
end
@test abmult(-3, 3) == 9

function abmult2(r0::Int, x0)
    r::Int = r0
    if r < 0
        r = -r
    end
    f = x -> x * r
    return f(x0)
end
let src = code_typed1(abmult2, (Int,Int))
    @test is_scalar_replaced(src)
end
@test abmult2(-3, 3) == 9

# comparison lifting
# ==================

let # lifting `===` through PhiNode
    src = code_typed1((Bool,Int,)) do c, x
        y = c ? x : nothing
        y === nothing # => ϕ(false, true)
    end
    @test count(iscall((src, ===)), src.code) == 0

    # should optimize away the iteration protocol
    src = code_typed1((Int,)) do n
        s = 0
        for i in 1:n
            s += i
        end
        s
    end
    @test !any(src.code) do @nospecialize x
        iscall((src, ===), x) && argextype(x.args[2], src) isa Union
    end
end

let # lifting `===` through Core.ifelse
    src = code_typed1((Bool,Int,)) do c, x
        y = Core.ifelse(c, x, nothing)
        y === nothing # => Core.ifelse(c, false, true)
    end
    @test count(iscall((src, ===)), src.code) == 0
end

let # lifting `isa` through PhiNode
    src = code_typed1((Bool,Int,)) do c, x
        y = c ? x : nothing
        isa(y, Int) # => ϕ(true, false)
    end
    @test count(iscall((src, isa)), src.code) == 0

    src = code_typed1((Int,)) do n
        s = 0
        itr = 1:n
        st = iterate(itr)
        while !isa(st, Nothing)
            i, st = itr
            s += i
            st = iterate(itr, st)
        end
        s
    end
    @test !any(src.code) do @nospecialize x
        iscall((src, isa), x) && argextype(x.args[2], src) isa Union
    end
end

let # lifting `isa` through Core.ifelse
    src = code_typed1((Bool,Int,)) do c, x
        y = Core.ifelse(c, x, nothing)
        isa(y, Int) # => Core.ifelse(c, true, false)
    end
    @test count(iscall((src, isa)), src.code) == 0
end

# lifting `isa` to the elements of `tuple` calls, which are not needed then (#42007)
let IF = Union{Int,Float64}
    src = code_typed1((Bool,IF,IF,Float64)) do c, x, y, z
        a, b = c ? (x, z) : (z, y)
        a + b
    end
    @test count(iscall((src, tuple)), src.code) == 0

    # more than one element decides, and a leaf that is not a tuple
    src = code_typed1((Bool,Bool,IF,IF)) do c, d, x, y
        isa(c ? (x, y) : d ? (y, x) : nothing, Tuple{Int,Float64})
    end
    @test count(iscall((src, tuple)), src.code) == 0

    src = code_typed1((Vector{Float64},Int,Int)) do xs, lo, hi
        for x in xs
            lo, hi = x < lo ? (x, hi) : x > hi ? (lo, x) : (lo, hi)
        end
        lo + hi
    end
    @test !any(src.code) do @nospecialize x
        iscall((src, tuple), x) && argextype(x.args[2], src) isa Union
    end

    # a tuple at the end of a block that turns out to be dead
    src = code_typed1((Bool,IF)) do c, x
        r = Ref(true)
        isa(c ? nothing : r[] ? (x, 1.0) : (Base.inferencebarrier(x)::IF, 1.0), Tuple{Int,Float64})
    end
    @test count(iscall((src, tuple)), src.code) == 0

    # the tuples come after the `isa`
    count_int_float = function (n::Int, x::IF, y::IF)
        t, s = nothing, 0
        for i in 1:n
            s += isa(t, Tuple{Int,Float64})
            t = isodd(i) ? (x, y) : (y, x)
        end
        return s
    end
    ir = first(only(Base.code_ircode(count_int_float, (Int,IF,IF))))
    @test count(iscall((ir, tuple)), ir.stmts.stmt) == 0
    ir.argtypes[1] = Tuple{}
    let f = Core.OpaqueClosure(ir)
        @test (f(4, 1, 2.0), f(4, 2.0, 1), f(4, 1, 2), f(4, 1.0, 2.0)) == (2, 1, 0, 0)
    end

    # the type of a tuple does not tell which type an element is
    ir = first(only(Base.code_ircode((Bool,Any)) do c, x
        isa(c ? (x,) : (x, x), Tuple{Type{Int}})
    end))
    ir.argtypes[1] = Tuple{}
    @test Core.OpaqueClosure(ir)(true, Int) === isa(Base.inferencebarrier((Int,)), Tuple{Type{Int}})
end

# `isa` must not be lifted when its second argument may not be a type, since it throws then
lift_isa_nontype(b::Bool, e::Bool) = isa(b ? 1 : 3.0, e ? Union{Int, String} : 1)
let src = code_typed1(lift_isa_nontype, (Bool, Bool))
    @test count(iscall((src, isa)), src.code) == 1
end
@test lift_isa_nontype(true, true)
@test !lift_isa_nontype(false, true)
@test_throws TypeError lift_isa_nontype(true, false)
@test_throws TypeError lift_isa_nontype(false, false)
# nor must the call be removed when inference already knows its result if it returns
isa_maybe_nontype(b::Bool) = isa(1, b ? Int : 1)
let src = code_typed1(isa_maybe_nontype, (Bool,))
    @test count(iscall((src, isa)), src.code) == 1
end
@test isa_maybe_nontype(true)
@test_throws TypeError isa_maybe_nontype(false)
# while `Union{}` is a valid second argument
struct IsaBottomField
    t::Type
end
isa_bottom_field(b::Bool) = 1 isa (b ? IsaBottomField(Int) : IsaBottomField(Union{})).t
@test isa_bottom_field(true)
@test !isa_bottom_field(false)

# a φ-node of a loop can have the lifted comparison itself as a value
function lift_isa_loop(x)
    for _ in 1:3
        x = x isa Bool
    end
    return x
end
function lift_egal_loop(x)
    for _ in 1:3
        x = x === nothing
    end
    return x
end
let src = code_typed1(lift_isa_loop, (Float64,))
    @test count(iscall((src, isa)), src.code) == 0
end
@test lift_isa_loop(2.0)
@test !lift_egal_loop(nothing)

let # lifting `isdefined` through PhiNode
    src = code_typed1((Bool,Some{Int},)) do c, x
        y = c ? x : nothing
        isdefined(y, 1) # => ϕ(true, false)
    end
    @test count(iscall((src, isdefined)), src.code) == 0

    src = code_typed1((Int,)) do n
        s = 0
        itr = 1:n
        st = iterate(itr)
        while isdefined(st, 2)
            i, st = itr
            s += i
            st = iterate(itr, st)
        end
        s
    end
    @test !any(src.code) do @nospecialize x
        iscall((src, isdefined), x) && argextype(x.args[2], src) isa Union
    end
end

let # lifting `isdefined` through Core.ifelse
    src = code_typed1((Bool,Some{Int},)) do c, x
        y = Core.ifelse(c, x, nothing)
        isdefined(y, 1) # => Core.ifelse(c, true, false)
    end
    @test count(iscall((src, isdefined)), src.code) == 0
end

# in a loop, the comparison can compare its own last result
for (init, compare) in (
        (1, :(z isa Int)),
        (nothing, :(z === nothing)),
        (Some(1), :(isdefined(z, :value))),
        (1, :(Core.ifelse(n > 3, 1, z isa Int))))
    f = @eval function (n::Int)
        z = $init
        for _ in 1:n
            z = $compare
        end
        return z
    end
    ir = first(only(Base.code_ircode(f, (Int,))))
    ir.argtypes[1] = Tuple{}
    @test map(Core.OpaqueClosure(ir), 0:3) == [init, true, false, false]
end

mutable struct Foo30594; x::Float64; end
Base.copy(x::Foo30594) = Foo30594(x.x)
function add!(p::Foo30594, off::Foo30594)
    p.x += off.x
    return p
end
Base.:(+)(a::Foo30594, b::Foo30594) = add!(copy(a), b)

let results = Float64[]
    @noinline use30594(x) = push!(results, x.x); nothing
    function foo30594(cnt::Int, dx::Int)
        step = Foo30594(dx)
        curr = step + Foo30594(1)
        for i in 1:cnt
            use30594(curr)
            curr = curr + step
        end
        nothing
    end

    foo30594(4, -1)
    @test results == [0.0, -1.0, -2.0, -3.0]
end

# Issue #29983
# This one is a bit hard to trigger, but the key is to create a case
# where SROA needs to introduce an intermediate type-unstable phi node
struct Foo29983{T}
    x::Tuple{T}
end
struct Bar29983{S}
    x::S
end
Base.:+(a::T, b::Bar29983{S}) where {T, S} = Bar29983(a + b.x)
Base.:+(a::Bar29983{S}, b::T) where {T, S} = b + a
Base.:+(a::Bar29983{S}, b::Bar29983{T}) where {T, S} = Bar29983(a.x + b.x)
Base.:+(a::Foo29983, b::Foo29983) = Foo29983((a.x[1] + b.x[1],))

function f(x::Vector{T}) where {T}
    x1 = Foo29983((x[1],))
    la1 = Foo29983((x[1],))
    f1 = Foo29983((0,))
    for _ in 1:2
        f1 += la1
    end
    return f1
end

@test f([Bar29983(1.0)]).x[1].x == 2.0

# Issue #31139 - Checking for correct number of arguments in getfield elim
let nt = (a=1, b=2)
    blah31139(x) = getfield(x)
    # Shouldn't throw
    @test isa(code_typed(blah31139, Tuple{typeof(nt)}), Array)
    # Should throw
    @test_throws ArgumentError blah31139(nt)
end

# Expr(:new) annotated as PartialStruct
struct FooPartialNew
    x
    y
    global f_partial
    f_partial(x) = new(x, 2).x
end
@test fully_eliminated(f_partial, Tuple{Float64})

# A SSAValue after the compaction line
let code = Any[
        # block 1
        nothing,
        # block 2
        PhiNode(Int32[1, 7], Any[Core.Argument(2), SSAValue(9)]),
        Expr(:call, isa, SSAValue(2), UnionAll),
        GotoIfNot(Core.SSAValue(3), 11),
        # block 3
        nothing,
        nothing,
        PiNode(SSAValue(2), UnionAll),
        Expr(:call, getfield, SSAValue(7), QuoteNode(:body)),
        SSAValue(8), # <-- This SSAValue is the problem.
                     # SROA needs to propagate the old taint when it follows
                     # the phinode here
        GotoNode(2),
        # block 5
        ReturnNode(Core.SSAValue(2)),
    ]
    ssavaluetypes = Any[
        Nothing,
        Any,
        Bool,
        Any,
        Nothing,
        Nothing,
        UnionAll,
        Any,
        Any,
        Any,
        Any
    ]
    slottypes = Any[Any, Any, Any]
    ir = make_ircode(code; ssavaluetypes, slottypes)
    ir = @test_nowarn Compiler.sroa_pass!(ir)
    @test Compiler.verify_ir(ir) === nothing
end

# A lifted Core.ifelse with an eliminated branch (#50276)
let code = Any[
        # block 1
        #=  %1: =# Core.Argument(2),
        # block 2
        #=  %2: =# Expr(:call, Core.ifelse, SSAValue(1), true, missing),
        #=  %3: =# GotoIfNot(SSAValue(2), 11),
        # block 3
        #=  %4: =# PiNode(SSAValue(2), Bool), # <-- This PiNode is the trigger of the bug, since it
                                              #     means that only one branch of the Core.ifelse
                                              #     is lifted.
        #=  %5: =# GotoIfNot(false, 8),
        # block 2
        #=  %6: =# nothing,
        #=  %7: =# GotoNode(8),
        # block 4
        #=  %8: =# PhiNode(Int32[5, 7], Any[SSAValue(4), SSAValue(6)]),
        #               ^-- N.B. This PhiNode also needs to have a Union{ ... } type in order
        #                   for lifting to be performed (it is skipped for e.g. `Bool`)
        #
        #=  %9: =# Expr(:call, isa, SSAValue(8), Missing),
        #= %10: =# ReturnNode(SSAValue(9)),
        # block 5
        #= %11: =# ReturnNode(false),
    ]
    ssavaluetypes = Any[
        Any,
        Union{Missing, Bool},
        Any,
        Bool,
        Any,
        Missing,
        Any,
        Union{Nothing, Bool},
        Bool,
        Any,
        Any
    ]
    slottypes = Any[Any, Any, Any]
    ir = make_ircode(code; ssavaluetypes, slottypes)
    ir = @test_nowarn Compiler.sroa_pass!(ir)
    @test Compiler.verify_ir(ir) === nothing
end

# irinterp removes the edge for `1` from a lifted `PhiNode` that the lifted `Core.ifelse` doesn't select
function lift_ifelse_lost_edge(cond, n)
    a = cond ? 1 : nothing
    b = ifelse(n > 0, a, "abc")
    b === nothing && return 0
    return b isa Int ? 1 : 2
end
@test (n -> lift_ifelse_lost_edge(false, n))(0) == 2

# Issue #31546 - missing widenconst in SROA
function f_31546(x)
    (a, b) = x == "r"  ? (false, false) :
             x == "r+" ? (true, false) :
             x == "w"  ? (true, true) : error()
    return a, b
end
@test f_31546("w") == (true, true)

# Tests for cfg simplification
let src = code_typed(gcd, Tuple{Int, Int})[1].first
    # Test that cfg_simplify doesn't mangle IR on code with loops
    ir = Compiler.inflate_ir(src)
    Compiler.verify_ir(ir)
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)
end

let # Test that CFG simplify combines redundant basic blocks
    code = Any[
        Compiler.GotoNode(2),
        Compiler.GotoNode(3),
        Compiler.GotoNode(4),
        Compiler.GotoNode(5),
        Compiler.GotoNode(6),
        Compiler.GotoNode(7),
        ReturnNode(2)
    ]
    ir = make_ircode(code)
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)
    ir = Compiler.compact!(ir)
    @test length(ir.cfg.blocks) == 1 && Compiler.length(ir.stmts) == 1
end

# Test cfg_simplify in complicated sequences of dropped and merged bbs
using .Compiler: Argument, IRCode, GotoNode, GotoIfNot, ReturnNode, NoCallInfo, BasicBlock, StmtRange, SSAValue
bb_term(ir, bb) = Compiler.getindex(ir, SSAValue(Compiler.last(ir.cfg.blocks[bb].stmts)))[:stmt]

function each_stmt_a_bb(stmts, preds, succs)
    ir = IRCode()
    empty!(ir.stmts.stmt)
    append!(ir.stmts.stmt, stmts)
    empty!(ir.stmts.type); append!(ir.stmts.type, [Any for _ = 1:length(stmts)])
    empty!(ir.stmts.flag); append!(ir.stmts.flag, [0x0 for _ = 1:length(stmts)])
    empty!(ir.stmts.line); append!(ir.stmts.line, [Int32(0) for _ = 1:3length(stmts)])
    empty!(ir.stmts.info); append!(ir.stmts.info, [NoCallInfo() for _ = 1:length(stmts)])
    empty!(ir.cfg.blocks); append!(ir.cfg.blocks, [BasicBlock(StmtRange(i, i), preds[i], succs[i]) for i = 1:length(stmts)])
    empty!(ir.cfg.index);  append!(ir.cfg.index,  [i for i = 2:length(stmts)])
    append!(ir.argtypes, Any[Bool for _ = 1:6])
    Compiler.verify_ir(ir)
    return ir
end

for gotoifnot in (false, true)
    stmts = [
        # BB 1
        GotoIfNot(Argument(1), 8),
        # BB 2
        GotoIfNot(Argument(2), 4),
        # BB 3
        GotoNode(9),
        # BB 4
        GotoIfNot(Argument(3), 10),
        # BB 5
        GotoIfNot(Argument(4), 11),
        # BB 6
        GotoIfNot(Argument(5), 12),
        # BB 7
        GotoNode(13),
        # BB 8
        ReturnNode(1),
        # BB 9
        nothing,
        # BB 10
        nothing,
        # BB 11
        gotoifnot ? GotoIfNot(Argument(6), 13) : GotoNode(13),
        # BB 12
        ReturnNode(2),
        # BB 13
        ReturnNode(3),
    ]
    preds = Vector{Int}[Int[], [1], [2], [2], [4], [5], [6], [1], [3], [4, 9], [5, 10], gotoifnot ? [6,11] : [6], [7, 11]]
    succs = Vector{Int}[[2, 8], [3, 4], [9], [5, 10], [6, 11], [7, 12], [13], Int[], [10], [11], gotoifnot ? [12, 13] : [13], Int[], Int[]]
    ir = each_stmt_a_bb(stmts, preds, succs)
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)

    if gotoifnot
        let term4 = bb_term(ir, 4), term5 = bb_term(ir, 5)
            @test isa(term4, GotoIfNot) && bb_term(ir, term4.dest).val == 3
            @test isa(term5, ReturnNode) && term5.val == 2
        end
    else
        @test length(ir.cfg.blocks) == 10
        let term = bb_term(ir, 3)
            @test isa(term, GotoNode) && bb_term(ir, term.label).val == 3
        end
    end
end

let stmts = [
        # BB 1
        GotoIfNot(Argument(1), 4),
        # BB 2
        GotoIfNot(Argument(2), 5),
        # BB 3
        GotoNode(5),
        # BB 4
        ReturnNode(1),
        # BB 5
        ReturnNode(2)
    ]
    preds = Vector{Int}[Int[], [1], [2], [1], [2, 3]]
    succs = Vector{Int}[[2, 4], [3, 5], [5], Int[], Int[]]
    ir = each_stmt_a_bb(stmts, preds, succs)
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)

    @test length(ir.cfg.blocks) == 4
    terms = map(i->bb_term(ir, i), 1:length(ir.cfg.blocks))
    @test Set(term.val for term in terms if isa(term, ReturnNode)) == Set([1,2])
end

let # Test that CFG simplify doesn't mess up when chaining past return blocks
    code = Any[
        Compiler.GotoIfNot(Compiler.Argument(2), 3),
        Compiler.GotoNode(4),
        ReturnNode(1),
        Compiler.GotoNode(5),
        Compiler.GotoIfNot(Compiler.Argument(2), 7),
        # This fall through block of the previous GotoIfNot
        # must be moved up along with it, when we merge it
        # into the goto 4 block.
        ReturnNode(2),
        ReturnNode(3)
    ]
    ir = make_ircode(code)
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)
    @test length(ir.cfg.blocks) == 5
    ret_2 = ir.stmts.stmt[ir.cfg.blocks[3].stmts[end]]
    @test isa(ret_2, Compiler.ReturnNode) && ret_2.val == 2
end

let # Test that CFG simplify doesn't try to merge every block in a loop into
    # its predecessor
    code = Any[
        # Block 1
        Compiler.GotoNode(2),
        # Block 2
        Compiler.GotoNode(3),
        # Block 3
        Compiler.GotoNode(1)
    ]
    ir = make_ircode(code)
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)
    @test length(ir.cfg.blocks) == 1
end

# `cfg_simplify!` shouldn't error in a presence of `try/catch` block
let ir = Base.code_ircode(; optimize_until="CC: SLOT2REG") do
        v = try
        catch
        end
        v
    end |> only |> first
    Compiler.verify_ir(ir)
    nb = length(ir.cfg.blocks)
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)
    na = length(ir.cfg.blocks)
    @test na < nb
end

# `cfg_simplify!` must keep the `PhiCNode` operand of an upsilon in a block that it merges
# into its successor (here the join block of `x > 0 && ...`, which holds only the
# upsilon of `done = false`)
@noinline upsilon_merged_g(x) = x == 1 ? error("boom") : nothing
@inline function upsilon_merged(x, flag::Bool, r)
    done = true
    try
        x > 0 && upsilon_merged_g(x + 1)
        done = false
        @goto next
        @label next
        upsilon_merged_g(x)
        done = true
    finally
        r[] = done
    end
    return flag
end
let ir = only(Base.code_ircode(upsilon_merged, (Int, Bool, Base.RefValue{Bool})))[1]
    nupsilon_false(ir) = count(s -> s isa UpsilonNode && s.val === false, ir.stmts.stmt)
    @test nupsilon_false(ir) == 1
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)
    @test nupsilon_false(ir) == 1
end
# Inlining a const-propagated callee runs `cfg_simplify!` on it
@noinline upsilon_merged_caller(x, r) = upsilon_merged(x, true, r)
let r = Ref(true)
    @test_throws ErrorException upsilon_merged_caller(1, r)
    @test !r[]
end

# `cfg_simplify!` must keep the empty block at the start of this catch block: the φ-nodes of
# the loop get their first value from it, and can't get one from the block of the `:enter`
const LOOP_IN_CATCH_LOG = Int[]
@noinline loop_in_catch_log(i::Int) = (push!(LOOP_IN_CATCH_LOG, i); nothing)
@noinline loop_in_catch_g(x::Int) = x > 3 ? error() : x
@inline function loop_in_catch(x::Int, flag::Bool)
    try
        flag && loop_in_catch_g(x)
    catch
        for i in 1:3
            loop_in_catch_log(i)
        end
        return true
    end
    return false
end
# Inlining a const-propagated callee runs `cfg_simplify!` on it
loop_in_catch_caller(x::Int) = loop_in_catch(x, true)
@test loop_in_catch_caller(4)
@test LOOP_IN_CATCH_LOG == 1:3
@test !loop_in_catch_caller(1)
@test LOOP_IN_CATCH_LOG == 1:3
let ir = only(Base.code_ircode(loop_in_catch, (Int, Bool)))[1]
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)
    enter = only(stmt for stmt in ir.stmts.stmt if isa(stmt, EnterNode))
    @test !isa(ir.stmts.stmt[first(ir.cfg.blocks[enter.catch_dest].stmts)], PhiNode)
    @test all(stmt -> !isa(stmt, PhiNode) || !(0 in stmt.edges), ir.stmts.stmt)
end
# the same with one more level, where the block of the `:enter` gets merged
@inline function loop_in_catch_middle(x::Int, flag::Bool)
    flag && loop_in_catch_log(0)
    return loop_in_catch(x, flag)
end
loop_in_catch_caller2(x::Int) = loop_in_catch_middle(x, true)
let ir = only(Base.code_ircode(loop_in_catch_caller2, (Int,)))[1]
    Compiler.verify_ir(ir)
    @test count(stmt -> isa(stmt, EnterNode), ir.stmts.stmt) == 1 # inlined
end

# `cfg_simplify!` must keep the error for a condition that is not a `Bool` if both ways of the
# branch lead to the same block, but nothing if there can't be an error
for code in (Any[
            # Block 1
            GotoIfNot(Argument(2), 3),
            # Block 2 (dropped)
            nothing,
            # Block 3
            ReturnNode(1)
        ], Any[
            # Block 1
            GotoIfNot(Argument(2), 5),
            # Block 2 (both ways of the branch lead here once block 4 is dropped)
            Expr(:call, GlobalRef(Core, :donotdelete), 1),
            GotoIfNot(Argument(3), 6),
            # Block 3
            ReturnNode(1),
            # Block 4
            GotoNode(2),
            # Block 5
            ReturnNode(2),
        ], Any[
            # Block 1
            GotoNode(3),
            # Block 2 (dropped, and stands before its predecessor)
            GotoNode(4),
            # Block 3
            GotoIfNot(Argument(2), 2),
            # Block 4 (both ways of the branch lead here once block 2 is dropped)
            Expr(:call, GlobalRef(Core, :donotdelete), 1),
            GotoIfNot(Argument(3), 7),
            # Block 5
            ReturnNode(1),
            # Block 6
            ReturnNode(2),
        ]), T in (Bool, Any, Union{Nothing,Bool}, Nothing)
    # not verified here, since not all of the blocks are in dominance order
    ir = make_ircode(copy(code); slottypes=Any[Tuple{}, T, Bool], verify=false)
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)
    @test !any(stmt -> isa(stmt, GotoIfNot) && stmt.cond === Argument(2), ir.stmts.stmt)
    @test count(iscall((ir, typeassert)), ir.stmts.stmt) == (T !== Bool)
end
# Inlining a const-propagated callee runs `cfg_simplify!` on it
@inline function noop_branch_empty(@nospecialize(flag), verbose::Bool)
    if flag
        verbose && println("message")
    end
    return 1
end
noop_branch_empty_caller(flags::Vector{Any}) = noop_branch_empty(flags[1], false)
@test noop_branch_empty_caller(Any[true]) == noop_branch_empty_caller(Any[false]) == 1
@test_throws TypeError noop_branch_empty_caller(Any[nothing])
@inline function noop_branch_backwards(@nospecialize(flag), verbose::Bool)
    if flag
        @label start
        verbose && println("message")
    else
        @goto start
    end
    return 1
end
noop_branch_backwards_caller(flags::Vector{Any}) = noop_branch_backwards(flags[1], false)
@test noop_branch_backwards_caller(Any[true]) == noop_branch_backwards_caller(Any[false]) == 1
@test_throws TypeError noop_branch_backwards_caller(Any[nothing])
# without an error to keep, nothing of the branch is left
let src = code_typed1(flag -> noop_branch_empty(flag, false), (Bool,))
    @test !any(x -> isa(x, GotoIfNot) || iscall((src, typeassert), x), src.code)
end

# Issue #66077: `cfg_simplify!` must keep a block of an empty endless loop
@noinline cfg_simplify_ask(x::Bool) = Base.inferencebarrier(x)::Bool
@inline function empty_loop_one_block(a::Bool, b::Bool, n::Int)
    cfg_simplify_ask(a) && @goto dead
    cfg_simplify_ask(b) && @goto dead
    return n + 1
    @label dead
    @goto dead
end
@inline function empty_loop_two_blocks(a::Bool, b::Bool, n::Int)
    cfg_simplify_ask(a) && @goto x
    cfg_simplify_ask(b) && @goto y
    return n + 1
    @label x
    @goto y
    @label y
    @goto x
end
for f in (empty_loop_one_block, empty_loop_two_blocks)
    ir = only(Base.code_ircode(f, (Bool, Bool, Int)))[1]
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)
    @test any(((i, bb),) -> i in bb.succs, enumerate(ir.cfg.blocks))
end
# Inlining a const-propagated callee runs `cfg_simplify!` on it
empty_loop_caller1(a::Bool, b::Bool) = empty_loop_one_block(a, b, 3)
empty_loop_caller2(a::Bool, b::Bool) = empty_loop_two_blocks(a, b, 3)
@test empty_loop_caller1(false, false) == 4
@test empty_loop_caller2(false, false) == 4

# `cfg_simplify!` must look through the empty blocks it already dropped: here the φ-node at `j`
# takes different values from the `if ask(d)` block, directly and through `e1` and `e2`
@inline function drop_two_empty_blocks(a::Bool, b::Bool, c::Bool, d::Bool, n::Int)
    r = 1
    if cfg_simplify_ask(a)
        cfg_simplify_ask(b) && @goto e1
        cfg_simplify_ask(c) && @goto e2
        return 0
    end
    if cfg_simplify_ask(d)
        @label j
        return r + n
    else
        @label e1
        n + 1 # unused, so this block becomes empty
        @label e2
        r = 2
        @goto j
    end
end
let ir = only(Base.code_ircode(drop_two_empty_blocks, (Bool, Bool, Bool, Bool, Int)))[1]
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)
    phi = only(stmt for stmt in ir.stmts.stmt if isa(stmt, PhiNode))
    @test allunique(phi.edges)
end
# the same if there is a constant before the φ-node
let ir = make_ircode(Any[
        GotoIfNot(Argument(2), 5),
        # block 2
        1,
        PhiNode(Int32[1, 5], Any[true, false]),
        ReturnNode(SSAValue(3)),
        # block 3, empty
        GotoNode(2),
    ]; slottypes=Any[Any, Bool])
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)
    phi = only(stmt for stmt in ir.stmts.stmt if isa(stmt, PhiNode))
    @test allunique(phi.edges)
end
# Inlining a const-propagated callee runs `cfg_simplify!` on it
drop_two_empty_blocks_caller(a::Bool, b::Bool, c::Bool, d::Bool) = drop_two_empty_blocks(a, b, c, d, 3)
@test drop_two_empty_blocks_caller(false, false, false, true) == 4
@test drop_two_empty_blocks_caller(false, false, false, false) == 5
@test drop_two_empty_blocks_caller(true, true, false, false) == 5

# Issue #29213
function f_29213()
    while true
        try
            break
        finally
        end
    end

    while 1==1
        try
            ed = (_not_defined,)
        finally
            break
        end
    end

    ed = string(ed)
end

@test_throws UndefVarError f_29213()

function test_29253(K)
    if true
        try
            error()
        catch e
        end
    end
    size(K,1)
end
let K = rand(2,2)
    @test test_29253(K) == 2
end

function no_op_refint(r)
    r[]
    return
end
@test fully_eliminated(no_op_refint,Tuple{Base.RefValue{Int}}; retval=nothing)

# check getfield elim handling of GlobalRef
const _some_coeffs = (1,[2],3,4)
splat_from_globalref(x) = (x, _some_coeffs...,)
@test splat_from_globalref(0) == (0, 1, [2], 3, 4)

function pi_on_argument(x)
    if isa(x, Core.Argument)
        return x.n
    end
    return -2
end
let src = code_typed(pi_on_argument, Tuple{Any})[1].first
    nisa = count(iscall((src, isa)), src.code)
    found_pi = any(==(Core.PiNode(Core.Argument(2), Core.Argument)), src.code)
    @test nisa == 1
    @test found_pi
end

# issue #38936
# check that getfield elim can handle unions of tuple types
mutable struct S38936{T} content::T end
struct PrintAll{T} <: Function
    parts::T
end
function (f::PrintAll)(io::IO)
    for x in f.parts
        print(io, x)
    end
end
let f = PrintAll((S38936("<span>"), "data", S38936("</span")))
    @test !any(code_typed(f, (IOBuffer,))[1][1].code) do stmt
        stmt isa Expr && stmt.head === :call && stmt.args[1] === GlobalRef(Core, :tuple)
    end
end

exc39508 = ErrorException("expected")
@noinline function test39508()
    local err
    try
        err = exc39508::Exception
        throw(err)
        false
    catch ex
        @test ex === err
    end
    return err
end
@test test39508() === exc39508

let # `typeassert` elimination after SROA
    # NOTE we can remove this optimization once inference is able to reason about memory-effects
    src = @eval Module() begin
        mutable struct Foo; x; end

        code_typed((Int,)) do a
            x1 = Foo(a)
            x2 = Foo(x1)
            return typeassert(x2.x, Foo).x
        end |> only |> first
    end
    # eliminate `typeassert(x2.x, Foo)`
    @test count(iscall((src, typeassert)), src.code) == 0
end

let # Test for https://github.com/JuliaLang/julia/issues/43402
    # Ensure that structs required not used outside of the ccall,
    # still get listed in the ccall_preserves

    src = @eval Module() begin
        @inline function effectful()
            s1 = Ref{Csize_t}()
            s2 = Ref{Csize_t}()
            ccall(:some_ccall, Cvoid,
                  (Ref{Csize_t},Ref{Csize_t}),
                  s1, s2)
            return s1[], s2[]
        end

        code_typed() do
            s1, s2 = effectful()
            return s1
        end |> only |> first
    end

    refs = map(Core.SSAValue, findall(@nospecialize(x)->Meta.isexpr(x, :new), src.code))
    some_ccall = findfirst(@nospecialize(x) -> Meta.isexpr(x, :foreigncall) && x.args[1] == Expr(:tuple, :(:some_ccall)), src.code)
    @assert some_ccall !== nothing
    stmt = src.code[some_ccall]
    nccallargs = length(stmt.args[3]::Core.SimpleVector)
    preserves = stmt.args[6+nccallargs:end]
    @test length(refs) == 2
    @test length(preserves) == 2
    @test all(alloc -> alloc in preserves, refs)
end

# test `flags_for_effects` and DCE
# ================================

@testset "effect-freeness computation for array allocation" begin

    # should eliminate dead allocations
    good_dims = [1, 2, 3, 4, 10]
    Ns = [1, 2, 3, 4, 10]
    Ts = Any[Int, Union{Missing,Nothing}, Nothing, Any]
    @testset "$dim, $N" for dim in good_dims, N in Ns
        Int64(dim)^N > typemax(Int) && continue
        dims = ntuple(i->dim, N)
        @test @eval fully_eliminated() do
            Array{Int,$N}(undef, $(dims...))
            nothing
        end
    end

    # shouldn't eliminate erroneous dead allocations
    bad_dims = [-1, typemax(Int)]
    @testset "$dim, $N, $T" for dim in bad_dims, N in Ns, T in Ts
        dims = ntuple(i->dim, N)
        @test @eval !fully_eliminated() do
            Array{$T,$N}(undef, $(dims...))
            nothing
        end
        @test_throws "invalid " @eval let
            Array{$T,$N}(undef, $(dims...))
            nothing
        end
    end

    # some high-level examples
    @test fully_eliminated() do
        Int[]
        nothing
    end
    @test fully_eliminated() do
        Matrix{Tuple{String,String}}(undef, 4, 4)
        nothing
    end
    @test fully_eliminated() do
        IdDict{Any,Any}()
        nothing
    end
end

# a dead `:new` with fewer arguments than the fields that are always initialized throws,
# so DCE must keep it
struct NewTooFewArgsDCE
    x::Int
    y::Int
end
let ir = make_ircode(Any[ReturnNode(nothing)])
    Compiler.insert_node!(ir, SSAValue(1),
        Compiler.NewInstruction(Expr(:new, NewTooFewArgsDCE, 1), NewTooFewArgsDCE))
    ir = Compiler.compact!(ir)
    @test count(isnew, ir.stmts.stmt) == 1
end
# but it may still remove a dead `:new` that initializes only the fields that every inner
# constructor initializes
mutable struct NewMinArgsDCE
    x::Int
    y::Any
    NewMinArgsDCE(x) = new(x)
end
let ir = make_ircode(Any[ReturnNode(nothing)])
    Compiler.insert_node!(ir, SSAValue(1),
        Compiler.NewInstruction(Expr(:new, NewMinArgsDCE, 1), NewMinArgsDCE))
    ir = Compiler.compact!(ir)
    @test count(isnew, ir.stmts.stmt) == 0
end

# allow branch folding to look at type information
let ci = code_typed1(optimize=false) do
        cond = 1 + 1 == 2
        if !cond
            gcd(24, 36)
        else
            gcd(64, 128)
        end
    end
    ir = Compiler.inflate_ir(ci)
    @test any(@nospecialize(stmt)->isa(stmt, Core.GotoIfNot), ir.stmts.stmt)
    ir = Compiler.compact!(ir, true)
    @test !any(@nospecialize(stmt)->isa(stmt, Core.GotoIfNot), ir.stmts.stmt)
end

# but if the constant is not a `Bool`, it must not become an expression in the branch, which has
# to throw. The `Symbol` was evaluated as a global variable
symbol_condition = true
mutable struct SymbolCondition
    flag::Any
end
symbol_condition_caller() = SymbolCondition(:symbol_condition).flag ? 1 : 2
@test_throws TypeError symbol_condition_caller()
let code = Any[
        # Block 1
        GotoIfNot(Argument(2), 3),
        # Block 2
        ReturnNode(1),
        # Block 3
        ReturnNode(2),
    ]
    for val in (:symbol_condition, GlobalRef(@__MODULE__, :symbol_condition), SSAValue(1), nothing)
        ir = make_ircode(copy(code); slottypes=Any[Tuple{}, Core.Const(val)])
        ir = Compiler.compact!(ir, true)
        Compiler.verify_ir(ir)
        @test ir.stmts.stmt[1] === GotoIfNot(Argument(2), 3)
    end
    # The statement that computes the condition is still used
    let ir = make_ircode(Any[
            # Block 1
            Expr(:call, GlobalRef(Core, :typeassert), Argument(2), GlobalRef(Core, :String)),
            GotoIfNot(SSAValue(1), 4),
            # Block 2
            ReturnNode(1),
            # Block 3
            ReturnNode(2),
        ]; slottypes=Any[Tuple{}, Any], ssavaluetypes=Any[Core.Const("not a Bool"), Any, Any, Any])
        ir.stmts[1][:flag] |= Compiler.IR_FLAGS_REMOVABLE
        ir = Compiler.compact!(ir, true)
        Compiler.verify_ir(ir)
        @test iscall((ir, typeassert), ir.stmts.stmt[1])
        @test ir.stmts.stmt[2] === GotoIfNot(SSAValue(1), 3)
    end
    for val in (true, false)
        ir = make_ircode(copy(code); slottypes=Any[Tuple{}, Core.Const(val)])
        ir = Compiler.compact!(ir, true)
        Compiler.verify_ir(ir)
        @test !any(@nospecialize(stmt) -> isa(stmt, GotoIfNot), ir.stmts.stmt)
    end
end

# Test that adce_pass! can drop phi node uses that can be concluded unused
# from PiNode analysis.
let src = @eval Module() begin
        @noinline mkfloat() = rand(Float64)
        @noinline use(a::Float64) = ccall(:jl_, Cvoid, (Any,), a)
        dispatch(a::Float64) = use(a)
        dispatch(a::Tuple) = nothing
        function foo(b)
            a = mkfloat()
            a = b ? (a, 2.0) : a
            dispatch(a)
        end
        code_typed(foo, Tuple{Bool})[1][1]
    end
    @test count(iscall((src, Core.tuple)), src.code) == 0
end

# Test that cfg_simplify can converging control flow through empty blocks
function foo_cfg_empty(b)
    if b
        @goto x
    end
    @label x
    return b
end
let ci = code_typed(foo_cfg_empty, Tuple{Bool}, optimize=true)[1][1]
    ir = Compiler.inflate_ir(ci)
    @test length(ir.stmts) == 3
    @test length(ir.cfg.blocks) == 3
    Compiler.verify_ir(ir)
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)
    @test length(ir.cfg.blocks) <= 2
    @test isa(ir.stmts[length(ir.stmts)][:stmt], ReturnNode)
end

@test Compiler.is_effect_free(Base.infer_effects(getfield, (Complex{Int}, Symbol)))

# We consider a potential deprecation warning an effect, so for completely unknown getglobal,
# we taint the effect_free bit.
@test !Compiler.is_effect_free(Base.infer_effects(getglobal, (Module, Symbol)))

# Test that UseRefIterator gets SROA'd inside of new_to_regular (#44557)
# expression and new_to_regular offset are arbitrary here, we just want to see the UseRefIterator erased
let e = Expr(:call, Core.GlobalRef(Base, :arrayset), false, Core.SSAValue(4), Core.SSAValue(9), Core.SSAValue(8))
    new_to_reg(expr) = Compiler.new_to_regular(expr, 1)
    @allocated new_to_reg(e) # warmup call
    @test (@allocated new_to_reg(e)) == 0
end

# Test that SROA doesn't try to forward a previous iteration's SSA value
let sroa_no_forward() = begin
    res = (0, 0)
    for i in 1:5
        a = first(res)
        a == 5 && error()
        if i == 1
            res = (i, 2.0)
        end
    end
    return res
    end
    @test sroa_no_forward() == (1, 2.0)
end

# The value from the previous iteration can also be the `getfield` that SROA is about to replace
self_field_leaf_init(n) = Ref{Any}(nothing)[] # inferred as `Any`
function self_field_leaf(n)
    p = self_field_leaf_init(n)
    for i in 1:n
        p = ((p::Tuple{Int})[1],)
    end
    return p
end
let ir = only(Base.code_ircode(self_field_leaf, (Int,)))[1]
    Compiler.verify_ir(ir)
    @test !any(iscall((ir, getfield)), ir.stmts.stmt)
end

@noinline function foo_defined_last_iter(n::Int)
    local x
    for i = 1:n
        if i == 5
            x = 1
        end
    end
    if n > 2
        return x + n
    end
    return 0
end
const_call_defined_last_iter() = foo_defined_last_iter(3)
@test foo_defined_last_iter(2) == 0
@test_throws UndefVarError foo_defined_last_iter(3)
@test_throws UndefVarError const_call_defined_last_iter()
@test foo_defined_last_iter(6) == 7

let src = code_typed1(foo_defined_last_iter, Tuple{Int})
    for i = 1:length(src.code)
        e = src.code[i]
        if isexpr(e, :throw_undef_if_not)
            @assert !isa(e.args[2], Bool)
        end
    end
end

# Issue #47180, incorrect phi counts in CmdRedirect
function a47180(b; stdout )
    c = setenv(b, b.env)
    if true
        c = pipeline(c, stdout)
    end
    c
end
@test isa(a47180(``; stdout), Base.AbstractCmd)

# A type can have another parameter than the one it was applied to, if they are equal:
# `Val{W}` is `Val{Int}` for `W == Int`
struct SparamBound{A, B<:A} end
const SparamAlias{S} = SparamBound{S, Vector}
const SparamOnce{S} = Tuple{S}
const SparamTwice{S} = Tuple{S, Vector{S}}
const SparamUnion{S} = Tuple{S, Union{S, B}} where B
get_sparam(::Val{T}) where {T} = T
get_sparam(::SparamBound{T}) where {T} = T
get_sparam(::Type{Array{T}}) where {T} = T
get_sparam(::Type{SparamTwice{T}}) where {T} = T
get_sparam(::Type{Tuple{T, Any}}) where {T} = T
get_sparam(::Type{SparamOnce{T}}) where {T>:(Tuple{S} where S)} = T
get_val_sparam(x) = get_sparam(Val{x}())
get_array_sparam(x) = get_sparam(Array{x})
let W = Base.inferencebarrier(Union{S1, S2} where {S1<:Int, S2<:Int})
    @test get_val_sparam(W) === get_array_sparam(W) === Int
    for f in (get_val_sparam, get_array_sparam)
        src = code_typed1(f, (Any,))
        @test !any(iscall((src, Core._compute_sparams)), src.code)
    end
    # `T` has the value of another equal object
    @test (x -> get_sparam(SparamTwice{x}))(Base.inferencebarrier(Type)) ===
        Base.inferencebarrier(get_sparam)(SparamTwice{Type})
    @test (@nospecialize(x::Type{>:Tuple{Any}}) -> get_sparam(SparamOnce{x}))(Tuple{Any}) ===
        Base.inferencebarrier(get_sparam)(SparamOnce{Tuple{Any}})
    @test (@nospecialize(x::Type{>:Vector}) -> get_sparam(SparamAlias{x}()))(
        Union{Vector{T}, T} where T>:Int) === Any
    # this type has no missing parameter
    @test (x -> get_sparam(SparamUnion{x}))(Base.inferencebarrier(Any)) === Any
end

# Test that _compute_sparams can be eliminated for NamedTuple
named_tuple_elim(name::Symbol, result) = NamedTuple{(name,)}(result)
let src = code_typed1(named_tuple_elim, Tuple{Symbol, Tuple})
    @test count(iscall((src, Core._compute_sparams)), src.code) == 0 &&
          count(iscall((src, Core._svec_ref)), src.code) == 0 &&
          count(iscall(x->!isa(argextype(x, src).val, Core.Builtin)), src.code) == 0
end

# A static parameter of a `Vararg` that the inlined call passes no arguments for
vararg_sparam_isdefined(x, ys::T...) where {T} = @isdefined(T)
@test code_typed1(x -> vararg_sparam_isdefined(x), (Int,)) isa Core.CodeInfo

# Test that sroa works if the struct type is a PartialStruct
mutable struct OneConstField
    const a::Int
    b::Int
end

@eval function one_const_field_partial()
    # Use explicit :new here to avoid inlining messing with the type
    strct = $(Expr(:new, OneConstField, 1, 2))
    strct.b = 4
    strct.b = 5
    return strct.b
end
@test fully_eliminated(one_const_field_partial; retval=5)

# Test that SROA updates the type of intermediate phi nodes (#50285)
struct Immut50285
    x::Any
end

function immut50285(b, x, y)
    if b
       z = Immut50285(x)
    else
       z = Immut50285(y)
    end
    z.x::Union{Float64, Int}
end

let src = code_typed1(immut50285, Tuple{Bool, Int, Float64})
    @test count(isnew, src.code) == 0
    @test count(iscall((src, typeassert)), src.code) == 0
end

function mut50285(b, x, y)
    z = Ref{Any}()
    if b
       z[] = x
    else
       z[] = y
    end
    z[]::Union{Float64, Int}
end

let src = code_typed1(mut50285, Tuple{Bool, Int, Float64})
    @test count(isnew, src.code) == 0
    @test count(iscall((src, typeassert)), src.code) == 0
end

# The inserted phi nodes can use each other, and do so in a cycle if there is a loop
function mut_loop50285(bs, x, y)
    z = Ref{Any}(x)
    for b in bs
        if b
            z[] = y
        end
    end
    z[]::Union{Float64, Int}
end

function mut_seq50285(b1, b2, x, y)
    z = Ref{Any}(x)
    if b1
        z[] = y
    end
    if b2
        z[] = y
    end
    z[]::Union{Float64, Int}
end

@testset "#50285: types of inserted phi nodes that use each other" begin
    let src = code_typed1(mut_loop50285, Tuple{Vector{Bool}, Int, Float64})
        @test count(isnew, src.code) == 0
        @test count(iscall((src, typeassert)), src.code) == 0
    end
    @test mut_loop50285([false, true, false], 1, 2.0) === 2.0
    @test mut_loop50285([false, false], 1, 2.0) === 1

    let src = code_typed1(mut_seq50285, Tuple{Bool, Bool, Int, Float64})
        @test count(isnew, src.code) == 0
        @test count(iscall((src, typeassert)), src.code) == 0
    end
    @test mut_seq50285(false, true, 1, 2.0) === 2.0
    @test mut_seq50285(false, false, 1, 2.0) === 1
end

# The declared type of the field is a `TypeVar` here, which must not become the type of a phi node
mutable struct MutTypeVar50285{T}
    x::T
end
function mut_typevar50285(b1, b2, @nospecialize(x), @nospecialize(y))
    z = MutTypeVar50285(x)
    b1 && setfield!(z, :x, y)
    b2 && setfield!(z, :x, y)
    return z.x
end
let src = code_typed1(mut_typevar50285, Tuple{Bool, Bool, Any, Any})
    @test all(@nospecialize(t) -> !isa(t, TypeVar), src.ssavaluetypes)
end
@test mut_typevar50285(true, false, 1, 2) === 2
@test mut_typevar50285(false, false, 1, 2) === 1

# Test that we can eliminate new{typeof(x)}(x)
@eval struct TParamTypeofTest1{T}
    x::T
    TParamTypeofTest1(x) = $(Expr(:new, :(TParamTypeofTest1{typeof(x)}), :x))
end
tparam_typeof_test_elim1(x) = TParamTypeofTest1(x).x
@test fully_eliminated(tparam_typeof_test_elim1, Tuple{Any})

@eval struct TParamTypeofTest2{S,T}
    x::S
    y::T
    TParamTypeofTest2(x, y) = $(Expr(:new, :(TParamTypeofTest2{typeof(x),typeof(y)}), :x, :y))
end
tparam_typeof_test_elim2(x, y) = TParamTypeofTest2(x, y).x
@test fully_eliminated(tparam_typeof_test_elim2, Tuple{Any,Any})

# Test that sroa doesn't get confused by free type parameters in struct types
struct Wrap1{T}
    x::T
end
@eval @inline (T::Type{Wrap1{X}} where X)(x) = $(Expr(:new, :T, :x))
Wrap1(x) = Wrap1{typeof(x)}(x)

function wrap1_wrap1_ifelse(b, x, w1)
    w2 = Wrap1(Wrap1(x))
    w3 = Wrap1(typeof(w1)(w1.x))
    Core.ifelse(b, w3, w2).x.x
end
function wrap1_wrap1_wrapper(b, x, y)
    w1 = Base.inferencebarrier(Wrap1(y))::Wrap1{<:Union{Int, Float64}}
    wrap1_wrap1_ifelse(b, x, w1)
end
@test wrap1_wrap1_wrapper(true, 1, 1.0) === 1.0
@test wrap1_wrap1_wrapper(false, 1, 1.0) === 1

# When SROA lifts a field through `ifelse`, it must not create a `Core.ifelse` with an argument that
# can be undefined
struct IfElseUndef
    x
    y
    IfElseUndef(x) = new(x)
    IfElseUndef(x, y) = new(x, y)
end
ifelse_undef_field(c, x) = ifelse(c, IfElseUndef(x), IfElseUndef(x, 5)).y
@test_throws UndefRefError ifelse_undef_field(true, 1)
# undefined on one edge of a φ-node
ifelse_undef_edge(c, d, x, y) = ifelse(c, d ? IfElseUndef(x) : IfElseUndef(x, y), IfElseUndef(x, nothing)).y
@test_throws UndefRefError ifelse_undef_edge(true, true, 1, "y")
# The edge with `nothing` has no value for `inner`. That is always an `IfElseUndef`, but if SROA lifts it,
# it then also lifts `y`
struct IfElseWrap
    inner::IfElseUndef
end
function ifelse_pruned_edge(c, d, x, y)
    a = d ? nothing : IfElseWrap(IfElseUndef(x, y))
    r = ifelse(c, a, IfElseWrap(IfElseUndef(x, nothing)))
    return r === nothing ? 0 : r.inner.y
end
@test ifelse_pruned_edge(true, true, 1, "y") === 0

# Regression test for #61740: `sroa_mutables!` previously asserted
# `widenconst(:type)::DataType`, which broke after #61719 extended
# `PartialStruct` to wrap parametric (UnionAll) types from `:new`.
mutable struct MutBox61740{T}
    const x::Some{Any}
    y::Int
    MutBox61740{T}(x, y) where T = new{T}(Some{Any}(x), y)
end
read_mutbox61740(box::MutBox61740) = box.x.value
@test Base.infer_return_type((Type, Int)) do T, x
    read_mutbox61740(MutBox61740{T}(x, 0))
end === Int

# Test unswitching-union optimization within SRO Apass
function sroaunswitchuniontuple(c, x1, x2)
    t = c ? (x1,) : (x2,)
    return getfield(t, 1)
end
struct SROAUnswitchUnion1{T}
    x::T
end
struct SROAUnswitchUnion2{S,T}
    x::T
    @inline SROAUnswitchUnion2{S}(x::T) where {S,T} = new{S,T}(x)
end
function sroaunswitchunionstruct1(c, x1, x2)
    x = c ? SROAUnswitchUnion1(x1) : SROAUnswitchUnion1(x2)
    return getfield(x, :x)
end
function sroaunswitchunionstruct2(c, x1, x2)
    x = c ? SROAUnswitchUnion2{:a}(x1) : SROAUnswitchUnion2{:a}(x2)
    return getfield(x, :x)
end
let src = code_typed1(sroaunswitchuniontuple, Tuple{Bool, Int, Float64})
    @test count(isnew, src.code) == 0
    @test count(iscall((src, getfield)), src.code) == 0
end
let src = code_typed1(sroaunswitchunionstruct1, Tuple{Bool, Int, Float64})
    @test count(isnew, src.code) == 0
    @test count(iscall((src, getfield)), src.code) == 0
end
@test sroaunswitchunionstruct2(true, 1, 1.0) === 1
@test sroaunswitchunionstruct2(false, 1, 1.0) === 1.0

# Test SROA of union into getfield
struct SingleFieldStruct1
    x::Int
end
struct SingleFieldStruct2
    x::Int
end
function foo(b, x)
    if b
        f = SingleFieldStruct1(x)
    else
        f = SingleFieldStruct2(x)
    end
    getfield(f, :x) + 1
end
@test foo(true, 1) == 2

# ifelse folding
# Math functions that should be removable if unused (nothrow + effect-free).
# Test all IEEEFloat types for single-argument functions.
@testset "math functions removable if unused: $f($T)" for (f, T) in Iterators.product(
    (exp, exp2, exp10, expm1, sinh, cosh, tanh, cbrt, frexp, modf, significand, rad2deg, deg2rad),
    (Float16, Float32, Float64),
)
    @test Compiler.is_removable_if_unused(Base.infer_effects(f, (T,)))
end
# ldexp takes (T, Int); test all float types
@testset "ldexp($T, Int) removable if unused" for T in (Float16, Float32, Float64)
    @test Compiler.is_removable_if_unused(Base.infer_effects(ldexp, (T, Int)))
end
# asinh is nothrow for Float32/Float64: non-finite inputs handled early; all log/log1p
# calls receive positive arguments. Float16 promotes via a separate method.
@testset "asinh($T) removable if unused" for T in (Float32, Float64)
    @test Compiler.is_removable_if_unused(Base.infer_effects(asinh, (T,)))
end
# hypot(Float32/Float16): _hypot uses sqrt(muladd(x,x,y*y)); argument is always ≥ 0.
# hypot(Float64) uses a more complex algorithm and is intentionally excluded here.
@testset "hypot($T, $T) removable if unused" for T in (Float16, Float32)
    @test Compiler.is_removable_if_unused(Base.infer_effects(hypot, (T, T)))
end
# unsafe_trunc(::Type{<:Integer}, ::Float64) is nothrow: the bit-shift result fits
# within `Int` so `% Int` rather than `Int(...)` keeps the conversion non-throwing.
@testset "unsafe_trunc($T, Float64) removable if unused" for T in (UInt128, Int128)
    @test Compiler.is_removable_if_unused(Base.infer_effects(unsafe_trunc, (Type{T}, Float64)))
end
@test !Compiler.is_inlineable(code_typed1(exp, (Float64,)))
@test fully_eliminated(; retval=Core.Argument(2)) do x::Float64
    return Core.ifelse(true, x, exp(x))
end
@test fully_eliminated(; retval=Core.Argument(2)) do x::Float64
    return ifelse(true, x, exp(x)) # the optimization should be applied to post-inlining IR too
end
@test fully_eliminated(; retval=Core.Argument(2)) do x::Float64
    return ifelse(isa(x, Float64), x, exp(x))
end
func_coreifelse(c, x) = Core.ifelse(c, x, x)
func_ifelse(c, x) = ifelse(c, x, x)
@test fully_eliminated(func_coreifelse, (Bool,Float64); retval=Core.Argument(3))
@test !fully_eliminated(func_coreifelse, (Any,Float64))
@test fully_eliminated(func_ifelse, (Bool,Float64); retval=Core.Argument(3))
@test !fully_eliminated(func_ifelse, (Any,Float64))

# PhiC fixup of compact! with cfg modification
@inline function big_dead_throw_catch()
    x = 1
    try
        x = 2
        if Ref{Bool}(false)[]
            Base.donotdelete(x)
            Base.donotdelete(x)
            Base.donotdelete(x)
            Base.donotdelete(x)
            Base.donotdelete(x)
            Base.donotdelete(x)
            Base.donotdelete(x)
            Base.donotdelete(x)
            Base.donotdelete(x)
            Base.donotdelete(x)
            Base.donotdelete(x)
            Base.donotdelete(x)
            Base.donotdelete(x)
            Base.donotdelete(x)
            Base.donotdelete(x)
            Base.donotdelete(x)
            Base.donotdelete(x)
            Base.donotdelete(x)
            Base.donotdelete(x)
            x = 3
        end
    catch
        return x
    end
end

function call_big_dead_throw_catch()
    if Ref{Bool}(false)[]
        return big_dead_throw_catch()
    end
    return 4
end

# Issue #51159 - Unreachable reached in try-catch block
function f_with_early_try_catch_exit()
    result = false
    for i in 3
        x = try
        catch
            # This introduces an early Expr(:leave) that we must respect when building
            # φᶜ-nodes in slot2ssa. In particular, we have to ignore the `result = x`
            # assignment that occurs outside of this try-catch block
            continue
        end
        result = x
    end
    result
end

let ir = first(only(Base.code_ircode(f_with_early_try_catch_exit, (); optimize_until="CC: SLOT2REG")))
    for i = 1:length(ir.stmts)
        expr = ir.stmts[i][:stmt]
        if isa(expr, PhiCNode)
            # The φᶜ should only observe the value of `result` at the try-catch :enter
            # (from the `result = false` assignment), since `result = x` assignment is
            # dominated by an Expr(:leave).
            @test length(expr.values) == 1
        end
    end
end

@test isnothing(f_with_early_try_catch_exit())

# Issue #51144 - UndefRefError during compaction
let code = Any[
        # block 1  → 2, 3
        #=  %1: =# Expr(:(=), Core.SlotNumber(4), Core.Argument(2)),
        #=  %2: =# Expr(:call, :(===), Core.SlotNumber(4), nothing),
        #=  %3: =# GotoIfNot(Core.SSAValue(1), 5),
        # block 2
        #=  %4: =# ReturnNode(nothing),
        # block 3  → 4, 5
        #=  %5: =# Expr(:(=), Core.SlotNumber(4), false),
        #=  %6: =# GotoIfNot(Core.Argument(2), 8),
        # block 4  → 5
        #=  %7: =# Expr(:(=), Core.SlotNumber(4), true),
        # block 5
        #=  %8: =# ReturnNode(nothing), # Must not insert a π-node here
    ]
    slottypes = Any[Any, Union{Bool, Nothing}, Bool, Union{Bool, Nothing}]
    src = make_codeinfo(code; slottypes)

    mi = ccall(:jl_new_method_instance_uninit, Ref{Core.MethodInstance}, ());
    mi.specTypes = Tuple{}
    mi.def = Module()

    # Simulate the important results from inference
    interp = Compiler.NativeInterpreter()
    sv = Compiler.OptimizationState(mi, src, interp)
    # (_4 !== nothing) conditional narrows the type, triggering PiNodes
    sv.bb_states[#=block_id=#3].vartable[#=slot_id=#4] = VarState(Bool, #=def=#5, #=maybe_undef=#false)
    sv.bb_states[#=block_id=#4].vartable[#=slot_id=#4] = VarState(Bool, #=def=#7, #=maybe_undef=#false)
    sv.bb_states[#=block_id=#5].vartable[#=slot_id=#4] = VarState(Bool, #=def=#7, #=maybe_undef=#false)

    ir = Compiler.convert_to_ircode!(src, sv)
    ir = Compiler.slot2reg(ir, src, sv)
    ir = Compiler.compact!(ir)

    Compiler.verify_ir(ir)
end

# The result slot of a value-position `while` with a conditional `break` is
# unassigned on the break path; lowering guards the read with `isdefined` and
# backfills `nothing`. Driving the optimizer directly from lowered
# (uninferred) code must treat every non-argument slot as maybe-undef —
# slotflags carry no used-undef information — or the guard is folded away.
f_breakblock_undef(c) = (v = while true; c && break; end; v)
@test f_breakblock_undef(true) === nothing
let m = only(methods(f_breakblock_undef))
    mi = Compiler.specialize_method(m, Tuple{typeof(f_breakblock_undef),Bool}, Core.svec())
    ci = Base.uncompressed_ir(m)
    ci.slottypes = Any[Any for _ = 1:length(ci.slotflags)]
    ci.ssavaluetypes = Any[Any for _ = 1:(ci.ssavaluetypes::Int)]
    sv = Compiler.OptimizationState(mi, ci, Compiler.NativeInterpreter())
    ir = Compiler.convert_to_ircode!(ci, sv)
    ir = Compiler.slot2reg(ir, ci, sv)
    ir = Compiler.compact!(ir)
    Compiler.verify_ir(ir)
    Compiler.replace_code_newstyle!(ci, ir)
    ci.ssavaluetypes = length(ci.ssavaluetypes::Vector{Any})
    oc = Core.OpaqueClosure(ci; sig=Tuple{Bool}, rettype=Any, nargs=1)
    @test oc(true) === nothing
end

function f_with_merge_to_entry_block()
    while true
        i = @noinline rand(Int)
        if @noinline isodd(i)
            return i
        end
    end
end

let (ir, _) = only(Base.code_ircode(f_with_merge_to_entry_block))
    Compiler.verify_ir(ir)
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)
end

# Test that CFG simplify doesn't leave an un-renamed SSA Value
let # Test that CFG simplify doesn't try to merge every block in a loop into
    # its predecessor
    code = Any[
        # Block 1
        GotoIfNot(Argument(1), 3),
        # Block 2
        GotoNode(5),
        # Block 3
        Expr(:call, Base.inferencebarrier, 1),
        GotoNode(6),
        # Block 4
        Expr(:call, Base.inferencebarrier, 2), # fallthrough
        # Block 5
        PhiNode(Int32[4, 5], Any[SSAValue(3), SSAValue(5)]),
        ReturnNode(1)
    ]
    ir = make_ircode(code)
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)
    @test length(ir.cfg.blocks) == 4
end

# JET.test_opt(Compiler.cfg_simplify!, (Compiler.IRCode,))

# Test support for Core.OptimizedGenerics.KeyValue protocol
function persistent_dict_elim()
    a = Base.PersistentDict(:a => 1)
    return a[:a]
end

# Ideally we would be able to fully eliminate this,
# but currently this would require an extra round of constprop
@test_broken fully_eliminated(persistent_dict_elim)
@test code_typed(persistent_dict_elim)[1][1].code[end] == Core.ReturnNode(1)

function persistent_dict_elim_multiple()
    a = Base.PersistentDict(:a => 1)
    b = Base.PersistentDict(a, :b => 2)
    return b[:a]
end
@test_broken fully_eliminated(persistent_dict_elim_multiple)
let code = code_typed(persistent_dict_elim_multiple)[1][1].code
    @test count(x->isexpr(x, :invoke), code) == 0
    @test code[end] == Core.ReturnNode(1)
end

function persistent_dict_elim_multiple_phi(c::Bool)
    if c
        a = Base.PersistentDict(:a => 1)
    else
        a = Base.PersistentDict(:a => 1)
    end
    b = Base.PersistentDict(a, :b => 2)
    return b[:a]
end
@test_broken fully_eliminated(persistent_dict_elim_multiple_phi)
@test code_typed(persistent_dict_elim_multiple_phi)[1][1].code[end] == Core.ReturnNode(1)

function persistent_dict_elim_multiple_phi2(c::Bool)
    z = Base.inferencebarrier(1)::Int
    if c
        a = Base.PersistentDict(:a => z)
    else
        a = Base.PersistentDict(:a => z)
    end
    b = Base.PersistentDict(a, :b => 2)
    return b[:a]
end
@test persistent_dict_elim_multiple_phi2(true) == 1

# Test CFG simplify with try/catch blocks
let code = Any[
        # Block 1
        GotoIfNot(Argument(1), 5),
        # Block 2
        EnterNode(4),
        # Block 3
        Expr(:leave, SSAValue(2)),
        # Block 4
        GotoNode(5),
        # Block 5
        ReturnNode(1)
    ]
    ir = make_ircode(code)
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)
    @test length(ir.cfg.blocks) <= 5
end

# Test CFG simplify with single predecessor phi node
let code = Any[
        # Block 1
        GotoNode(3),
        # Block 2
        nothing,
        # Block 3
        Expr(:call, Base.inferencebarrier, 1),
        GotoNode(5),
        # Block 4
        PhiNode(Int32[4], Any[SSAValue(3)]),
        ReturnNode(SSAValue(5))
    ]
    ir = make_ircode(code)
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)
    @test length(ir.cfg.blocks) <= 2
    ir = Compiler.compact!(ir)
    @test length(ir.stmts) <= 3
    @test (ir[SSAValue(length(ir.stmts))][:stmt]::ReturnNode).val !== nothing
end

let code = Any[
    Expr(:call, Base.inferencebarrier, Argument(1)), # ::Bool
    Expr(:call, Core.tuple, 1), # ::Tuple{Int}
    Expr(:call, Core.tuple, 1.0), # ::Tuple{Float64}
    Expr(:call, Core.ifelse, SSAValue(1), SSAValue(2), SSAValue(3)), # ::Tuple{Int} (e.g. from inlining)
    Expr(:call, Core.getfield, SSAValue(4), 1), # ::Int
    ReturnNode(SSAValue(5))
]
    try
        argtypes = Any[Bool]
        ssavaluetypes = Any[Bool, Tuple{Int}, Tuple{Float64}, Tuple{Int}, Int, Any]
        ir = make_ircode(code; slottypes=argtypes, ssavaluetypes, verify=true)
        Compiler.__set_check_ssa_counts(true)
        ir = Compiler.sroa_pass!(ir)
        Compiler.verify_ir(ir)
    finally
        Compiler.__set_check_ssa_counts(false)
    end
end

# Test SROA all_same on NewNode
let code = Any[
    # Block 1
    Expr(:call, tuple, Argument(1)),
    GotoIfNot(Argument(4), 5),
    # Block 2
    Expr(:call, tuple, Argument(2)),
    GotoIfNot(Argument(4), 9),
    # Block 3
    PhiNode(Int32[2, 4], Any[SSAValue(1), SSAValue(3)]),
    Expr(:call, getfield, SSAValue(5), 1),
    Expr(:call, tuple, SSAValue(6), Argument(2)), # ::Tuple{Int, Int}
    Expr(:call, tuple, SSAValue(7), Argument(3)), # ::Tuple{Tuple{Int, Int}, Int}
    # Block 4
    PhiNode(Int32[4, 8], Any[nothing, SSAValue(8)]),
    Expr(:call, Core.Intrinsics.not_int, Argument(4)),
    GotoIfNot(SSAValue(10), 13),
    # Block 5
    ReturnNode(1),
    # Block 6
    PiNode(SSAValue(9), Tuple{Tuple{Int, Int}, Int}),
    Expr(:call, getfield, SSAValue(13), 1),
    Expr(:call, getfield, SSAValue(14), 1),
    ReturnNode(SSAValue(15))
]

    argtypes = Any[Int, Int, Int, Bool]
    ssavaluetypes = Any[Tuple{Int}, Any, Tuple{Int}, Any, Tuple{Int}, Int, Tuple{Int, Int}, Tuple{Tuple{Int, Int}, Int},
                        Union{Nothing, Tuple{Tuple{Int, Int}, Int}}, Bool, Any, Any,
                        Tuple{Tuple{Int, Int}, Int},
                        Tuple{Int, Int}, Int, Any]
    ir = make_ircode(code; slottypes=argtypes, ssavaluetypes, verify=true)
    ir = Compiler.sroa_pass!(ir)
    Compiler.verify_ir(ir)
    ir = Compiler.compact!(ir)
    Compiler.verify_ir(ir)
end

# Test correctness of current_scope folding
@eval function scope_folding()
    $(Expr(:tryfinally,
        Expr(:block,
            Expr(:tryfinally, :(), :(), 2),
            :(return Core.current_scope())),
    :(), 1))
end

@eval function scope_folding_opt()
    $(Expr(:tryfinally,
        Expr(:block,
            Expr(:tryfinally, :(), :(), :(Base.inferencebarrier(2))),
            :(return Core.current_scope())),
    :(), :(Base.inferencebarrier(1))))
end

@test scope_folding() == 1
@test scope_folding_opt() == 1
@test_broken fully_eliminated(scope_folding)
@test_broken fully_eliminated(scope_folding_opt)
let ir = first(only(Base.code_ircode(scope_folding, ())))
    @test Compiler.compute_trycatch(ir) isa Compiler.HandlerInfo
end
let ir = first(only(Base.code_ircode(scope_folding_opt, ())))
    @test Compiler.compute_trycatch(ir) isa Compiler.HandlerInfo
end

# Function that happened to have lots of sroa that
# happened to trigger a bad case in the renamer. We
# just want to check this doesn't crash in inference.
function f52610()
    slots_dict = IdDict()
    for () in Base.inferencebarrier(1)
       for x in 1
           if Base.inferencebarrier(true)
               slots_dict[x] = 0
           end
       end
    end
    return nothing
end
@test code_typed(f52610)[1][2] === Nothing

# Issue #52703
@eval function f52703()
    try
        $(Expr(:tryfinally,
            Expr(:block,
                Expr(:tryfinally, :(), :(), 2),
                :(return Base.inferencebarrier(Core.current_scope)()::Int)),
        :(), 1))
    catch
        return 1
    end
    return 0
end
@test code_typed(f52703)[1][2] === Int

# Issue #52858 - compaction gets confused by pending node
let code = Any[
    # Block 1
    GotoIfNot(true, 6),
    # Block 2
    Expr(:call, println, 1),
    Expr(:call, Base.inferencebarrier, true),
    GotoIfNot(SSAValue(3), 6),
    # Block 3
    nothing,
    # Block 4
    PhiNode(Int32[1, 4, 5], Any[1, 2, 3]),
    ReturnNode(SSAValue(6))
]
    ir = make_ircode(code)
    Compiler.insert_node!(ir, SSAValue(5),
        Compiler.NewInstruction(
            Expr(:call, println, 2), Nothing, Int32(1)),
            #= attach_after = =# true)
    ir = Compiler.compact!(ir, true)
    @test Compiler.verify_ir(ir) === nothing
    @test count(x->isa(x, GotoIfNot), ir.stmts.stmt) == 1
end

# Issue #52857 - Affinity of sroa definedness check
let code = Any[
    Expr(:new, ImmutableRef{Any}),
    GotoIfNot(Argument(1), 4),
    Expr(:call, GlobalRef(Base, :getfield), SSAValue(1), 1), # Will throw
    ReturnNode(1)
]
    ir = make_ircode(code; ssavaluetypes = Any[ImmutableRef{Any}, Any, Any, Any], slottypes=Any[Bool], verify=true)
    ir = Compiler.sroa_pass!(ir)
    @test Compiler.verify_ir(ir) === nothing
    @test !any(iscall((ir, getfield)), ir.stmts.stmt)
    @test length(ir.cfg.blocks[end].stmts) == 1
end

# https://github.com/JuliaLang/julia/issues/47065
# `Compiler.sort!` should be able to handle a big list
let n = 1000
    ex = :(return 1)
    for _ in 1:n
        ex = :(rand() < .1 && $(ex))
    end
    @eval global function f_1000_blocks()
        $ex
        return 0
    end
end
@test f_1000_blocks() == 0

# https://github.com/JuliaLang/julia/issues/53521
# Incorrect scope counting in :leave
using Base.ScopedValues
function f53521()
    VALUE = ScopedValue(1)
    @with VALUE => 2 begin
        for i = 1
            @with VALUE => 3 begin
                try
                    foo()
                catch
                    nothing
                end
            end
        end
    end
end
let (ir,rt) = only(Base.code_ircode(f53521, ()))
    @test rt == Nothing
    Compiler.verify_ir(ir)
    Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)
end

Base.@assume_effects :foldable Base.@constprop :aggressive function f53521(x::Int, ::Int)
    VALUE = ScopedValue(x)
    @with VALUE => 2 begin
        for i = 1
            @with VALUE => 3 begin
                local v
                try
                    v = sin(VALUE[])
                catch
                    v = nothing
                end
                return v
            end
        end
    end
end
let (ir,rt) = only(Base.code_ircode((Int,)) do y
        f53521(1, y)
    end)
    @test rt == Union{Nothing,Float64}
end

# issue #62082: a frame-less (`catch_dest == 0`) EnterNode's scope operand must be
# renumbered too, else `Core.current_scope()` reads a stale value in the scoped region
let sval = ScopedValue(1)
    @noinline observe_scope() = Core.current_scope()
    function scope_renumber(c::Bool)
        if c
            error("x")
        end
        @with sval => 2 observe_scope()
    end
    @test scope_renumber(false) isa Base.ScopedValues.Scope
    @test_throws ErrorException scope_renumber(true)
end

# Test that adce_pass! sets Refined on PhiNode values
let code = Any[
    # Basic Block 1
    GotoIfNot(false, 3)
    # Basic Block 2
    nothing
    # Basic Block 3
    PhiNode(Int32[1, 2], Any[1.0, 1])
    ReturnNode(Core.SSAValue(3))
]
    ir = make_ircode(code; ssavaluetypes=Any[Any, Nothing, Union{Int64, Float64}, Any])
    (ir, made_changes) = Compiler.adce_pass!(ir)
    @test made_changes
    @test (ir[Core.SSAValue(length(ir.stmts))][:flag] & Compiler.IR_FLAG_REFINED) != 0
end

# JuliaLang/julia#52991: statements that may not :terminate should not be deleted
@noinline Base.@assume_effects :effect_free :nothrow function issue52991(n)
    local s = 0
    try
        while true
            yield()
            if n - rand(1:10) > 0
                s += 1
            else
                break
            end
        end
    catch
    end
    return s
end
@test !Compiler.is_removable_if_unused(Base.infer_effects(issue52991, (Int,)))
let src = code_typed1((Int,)) do x
        issue52991(x)
        nothing
    end
    @test count(isinvoke(:issue52991), src.code) == 1
end
let t = @async begin
        issue52991(11) # this call never terminates
        nothing
    end
    sleep(1)
    if istaskdone(t)
        ok = false
    else
        ok = true
        schedule(t, InterruptException(); error=true)
    end
    @test ok
end

# JuliaLang/julia47664
@test !fully_eliminated() do
    any(isone, Iterators.repeated(0))
end
@test !fully_eliminated() do
    all(iszero, Iterators.repeated(0))
end

## Test that cfg_simplify respects implicit `unreachable` terminators
let code = Any[
        # block 1
        GotoIfNot(Core.Argument(2), 4),
        # block 2
        Expr(:call, Base.throw, "error"), # an implicit `unreachable` terminator
        # block 3
        Expr(:call, :opaque),
        # block 4
        ReturnNode(nothing),
    ]
    ir = make_ircode(code; ssavaluetypes=Any[Any, Union{}, Any, Union{}])

    # Unfortunately `compute_basic_blocks` does not notice the `throw()` so it gives us
    # a slightly imprecise CFG. Instead manually construct the CFG we need for this test:
    empty!(ir.cfg.blocks)
    push!(ir.cfg.blocks, BasicBlock(StmtRange(1,1), [], [2,4]))
    push!(ir.cfg.blocks, BasicBlock(StmtRange(2,2), [1], []))
    push!(ir.cfg.blocks, BasicBlock(StmtRange(3,3), [], []))
    push!(ir.cfg.blocks, BasicBlock(StmtRange(4,4), [1], []))
    empty!(ir.cfg.index)
    append!(ir.cfg.index, Int[2,3,4])
    ir.stmts.stmt[1] = GotoIfNot(Core.Argument(2), 4)

    Compiler.verify_ir(ir)
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)
    @test length(ir.cfg.blocks) == 3 # should have removed block 3
end

let code = Any[
        # block 1
        EnterNode(4, 1),
        # block 2
        GotoNode(3), # will be turned into nothing
        # block 3
        GotoNode(5),
        # block 4
        ReturnNode(),
        # block 5
        Expr(:leave, SSAValue(1)),
        # block 6
        GotoIfNot(Core.Argument(1), 8),
        # block 7
        ReturnNode(1),
        # block 8
        ReturnNode(2),
    ]
    ir = make_ircode(code; ssavaluetypes=Any[Any, Any, Any, Any, Any, Any, Union{}, Union{}], verify=true)
    @test length(ir.cfg.blocks) == 8

    # Union typed deletion marker in basic block 2
    Compiler.setindex!(ir, nothing, SSAValue(2))

    # Test cfg_simplify
    Compiler.verify_ir(ir)
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)
    @test length(ir.cfg.blocks) == 6
    gotoifnot = Compiler.last(ir.cfg.blocks[3].stmts)
    inst = ir[SSAValue(gotoifnot)]
    @test isa(inst[:stmt], GotoIfNot)
    # Make sure we didn't accidentally schedule the unreachable block as
    # fallthrough
    @test isdefined(ir[SSAValue(gotoifnot+1)][:inst]::ReturnNode, :val)
end

# Make sure that PhiNode values containing forward references are eventually updated.
let code = Any[
             # block 1
    #= %1 =# Argument(2),
    #= %2 =# GotoNode(4),
             # block 2
    #= %3 =# GotoNode(4), # will be removed, shifting SSA indices by 1
             # block 3
    #= %4 =# PhiNode(Int32[1, 9, 13], Any[SSAValue(1), SSAValue(6), SSAValue(6)]),
    #= %5 =# GotoNode(6),
             # block 4
    #= %6 =# Expr(:call, :add_int, Argument(2), 1),
    #= %7 =# GotoIfNot(Argument(3), 9),
             # block 5
    #= %8 =# ReturnNode(Argument(3)),
             # block 6
    #= %9 =# GotoIfNot(Argument(3), 4),
             # block 7
    #= %10=# GotoIfNot(Argument(3), 12),
             # block 8
    #= %11=# GotoNode(13),
             # block 9
    #= %12=# GotoNode(13),
             # block 10
    #= %13=# GotoNode(4),
    ]
    ssavaluetypes = Any[Int64, Any, Any, Int64, Any, Int64, Any, Int64, Any, Any, Any, Any, Any]
    slottypes = Any[Any, Int, Bool]
    ir = make_ircode(code; ssavaluetypes, slottypes, verify=true)
    @test length(ir.cfg.blocks) == 10
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)
    @test length(ir.cfg.blocks) == 6
    phistmt = ir.cfg.blocks[2].stmts[1]
    phinode = ir[SSAValue(phistmt)][:stmt]
    @test isa(phinode, PhiNode)
    @test phinode.values[2] == phinode.values[3] == SSAValue(5)
end

# A block that may fall through has to be followed by the next one, also if a jump reaches that one
# first.
let code = Any[
        # block 1
        GotoIfNot(Argument(2), 7),
        # block 2
        GotoNode(8),
        # block 3 (dominates block 5, but only blocks 6 and 7 lead to it)
        Expr(:call, :opaque),
        GotoIfNot(Argument(2), 6),
        # block 4
        ReturnNode(nothing),
        # block 5 (falls through to block 6, which is reached before block 3)
        Expr(:call, :opaque, SSAValue(3)),
        # block 6
        GotoIfNot(Argument(2), 3),
        # block 7
        Expr(:call, :opaque),
        GotoNode(3),
    ]
    ir = make_ircode(code; slottypes=Any[Tuple{}, Bool])
    ir = Compiler.cfg_simplify!(ir)
    @test Compiler.verify_ir(ir) === nothing
end
# The blocks are sorted again if one comes before a block that dominates it, which can happen when a
# branch is folded
let code = Any[
        # block 1
        GotoIfNot(Argument(2), 6),
        # block 2
        ReturnNode(0),
        # block 3 (the handler for block 5, which dominates it)
        PhiCNode(Any[SSAValue(6), SSAValue(9)]),
        Expr(:pop_exception, SSAValue(7)),
        ReturnNode(SSAValue(3)),
        # block 4
        UpsilonNode(1),
        # block 5
        EnterNode(3),
        # block 6 (throws, and has no successor)
        Expr(:call, throw, 1),
        # block 7 (unreachable)
        UpsilonNode(2),
        GotoNode(9),
    ]
    ir = make_ircode(code; slottypes=Any[Tuple{}, Bool], verify=false)
    ir[SSAValue(8)][:type] = Union{}
    Compiler.kill_edge!(ir, 6, 7)
    ir = Compiler.cfg_simplify!(ir)
    Compiler.verify_ir(ir)
    idoms = Compiler.construct_domtree(ir).idoms_bb
    @test all(bb -> idoms[bb] < bb, eachindex(idoms))
    @test Core.OpaqueClosure(ir)(false) === 1
end
# A statement of type `Union{}` doesn't end the control flow if its block still has a successor.
# irinterp leaves such a block behind if it finds that a call after a loop throws.
let code = Any[
        # block 1
        GotoIfNot(Argument(2), 3),
        # block 2
        GotoNode(5),
        # block 3
        Expr(:call, :opaque),
        GotoNode(6),
        # block 4 (merged into block 2, and has to be followed by block 5)
        Expr(:call, throw, 1),
        # block 5
        ReturnNode(nothing),
    ]
    ir = make_ircode(code; slottypes=Any[Tuple{}, Bool])
    ir[SSAValue(5)][:type] = Union{}
    ir = Compiler.cfg_simplify!(ir)
    @test Compiler.verify_ir(ir) === nothing
end

# https://github.com/JuliaLang/julia/issues/54596
# finalized object's uses have no postdominator
let f = (x)->nothing, mi = Base.method_instance(f, (Base.RefValue{Nothing},)), code = Any[
   # Basic Block 1
   Expr(:new, Base.RefValue{Nothing}, nothing)
   Expr(:call, Core.finalizer, f, SSAValue(1), true, mi)
   GotoIfNot(false, 6)
   # Basic Block 2
   Expr(:call, Base.getfield, SSAValue(1), :x)
   ReturnNode(SSAValue(4))
   # Basic Block 3
   Expr(:call, Base.getfield, SSAValue(1), :x)
   ReturnNode(SSAValue(6))
]
   ir = make_ircode(code; ssavaluetypes=Any[Base.RefValue{Nothing}, Nothing, Any, Nothing, Any, Nothing, Any], verify=true)
   inlining = Compiler.InliningState(Compiler.NativeInterpreter())
   ir = Compiler.sroa_pass!(ir, inlining)
   Compiler.verify_ir(ir)
end

let code = Any[
        # block 1
        GotoNode(4), # skip
        # block 2
        Expr(:leave, SSAValue(4)), # not domsorted - make sure we move it correctly
        # block 3
        ReturnNode(2),
        # block 4
        EnterNode(7),
        # block 5
        GotoIfNot(Argument(1), 2),
        # block 6
        Expr(:leave, SSAValue(4)),
        # block 7
        ReturnNode(1),
        # block 8
        ReturnNode(nothing),
    ]
    ir = make_ircode(code; ssavaluetypes=Any[Any, Any, Union{}, Any, Any, Any, Union{}, Union{}], verify=false)
    @test length(ir.cfg.blocks) == 8

    # The IR should remain valid after domsorting
    # (esp. including the insertion of new BasicBlocks for any fix-ups)
    domtree = Compiler.construct_domtree(ir)
    ir = Compiler.domsort_ssa!(ir, domtree)
    Compiler.verify_ir(ir)
end

let code = Any[
        # block 1
        GotoNode(5), # skip
        # block 2
        Expr(:gc_preserve_end, SSAValue(7)), # not domsorted
        Expr(:gc_preserve_end, SSAValue(100)), # compaction can leave an out-of-range value here
        ReturnNode(1),
        # block 3
        GotoIfNot(Argument(1), 2),
        # block 4
        Expr(:call, throw, 1), # no successor, once the edge to the next block is gone
        # block 5
        Expr(:gc_preserve_begin, Argument(1)), # unreachable, but used in block 2
        GotoNode(2),
        # block 6
        GotoNode(7),
    ]
    ir = make_ircode(code; ssavaluetypes=Any[Any, Nothing, Nothing, Any, Any, Union{}, Any, Any, Any], verify=false)
    Compiler.kill_edge!(ir, 4, 5)
    # new nodes go away with their (unreachable) block
    dropped = Compiler.insert_node!(ir, 8, Compiler.NewInstruction(UpsilonNode(1), Int))
    kept = Compiler.insert_node!(ir, 5, Compiler.NewInstruction(UpsilonNode(2), Int))
    phic = Compiler.insert_node!(ir, 2, Compiler.NewInstruction(PhiCNode(Any[dropped, kept]), Int))
    ir[SSAValue(4)][:stmt] = ReturnNode(phic)
    ir = Compiler.domsort_ssa!(ir, Compiler.construct_domtree(ir))
    Compiler.verify_ir(ir)
    @test length(ir.cfg.blocks) == 4
    @test isempty(ir.cfg.blocks[3].succs)
    @test length(ir.new_nodes) == 2
    ir = Compiler.compact!(ir)
    Compiler.verify_ir(ir)
    phic = only(stmt for stmt in ir.stmts.stmt if isa(stmt, PhiCNode))
    @test ir[only(phic.values)][:stmt] === UpsilonNode(2)
end

# https://github.com/JuliaLang/julia/issues/57141
# don't eliminate `setfield!` when the field is to be used
let src = code_typed1(()) do
        ref = Ref{Any}()
        ref[] = 0
        @assert isdefined(ref, :x)
        inner() = ref[] + 1
        (inner(), ref[])
    end
    @test count(iscall((src, setfield!)), src.code) == 1
end

# the same if an unused load is deleted with the `PiNode` that it goes through
function unused_load_of_pi(v)
    ref = Ref{Any}()
    ref[] = v
    _, isset = isassigned(ref) ? (ref[], true) : (nothing, false)
    return isset ? ref : nothing
end
@test unused_load_of_pi(1)[] == 1

# the same if another `setfield!` is deleted
let src = code_typed1((Int,)) do v
        ref = Ref(0)
        ref[] = v
        t = Base.@assume_effects :removable (setfield!(ref, :x, v), v)
        return ref, t[2]
    end
    @test count(iscall((src, setfield!)), src.code) == 1
end

module _Partials_irpasses
    mutable struct Partial
        x::String
        y::Integer
        z::Any
        Partial() = new()
    end
end

# once `isdefined(p, name)` holds, this information should be kept
# as a `PartialStruct` over `p` for subsequent constant propagation.
let src = code_typed1(()) do
        p = _Partials_irpasses.Partial()
        invokelatest(identity, p)
        isdefined(p, :z) && isdefined(p, :x) || return nothing
        isdefined(p, :x) & isdefined(p, :z)
    end
    @test count(iscall((src, isdefined)), src.code) == 2
end

# optimize `isdefined` away in the presence of a dominating `setfield!`
let src = code_typed1(()) do
        a = Ref{Any}()
        setfield!(a, :x, 2)
        invokelatest(identity, a)
        isdefined(a, :x) && return 1.0
        a[]
    end
    @test count(iscall((src, isdefined)), src.code) == 0
end

# only eliminate `isdefined` and `getfield` with an atomic ordering if that is valid
let f(x) = isdefined(Ref(x), :x, true)
    @test_throws TypeError f(1)
end
let f(x, order) = getfield(Ref(x), :x, order, :not_atomic) # the last argument is `boundscheck`
    src = code_typed1(f, (Int,Int))
    @test count(iscall((src, getfield)), src.code) == 1
    @test_throws TypeError f(1, 1)
end
let f(x) = getfield(Some(x), :value, :acquire, :not_atomic)
    @test_throws TypeError f(1)
end
@test fully_eliminated(x -> getfield(Ref(x), :x, :not_atomic, true), (Int,); retval=Core.Argument(2))
@test fully_eliminated(x -> isdefined(Ref(x), :x, :not_atomic), (Int,); retval=true)

# eliminating a `setfield!` must keep its return value
sroa_setfield_return(y::Int) = setfield!(Ref(0), :x, y)
let src = code_typed1(sroa_setfield_return, (Int,))
    @test !any(iscall((src, setfield!)), src.code)
    @test src.code[end] == ReturnNode(Argument(2))
end
@test sroa_setfield_return(42) == 42

# We should successfully fold the default values of a ScopedValue
const svalconstprop = ScopedValue(1)
foosvalconstprop() = svalconstprop[]

let src = code_typed1(foosvalconstprop, ())
    function is_constfield_load(expr)
        iscall((src, getfield))(expr) && expr.args[3] in (:(:has_default), :(:default))
    end
    @test count(is_constfield_load, src.code) == 0
end

# JuliaLang/julia#58330: propagate SROA type refinements through scoped value reads and comparisons
const sval58330 = ScopedValue(1)
struct SROAEgalNonConst
    x::Any
end

@testset "SROA type refinement propagation" begin
    let (ir, _) = only(Base.code_ircode(()) do
            @with sval58330 => 2 sval58330[]
        end)
        ret = only(filter(isreturn, ir.stmts.stmt))
        @test singleton_type(Compiler.argextype(ret.val, ir)) === 2
    end

    let (ir, _) = only(Base.code_ircode(()) do
            with(sval58330 => 2) do
                sval58330[]
            end
        end)
        ret = only(filter(isreturn, ir.stmts.stmt))
        @test singleton_type(Compiler.argextype(ret.val, ir)) === 2
    end

    let (ir, _) = only(Base.code_ircode(
            (Bool, Int, Float64, String); optimize_until="CC: SROA") do b, x, y, z
            local val
            if b
                val = SROAEgalNonConst(x)
            else
                val = SROAEgalNonConst(y)
            end
            val.x === z
        end)
        ret = only(filter(isreturn, ir.stmts.stmt))
        @test singleton_type(Compiler.argextype(ret.val, ir)) === false
    end
end
# JuliaLang/julia #59548
# Rewrite `Core._apply_iterate` to use `Core.svec` instead of `tuple` to better match
# the codegen ABI
let src = code_typed1((Vector{Any},)) do xs
        println(stdout, xs...)
    end
    @test count(iscall((src, Core.svec)), src.code) == 1
end
let src = code_typed1((Vector{Any},)) do xs
        println(stdout, 1, xs...) # convert tuples represented by `PartialStruct`
    end
    @test count(iscall((src, Core.svec)), src.code) == 1
end
# The φ-node for `n[]` has to go before the `svec`, which was inserted at the same place earlier
function splat_after_branch(c, x, xs)
    n = Ref(1)
    c && (n[] = 2)
    ys = (x..., xs...)
    return n[], ys
end
let ir = only(Base.code_ircode(splat_after_branch, (Bool, Tuple{Int}, Vector{Int})))[1]
    @test Compiler.verify_ir(ir) === nothing
end

# Negative NewSSAValue ids must be preserved during compaction
function f_57827(op, init, x)
    v = op(init, x)
    i = 0
    while i < 1
        v = op(v, x)
        i += 1
    end
    return v
end
let rf = (acc, x) -> ifelse(x > acc[1], (x,), (acc[1],))
    @test f_57827(rf, (0.0,), 1) === (1,)
    ir = first(only(Base.code_ircode(f_57827, (typeof(rf), Tuple{Float64}, Int64); optimize_until="CC: SROA")))
    @test ir isa Compiler.IRCode
end

# The value of a φ-node with a single predecessor can be a node that SROA has just inserted
inserted_phi_fail(i) = (Ref(false)[] || error("failed"); nothing) # inferred to return `nothing`
let f = function (n)
        p = (x = 0,)
        for i in 1:n
            p = p.x < 100 ? (x = i,) : inserted_phi_fail(i)
        end
        return p.x
    end
    try
        Compiler.__set_check_ssa_counts(true)
        @test !any(isnew, code_typed1(f, (Int,)).code)
    finally
        Compiler.__set_check_ssa_counts(false)
    end
    @test f(3) == 3
end

# Test that SROA lifting cache deduplicates phi nodes when multiple
# getfield calls access the same field of the same phi node.
struct LiftCachePoint
    x::Float64
    y::Float64
end
let src = code_typed1((Bool,)) do cond
        p = cond ? LiftCachePoint(1.0, 2.0) : LiftCachePoint(3.0, 4.0)
        return abs(p.x) + p.x * 2.0
    end
    @test count(isnew, src.code) == 0
    @test !any(iscall((src, getfield)), src.code)
    # the lifting cache should deduplicate: only 1 phi for `p.x`, not 2
    @test count(x -> isa(x, Core.PhiNode), src.code) == 1
end

# For the inner tuple of `p`, SROA inserts a φ-node into the loop, which comes after the block at
# `done`. The `x` of the current iteration does not dominate it.
Base.@constprop :none @inline function previous_field(n, i)
    if false
        @label done
        return p[i][i]
    end
    p = nothing
    k = 0
    while true
        x = 10k
        k >= n && p !== nothing && @goto done
        p = ((x,),)
        k += 1
    end
end
previous_field(n) = previous_field(n, 1)
@test previous_field(1) == 0

function inserted_phi_goto(x)
    r = Ref{Any}(x)
    if false
        @label a
        return r[]
    end
    r[] += 1
    r[] * 100
    @goto a
end
function inserted_phi_collatz(n, ::Val{skipcheck}) where skipcheck
    st = Ref{Any}(n)
    k = Ref{Any}(0)
    skipcheck && @goto step
    @label check
    st[] == 1 && return k[]
    @label step
    st[] = iseven(st[]) ? st[] ÷ 2 : 3st[] + 1
    k[] += 1
    @goto check
end
@testset "#53011: forward reference from inserted phi" begin
    @test inserted_phi_goto(15) == 16
    @test code_typed1(inserted_phi_collatz, (Int, Val{true})) isa CodeInfo
    @test inserted_phi_collatz(6, Val(true)) == 8
end

# Folding a branch can show that a block is dead after compaction has passed that block, or
# something that refers to it.
# Here the catch block is the header of a loop, so its `φᶜ` comes before the `ϒ` on the back edge
function compact_dead_back_edge(x::Int)
    try
        x > 10 && error()
    catch
        while Ref(false)[]
            x += 1
        end
        return x
    end
end
# The block after `@label again` is compacted while the branch back to it still seems possible
function compact_dead_phi(x::Int, n::Int)
    a = Ref(false)
    a[] || @goto check
    @label again
    w = n > 1 ? x : nothing
    w = n > 4 ? w : 2.0
    w isa Int && (x += w) # the only use of the last `φ` for `w` is a `π`
    @label check
    a[] && @goto again
    return x
end
# A dead loop that compaction has not reached yet, in which `again` leads back to itself
function compact_dead_loop(x::Bool)
    a = Ref(false)
    a[] && @goto inside
    a[] || @goto done
    @label again
    if x
        @label done
        return
    end
    @label inside
    @goto again
end
# Here `v` is undefined on the edge that goes away
function compact_dead_undef(x::Int, n::Int)
    a = Ref(false)
    if x > n
        v = x
        @label merge
        return v
    end
    a[] && @goto merge
    return 0
end
for (f, args) in ((compact_dead_back_edge, (Int,)), (compact_dead_phi, (Int, Int)),
                  (compact_dead_loop, (Bool,)), (compact_dead_undef, (Int, Int)))
    ir = try
        Compiler.__set_check_ssa_counts(true)
        only(Base.code_ircode(f, args))[1]
    finally
        Compiler.__set_check_ssa_counts(false)
    end
    Compiler.verify_ir(ir)
end
@test compact_dead_back_edge(20) == 20
# The edge that goes away leads back to a block with a `π` before its `φ`
let ir = make_ircode(Any[
        # block 1
        nothing,
        # block 2
        PiNode(Argument(2), Bool),
        PhiNode(Int32[1, 4], Any[1, 2]),
        GotoIfNot(true, 2),
        # block 3
        ReturnNode(SSAValue(3)),
    ]; slottypes=Any[Any, Any], ssavaluetypes=Any[Nothing, Bool, Int, Any, Any])
    ir = Compiler.compact!(ir, true)
    Compiler.verify_ir(ir)
    phi = only(filter(stmt -> isa(stmt, PhiNode), ir.stmts.stmt))
    @test phi.values == Any[1]
end
# The dead block ends in a `ϒ`. When the `φᶜ` no longer uses it, the use count must say so, but
# the `unreachable` that takes its place must stay.
let ir = make_ircode(Any[
        # block 1
        EnterNode(8),
        # block 2
        GotoIfNot(false, 5),
        # block 3
        UpsilonNode(1),
        UpsilonNode(2),
        # block 4
        UpsilonNode(3),
        GotoIfNot(true, 3),
        # block 5
        ReturnNode(0),
        # block 6
        PhiCNode(Any[SSAValue(3), SSAValue(4), SSAValue(5)]),
        ReturnNode(SSAValue(8)),
    ]; ssavaluetypes=Any[Any, Any, Int, Int, Int, Any, Any, Int, Any], verify=false)
    ir[SSAValue(4)][:flag] |= Compiler.IR_FLAGS_REMOVABLE
    Compiler.verify_ir(ir)
    try
        Compiler.__set_check_ssa_counts(true)
        ir = Compiler.compact!(ir, true)
    finally
        Compiler.__set_check_ssa_counts(false)
    end
    Compiler.verify_ir(ir)
    phic = only(filter(stmt -> isa(stmt, PhiCNode), ir.stmts.stmt))
    @test ir[only(phic.values)][:stmt] === UpsilonNode(3)
    @test ir[SSAValue(last(ir.cfg.blocks[3].stmts))][:stmt] === ReturnNode()
end
# Here the `ϒ`s are inserted while compacting, the second one into a dead block
let ir = make_ircode(Any[
        # block 1
        EnterNode(4),
        # block 2
        Expr(:leave, SSAValue(1)),
        # block 3
        ReturnNode(0),
        # block 4
        PhiCNode(Any[]),
        GotoIfNot(false, 7),
        # block 5
        GotoNode(4),
        # block 6
        ReturnNode(SSAValue(4)),
    ])
    compact = Compiler.IncrementalCompact(ir, #=allow_cfg_transforms=#true)
    for (pos, val) in (5 => 1, 6 => 2)
        upsilon = Compiler.NewInstruction(UpsilonNode(val), Int)
        push!(ir[SSAValue(4)][:stmt].values, Compiler.insert_node!(compact, SSAValue(pos), upsilon))
    end
    foreach(identity, compact)
    ir = Compiler.finish(compact)
    phic = only(filter(stmt -> isa(stmt, PhiCNode), ir.stmts.stmt))
    @test [ir[value][:stmt] for value in phic.values] == [UpsilonNode(1)]
end

# JuliaLang/julia#65450: when SROA forwards the stored value to a field read, it must keep
# the type inference narrowed the read to, even if the stored value has a wider type
getfield_objects_narrowed65450(src::CodeInfo) = all(src.code) do @nospecialize stmt
    !iscall((src, getfield), stmt) || argextype(stmt.args[2], src) === Some{Int8}
end

struct NarrowedRead65450
    x::Union{Some{Int8}, Nothing}
end
@inline function narrowed_read_wrap65450(x::Float32)
    return x > 0 ? NarrowedRead65450(Some(Int8(1))) :
           x < 0 ? NarrowedRead65450(Some(Int8(-1))) : NarrowedRead65450(nothing)
end
function narrowed_read65450(x::Float32)
    found = narrowed_read_wrap65450(x)
    found.x isa Nothing && return Int8(0)
    return found.x.value
end

# the stored value and the narrowed read have overlapping types, neither containing the other
@noinline narrowed_overlap_val65450(v::Float32) = v > 0 ? Some(Int8(1)) : nothing
struct NarrowedOverlapRead65450
    x::Any
end
function narrowed_overlap_read65450(v::Float32)
    found = NarrowedOverlapRead65450(narrowed_overlap_val65450(v))
    found.x isa Some || return Int8(0)
    return found.x.value
end

mutable struct NarrowedMutableRead65450
    const x::Union{Some{Int8}, Nothing}
    NarrowedMutableRead65450(b::Bool) = new(b ? Some(Int8(1)) : nothing)
end
function narrowed_mutable_read65450(b::Bool)
    found = NarrowedMutableRead65450(b)
    found.x isa Nothing && return Int8(0)
    return found.x.value
end

mutable struct NarrowedMutableOverlapRead65450
    const x::Any
    NarrowedMutableOverlapRead65450(v::Float32) = new(narrowed_overlap_val65450(v))
end
function narrowed_mutable_overlap_read65450(v::Float32)
    found = NarrowedMutableOverlapRead65450(v)
    found.x isa Some || return Int8(0)
    return found.x.value
end

mutable struct NarrowedAnyRead65450
    const x::Any
    NarrowedAnyRead65450(b::Bool) = new(b ? 1.0 : "a")
end
function narrowed_any_read65450(b::Bool)
    found = NarrowedAnyRead65450(b)
    found.x isa Real || return 0
    return found.x isa Int ? 1 : 2
end

@testset "#65450: SROA keeps the type inference narrowed a field read to" begin
    # immutable structs
    @test is_load_forwarded(code_typed1(narrowed_read65450, (Float32,)))
    @test narrowed_read65450.(Float32[2, -1, 0]) == Int8[1, -1, 0]

    @test getfield_objects_narrowed65450(code_typed1(narrowed_overlap_read65450, (Float32,)))
    @test narrowed_overlap_read65450(1f0) === Int8(1)
    @test narrowed_overlap_read65450(-1f0) === Int8(0)

    # mutable structs
    let src = code_typed1(narrowed_mutable_read65450, (Bool,))
        @test !any(isnew, src.code)
        @test getfield_objects_narrowed65450(src)
    end
    @test narrowed_mutable_read65450(true) === Int8(1)
    @test narrowed_mutable_read65450(false) === Int8(0)

    let src = code_typed1(narrowed_mutable_overlap_read65450, (Float32,))
        @test !any(isnew, src.code)
        @test getfield_objects_narrowed65450(src)
    end
    @test narrowed_mutable_overlap_read65450(1f0) === Int8(1)
    @test narrowed_mutable_overlap_read65450(-1f0) === Int8(0)

    # the narrowed type must not be taken for more than inference proved
    let src = code_typed1(narrowed_any_read65450, (Bool,))
        @test !any(isnew, src.code)
        @test !any(src.code) do @nospecialize stmt
            isa(stmt, ReturnNode) && isdefined(stmt, :val) && stmt.val === 1
        end
    end
    @test narrowed_any_read65450(true) == 2
    @test narrowed_any_read65450(false) == 0
end

@testset "try_resolve_finalizer! narrows finalizer_stmt to Expr" begin
    sig = Tuple{
        Compiler.IRCode, Int, Int, Compiler.SSADefUse, Compiler.InliningState,
        Compiler.LazyDomtree, Compiler.LazyPostDomtree,
        Compiler.CallInfo, Bool,
    }
    src = code_typed1(Compiler.try_resolve_finalizer!, sig)
    # `finalizer_stmt` should be narrowed to `Expr` so `length(finalizer_stmt.args) >= 4`
    # does not dispatch dynamically on `>=(::Any, ::Int)`.
    @test !any(src.code) do @nospecialize stmt
        isa(stmt, Expr) && stmt.head === :call && length(stmt.args) >= 1 &&
            (stmt.args[1] === GlobalRef(Compiler, :(>=)) ||
             stmt.args[1] === GlobalRef(Base, :(>=)) ||
             stmt.args[1] === (>=))
    end
end

# A single-valued φ-node that SROA inserts can have a value that is a `NewSSAValue`. The dead loop
# leaves the φ-node that gets lifted here.
@inline function dead_loop_identity(@nospecialize x)
    y = x
    while Ref(false)[]
        y = nothing
    end
    return y
end
function lift_single_value_phi(n)
    x = nothing
    y = 1
    for i in 1:n
        Base.inferencebarrier(y === nothing)
        x === nothing || Base.inferencebarrier(1)
        x = dead_loop_identity(y)
        y = iseven(i) ? 3 : nothing
    end
    return x
end
@test code_typed1(lift_single_value_phi, (Int,)) isa Core.CodeInfo
@test lift_single_value_phi(1) === 1
@test lift_single_value_phi(2) === nothing
@test lift_single_value_phi(3) === 3

# SROA must not forward the initial value of a field to a handler, or past it, if the body of
# the `try` stored to the field: no φ node can carry the stored value, for lack of a CFG edge.
# The inner handler never ends normally, so the object is live only into the outer one.
@inline function store_in_nested_try!(r, b::Bool)
    try
        try
            r[] = 2
            b && error()
        catch
            rethrow()
        end
    catch
    end
    nothing
end
@test (b -> (r = Ref(1); store_in_nested_try!(r, b); r[]))(true) == 2
# an object that no handler needs is still taken apart
@test !any(isnew, code_typed1((Int, Bool)) do x, b
    y = 0
    try
        r = Ref(x)
        r[] += 1
        b && error()
        y = r[]
    catch
    end
    return y
end.code)

# If `new` leaves the field undefined, SROA walks back through the catch block, which has the
# virtual predecessor 0. The body of the `try` does not store to the object.
@inline parse_in_try(s) = (try; parse(Int, s); catch; end; nothing)
@test !any(isnew, code_typed1((String, Bool)) do s, c
    r = Ref{Any}()
    c ? (r[] = 5) : (r[] = 6)
    parse_in_try(s)
    return r[]
end.code)

# Deleting a CFG edge can leave a block before its new immediate dominator. The blocks have to be
# sorted again, or SROA forwards a value to a use that precedes it, which later passes misread.
mutable struct Issue53013
    x::Int
end
# the edge is deleted when ADCE folds the branch in the inlinee,
@inline function issue53013_folded(data)
    if false
        @label a
        return data.x
    end
    data.x += 1
    @goto a
end
function issue53013_adce(x)
    y = issue53013_folded(Issue53013(x))
    s = 0
    for _ in 1:3
        s += y
    end
    return s
end
# when irinterp folds it,
Base.@assume_effects :foldable function issue53013_foldable(c::Bool, x::Int, y)
    if c
        @label a
        return y[1] + 1
    end
    y = (x + 1,)
    @goto a
end
issue53013_irinterp(x, y) = issue53013_foldable(false, x, y)
# or when the inliner finds out that `issue53013_throws` does not return. This also leaves uses in
# unreachable blocks,
issue53013_throws(x) = (Ref(true)[] && error(); x)
function issue53013_unreachable(c::Bool, x)
    data = Issue53013(x)
    if c
        issue53013_throws(x)
        data.x += 1
    end
    return data.x
end
# or a φ-node with a single edge, whose value is a statement that SROA has just inserted
issue53013_nothing(x) = (issue53013_throws(x); nothing)
function issue53013_loop(n)
    p = (x = 0,)
    for i in 1:n
        p = p.x < 100 ? (x = i,) : issue53013_nothing(i)
    end
    return p.x
end
for (f, args, result) in Any[
        (issue53013_adce, (10,), 33),
        (issue53013_irinterp, (1, (1,)), 3),
        (issue53013_unreachable, (false, 1), 1),
        (issue53013_loop, (3,), 3)]
    Compiler.verify_ir(only(Base.code_ircode(f, Base.typesof(args...)))[1])
    @test f(args...) == result
end

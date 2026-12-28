test_mod = Module()

# Function calls
# Splatting
@test JuliaLowering.include_string(test_mod, """
let
    x = 1
    y = 2
    zs = (3,4)
    w = 5
    (tuple(zs...),
     tuple(zs..., w),
     tuple(y, zs...),
     tuple(x, y, zs..., w))
end
""") == ((3,4),
         (3,4,5),
         (2,3,4),
         (1,2,3,4,5))

# Nested splatting
@test JuliaLowering.include_string(test_mod, """
let
    xs = [[1, 2], [3, 4]]
    tuple((xs...)...)
end
""") == (1, 2, 3, 4)

@test JuliaLowering.include_string(test_mod, """
let
    xs = [[1, 2]]
    ys = [[3, 4]]
    tuple((xs...)..., (ys...)...)
end
""") == (1, 2, 3, 4)

# Multiple (>2) nested splat
@test JuliaLowering.include_string(test_mod, """
let
    xs = [[[1, 2]]]
    tuple(((xs...)...)...)
end
""") == (1, 2)
@test JuliaLowering.include_string(test_mod, """
let
    xs = [[[1, 2]]]
    ys = [[[3, 4]]]
    tuple(((xs...)...)..., ((ys...)...)...)
end
""") == (1, 2, 3, 4)
@test JuliaLowering.include_string(test_mod, """
let
    xs = [[[1, 2]]]
    ys = [[[3, 4]]]
    tuple(((xs...)...)..., ((ys...)...))
end
""") == (1, 2, [3, 4])

# Trailing comma case should still work (different semantics)
@test JuliaLowering.include_string(test_mod, """
let
    xs = [[1, 2], [3, 4]]
    tuple((xs...,)...)
end
""") == ([1, 2], [3, 4])

# Keyword calls
Base.eval(test_mod, :(
begin
    function kwtest(; kws...)
        values(kws)
    end

    # Note this definition generates an arguably-spurious warning when run via
    # `Pkg.test()` due to the use of `--warn-override=true` in the test
    # harness.
    function kwtest()
        "non-kw version of kwtest"
    end
end
))

@test JuliaLowering.include_string(test_mod, """
let
    kws = (c=3,d=4)
    kwtest(; kws..., a=1, d=0, e=5)
end
""") == (c=3, d=0, a=1, e=5)

@test jl_eval(test_mod, """
let
    kws = (;)
    kwtest(; kws..., kws...)
end
""") == "non-kw version of kwtest"

@test jl_eval(test_mod, """
kwtest(;)
""") == "non-kw version of kwtest"

@test jl_eval(test_mod, """
kwtest(; Base.identity)
""") == (identity=Base.identity,)

@test jl_eval(test_mod, """
kwtest(; :k => 1)
""") == (k=1,)

@test jl_eval(test_mod, """
let
    p = (:b, 2)
    nt = (c = 3,)
    kwtest(; :a => 1, p[1] => p[2], nt.c)
end
""") == (a=1, b=2, c=3)

# computed names must be Symbols
@test_throws(TypeError(Symbol("keyword argument name"), "", Symbol, "a"),
             jl_eval(test_mod, "kwtest(; \"a\" => 1)"))
@test_throws(TypeError(Symbol("named tuple field name"), "", Symbol, "a"),
             jl_eval(test_mod, "(; \"a\" => 1)"))

# positional and kwargs should always be evaluated left-to-right
@test jl_eval(test_mod, """
let
    log = Int[]
    f(x) = (push!(log, x); x)
    g(args...; kws...) = nothing
    g(f(1), f(2); a = f(3), b = f(4))
    g(f(5), a = f(6), f(7); b = f(8))
    log
end
""") == 1:8

# literal_pow
@test JuliaLowering.include_string(test_mod, """
2^4
""") == 16

#-------------------------------------------------------------------------------
# Arrow syntax
@test JuliaLowering.include_string(test_mod, """
let
    f = ((x::T, y::T) where T) -> x + y
    f(1, 2)
end
""") === 3

@test JuliaLowering.include_string(test_mod, """
let
    f = ((x::T; y=2) where T) -> x + y
    f(1)
end
""") === 3

# Passes desugaring, but T is detected as unused and throws an error.
# Is it clear whether this should be `f(x::T) where T` or `f(x::T where T)`?
@test JuliaLowering.include_string(test_mod, """
let
    f = ((x::T) where T) -> x
    f(1)
end
""") === 1

#-------------------------------------------------------------------------------
# Function definitions
@test JuliaLowering.include_string(test_mod, """
begin
    function f(x)
        y = x + 1
        "hi", x, y
    end

    f(1)
end
""") == ("hi", 1, 2)

@test JuliaLowering.include_string(test_mod, """
begin
    function unused_arg(x, _, y)
        x + y
    end
    unused_arg(1,2,3)
end
""") == 4

@test JuliaLowering.include_string(test_mod, """
begin
    function g(x)::Int
        if x == 1
            return 42.0
        end
        0xff
    end
    (g(1), g(2))
end
""") === (42, 255)

# static parameters
@test JuliaLowering.include_string(test_mod, """
begin
    function h(x, y)
        "fallback"
    end
    function h(::Vector{T}, ::S) where {T, S <: T}
        T, S
    end
    (h(1, 2), h(Number[0xff], 1.0), h(Int[1], 1), h(Int[1], 1.0))
end
""") === ("fallback", (Number, Float64), (Int, Int), "fallback")

# Static parameter may be undefined
@test JuliaLowering.include_string(test_mod, """
begin
    func_undef_static_param(x::Union{T,Nothing}) where T = @isdefined(T)
    (func_undef_static_param(nothing), func_undef_static_param(42))
end
""") === (false, true)

Base.eval(test_mod,
:(struct X1{T} end)
)

# `where` params used in function obj type
@test JuliaLowering.include_string(test_mod, """
begin
    function (x::X1{T})() where T
        T
    end
    X1{Int}()()
end
""") === Int
# or anywhere
@test JuliaLowering.include_string(test_mod, """
let f = function foo(y::X1{T})::X1{T} where T
        y
    end
    f(X1{Int}())
end
""") == test_mod.X1{Int}()
@test JuliaLowering.include_string(test_mod, """
let f = function foo(y::X1{<:T})::X1{<:T} where T
        y
    end
    f(X1{Int}())
end
""") == test_mod.X1{Int}()

@testset "`where` in an argument type with the name of a static parameter" begin
    for ev in (fl_eval, jl_eval)
        @test ev(Module(), """
        f(x::(Vector{T} where T), y::T) where {T} = (T, () -> T)
        (f([1], 2.0)[1], f([1], 2.0)[2]())
        """) === (Float64, Float64)
        # In `T<:T`, the second one is the static parameter
        @test ev(Module(), """
        f(x::(Vector{T} where T<:T), y::Type{T}) where {T} = T
        f(x::(Pair{T,S} where {S<:T,T<:S}), y::Type{T}) where {T} = T
        f(x::(Tuple{Pair{T,S}} where S<:T where T), y::Type{T}) where {T} = T
        f(x, y) = :other
        (f([1], Real), f(['a'], Real),
         f(Pair{Int,Real}(1, 2), Real), f(1=>'a', Real), f(Pair{Any,Any}(1, 2), Real),
         f((Pair{Integer,Int}(1, 2),), Char), f(('a'=>1,), Char))
        """) === (Real, :other, Real, :other, :other, Char, :other)
        # In the bound of another static parameter
        @test ev(Module(), """
        f(x::S, y::T) where {T, S<:(Vector{T} where T<:Real)} = (S, T)
        f(x, y) = :other
        (f([1], 'a'), f(['a'], 'a'))
        """) === ((Vector{Int}, Char), :other)
        # A local variable of a function in the type
        @test ev(Module(), """
        f(x::(() -> (T = Int; T))(), y::T) where {T} = T
        f(1, 2.0)
        """) === Float64
        # Optional and keyword arguments
        @test ev(Module(), """
        f(y::T, x::(Vector{T} where T)=['a']; k::(Vector{T} where T)=[y]) where {T} = (T, x[1], k[1])
        (f(1), f(1, [2.0]; k=[:c]))
        """) === ((Int, 'a', 1), (Int, 2.0, :c))
        # Local functions
        @test ev(Module(), """
        function f(::Type{T}) where {T}
            g() = T
            g(x::(Vector{T} where T<:T), y::Type{T}) where {T} = (T, () -> T)
            h(x::(Vector{T} where T<:T), y::T) = T
            h(x, y) = :other
            (g(), g([1], Real)[1], g([1], Real)[2](), h([1], 2), h(['a'], 2))
        end
        f(Int)
        """) === (Int, Real, Real, Int, :other)
    end
end

Base.include_string(test_mod,
"""
    struct X end

    # Erroneous `convert` to test type assert in function return values
    Base.convert(::Type{X}, y) = y
""")

@test_throws TypeError JuliaLowering.include_string(test_mod, """
begin
    function h()::X
        return nothing
    end
    h()
end
""")

@test JuliaLowering.include_string(test_mod, """
x = 0
function f_return_in_value_pos()
    global x
    x = return 42
end

(f_return_in_value_pos(), x)
""") === (42, 0)

@test JuliaLowering.include_string(test_mod, """
function f_return_in_call()
    f_return_in_call(return 123)
end

f_return_in_call()
""") === 123

@test JuliaLowering.include_string(test_mod, raw"""
function f_return_in_interpolation()
    :(1 + $(return 123))
end

f_return_in_interpolation()
""") === 123

@test JuliaLowering.include_string(test_mod, raw"""
function f_return_in_pparam_default(x, y=(return x), z=10)
    (x, y, z)
end
(f_return_in_pparam_default(1),
 f_return_in_pparam_default(1,2),
 f_return_in_pparam_default(1,2,3))
""") === (1, (1,2,10), (1,2,3))

@test JuliaLowering.include_string(test_mod, raw"""
function f_return_in_pparam_default2(x, y=(return x), z=(return y); kw=1)
    (x, y, z, kw)
end
(f_return_in_pparam_default2(1),
 f_return_in_pparam_default2(1,2),
 f_return_in_pparam_default2(1,2,3),
 f_return_in_pparam_default2(1;kw=0),
 f_return_in_pparam_default2(1,2;kw=0),
 f_return_in_pparam_default2(1,2,3;kw=0))
""") === (1, 2, (1,2,3,1), 1, 2, (1,2,3,0))

@testset "Optional positional arguments" begin
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_def_simple(x=1, y=2, z=x)
            (x,y,z)
        end

        (f_def_simple(), f_def_simple(10), f_def_simple(10,20), f_def_simple(10,20,30))
    end
    """) == ((1,2,1), (10,2,10), (10,20,10), (10,20,30))

    # anon forms
    @test JL.include_string(test_mod, "((x=1,y=2,z=3,va...)->(x,y,z,va))()") == (1,2,3,())
    @test JL.include_string(test_mod, "((x=1,y=2,z=3,va...)->(x,y,z,va))(0)") == (0,2,3,())
    @test JL.include_string(test_mod, "((x=1,y=2,z=3,va...)->(x,y,z,va))(0,0)") == (0,0,3,())
    @test JL.include_string(test_mod, "((x=1,y=2,z=3,va...)->(x,y,z,va))(0,0,0)") == (0,0,0,())
    @test JL.include_string(test_mod, "((x=1,y=2,z=3,va...)->(x,y,z,va))(0,0,0,0)") == (0,0,0,(0,))
    @test JL.include_string(test_mod, "(function (x=1,y=2,z=3,va...); (x,y,z,va); end)()") == (1,2,3,())
    @test JL.include_string(test_mod, "(function (x=1,y=2,z=3,va...); (x,y,z,va); end)(0)") == (0,2,3,())
    @test JL.include_string(test_mod, "(function (x=1,y=2,z=3,va...); (x,y,z,va); end)(0,0)") == (0,0,3,())
    @test JL.include_string(test_mod, "(function (x=1,y=2,z=3,va...); (x,y,z,va); end)(0,0,0)") == (0,0,0,())
    @test JL.include_string(test_mod, "(function (x=1,y=2,z=3,va...); (x,y,z,va); end)(0,0,0,0)") == (0,0,0,(0,))

    # defaults containing previous args
    @test JL.include_string(test_mod, "((x=1,y=x,z=x,va...=x)->(x,y,z,va))()") == (1,1,1,(1,))
    @test JL.include_string(test_mod, "((x=1,y=x,z=x,va...=x)->(x,y,z,va))(2)") == (2,2,2,(2,))
    @test JL.include_string(test_mod, "((x=1,y=x,z=y+x,va...=z+y+x)->(x,y,z,va))()") == (1,1,2,(4,))
    @test JL.include_string(test_mod, "((x=1,y=x,z=y+x,va...=z+y+x)->(x,y,z,va))(2)") == (2,2,4,(8,))
    # defaults shadowed by later args (resolution should not pick the arg)
    @test JL.include_string(test_mod, "let x = 1; ((x=x)->(x,))(); end") == (1,)
    @test JL.include_string(test_mod, "let x = 1; ((x=x)->(x,))(0); end") == (0,)
    @test JL.include_string(test_mod, "let x = 1; ((x...=x)->(x,))(); end") == ((1,),)
    @test JL.include_string(test_mod, "let x = 1; ((x...=x)->(x,))(0); end") == ((0,),)
    @test JL.include_string(test_mod, "let y = 2; ((x=y,y=y)->(x,y))(); end") == (2,2,)
    @test JL.include_string(test_mod, "let y = 2; ((x=y,y=y)->(x,y))(0); end") == (0,2,)
    @test JL.include_string(test_mod, "let y = 2; ((x=y,y=y)->(x,y))(0,0); end") == (0,0,)
    @test JL.include_string(test_mod, "let y = 2; ((x=y,y...=y)->(x,y))(); end") == (2,(2,),)
    @test JL.include_string(test_mod, "let y = 2; ((x=y,y...=y)->(x,y))(0); end") == (0,(2,),)
    @test JL.include_string(test_mod, "let y = 2; ((x=y,y...=y)->(x,y))(0,0); end") == (0,(0,),)
    @test JL.include_string(test_mod, "let y = 2; ((x=y,y=y,z=y)->(x,y,z))(); end") == (2,2,2)
    @test JL.include_string(test_mod, "let y = 2; ((x=y,y=y,z=y)->(x,y,z))(0); end") == (0,2,2)
    @test JL.include_string(test_mod, "let y = 2; ((x=y,y=y,z=y)->(x,y,z))(0,0); end") == (0,0,0)
    # defaults containing previous sparams
    @test JL.include_string(test_mod, "(((x::T=1,y=T) where T)->(x,y,T))()") == (1, Int, Int)
    @test JL.include_string(test_mod, "(((x::T=1,y=T) where T)->(x,y,T))(true)") == (true, Bool, Bool)
    @test JL.include_string(test_mod, "(((x::Type{T}=Vector{Int},y=T) where T)->(x,y,T))()") ==
        (Vector{Int}, Vector{Int}, Vector{Int})
    @test JL.include_string(test_mod, "(((x::Type{T}=Vector{Int},y=T) where T)->(x,y,T))(Bool)") ==
        (Bool, Bool, Bool)
    # https://github.com/JuliaLang/JuliaLowering.jl/issues/158
    @test JL.include_string(
        test_mod, "(((::Type{T}=Vector{UInt8}, sz=Base.aligned_sizeof(eltype(T))) where T)->sz)()") ==
            1
    @test JL.include_string(
        test_mod, "(((::Type{T}=Vector{UInt8}, sz=Base.aligned_sizeof(eltype(T))) where T)->sz)(Int32)") ==
            4

    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_def_placeholders(::T=1, _::S=1.0) where {T,S}
            (T,S)
        end

        (f_def_placeholders(), f_def_placeholders(1.0), f_def_placeholders(1.0, 1))
    end
    """) == ((Int,Float64), (Float64,Float64), (Float64,Int))

    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_def_typevars(x, y::S=[1], z::U=2) where {T, S<:AbstractVector{T}, U}
            (x, y, z, T, S, U)
        end

        (f_def_typevars(1), f_def_typevars(1,[1.0]), f_def_typevars(1,[1.0],-1.0))
    end
    """) == ((1, [1], 2, Int, Vector{Int}, Int),
             (1, [1.0], 2, Float64, Vector{Float64}, Int),
             (1, [1.0], -1.0, Float64, Vector{Float64}, Float64))

    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_def_typevar_vararg_undef(x::T, y::Vararg{S}) where {T,S}
            (x, y, @isdefined S)
        end

        (f_def_typevar_vararg_undef(1), f_def_typevar_vararg_undef(1,2), f_def_typevar_vararg_undef(1,2,3))
    end
    """) === ((1, (), false), (1, (2,), true), (1, (2, 3), true))

    @test JuliaLowering.include_string(test_mod, """
    begin
        f_def_typevar_with_lowerbound(x::T) where {T>:Int} =
            (x, @isdefined(T))
        (f_def_typevar_with_lowerbound(1), f_def_typevar_with_lowerbound(1.0))
    end
    """) == ((1, true), (1.0, false))

    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_def_slurp(x=1, ys...)
            (x, ys)
        end

        (f_def_slurp(), f_def_slurp(2), f_def_slurp(2,3))
    end
    """) == ((1, ()),
             (2, ()),
             (2, (3,)))

    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_def_ret_type(x=1.0)::Int
            x
        end

        (f_def_ret_type(), f_def_ret_type(10.0))
    end
    """) === (1,10)

    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_def_slurp_splat(ys...=(1,2)...)
            ys
        end

        (f_def_slurp_splat(), f_def_slurp_splat(10,20))
    end
    """) == ((1,2),
             (10,20))

    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_def_destructure(x, (y,z)::Tuple{Int,Int}, (w,)...=(4,)...)
            (x,y,z,w)
        end

        f_def_destructure(1, (2,3))
    end
    """) == (1,2,3,4)

    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_optarg_complex_spbounds(p::T, o=1) where {T<:Complex{<:Real}}
            T, p, o
        end
        f_optarg_complex_spbounds(Complex(1)), f_optarg_complex_spbounds(Complex(2), Complex(3))
    end
    """) == ((Complex{Int},Complex(1),1), (Complex{Int},Complex(2),Complex(3)))

    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_optarg_complex_spbounds2(p::T, o::T=Complex(0)) where {T<:Complex{<:Real}}
            T, p, o
        end
        f_optarg_complex_spbounds2(Complex(1)), f_optarg_complex_spbounds2(Complex(2))
    end
    """) == ((Complex{Int},Complex(1),Complex(0)), (Complex{Int},Complex(2),Complex(0)))

    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_optarg_complex_spbounds_rett(p::T, o=1)::T where {T<:Complex{<:Real}}
            p
        end
        f_optarg_complex_spbounds_rett(Complex(1)), f_optarg_complex_spbounds_rett(Complex(2))
    end
    """) == (Complex(1), Complex(2))

    # flisp will evaluate the sparam bound multiple times
    let res = JuliaLowering.include_string(test_mod, """
        let eval_spbounds_counter = 0
            global function f_optarg_eval_spbounds_counter(
                    p::T, o=1,_=2,_=3) where {
                        T<:Complex{<:(eval_spbounds_counter += 1; Real)}}
                (p, eval_spbounds_counter)
            end
            f_optarg_eval_spbounds_counter(Complex(1))
        end
        """)
        @test res == (Complex(1), 1)
    end
end

@testset "slotflags" begin
    # Direct and broadcast callees should be marked called for specialization.
    JuliaLowering.include_string(test_mod, """
    function f_slotflags(x, y, f, z)
        f() + x + y
    end

    f_slotflags_broadcast(f, x) = f.(x)
    f_slotflags_broadcast_kw(f, x) = f.(x; init=0)
    """)
    @test only(methods(test_mod.f_slotflags)).called == 0b0100
    @test only(methods(test_mod.f_slotflags_broadcast)).called == 0b0001
    @test only(methods(test_mod.f_slotflags_broadcast_kw)).called == 0b0001

    JuliaLowering.include_string(test_mod, """
    f45162(f) = f(x=1)
    f45162_2(f) = f([]...)
    """)
    @test first(methods(test_mod.f45162)).called != 0
    @test first(methods(test_mod.f45162_2)).called != 0

    # Slots are marked as used (0x08) if they are read, including those of
    # temporary values (#48596)
    add_reads!(reads, @nospecialize(x)) =
        if x isa Core.SlotNumber
            push!(reads, x.id)
        elseif x isa Core.ReturnNode
            isdefined(x, :val) && add_reads!(reads, x.val)
        elseif x isa Core.GotoIfNot
            add_reads!(reads, x.cond)
        elseif x isa Expr
            foreach(a -> add_reads!(reads, a),
                    x.head === :(=) ? x.args[2:end] : x.args)
        end
    @testset "$prog" for prog in [
                "f48596(c) = (local x; y = c; nothing)",
                "f48596(c) = (x = if c; 1; end; x)",
                "f48596(c) = (x = try; c; catch; 2; end; x)",
                "f48596(c) = (x = while c; c && break; end; x)",
                "f48596(c)::Int = c",
                "f48596(c) = (T = Int; x::T = c; x)",
                "f48596(c) = (x::Int = c; nothing)",
                "f48596(c) = (c = c + 1; c)",
                "f48596(c) = (c = 1; nothing)", # the copy of `c` is not read
                "f48596(c) = (g() = (c = 1); g(); c)",
                "f48596(c) = (try; c && return c(); finally; c(); end; 1)",
                "f48596(c) = (try; c(); finally; c(); end; 1)", # nor is the tag here
            ], eval_str in (JuliaLowering.include_string, fl_eval)
        m = Module()
        eval_str(m, prog)
        ci = Base.uncompressed_ir(only(methods(Base.invokelatest(getglobal, m, :f48596))))
        reads = Set{Int}()
        foreach(stmt -> add_reads!(reads, stmt), ci.code)
        local_slots = ci.nargs+1:length(ci.slotflags)
        @test !isempty(local_slots)
        @test filter(i -> ci.slotflags[i] & 0x08 != 0, local_slots) ==
            filter(in(reads), local_slots)
    end

    # If the flag is missing for an argument of a generator, inference runs the
    # generator with types that are not concrete
    for eval_str in (JuliaLowering.include_string, fl_eval)
        m = Module()
        eval_str(m, """
        @generated function g48596(T)
            x::T = 1
            return typeof(x)
        end
        h48596(r) = g48596(r[])
        """)
        @test @invokelatest(m.h48596(Ref{Real}(1.5))) === Float64
    end
end

@testset "nospecialize" begin
    # note f(a,b,c) means a is arg 1, not f
    function test_arg_unspecialized(f::Function, arg_i::Int)
        for m in methods(f)
            arg_i > m.nargs-1 && return nothing
            @test m.nospecialize & (1 << (arg_i-1)) != 0
        end
    end
    function test_arg_specialized(f::Function, arg_i::Int)
        for m in methods(f)
            arg_i > m.nargs-1 && return nothing
            @test m.nospecialize & (1 << (arg_i-1)) == 0
        end
    end

    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_nospecialize(u, v, @nospecialize(x), y, @nospecialize(z))
            (u, v, x, y, z)
        end

        f_nospecialize(1,2,3,4,5)
    end
    """) == (1,2,3,4,5)
    # We dig into the internal of `Method` here to check which slots have been
    # flagged as nospecialize.
    @test only(methods(test_mod.f_nospecialize)).nospecialize == 0b10100

    # Branching combined with nospecialize meta in CodeInfo
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_branch_meta(@nospecialize(x), cond)
            if cond
                x + 1
            else
                x + 2
            end
        end

        (f_branch_meta(10, false), f_branch_meta(20, true))
    end
    """) == (12, 21)

    # @nospecialize with multiple args in function body
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_nospecialize_multi_body(a, b, c, d)
            @nospecialize a c d
            (a, b, c, d)
        end

        f_nospecialize_multi_body(1, 2, 3, 4)
    end
    """) == (1, 2, 3, 4)
    @test only(methods(test_mod.f_nospecialize_multi_body)).nospecialize == 0b1101

    # @nospecialize with single arg in function body
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_nospecialize_single_body(a, b)
            :nonmeta_should_not_interfere
            @nospecialize b
            (a, b)
        end

        f_nospecialize_single_body(1, 2)
    end
    """) == (1, 2)
    @test only(methods(test_mod.f_nospecialize_single_body)).nospecialize == 0b10

    # @nospecialize with zero args in function body (blanket nospecialize)
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_nospecialize_zero_body(a, b, c)
            :nonmeta_should_not_interfere
            @nospecialize
            (a, b, c)
        end

        f_nospecialize_zero_body(1, 2, 3)
    end
    """) == (1, 2, 3)
    # 0-arg @nospecialize sets all bits (-1 == typemax(Int32) for nospecialize)
    @test only(methods(test_mod.f_nospecialize_zero_body)).nospecialize == -1

    # @nospecialize with exceptions
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_nospecialize_body_exceptions(a, @specialize(b), c)
            @nospecialize
            @specialize c
            (a,b,c)
        end
        f_nospecialize_body_exceptions(1, 2, 3)
    end
    """) == (1, 2, 3)
    @test only(methods(test_mod.f_nospecialize_body_exceptions)).nospecialize & 0b111 == 0b001

    # Annotations in the body apply in order
    @testset for (body, flags) in [
            :(@nospecialize; @specialize a) => 0b10
            :(@specialize a; @nospecialize) => 0b11
            :(@specialize; @nospecialize a) => 0b01
            :(@nospecialize a; @specialize) => 0b00
        ]
        f = jl_eval(test_mod, :(function (a, b); $(body.args...); a; end);
                    edition=JL_NEW_EDITION)
        Core.@latestworld
        @test only(methods(f)).nospecialize & 0b11 == flags
    end

    # Annotations apply anywhere in the body, but not in inner functions
    @testset for (stmt, flags) in [
            :(let; @nospecialize a; end) => 0b01
            :(begin; begin; @nospecialize a; end; end) => 0b01
            :(if b; @nospecialize a b; end) => 0b11
            :(try; @nospecialize a; catch; @nospecialize b; end) => 0b11
            :(for i in b; @nospecialize a; end) => 0b01
            :(b = begin; @nospecialize b; a; end) => 0b10
            :(let; @nospecialize; @specialize a; end) => 0b10
            :(@nospecialize; let; @specialize a; end) => 0b10
            :(@specialize a; let; @nospecialize; end) => 0b11
            :(let; @nospecialize a; end; @specialize) => 0b00
            :(let; @nospecialize a b; end; @specialize a) => 0b10
            :(a -> (@nospecialize a; a)) => 0b00
            :(b -> (@nospecialize a; b)) => 0b00
            :(g(a) = (@nospecialize a; a)) => 0b00
            :(function g(a); @nospecialize a; end) => 0b00
            :(map(b) do a; @nospecialize a; end) => 0b00
            :([(@nospecialize a; i) for i in b]) => 0b00
            :(:(@nospecialize a)) => 0b00
            :(if $(Expr(:generated)); @nospecialize a; else; @nospecialize b; end) => 0b10
        ], eval_ in ((m, x)->jl_eval(m, x; edition=JL_OLD_EDITION), fl_eval)
        f = eval_(test_mod, :(function (a, b); $stmt; a; end))
        Core.@latestworld
        @test only(methods(f)).nospecialize & 0b11 == flags
    end

    # Annotation in a nested block with optional and keyword arguments
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_nospecialize_nested_default(x, y=1)
            let
                @nospecialize x
            end
            (x, y)
        end
        (f_nospecialize_nested_default(10, 20), f_nospecialize_nested_default(30))
    end
    """) == ((10, 20), (30, 1))
    test_arg_unspecialized(test_mod.f_nospecialize_nested_default, 1)
    test_arg_specialized(test_mod.f_nospecialize_nested_default, 2)
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_nospecialize_nested_kw(x; y=1)
            let
                @nospecialize x
            end
            (x, y)
        end
        (f_nospecialize_nested_kw(10; y=20), f_nospecialize_nested_kw(30))
    end
    """) == ((10, 20), (30, 1))
    test_arg_unspecialized(test_mod.f_nospecialize_nested_kw, 1)
    @test only(methods(Core.kwcall, (NamedTuple, typeof(test_mod.f_nospecialize_nested_kw), Any))
               ).nospecialize == 1 << 2

    # @nospecialize with default value in signature
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_nospecialize_default(x, @nospecialize(y=1))
            (x, y)
        end

        (f_nospecialize_default(10, 20), f_nospecialize_default(30))
    end
    """) == ((10, 20), (30, 1))
    # The 2-arg method has nospecialize on y (bit 2), the 1-arg forwarding method has no y
    ms = collect(methods(test_mod.f_nospecialize_default))
    @test any(m -> m.nargs == 3 && m.nospecialize == 0b10, ms)
    @test any(m -> m.nargs == 2 && m.nospecialize == 0b00, ms)

    # Body-level @nospecialize with default value in signature
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_body_nospecialize_default(x, y=1)
            :nonmeta_should_not_interfere
            @nospecialize
            (x, y)
        end
        (f_body_nospecialize_default(10, 20), f_body_nospecialize_default(30))
    end
    """) == ((10, 20), (30, 1))
    # The 2-arg method has nospecialize on y (bit 2), the 1-arg forwarding method has no y
    ms = collect(methods(test_mod.f_body_nospecialize_default))
    @test count(m -> m.nargs == 3 && m.nospecialize == -1, ms) == 1
    @test count(m -> m.nargs == 2 && m.nospecialize == -1, ms) == 1

    # body nospecialize into complex sig: all
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_body_nospecialize_nontrivial_sig(x::T, y::Vector{<:U}=[])::Any where T where U
            :nonmeta_should_not_interfere
            @nospecialize
            (x, y)
        end
        (f_body_nospecialize_nontrivial_sig(10, [20]), f_body_nospecialize_nontrivial_sig(30))
    end
    """) == ((10, [20]), (30, []))
    test_arg_unspecialized(test_mod.f_body_nospecialize_nontrivial_sig, 1)
    test_arg_unspecialized(test_mod.f_body_nospecialize_nontrivial_sig, 2)
    # should be blanket-nospecialized
    ms = collect(methods(test_mod.f_body_nospecialize_nontrivial_sig))
    @test count(m -> m.nargs == 3 && m.nospecialize == -1, ms) == 1
    @test count(m -> m.nargs == 2 && m.nospecialize == -1, ms) == 1

    # body nospecialize into complex sig: by name
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_body_nospecialize_nontrivial_sig2(x::T, y::Vector{<:U}=[])::Any where T where U
            :nonmeta_should_not_interfere
            @nospecialize x
            (x, y)
        end
        (f_body_nospecialize_nontrivial_sig2(10, [20]), f_body_nospecialize_nontrivial_sig2(30))
    end
    """) == ((10, [20]), (30, []))
    test_arg_unspecialized(test_mod.f_body_nospecialize_nontrivial_sig2, 1)
    test_arg_specialized(test_mod.f_body_nospecialize_nontrivial_sig2, 2)

    # callable type: should compile, but nospecialize doesn't do anything
    @test JuliaLowering.include_string(test_mod, """
    struct nospecialize_callable_type; field; end
    (@nospecialize(x::nospecialize_callable_type))() = (x.field,)
    nospecialize_callable_type(0)()
    """) == (0,)
    @test JuliaLowering.include_string(test_mod, """
    (@nospecialize(::nospecialize_callable_type))(x::Int) = (x,)
    nospecialize_callable_type(0)(1)
    """) == (1,)
    @test JuliaLowering.include_string(test_mod, """
    (@nospecialize(_::nospecialize_callable_type))(x::Int, y::Int) = (x,y)
    nospecialize_callable_type(0)(1,2)
    """) == (1,2)
    @test JuliaLowering.include_string(test_mod, """
    function (self::nospecialize_callable_type)(x::Int, y::Int, z::Int)
        @nospecialize self
        (self.field,x,y,z)
    end
    nospecialize_callable_type(0)(1,2,3)
    """) == (0,1,2,3)
    @test JuliaLowering.include_string(test_mod, """
    (@nospecialize((;field)::nospecialize_callable_type))(x::Int, y::Int, z::Int, a::Int) = (field,x,y,z,a)
    nospecialize_callable_type(0)(1,2,3,4)
    """) == (0,1,2,3,4)
    @test_throws LoweringError JuliaLowering.include_string(test_mod, """
    (@nospecialize(x)::nospecialize_callable_type)() = 1
    """)

    # function name: should compile, but nospecialize doesn't do anything
    @test_broken JuliaLowering.include_string(test_mod, """
    (@nospecialize(_))(x::Int) = ()
    func_nospecialize_self(1)
    """) == ()
    @test JuliaLowering.include_string(test_mod, """
    (@nospecialize(func_nospecialize_self))(x::Int) = (x,)
    func_nospecialize_self(1)
    """) == (1,)

    # all positional arg forms
    @testset for arg0 in [:x, :(x::Type), :(::Type), :(_), :(_::Type),
                          :((x, y)), :((x, y)::Type), :((; x)), :((; x)::Type)],
        arg1 in [arg0, Expr(:..., arg0)],
        arg2 in [arg1, Expr(:kw, arg1, :Int)],
        expander in [fl_macroexpand,
                     (m, x)->jl_macroexpand(m, x; edition=JL_NEW_EDITION)]

        @testset let expanded = expander(
            test_mod, :(function (specialized, @nospecialize($arg2))
                            specialized
                        end))
            f = jl_eval(test_mod, expanded; edition=JL_NEW_EDITION)
            test_arg_specialized(f, 1)
            test_arg_unspecialized(f, 2)
        end

        @testset let expanded = expander(
            test_mod, :(function ($arg2,)
                            @nospecialize
                        end))
            f = jl_eval(test_mod, expanded; edition=JL_NEW_EDITION)
            test_arg_unspecialized(f, 1)
        end
    end

    # nospecialize should still compile where flisp drops it
    @test jl_eval(
        test_mod,
        :(let bad(@nospecialize(x) = 1) = x
              (bad(0), bad())
          end); edition=JL_NEW_EDITION) == (0, 1)
    @test jl_eval(
        test_mod,
        :(let bad(@nospecialize(x::Int) = 1) = x
              (bad(0), bad())
          end); edition=JL_NEW_EDITION) == (0, 1)

    # Issue #49512: A local variable is an error in any edition, and other names
    # that are not arguments only in the new one.
    @testset "non-argument in the body" for (ex, is_local) in [
            :(function (a); @nospecialize x; x = 1; end) => true
            :(function (a); @specialize x; local x = 1; end) => true
            :(function (); @nospecialize x; x = 1; end) => true
            :(function (); @specialize x; x = 1; end) => true
            :(function ((a, b), c); @nospecialize a; end) => true
            :(function (a); let b = a; @nospecialize b; end; end) => true
            :(function (a; k=1); @nospecialize a x; x = k; end) => true
            :(a->(@nospecialize x; x = a)) => true
            :(function (a); @nospecialize x; a; end) => false
            :(function (); @nospecialize x; end) => false
            :(function (a; k=1); @nospecialize a k x; end) => false
            :(function (a::T) where {T}; @nospecialize T; T; end) => false
            :(let x = 1; a->(@nospecialize x; x + a); end) => false
            :((x->(a->(@nospecialize x; x + a)))(1)) => false
        ]
        msg = "which is not an argument of this function"
        @test_throws msg jl_eval(test_mod, ex; edition=JL_NEW_EDITION)
        if is_local
            @test_throws msg jl_eval(test_mod, ex; edition=JL_OLD_EDITION)
            @test_throws "applied to a non-argument" fl_eval(test_mod, ex)
        else
            @test jl_eval(test_mod, ex; edition=JL_OLD_EDITION) isa Function
            @test fl_eval(test_mod, ex) isa Function
        end
    end

    @testset "argument in the body" for ex in [
            :(function (a, b::Int, c=1, d...); @nospecialize a b c d; end)
            :(function (a, b::Int, c=1, d...); @specialize a b c d; end)
            :(function (a; k, l::Int=1, m...); @nospecialize a k l m; end)
            :(function (a, (b, c), d); @nospecialize a d; b; end)
            :(function (a::T) where {T}; @nospecialize a; a = a; end)
            :(function (a); let; @nospecialize a; end; end)
            :(function (a); () -> a; @nospecialize a; a = 1; end)
            :(a->(@nospecialize a; a))
        ]
        @test jl_eval(test_mod, ex; edition=JL_NEW_EDITION) isa Function
        @test jl_eval(test_mod, ex; edition=JL_OLD_EDITION) isa Function
    end

    @testset "kwargs" for expander in [fl_macroexpand, (_,x)->x]
        local f
        @test (f = jl_eval(test_mod, expander(
            test_mod, quote
                function (@nospecialize(a); kw=1)
                    (a, kw)
                end
            end); edition=JL_NEW_EDITION)) isa Function
        Core.@latestworld
        @test f(1, kw=2) == (1,2) && f(3) == (3,1)
        test_arg_unspecialized(f, 1)
        @test only(methods(Core.kwcall, (NamedTuple,typeof(f),Any))).nospecialize == 1 << 2

        # Body-level @nospecialize
        @test (f = jl_eval(test_mod, expander(
            test_mod, quote
                function (a; kw=1)
                    @nospecialize a
                    (a, kw)
                end
            end); edition=JL_NEW_EDITION)) isa Function
        Core.@latestworld
        @test f(1, kw=2) == (1,2) && f(3) == (3,1)
        test_arg_unspecialized(f, 1)
        @test only(methods(Core.kwcall, (NamedTuple,typeof(f),Any))).nospecialize == 1 << 2

        # kw nospecialize.  TODO: The body method is local; how do we get it out
        # for testing?
        @test (f = jl_eval(test_mod, expander(
            test_mod, quote
                function (a; @nospecialize(kw=1))
                    (a, kw)
                end
            end); edition=JL_NEW_EDITION)) isa Function
        Core.@latestworld
        @test f(1, kw=2) == (1,2) && f(3) == (3,1)
        test_arg_specialized(f, 1)
        @test only(methods(Core.kwcall, (NamedTuple,typeof(f),Any))).nospecialize == 1

        # kw... nospecialize (same TODO)
        @test (f = jl_eval(test_mod, expander(
            test_mod, quote
                function (a; @nospecialize(kw...))
                    (a, kw...)
                end
            end); edition=JL_NEW_EDITION)) isa Function
        Core.@latestworld
        @test f(1, kw=2, a=3) == (1,:kw=>2,:a=>3)
        test_arg_specialized(f, 1)
        @test only(methods(Core.kwcall, (NamedTuple,typeof(f),Any))).nospecialize == 1
    end

    # A closure stores a captured nospecialized argument in an `Any` field
    @test JuliaLowering.include_string(test_mod, """
    begin
        f_nospecialize_capture(@nospecialize(x)) = () -> x
        fieldtypes(typeof(f_nospecialize_capture(1)))
    end
    """) == (Any,)
    @test JuliaLowering.include_string(test_mod, """
    begin
        f_nospecialize_nested_capture(x) = (let; @nospecialize x; end; () -> x)
        fieldtypes(typeof(f_nospecialize_nested_capture(1)))
    end
    """) == (Any,)

    # macros already mark all non-internal args nospecialize
    @testset "macro definitions" begin
        @gensym sym
        @test jl_eval(test_mod, :(macro $sym(@nospecialize(x)); end); edition=JL_NEW_EDITION) isa Function
        @gensym sym
        @test jl_eval(test_mod, :(macro $sym(@nospecialize(x::Int)); end); edition=JL_NEW_EDITION) isa Function
        @gensym sym
        @test jl_eval(test_mod, :(macro $sym(@nospecialize(x=1)); end); edition=JL_NEW_EDITION) isa Function
        @gensym sym
        @test jl_eval(test_mod, :(macro $sym(@nospecialize(x::Int=1)); end); edition=JL_NEW_EDITION) isa Function

        @gensym sym
        @test jl_eval(test_mod, :(macro $sym(x); @nospecialize(); end); edition=JL_NEW_EDITION) isa Function

        @gensym sym
        @test jl_eval(test_mod, :(macro $sym(x); @nospecialize(x); x; end); edition=JL_NEW_EDITION) isa Function
        @gensym sym
        @test jl_eval(test_mod, :(macro $sym(x::Int); @nospecialize(x); x; end); edition=JL_NEW_EDITION) isa Function
        @gensym sym
        @test jl_eval(test_mod, :(macro $sym(x=1); @nospecialize(x); x; end); edition=JL_NEW_EDITION) isa Function
        @gensym sym
        @test jl_eval(test_mod, :(macro $sym(x::Int=1); @nospecialize(x); x; end); edition=JL_NEW_EDITION) isa Function

        @gensym sym
        @test jl_eval(test_mod, :(macro $sym(@nospecialize(_)); end); edition=JL_NEW_EDITION) isa Function
        @gensym sym
        @test jl_eval(test_mod, :(macro $sym(@nospecialize(_::Int)); end); edition=JL_NEW_EDITION) isa Function
        @gensym sym
        @test jl_eval(test_mod, :(macro $sym(@nospecialize(_=1)); end); edition=JL_NEW_EDITION) isa Function
        @gensym sym
        @test jl_eval(test_mod, :(macro $sym(@nospecialize(_::Int=1)); end); edition=JL_NEW_EDITION) isa Function
    end
end

@testset "Keyword functions" begin
    JuliaLowering.include_string(test_mod, """
    function f_kw_simple(a::Int=1, b::Float64=1.0; x::Char='a', y::Bool=true)
        (a, b, x, y)
    end
    """)

    @test test_mod.f_kw_simple()               === (1, 1.0, 'a', true)
    @test test_mod.f_kw_simple(x='b')          === (1, 1.0, 'b', true)
    @test test_mod.f_kw_simple(y=false)        === (1, 1.0, 'a', false)
    @test test_mod.f_kw_simple(x='b', y=false) === (1, 1.0, 'b', false)

    @test test_mod.f_kw_simple(20)                 === (20, 1.0, 'a', true)
    @test test_mod.f_kw_simple(20; x='b')          === (20, 1.0, 'b', true)
    @test test_mod.f_kw_simple(20; y=false)        === (20, 1.0, 'a', false)
    @test test_mod.f_kw_simple(20; x='b', y=false) === (20, 1.0, 'b', false)

    @test test_mod.f_kw_simple(20, 2.0)                 === (20, 2.0, 'a', true)
    @test test_mod.f_kw_simple(20, 2.0; x='b')          === (20, 2.0, 'b', true)
    @test test_mod.f_kw_simple(20, 2.0; y=false)        === (20, 2.0, 'a', false)
    @test test_mod.f_kw_simple(20, 2.0; x='b', y=false) === (20, 2.0, 'b', false)

    # Bad types for keyword args throw a type error
    @test_throws(TypeError(Symbol("keyword argument"), :x, Char, 100),
                 test_mod.f_kw_simple(x=100))
    @test_throws(TypeError(Symbol("keyword argument"), :y, Bool, 100),
                 test_mod.f_kw_simple(y=100))

    # Keywords which aren't present throw an error
    try
        test_mod.f_kw_simple(20; not_present=100)
        @test false
    catch exc
        @test exc isa MethodError
        @test exc.f == Core.kwcall
        @test exc.args == ((; not_present=100), test_mod.f_kw_simple, 20, 1.0)
    end

    @testset "anonymous forms" begin
        f = JL.include_string(test_mod, "function (;kw); kw; end")
        @test f(;kw=1) == 1
        @test_throws UndefKeywordError f(;)
        @test_throws MethodError f(1)
        f = JL.include_string(test_mod, "function (;kw::Int); kw; end")
        @test f(;kw=1) == 1
        @test_throws TypeError f(;kw=1.1)
        @test_throws UndefKeywordError f(;)
        @test_throws MethodError f(1)
        f = JL.include_string(test_mod, "function (;kw=2); kw; end")
        @test f(;kw=1) == 1
        @test f(;) == 2
        @test_throws MethodError f(1)
        f = JL.include_string(test_mod, "function (;kw::Int=2); kw; end")
        @test f(;kw=1) == 1
        @test f(;) == 2
        @test_throws TypeError f(;kw=1.1)
        @test_throws MethodError f(1)
        f = JL.include_string(test_mod, "function (;kw...); kw; end")
        @test f(;kw=1) isa Base.Pairs
        @test (f(;kw=1))[:kw] == 1
        exkw = (;k3=3)
        @test f(;k1=1, k2=2, exkw...) isa Base.Pairs
        @test (f(;k1=1, k2=2, exkw...))[:k1] == 1
        @test (f(;k1=1, k2=2, exkw...))[:k2] == 2
        @test (f(;k1=1, k2=2, exkw...))[:k3] == 3
        # ->
        f = JL.include_string(test_mod, "(;kw)->kw")
        @test f(;kw=1) == 1
        @test_throws UndefKeywordError f(;)
        @test_throws MethodError f(1)
        f = JL.include_string(test_mod, "(;kw::Int)->kw")
        @test f(;kw=1) == 1
        @test_throws TypeError f(;kw=1.1)
        @test_throws UndefKeywordError f(;)
        @test_throws MethodError f(1)
        f = JL.include_string(test_mod, "(;kw=2)->kw")
        @test f(;kw=1) == 1
        @test f(;) == 2
        @test_throws MethodError f(1)
        f = JL.include_string(test_mod, "(;kw::Int=2)->kw")
        @test f(;kw=1) == 1
        @test f(;) == 2
        @test_throws TypeError f(;kw=1.1)
        @test_throws MethodError f(1)
        f = JL.include_string(test_mod, "(;kw...)->kw")
        @test f(;kw=1) isa Base.Pairs
        @test (f(;kw=1))[:kw] == 1
        exkw = (;k3=3)
        @test f(;k1=1, k2=2, exkw...) isa Base.Pairs
        @test (f(;k1=1, k2=2, exkw...))[:k1] == 1
        @test (f(;k1=1, k2=2, exkw...))[:k2] == 2
        @test (f(;k1=1, k2=2, exkw...))[:k3] == 3
    end

    # Slurping of positional args with keywords
    JuliaLowering.include_string(test_mod, """
    function f_pos_slurp_with_kws(z, args...; x=1,y=2)
        args
    end
    """)
    @test test_mod.f_pos_slurp_with_kws(3, 2, 1; x = 100) === (2,1)
    @test test_mod.f_pos_slurp_with_kws(3, 2, 1) === (2,1)

    # Slurping of keyword args
    JuliaLowering.include_string(test_mod, """
    function f_kw_slurp_all(; kws...)
        kws
    end
    """)
    @test values(test_mod.f_kw_slurp_all(x = 1, y = 2)) === (x=1, y=2)
    @test values(test_mod.f_kw_slurp_all()) === (;)

    # Slurping of keyword args
    JuliaLowering.include_string(test_mod, """
    function f_kw_slurp_some(; x=1, y=2, kws...)
        kws
    end
    """)
    @test values(test_mod.f_kw_slurp_some(z=3, x = 1, y = 2, w=4)) === (z=3, w=4)
    @test values(test_mod.f_kw_slurp_some(x = 1)) === (;)
    @test values(test_mod.f_kw_slurp_some()) === (;)

    # Slurping with defaults depending on keyword names
    JuliaLowering.include_string(test_mod, """
    function f_kw_slurp_dep(; a=1, b=a, kws...)
        (a, b, length(kws))
    end
    """)
    @test test_mod.f_kw_slurp_dep(; a=1) == (1, 1, 0)
    @test test_mod.f_kw_slurp_dep(; a=2, c=3) == (2, 2, 1)

    # Keyword defaults which depend on other keywords.
    JuliaLowering.include_string(test_mod, """
    begin
        aaa = :outer
        function f_kw_default_dependencies(; x=1, y=x, bbb=aaa, aaa=:aaa_kw, ccc=aaa)
            (x, y, bbb, aaa, ccc)
        end
    end
    """)
    @test values(test_mod.f_kw_default_dependencies()) === (1, 1, :outer, :aaa_kw, :aaa_kw)
    @test values(test_mod.f_kw_default_dependencies(x = 10)) === (10, 10, :outer, :aaa_kw, :aaa_kw)
    @test values(test_mod.f_kw_default_dependencies(x = 10, aaa=:blah)) === (10, 10, :outer, :blah, :blah)

    # depend on positional args
    @test JuliaLowering.include_string(test_mod, """
    function f_kw_pos_dependencies(p1, o1=1, va...; kw1=p1, kw2=o1, kw3=va)
        (p1, o1, va..., kw1, kw2, kw3...)
    end
    """) isa Function
    @test test_mod.f_kw_pos_dependencies('p', 'o', 'v', 'v') ==
        ('p', 'o', 'v', 'v', 'p', 'o', 'v', 'v')
    @test test_mod.f_kw_pos_dependencies('p', 'o', 'v') ==
        ('p', 'o', 'v', 'p', 'o', 'v')
    @test test_mod.f_kw_pos_dependencies('p', 'o') ==
        ('p', 'o', 'p', 'o')
    @test test_mod.f_kw_pos_dependencies('p') ==
        ('p', 1, 'p', 1)

    # Keywords with static parameters
    JuliaLowering.include_string(test_mod, """
    function f_kw_sparams(x::X, y::Y; a::A, b::B) where {X,Y,A,B}
        (X,Y,A,B)
    end
    """)
    @test values(test_mod.f_kw_sparams(1, 1.0; a="a", b='b')) === (Int, Float64, String, Char)

    # Keywords with static parameters, where some keyword types can be inferred
    # based on the positional parameters and others cannot.
    JuliaLowering.include_string(test_mod, """
    function f_kw_type_errors(x::X; a::F, b::X) where {X<:Integer,F<:AbstractFloat}
        (X,F)
    end
    """)
    @test values(test_mod.f_kw_type_errors(1; a=1.0, b=10)) === (Int, Float64)
    # The following is a keyword TypeError because we can infer `X` based on
    # the positional parameters and use that to check the type of `b`.
    @test_throws TypeError values(test_mod.f_kw_type_errors(1; a=1.0, b="str"))
    # The following is only a method error as we can't infer `F` prior to
    # dispatching to the body function.
    @test_throws MethodError values(test_mod.f_kw_type_errors(1; a="str", b=10))

    # Return type annotation using default argument names
    # The return type must be evaluated in a scope where keyword args are bound.
    JuliaLowering.include_string(test_mod, """
    function f_default_rett(T::Type=Int)::Vector{T}
        T[1,2,3]
    end
    """)
    @test test_mod.f_default_rett() isa Vector{Int}
    @test test_mod.f_default_rett(Float64) isa Vector{Float64}

    # Return type annotation using keyword argument names
    # The return type must be evaluated in a scope where keyword args are bound.
    JuliaLowering.include_string(test_mod, """
    function f_kw_rett(; T::Type=Int)::Vector{T}
        T[1,2,3]
    end
    """)
    @test test_mod.f_kw_rett() isa Vector{Int}
    @test test_mod.f_kw_rett(T=Float64) isa Vector{Float64}

    JuliaLowering.include_string(test_mod, """
    function f_kw_rett2(; T::Type=Int)::Union{Vector{<:T}, Vector{<:AbstractVector{<:T}}}
        false && return T[]
        T == Int ? T[1,2,3] : [T[1,2],T[3,4]]
    end
    """)
    @test test_mod.f_kw_rett2() isa Vector{Int}
    @test test_mod.f_kw_rett2() == Int[1,2,3]
    @test test_mod.f_kw_rett2(T=Float64) isa Vector{Vector{Float64}}
    @test test_mod.f_kw_rett2(T=Float64) == [Float64[1.0,2.0],Float64[3.0,4.0]]

    # Throwing of UndefKeywordError
    JuliaLowering.include_string(test_mod, """
    function f_kw_no_default(; x)
        x
    end
    """)
    @test test_mod.f_kw_no_default(x = 10) == 10
    @test_throws UndefKeywordError(:x) test_mod.f_kw_no_default() == 10

    # Closure with keywords
    cl = JuliaLowering.include_string(test_mod, """
    let y = 1
        function f_kw_closure(; x=10)
            x + y
        end
    end
    """)
    @test cl() == 11
    @test cl(x = 20) == 21
    f = JuliaLowering.include_string(test_mod, """
    function f_kw_closure_outer(; x=1)
        function f_kw_closure(; y=2)
            (x, y)
        end
    end
    """)
    @test f() isa Function
    @test f()() == (1, 2)
    @test f()(y = 3) == (1, 3)
    @test f(x = 10) isa Function
    @test f(x = 10)(y = 10) == (10, 10)
    f = JuliaLowering.include_string(test_mod, """
    function f_kw_closure_capt_default(; x=1)
        function f_kw_closure(; y=x)
            (x, y)
        end
    end
    """)
    @test f() isa Function
    @test f()() == (1, 1)
    @test f(x=2)(y=3) == (2, 3)
    f = JuliaLowering.include_string(test_mod, """
    let outer_capt = 0
    function f_kw_closure_capt_default(; x=1)
        function f_kw_closure(; y=x)
            (outer_capt, x, y)
        end
    end
    end
    """)
    @test f() isa Function
    @test f()() == (0, 1, 1)
    @test f(x=2)(y=3) == (0, 2, 3)

    f = JuliaLowering.include_string(test_mod, """
    function f_kw_anon(outervar)
        (a,;kw=1)->a+kw+outervar
    end
    """)

    @test f(100) isa Function
    @test f(100)(2) == 103
    @test f(100)(2;kw=2) == 104

    @testset "complex arg types requiring temporaries" begin
        @test JL.include_string(
            test_mod, """
            let f = function (x::Vector{<:Number};kw=[2])
                        (x,kw)
                    end
                f([1]), f([1], kw=[0])
            end
        """) == (([1], [2]), ([1], [0]))
        @test JL.include_string(
            test_mod, """
            let f = function (x::Vector{<:Number}, o1=10, o2=20;kw=[2])
                        (x,kw,o1,o2)
                    end
                f([1]), f([1], kw=[0])
            end
        """) == (([1], [2], 10, 20), ([1], [0], 10, 20))
        @test JL.include_string(
            test_mod, """
            let f = function (x;kw::Vector{<:Number}=x)
                        (x,kw)
                    end
                f([1]), f([1], kw=[0])
            end
        """) == (([1], [1]), ([1], [0]))
        @test JL.include_string(
            test_mod, """
            let f = function (x, o1=10, o2=20;kw::Vector{<:Number}=x)
                        (x,kw,o1,o2)
                    end
                f([1]), f([1], kw=[0])
            end
        """) == (([1], [1], 10, 20), ([1], [0], 10, 20))
        @test JL.include_string(
            test_mod, """
            let f = function (o1::Vector{<:Number}=[10];kw=1)
                        (kw,o1)
                    end
                f(), f([1]), f(;kw=2), f([1]; kw=2)
            end
        """) == ((1, [10]), (1, [1]), (2, [10]), (2, [1]))
    end
    @testset "complex sparam bounds requiring temporaries" begin
        @test JL.include_string(
            test_mod, """
            let f = function (x::T;kw=[2]) where {T<:Vector{<:Number}}
                        (T,x,kw)
                    end
                f([1]), f([1], kw=[0])
            end
        """) == ((Vector{Int}, [1], [2]), (Vector{Int}, [1], [0]))
        @test JL.include_string(
            test_mod, """
            let f = function (x::T, o1=10, o2=20;kw=[2]) where {T<:Vector{<:Number}}
                        (T,x,kw,o1,o2)
                    end
                f([1]), f([1], kw=[0])
            end
        """) == ((Vector{Int}, [1], [2], 10, 20), (Vector{Int}, [1], [0], 10, 20))
        @test JL.include_string(
            test_mod, """
            let f = function (x;kw::T=x) where {T<:Vector{<:Number}}
                        (T,x,kw)
                    end
                f([1]), f([1], kw=[0])
            end
        """) == ((Vector{Int}, [1], [1]), (Vector{Int}, [1], [0]))
        @test JL.include_string(
            test_mod, """
            let f = function (x, o1=10, o2=20;kw::T=x) where {T<:Vector{<:Number}}
                        (T,x,kw,o1,o2)
                    end
                f([1]), f([1], kw=[0])
            end
        """) == ((Vector{Int}, [1], [1], 10, 20), (Vector{Int}, [1], [0], 10, 20))
        @test JL.include_string(
            test_mod, """
            let f = function (o1::T=[10];kw=1) where {T<:Vector{<:Number}}
                        (T,kw,o1)
                    end
                f(), f([1]), f(;kw=2), f([1]; kw=2)
            end
        """) == ((Vector{Int}, 1, [10]), (Vector{Int}, 1, [1]),
                 (Vector{Int}, 2, [10]), (Vector{Int}, 2, [1]))
    end

    @testset "destructured args" begin
        @test JL.include_string(
            test_mod, "(function ((d1,d2);kw); [d1,d2,kw]; end)((1,2);kw=3)") == [1,2,3]
        # with kw default
        @test JL.include_string(
            test_mod, "(function ((d1,d2);kw=4); [d1,d2,kw]; end)((1,2);kw=3)") == [1,2,3]
        @test JL.include_string(
            test_mod, "(function ((d1,d2);kw=4); [d1,d2,kw]; end)((1,2))") == [1,2,4]
        # flisp doesn't do this either
        @test_broken JL.include_string(
            test_mod, "(function ((d1,d2);kw1=d1); [d1,d2,kw1]; end)((1,2))") == [1,2,1]
        # with kw deps
        @test JL.include_string(
            test_mod, "(function ((d1,d2);kw1=1,kw2=kw1); [d1,d2,kw1,kw2]; end)((1,2);kw1=9)") == [1,2,9,9]
        @test JL.include_string(
            test_mod, "(function ((d1,d2);kw1=1,kw2=kw1); [d1,d2,kw1,kw2]; end)((1,2);kw1=9,kw2=10)") == [1,2,9,10]
    end
end

# Brittle test, needs fixing if kw_body naming or kwarg implementation changes
@testset "(AI) kw function helper is declared in the correct module" begin
    # Extending another module's keyword function with a new keyword method must
    # reserve the hidden `#kw_body#...` global in the *extending* module (the
    # call/eval site), never in the extended function's home module -- reserving
    # it in a foreign (possibly precompiled/closed) module breaks incremental
    # compilation.  This is most easily broken when the method name arrives as an
    # interpolated `GlobalRef` *value* (the StatsBase/TracedSample shape), whose
    # `:mod` attribute would otherwise steer the reservation to the owner module.
    kwbodies(m) = filter(s -> occursin("kw_body", String(s)), names(m; all=true))

    # (a) interpolated `GlobalRef` value as the method name (the regressing case)
    OwnerA = Module()
    JL.include_string(OwnerA, "sample(x; y=1) = x + y")
    a_before = Set(kwbodies(OwnerA))
    ExtA = Module()
    @eval ExtA const OwnerA = $OwnerA
    JL.include_string(ExtA, """
        let fn = GlobalRef(OwnerA, :sample)
            @eval \$fn(x::Symbol; y=1) = y
        end
    """)
    @test isempty(setdiff(Set(kwbodies(OwnerA)), a_before))  # no new global in owner
    @test !isempty(kwbodies(ExtA))                           # reserved in extender
    @test OwnerA.sample(3; y=10) == 13                       # original method intact
    @test OwnerA.sample(:s; y=7) == 7                        # new method dispatches
    @test OwnerA.sample(:s) == 1                             # ...with its own default

    # (b) syntactic dotted name reaches the same conclusion (guards the common path)
    OwnerB = Module()
    JL.include_string(OwnerB, "sample(x; y=1) = x + y")
    b_before = Set(kwbodies(OwnerB))
    ExtB = Module()
    @eval ExtB const OwnerB = $OwnerB
    JL.include_string(ExtB, "function OwnerB.sample(x::Symbol; y=1); y; end")
    @test isempty(setdiff(Set(kwbodies(OwnerB)), b_before))
    @test !isempty(kwbodies(ExtB))
    @test OwnerB.sample(:s; y=7) == 7
end

@testset "pre-desugared arg::Vararg" begin
    @test JuliaLowering.include_string(test_mod, """
    let
        f_vararg_nosplat = function (x::Vararg{Int})
            x
        end
        f_vararg_nosplat(1,2,3)
    end
    """) == (1, 2, 3)

    @test JuliaLowering.include_string(test_mod, """
    let
        f_vararg_nosplat = function ((a,b,c)::Vararg{Int})
            (a,b,c)
        end
        f_vararg_nosplat(1,2,3)
    end
    """) == (1, 2, 3)

    @test JuliaLowering.include_string(test_mod, """
    let
        f_vararg_nosplat = function (((a,b)...,c)::Vararg{Int})
            (a,b,c)
        end
        f_vararg_nosplat(1,2,3)
    end
    """) == (1, 2, 3)

    @test JuliaLowering.include_string(test_mod, """
    let
        f_vararg_nosplat = function (((a,b)...,c)::Vararg{Tuple{Vararg{Int}}})
            (a,b,c)
        end
        f_vararg_nosplat((1,2),(3,),(4,))
    end
    """) == ((1, 2), (3,), (4,))

    @testset "(AI) in keyword functions" begin
        # A trailing positional `Vararg{T,N}` written with an explicit `::Vararg`
        # annotation (rather than `...`) must still be splatted when the keyword
        # wrappers forward it to the body method.  The zero-keyword path (defaulting
        # sorter), the explicit-keyword path, and splatted keywords must all work,
        # and `N` may be referenced in the signature and body.
        JuliaLowering.include_string(test_mod, """
        function f_vararg_N_kws(y::Integer, args::Vararg{Integer,N}; kwargs...) where {N}
            (y, args, N, kwargs)
        end
        """)
        @test test_mod.f_vararg_N_kws(1, 2, 3) === (1, (2, 3), 2, Base.pairs(NamedTuple()))
        let r = test_mod.f_vararg_N_kws(1, 2, 3; foo=1)
            @test (r[1], r[2], r[3]) === (1, (2, 3), 2)
            @test r[4][:foo] == 1
        end
        let ekw = (a=1, b=2), r = test_mod.f_vararg_N_kws(1, 2; ekw...)
            @test (r[1], r[2], r[3]) === (1, (2,), 1)
            @test (r[4][:a], r[4][:b]) == (1, 2)
        end

        # `N` used as a keyword default (exercises the sorter/body kw forwarding too).
        JuliaLowering.include_string(test_mod, """
        function f_vararg_N_kwdefault(y::Integer, args::Vararg{Integer,N}; scale::Int=N) where {N}
            (y, args, scale)
        end
        """)
        @test test_mod.f_vararg_N_kwdefault(1, 2, 3) === (1, (2, 3), 2)
        @test test_mod.f_vararg_N_kwdefault(1, 2, 3; scale=10) === (1, (2, 3), 10)

        # `Vararg{T}` with no count, and a bare `Vararg`, plus `Vararg` on an
        # anonymous (unnamed) positional argument.
        JuliaLowering.include_string(test_mod, """
        function f_vararg_T_kws(y, args::Vararg{Integer}; kwargs...)
            (y, args, kwargs)
        end
        """)
        @test test_mod.f_vararg_T_kws(1, 2, 3) === (1, (2, 3), Base.pairs(NamedTuple()))
        @test test_mod.f_vararg_T_kws(1, 2, 3; foo=1)[3][:foo] == 1

        JuliaLowering.include_string(test_mod, """
        function f_vararg_bare_kws(y, args::Vararg; kwargs...)
            (y, args, kwargs)
        end
        """)
        @test test_mod.f_vararg_bare_kws(1, 2, 3) === (1, (2, 3), Base.pairs(NamedTuple()))
        @test test_mod.f_vararg_bare_kws(1; z=9)[3][:z] == 9

        JuliaLowering.include_string(test_mod, """
        function f_vararg_anon_kws(y, ::Vararg{Integer,N}; kwargs...) where {N}
            (y, N, kwargs)
        end
        """)
        @test test_mod.f_vararg_anon_kws(1, 2, 3) === (1, 2, Base.pairs(NamedTuple()))
        @test test_mod.f_vararg_anon_kws(1, 2, 3; k=1)[3][:k] == 1

        # Equivalent `args::T...` and plain `args...` forms with kwargs (already
        # handled, covered here for parity).
        JuliaLowering.include_string(test_mod, """
        function f_vararg_dots_typed_kws(y, args::Integer...; kwargs...)
            (y, args, kwargs)
        end
        """)
        @test test_mod.f_vararg_dots_typed_kws(1, 2, 3) === (1, (2, 3), Base.pairs(NamedTuple()))
        @test test_mod.f_vararg_dots_typed_kws(1, 2, 3; foo=1)[3][:foo] == 1

        JuliaLowering.include_string(test_mod, """
        function f_vararg_dots_kws(y, args...; kwargs...)
            (y, args, kwargs)
        end
        """)
        @test test_mod.f_vararg_dots_kws(1, 2, 3) === (1, (2, 3), Base.pairs(NamedTuple()))
        @test test_mod.f_vararg_dots_kws(1, 2, 3; foo=1)[3][:foo] == 1

        # Vararg-annotated positional args carrying a default value (`:kw`-wrapped
        # in the AST), both named and anonymous.
        JuliaLowering.include_string(test_mod, """
        function f_vararg_default_kws(y, args::Vararg{Int,N}=1; k=1) where {N}
            (y, args, N, k)
        end
        """)
        @test test_mod.f_vararg_default_kws(1, 2, 3) === (1, (2, 3), 2, 1)
        @test test_mod.f_vararg_default_kws(1, 2, 3; k=9) === (1, (2, 3), 2, 9)

        JuliaLowering.include_string(test_mod, """
        function f_vararg_anon_default_kws(y, ::Vararg{Int,N}=1; k=1) where {N}
            (y, N, k)
        end
        """)
        @test test_mod.f_vararg_anon_default_kws(1, 2, 3) === (1, 2, 1)
        @test test_mod.f_vararg_anon_default_kws(1, 2, 3; k=9) === (1, 2, 9)

        # Callable-type method with a trailing Vararg and keywords (shape from
        # SerializedElementArrays.jl).
        JuliaLowering.include_string(test_mod, """
        struct VKS{T,N}
            dims::NTuple{N,Int}
        end
        function (A::Type{VKS{<:Any,N}})(::UndefInitializer, dims::Vararg{Integer,N}; kw=1) where {N}
            (N, dims, kw)
        end
        """)
        @test test_mod.VKS{<:Any,2}(undef, 3, 4) === (2, (3, 4), 1)
        @test test_mod.VKS{<:Any,1}(undef, 7; kw=9) === (1, (7,), 9)
    end
end

@testset "all known valid positional argument forms" begin
    make_defaults(x) = let (ps, vals) = x
        # (p1,p2,p3) => (v1,v2,v3) to
        # ((kw p1 v1),(kw p2 v2),(kw p3 v3)) => (v1,v2,v3)
        map(zip(ps, vals)) do pv
            Expr(:kw, pv[1], pv[2])
        end => vals
    end
    make_typed(pv) = let (ps, vals) = pv
        new_ps = map(ps) do p
            # types go under `...`
            if Meta.isexpr(p, :...)
                Expr(:..., Expr(:(::), p.args[1], Any))
            else
                Expr(:(::), p, Any)
            end
        end
        new_ps => vals
    end

    pparams_req = let
        # tuple of params => tuple of acceptable values
        pparams_untyped = [
            # x,y,z must be defined for testing
            (:x,
             :y,
             :z) =>
                 (1,2,3),
            (:x,
             Expr(:tuple, :y, :z)) =>
                 (1,(2,3)),
            (:x,
             Expr(:tuple, Expr(:parameters, :y, :z))) =>
                 (1,(;y=2,z=3)),
            (:x,
             Expr(:tuple, Expr(:..., :y), :z)) =>
                (1,(2,3,4)),
            (Expr(:tuple, Expr(:tuple, :x, :y), :z),) =>
                (((1,2),3),),
            (Expr(:tuple, Expr(:..., Expr(:tuple, :x, :y)), :z),) =>
                ((1,2,3),),
            (Expr(:tuple, Expr(:..., Expr(:tuple, :x, :y)), :z),) =>
                ((1,2,3,4,5),),
            (:x,
             :y,
             Expr(:..., :z)) =>
                 (1,2,3),
        ]
        pparams_typed = map(make_typed, pparams_untyped)
        vcat(pparams_untyped, pparams_typed)
    end

    @testset "required args" for (params_i, args_i) in pparams_req
        @testset let f_expr = Expr(:function,
                                   Expr(:call, gensym(), params_i...),
                                   Expr(:tuple, :x, :y, :z)),
                f_st = JuliaLowering.expr_to_est(f_expr)

            local func_ref, func_test
            @test ((func_ref = fl_eval(test_mod, f_expr)) isa Function)
            @test ((func_test = jl_eval(test_mod, f_st; edition=JL_NEW_EDITION)) isa Function)
            Core.@latestworld
            @test func_ref(args_i...) == func_test(args_i...)
        end
    end

    pparams_default = map(make_defaults, pparams_req)

    @testset "default args" for (params_i, args_i) in pparams_default
        @testset let f_expr = Expr(:function,
                                   Expr(:call, gensym(), params_i...),
                                   Expr(:tuple, :x, :y, :z)),
                    f_st = JuliaLowering.expr_to_est(f_expr)

            local func_ref, func_test
            @test ((func_ref = fl_eval(test_mod, f_expr)) isa Function)
            @test ((func_test = jl_eval(test_mod, f_st; edition=JL_NEW_EDITION)) isa Function)
            Core.@latestworld
            @test func_ref(args_i...) == func_test(args_i...)
            @test func_ref() == func_test()
        end
    end

    # test vararg-tuples and splatted defaults separately, as providing defaults
    # must be done with a syntactic splat, and some variants are valid syntax
    # but not callable (may later be disallowed)
    @test JuliaLowering.include_string(test_mod, """
    let
        f_vararg_tuple = function ((x,y,z)...)
            (x,y,z)
        end
        f_vararg_tuple(1,2,3), f_vararg_tuple(1,2,3,4,5)
    end
    """) === ((1,2,3), (1,2,3))
    @test JuliaLowering.include_string(test_mod, """
    let
        f_vararg_tuple = function ((x,y,z)...=(1,2,3)...)
            (x,y,z)
        end
        f_vararg_tuple(4,5,6,7), f_vararg_tuple()
    end
    """) === ((4,5,6), (1,2,3))
    @test JuliaLowering.include_string(test_mod, """
    let
        f_vararg_tuple = function ((x,(y,z))...=(1,(2,3))...)
            (x,y,z)
        end
        f_vararg_tuple(4,(5,6),7), f_vararg_tuple()
    end
    """) === ((4,5,6), (1,2,3))
    @test JuliaLowering.include_string(test_mod, """
    let
        f_vararg_tuple = function ((x,(y,z)...)...=(1,(2,3)...)...)
            (x,y,z)
        end
        f_vararg_tuple(4,5,6,7), f_vararg_tuple()
    end
    """) === ((4,5,6), (1,2,3))

    # uncallable(?)
    @test JuliaLowering.include_string(test_mod, """
    let
        f_vararg_tuple = function ((x,y,z)::Tuple...)
            (x,y,z)
        end
    end
    """) isa Function
    @test JuliaLowering.include_string(test_mod, """
    let
        f_vararg_tuple = function ((;x,y,z)...)
            (x,y,z)
        end
    end
    """) isa Function
    @test JuliaLowering.include_string(test_mod, """
    let
        f_vararg_tuple = function ((;x,y,z)::NamedTuple...)
            (x,y,z)
        end
    end
    """) isa Function

    # final default arg may always be splatted, even if no-op
    @test JuliaLowering.include_string(test_mod, """
    let
        f = function (x=1...)
            x
        end
        f(), f(2), try; f(9,9); catch e; "fail"; end
    end
    """) === (1, 2, "fail")
    # also if a vararg follows, but not if that has a default
    @test JuliaLowering.include_string(
        test_mod, "((x=(1,2)..., xs...) -> (x, xs))()") === (1, (2,))
    @test_throws "splat only allowed on final" JuliaLowering.include_string(
        test_mod, "(x=(1,2)..., xs...=3) -> x")
end

@testset "first-arg destructuring" begin
    @eval test_mod struct XY; x; y; end
    Core.@latestworld
    xy = test_mod.XY(1,2)
    @test JL.include_string(test_mod, "((;x,y)::XY)(arg) = (x,y,arg)") === nothing
    Core.@latestworld
    @test xy(3) == (1,2,3)

    @eval test_mod begin
        struct XYVec; val::Core.SimpleVector; end
        Base.iterate(x::XYVec) = Base.iterate(x.val)
        Base.iterate(x::XYVec, i) = Base.iterate(x.val, i)
    end
    xy = test_mod.XYVec(Core.svec(1,2,999))
    @test JL.include_string(test_mod, "((x,y)::XYVec)(arg) = (x,y,arg)") === nothing
    Core.@latestworld
    @test xy(3) == (1,2,3)

    # `...`
    xy = test_mod.XYVec(Core.svec(1,2,9,9,9))
    @test JL.include_string(test_mod, "((x,y,rest...)::XYVec)() = (x,y,rest...,)") === nothing
    Core.@latestworld
    @test xy() == (1,2,9,9,9)

    xy = test_mod.XYVec(Core.svec(1,9,9,9,2))
    @test JL.include_string(test_mod, "((x,rest...,y)::XYVec)(a1,a2) = (x,rest...,y,a1,a2)") === nothing
    Core.@latestworld
    @test xy(0,0) == (1,9,9,9,2,0,0)
end

@testset "sparam in keyword default" begin
    # The keyword default is evaluated in the body method, which carries all
    # of the function's static parameters
    @test JL.include_string(test_mod,
        "f_kwdef_sp(y::T; k=T) where T = (y, k); f_kwdef_sp(1)") == (1, Int)
    # ... but an sparam unused in the signature is undetermined at dispatch
    @test_warn r"declares type variable T but does not use it" JL.include_string(
        test_mod, "f_kwdef_sp_undet(y; k=T) where T = (y, k)")
    @test_throws UndefVarError test_mod.f_kwdef_sp_undet(1)
end

@testset "anonymous static parameters" begin
    # `where _` declares a static parameter which can never be referenced. In the
    # old edition, it is mangled into an unused (but nameable) type variable for
    # flisp compatibility (#60626), so the method definition warns.
    @test_warn r"declares type variable _" @test jl_eval(
        test_mod, "f_anon_sp(x) where _ = x; f_anon_sp(42)"; edition=JL_OLD_EDITION) == 42
    @test_warn r"declares type variable _" @test jl_eval(
        test_mod, "f_anon_sp2(x::T) where {T, _} = (x, T); f_anon_sp2(1.5)";
        edition=JL_OLD_EDITION) == (1.5, Float64)
    @test_throws LoweringError jl_eval(
        test_mod, "f_anon_sp3(x) where {_, _} = x"; edition=JL_OLD_EDITION)

    # In the new edition, `_` static parameters are truly anonymous
    @test_nowarn @test jl_eval(
        test_mod, "f_anon_sp_new(x) where _ = x; f_anon_sp_new(42)";
        edition=JL_NEW_EDITION) == 42
    @test_nowarn @test jl_eval(
        test_mod, "f_anon_sp2_new(x::T) where {T, _} = (x, T); f_anon_sp2_new(1.5)";
        edition=JL_NEW_EDITION) == (1.5, Float64)
    @test jl_eval(
        test_mod, "f_anon_sp3_new(x) where {_, _} = x; f_anon_sp3_new(3)";
        edition=JL_NEW_EDITION) == 3
end

@testset "first arg `curly`" begin
    @eval test_mod struct first_arg_curly{T, U}; x::T; y::U; end

    @test jl_eval(test_mod, raw"""
    first_arg_curly{Int, Int}() = first_arg_curly(1, 1)
    """) === nothing
    @test test_mod.first_arg_curly{Int, Int}() == test_mod.first_arg_curly(1,1)

    @test jl_eval(test_mod, raw"""
    @eval ($first_arg_curly{Bool, Bool})() = first_arg_curly(true, true)
    """) === nothing
    @test test_mod.first_arg_curly{Bool, Bool}() == test_mod.first_arg_curly(true, true)

    @test jl_eval(test_mod, raw"""
    first_arg_curly{Int}{String}() = first_arg_curly(1, "foo")
    """) === nothing
    @test test_mod.first_arg_curly{Int, String}() == test_mod.first_arg_curly(1,"foo")

    @test jl_eval(test_mod, raw"""
    @eval ($first_arg_curly{Bool}{String})() = first_arg_curly(true, "foo")
    """) === nothing
    @test test_mod.first_arg_curly{Bool, String}() == test_mod.first_arg_curly(true,"foo")
end

@testset "first arg `where`" begin
    @eval test_mod struct A12238{T} end
    Core.@latestworld
    @test JL.include_string(test_mod, "(A12238{T} where T<:Real)(x) = 0") === nothing
    @test test_mod.A12238{<:Real}(0) == 0
    @test_throws MethodError test_mod.A12238{<:Integer}(0)

    # Nested where
    @eval test_mod struct A12238_2{T, U}; x::T; y::U; end
    Core.@latestworld
    @test JL.include_string(
        test_mod,
        "(A12238_2{T, U} where T<:U where U<:Real)(x) = A12238_2(x,x)") === nothing
    @test (test_mod.A12238_2{T, U} where {U<:Real, T<:U})(0) ===
        test_mod.A12238_2{Int, Int}(0, 0)

    # Implicit whereparams
    @eval test_mod struct A12238_3{T, U}; x::T; y::U; end
    Core.@latestworld
    @test JL.include_string(
        test_mod,
        "(A12238_3{<:Real, <:AbstractVector{<:Real}})() = A12238_3(1,Int[1])") === nothing
    @test (test_mod.A12238_3{<:Real, <:AbstractVector{<:Real}})() isa
        test_mod.A12238_3{Int, Vector{Int}}
    @test (test_mod.A12238_3{<:Real, <:AbstractVector{<:Real}})().x == 1
    @test (test_mod.A12238_3{<:Real, <:AbstractVector{<:Real}})().y == [1]

    # >:
    @eval test_mod struct A12238_4{T} end
    Core.@latestworld
    @test JL.include_string(
        test_mod,
        "(A12238_4{T} where T>:Int)(x) = x") === nothing
    @test test_mod.A12238_4{>:Int}(1) == 1
    @test_throws MethodError test_mod.A12238_4{<:Int}(1)
end

@testset "Write-only placeholder function arguments" begin
    # positional arguments may be duplicate placeholders.  keyword arguments can
    # contain placeholders, but they must be unique
    params_req = [""
                  "_"
                  "::Int"
                  "_, _"
                  "(_, _)"]
    params_opt = [""
                  "::Int=2"
                  "_=2"]
    params_va  = ["", "_..."]
    params_kw  = [""
                  "; _"
                  "; _::Int"
                  "; _::Int=1"
                  "; _=1, __=2"
                  "; _..."
                  "; _=1, __..."]
    for req in params_req, opt in params_opt, va in params_va, kw in params_kw
        arg_str = join(filter(!isempty, (req, opt, va, kw)), ", ")
        f_str = "function ($arg_str); end"
        @testset "$f_str" begin
            @test JuliaLowering.include_string(test_mod, f_str) isa Function
        end
        f_lam_str = "($arg_str)->nothing"
        @testset "$f_lam_str" begin
            @test JuliaLowering.include_string(test_mod, f_lam_str) isa Function
        end
    end
end

@testset "Badly-parsed anonymous forms (fix_arglist)" begin
    @test JL.include_string(test_mod, "(()->nothing)()") == nothing
    @test JL.include_string(test_mod, "((a...)->(a...,))(1,2,3)") == (1,2,3)
    @test JL.include_string(test_mod, "((a::Int)->(a))(1)") == 1
    @test JL.include_string(test_mod, "((a::Int...)->(a...,))(1,2,3)") == (1,2,3)
    @test JL.include_string(test_mod, "((;)->nothing)()") == nothing
    @test JL.include_string(test_mod, "((a;)->a)(1)") == 1
    @test JL.include_string(test_mod, "((a;b=2)->(a,b))(1)") == (1,2)
    @test JL.include_string(test_mod, "((a;b=2)->(a,b))(1;b=3)") == (1,3)
    @test JL.include_string(test_mod, "((a=0;b=2)->(a,b))()") == (0,2)
    @test JL.include_string(test_mod, "((a=0;b=2)->(a,b))(1)") == (1,2)
    @test JL.include_string(test_mod, "((a=0;b=2)->(a,b))(;b=3)") == (0,3)
    @test JL.include_string(test_mod, "((a=0;b=2)->(a,b))(1;b=3)") == (1,3)
    @test JL.include_string(test_mod, "((a;@nospecialize(b=2))->(a,b))(1)") == (1,2)
    @test JL.include_string(test_mod, "((a;@nospecialize(b))->(a,b))(1;b=3)") == (1,3)
    @test JL.include_string(test_mod, "((a;@nospecialize(b...))->(a,b[:c]))(1;c=3)") == (1,3)
    @test_throws LoweringError JL.include_string(test_mod, "(a=0;b=2;c=3)->nothing")

    # try again with `where`
    @test JL.include_string(test_mod, "(((a::T...)      where T<:U where U<:Any) ->(a...,))(1,2,3)") == (1,2,3)
    @test JL.include_string(test_mod, "(((a::T;)        where T<:U where U<:Any) ->a)(1)") == 1
    @test JL.include_string(test_mod, "(((a::T;b=2)     where T<:U where U<:Any) ->(a,b))(1)") == (1,2)
    @test JL.include_string(test_mod, "(((a::T;b=2)     where T<:U where U<:Any) ->(a,b))(1;b=3)") == (1,3)
    @test JL.include_string(test_mod, "(((a::T=0;b=2)   where T<:U where U<:Any) ->(a,b))()") == (0,2)
    @test JL.include_string(test_mod, "(((a::T=0;b=2)   where T<:U where U<:Any) ->(a,b))(1)") == (1,2)
    @test JL.include_string(test_mod, "(((a::T=0;b=2)   where T<:U where U<:Any) ->(a,b))(;b=3)") == (0,3)
    @test JL.include_string(test_mod, "(((a::T=0;b=2)   where T<:U where U<:Any) ->(a,b))(1;b=3)") == (1,3)
    @test_throws LoweringError JL.include_string(test_mod, "(a=0;b=2;c=3)->nothing")

    # `...` is the only parser-reachable bad form with (function notcall _) forms
    @test JL.include_string(test_mod, "(function (a...); (a...,); end)(1,2,3)") == (1,2,3)
    @test JL.include_string(test_mod, "(function (a::Int...); (a...,); end)(1,2,3)") == (1,2,3)
    # test with where: need empty tv list to avoid unused sparam warning
    @test jl_eval(test_mod,
                  Expr(:call,
                       Expr(:function, Expr(:where, Expr(:where, Expr(:..., :a))),
                            Expr(:block, Expr(:tuple, Expr(:..., :a)))),
                       1,2,3); edition=JL_NEW_EDITION) == (1,2,3)
    @test JL.include_string(test_mod, "(function (a::T) where T<:U where U<:Any; a; end)(1)") == 1
    @test JL.include_string(test_mod, "(function (a::T...) where T<:U where U<:Any; a; end)(1,2,3)") == (1,2,3)
end

@testset "Consequences of accepting badly-parsed anonymous forms" begin
    # empty block
    @test jl_eval(test_mod,
                  Expr(:call,
                       Expr(:function, Expr(:block),
                            Expr(:block, Expr(:tuple))),
                       )) == ()

    # unwrapped or block-wrapped arg
    @testset for a1 in [:a, Expr(:(::), :a, :Int)],
        a2 in [a1, Expr(:(=), :a, 0), Expr(:kw, :a, 0)],
        wrap_where in [identity, x->Expr(:where, x), x->Expr(:where, Expr(:where, x))]

        @test jl_eval(test_mod,
                      Expr(:call,
                           Expr(:function, wrap_where(Expr(:block, a2)),
                                Expr(:block, Expr(:tuple, :a))),
                           1)) == (1,)
    end

    # two-arg block
    @test jl_eval(test_mod,
                  Expr(:call,
                       Expr(:function, Expr(:block, :a, :b),
                            Expr(:block, Expr(:tuple, :a, :b))),
                       1, Expr(:kw, :b, 2))) == (1,2)
end

@testset "assignment to where-wrapped-tuple" begin
    @test_throws LoweringError JL.include_string(
        test_mod, "(((a,b,c::T)     where T<:U where U<:Any) = (a,b,c))(1,2,3)") == (1,2,3)
    @test_throws LoweringError JL.include_string(
        test_mod, "(((a,b=0,c::T=0) where T<:U where U<:Any) = (a,b,c))(1)") == (1,0,0)
    @test_throws LoweringError JL.include_string(
        test_mod, "(((a,b=0,c::T=0) where T<:U where U<:Any) = (a,b,c))(1,2)") == (1,2,0)
    @test_throws LoweringError JL.include_string(
        test_mod, "(((a,b=0,c::T=0) where T<:U where U<:Any) = (a,b,c))(1,2,3)") == (1,2,3)
    @test_throws LoweringError JL.include_string(
        test_mod, "(((a::T...)      where T<:U where U<:Any) = (a...,))(1,2,3)") == (1,2,3)
    @test_throws LoweringError JL.include_string(
        test_mod, "(((a::T;)        where T<:U where U<:Any) = a)(1)") == 1
    @test_throws LoweringError JL.include_string(
        test_mod, "(((a::T;b=2)     where T<:U where U<:Any) = (a,b))(1)") == (1,2)
    @test_throws LoweringError JL.include_string(
        test_mod, "(((a::T;b=2)     where T<:U where U<:Any) = (a,b))(1;b=3)") == (1,3)
    @test_throws LoweringError JL.include_string(
        test_mod, "(((a::T=0;b=2)   where T<:U where U<:Any) = (a,b))()") == (0,2)
    @test_throws LoweringError JL.include_string(
        test_mod, "(((a::T=0;b=2)   where T<:U where U<:Any) = (a,b))(1)") == (1,2)
    @test_throws LoweringError JL.include_string(
        test_mod, "(((a::T=0;b=2)   where T<:U where U<:Any) = (a,b))(;b=3)") == (0,3)
    @test_throws LoweringError JL.include_string(
        test_mod, "(((a::T=0;b=2)   where T<:U where U<:Any) = (a,b))(1;b=3)") == (1,3)
    @test_throws LoweringError JL.include_string(
        test_mod, "(a=0;b=2;c=3) where T = nothing")
    @test_throws LoweringError jl_eval(
        test_mod,
        Expr(:call,
             Expr(:(=), Expr(:where, Expr(:where, Expr(:..., :a))),
                  Expr(:block, Expr(:tuple, Expr(:..., :a)))),
             1,2,3); edition=JL_NEW_EDITION) == (1,2,3)
end

@testset "Assigned-to arguments" begin
    # These examples are all macros, since they have specialized de-optimization
    # behavior that sends un-optimized code straight to codegen. Normal compiled
    # functions essentially always pass through SSA conversion on the way to the
    # optimizer, erasing these slots (potentially hiding bugs in slot handling)

    @test jl_eval(test_mod, raw"""
    macro m_assigned_args_1(x)
        x = x + 1
        return x
    end
    var"@m_assigned_args_1"(LineNumberNode(0, nothing), Main, 2)
    """; edition=JL_OLD_EDITION) == 3

    @test jl_eval(test_mod, raw"""
    macro m_assigned_args_2(x, y = 1)
        (y, x) = (x + 1, y + 1)
        return y - x
    end
    (
        var"@m_assigned_args_2"(LineNumberNode(0, nothing), Main, 2),
        var"@m_assigned_args_2"(LineNumberNode(0, nothing), Main, 1, 2),
    )
    """; edition=JL_OLD_EDITION) == (1, -1)

    for edition in (JL_NEW_EDITION, JL_OLD_EDITION)
        @test jl_eval(test_mod, raw"""
        macro m_assigned_args(ex)
            ex = Base.remove_linenums!(ex)
            return ex
        end
        ((@m_assigned_args 1 + 1), @m_assigned_args 1)
        """; edition) == (2, 1)
    end
end

@testset "return type: $def" for (def, call, result) in [
        # The return type, the body and closures in them share the variables
        ("f(x)::typeof(x) = (foreach(i -> x += i, 1:3); x)", "f(1)", 7),
        ("f(x)::(x = 2; Any) = x", "f(1)", 2),
        ("f(x)::(T = Any; (() -> T = Tuple)(); T) = (T, x)", "f(1)", (Tuple, 1)),
        # An empty body returns `nothing`, also after an assignment in the return type
        ("f(x)::(T = Nothing; T) = begin end", "f(1)", nothing),
        # A `return` in the return type (`finally` generates one, too) isn't converted to it
        ("f(x)::(try; x === 1 && return \"early\"; Int; finally; sin(1); end) = x",
         "(f(1), f(2.0))", ("early", 2)),
    ]
    @test jl_eval(@newmod(), "$def; $call") === result
end

@testset "Generated functions" begin; for edition in (JL_NEW_EDITION, JL_OLD_EDITION)
    local genfunc_s, genfunc_f
    @eval test_mod import JuliaLowering.@legacy_quote_to_syntax

    edition == JL_OLD_EDITION && @testset "returning special syntax forms" begin
        @test jl_eval(test_mod, raw"""
        begin
            @generated f_gen_nothing() = nothing
            f_gen_nothing()
        end
        """; edition) == nothing

        @test jl_eval(test_mod, raw"""
        begin
            @generated f_gen_quotenothing() = :(nothing)
            f_gen_quotenothing()
        end
        """; edition) == nothing

        @test jl_eval(test_mod, raw"""
        begin
            @generated f_gen_quotenodenothing() = QuoteNode(nothing)
            f_gen_quotenodenothing()
        end
        """; edition) == nothing

        @test jl_eval(test_mod, raw"""
        begin
            @generated f_gen_quotenodeexpr() = QuoteNode(Expr(:begin, nothing))
            f_gen_quotenodeexpr()
        end
        """; edition) == Expr(:begin, nothing)

        @test jl_eval(test_mod, raw"""
        begin
            @generated f_gen_gr_nothing() = GlobalRef(Core, :nothing)
            f_gen_gr_nothing()
        end
        """; edition) == nothing

        @test jl_eval(test_mod, raw"""
        begin
            @generated f_gen_quotegr_nothing() = :(GlobalRef(Core, :nothing))
            f_gen_quotegr_nothing()
        end
        """; edition) == GlobalRef(Core, :nothing)

        @test jl_eval(test_mod, raw"""
        begin
            @generated f_gen_quotenodegr_nothing() = QuoteNode(GlobalRef(Core, :nothing))
            f_gen_quotenodegr_nothing()
        end
        """; edition) == GlobalRef(Core, :nothing)
    end

    @testset "non-`Syntax` from the generator" begin
        for (name, ret, expected) in [("expr", ":(x.a + 1)", 2),
                                      ("sym", ":x", (a=1,)),
                                      ("lit", "1", 1)],
            (how, kw, args) in [("return", "return ", "x"),
                                ("last", "", "x"),
                                ("spliced", "", "x; k=1")]
            code = """begin
                @generated function f_gen_$(how)_$name($args)
                    $kw$ret
                end
                f_gen_$(how)_$name((a=1,))
            end
            """
            if edition == JL_OLD_EDITION
                @test jl_eval(test_mod, code; edition) == expected
            else
                @test_throws "expected `Syntax` from generated function" jl_eval(
                    test_mod, code; edition)
            end
        end

        @test jl_eval(test_mod, raw"""
        begin
            @generated function f_gen_return_syntax(x)
                return @legacy_quote_to_syntax :(x.a + $(fieldcount(x)))
            end
            f_gen_return_syntax((a=1,))
        end
        """; edition) == 2
    end

    @test jl_eval(test_mod, raw"""
    begin
        @generated function f_gen_trivial(x)
            @legacy_quote_to_syntax :($x)
        end

        f_gen_trivial(1), f_gen_trivial(Int[1])
    end
    """; edition) == (Int, Vector{Int})

    @test jl_eval(test_mod, raw"""
    begin
        function f_gen_trivial_if(x)
            if @generated
                @legacy_quote_to_syntax :($x)
            else
                :($x, "nongen")
            end
        end

        f_gen_trivial_if(1), f_gen_trivial_if(Int[1])
    end
    """; edition) == (Int, Vector{Int})

    @testset "anonymous forms" begin
        @test jl_eval(test_mod, raw"""
        let
            f = @generated function (x); @legacy_quote_to_syntax(:($x)); end
            f(1), f(Int[1])
        end
        """; edition) == (Int, Vector{Int})
        @test jl_eval(test_mod, raw"""
        let
            f = (x)->(if @generated(); @legacy_quote_to_syntax(:($x)); else; "nongen"; end)
            f(1), f(Int[1])
        end
        """; edition) == (Int, Vector{Int})
    end

    @testset "destructured args" begin
        genfunc_s = raw"""
        function ((d1,d2)::T) where {T}
            if @generated
                @legacy_quote_to_syntax :($T, "gen")
            else
                :($T, "nongen")
            end
        end
        """
        @test (genfunc_f = jl_eval(test_mod, genfunc_s; edition)) isa Function
        @test genfunc_f((1,2)) == (Tuple{Int, Int}, "gen")
    end

    @testset "destructured args: values" begin
        genfunc_s = raw"""
        function ((d1,d2)::T) where {T}
            if @generated
                @legacy_quote_to_syntax :(d1, d2, $T, "gen")
            else
                :($T, "nongen")
            end
        end
        """
        @test (genfunc_f = jl_eval(test_mod, genfunc_s; edition)) isa Function
        @test genfunc_f((1,2)) == (1, 2, Tuple{Int, Int}, "gen")
    end

    @testset "(AI) destructured args: shapes" begin
        # A destructured-tuple argument in a fully-`@generated` function whose
        # body is a `quote`/`Expr(:block)` (not a bare single expression): the
        # implicit `(names...) = <arg>` prologue must reach the generated code.
        @test jl_eval(test_mod, raw"""
            @generated function fds_named(x, (a, b)); @legacy_quote_to_syntax quote a + b end; end
            fds_named(1, (2, 3))
        """; edition) == 5
        # Same, with the generated body built as an explicit `Expr(:block, ...)`.
        edition == JL_OLD_EDITION && @test jl_eval(test_mod, raw"""
            @generated function fds_exprblock(x, (a, b)); Expr(:block, :(a + b)); end
            fds_exprblock(1, (2, 3))
        """; edition) == 5
        # Nested destructuring.
        @test jl_eval(test_mod, raw"""
            @generated function fds_nested(x, (a, (b, c))); @legacy_quote_to_syntax quote a + b + c end; end
            fds_nested(1, (2, (3, 4)))
        """; edition) == 9
        # Nested destructuring of a slurp.
        @test jl_eval(test_mod, raw"""
            @generated function fds_slurp(x, (a, (b, c)...)); @legacy_quote_to_syntax quote a + b + c end; end
            fds_slurp(1, (2, 3, 4))
        """; edition) == 9
        # Destructured first argument.
        @test jl_eval(test_mod, raw"""
            @generated function fds_first((a, b)); @legacy_quote_to_syntax quote a + b end; end
            fds_first((2, 3))
        """; edition) == 5
        # Positional vararg after a destructured argument.
        @test jl_eval(test_mod, raw"""
            @generated function fds_va((a, b), xs...); @legacy_quote_to_syntax quote a + b + length(xs) end; end
            fds_va((2, 3), 10, 20)
        """; edition) == 7
        # Destructured argument alongside keyword arguments.
        @test jl_eval(test_mod, raw"""
            @generated function fds_kw((a, b); k=0); @legacy_quote_to_syntax quote a + b + k end; end
            fds_kw((2, 3); k=10)
        """; edition) == 15
        # Multiple destructured args
        @test jl_eval(test_mod, raw"""
            @generated function fds_multi((a, b), (c, d)); @legacy_quote_to_syntax quote a + b + c + d end; end
            fds_multi((1, 2), (3, 4))
        """; edition) == 10
    end

    @testset "destructured args: `return` in the generator" begin
        for (code, expected) in [
                (raw"""
                @generated function fdr_long((a, b)); return @legacy_quote_to_syntax :(a + b); end
                fdr_long((1, 2))
                """, 3),
                (raw"""
                @generated fdr_short((; x, y); k=0) = (return @legacy_quote_to_syntax :(x - y + k))
                fdr_short((y=1, x=2)), fdr_short((y=1, x=2); k=3)
                """, (1, 4)),
                (raw"""
                function fdr_partial((a, b), c=10)
                    if @generated
                        return @legacy_quote_to_syntax :(a + b + c)
                    else
                        return "nongen"
                    end
                end
                fdr_partial((1, 2)), fdr_partial((1, 2), 3)
                """, (13, 6)),
                # Only some paths return, and only from the generator itself
                (raw"""
                @generated function fdr_paths((a, b)::T) where {T}
                    inner(x) = return x
                    for i in 1:fieldcount(T)
                        try
                            fieldtype(T, i) == Int && return @legacy_quote_to_syntax :((a, $(inner(i))))
                        finally
                            map(x -> (return x), 1:2)
                        end
                    end
                    @legacy_quote_to_syntax quote
                        a > 0 && return b
                        a
                    end
                end
                fdr_paths((1, 2)), fdr_paths((1.0, 2)), fdr_paths((1.0, 2.0)), fdr_paths((-1.0, 2.0))
                """, ((1, 1), (1.0, 2), 2.0, -1.0)),
                (raw"""
                @generated function fdr_nested((a, b)::Tuple{T, T}) where {T}
                    return (T == Int && return @legacy_quote_to_syntax :(a - b);
                            @legacy_quote_to_syntax :(a + b))
                end
                fdr_nested((1, 2)), fdr_nested((1.0, 2.0))
                """, (-1, 3.0)),
                (raw"""
                @generated fdr_underscore((a, _), (_, _), c) = @legacy_quote_to_syntax :(a + c)
                @generated fdr_underscore((a, _), (_, _)) = (return @legacy_quote_to_syntax :(a))
                fdr_underscore((1, 2), (3, 4), 5), fdr_underscore((1, 2), (3, 4))
                """, (6, 1))]
            @test jl_eval(test_mod, code; edition) == expected
            edition == JL_OLD_EDITION && @test fl_eval(test_mod, code) == expected
        end
        # The returned value is checked as without destructured args
        edition == JL_OLD_EDITION || @test_throws(
            "expected `Syntax` from generated function", jl_eval(test_mod, raw"""
            @generated function fdr_expr((a, b)); return :(a + b); end
            fdr_expr((1, 2))
            """; edition))
    end

    @testset "keyword args" begin
        genfunc_f = jl_eval(test_mod, raw"""
        function (parg::Tuple{T}; kw) where {T}
            if @generated
                @legacy_quote_to_syntax :($parg, $T, $kw, "gen")
            else
                :($parg, $T, $kw, "nongen")
            end
        end
        """; edition)

        @test genfunc_f((1,); kw=1) ==
                (Tuple{Int}, Int, Int, "gen")
        @test_throws UndefKeywordError genfunc_f((1,))

        genfunc_f = jl_eval(test_mod, raw"""
        function (parg::Tuple{T}; kw::Vector{T}) where {T}
            if @generated
                @legacy_quote_to_syntax :($parg, $T, $kw, "gen")
            else
                :($parg, $T, $kw, "nongen")
            end
        end
        """; edition)

        @test genfunc_f((1,); kw=[1]) == (Tuple{Int}, Int, Vector{Int}, "gen")
        @test_throws UndefKeywordError genfunc_f((1,))
        @test_throws TypeError genfunc_f((1,); kw=1)

        genfunc_f = jl_eval(test_mod, raw"""
        function (; kw::T, rkw...) where {T}
            if @generated
                @legacy_quote_to_syntax :($T, $kw, $rkw, "gen")
            else
                :($T, $kw, $rkw, "nongen")
            end
        end
        """; edition)

        @test genfunc_f(; kw=1) ==
            (Int, Int, Base.Pairs{Symbol, Union{}, Nothing, @NamedTuple{}}, "gen")
        @test genfunc_f(; kw=1, kw2=2) ==
            (Int, Int, Base.Pairs{Symbol, Int, Nothing, @NamedTuple{kw2::Int}}, "gen")
        @test_throws UndefKeywordError genfunc_f()
    end

    @test jl_eval(test_mod, raw"""
    begin
        @generated function f_gen(x::NTuple{N,T}) where {N,T}
            @legacy_quote_to_syntax quote
                ($x, $N, $T)
            end
        end

        f_gen((1,2,3,4,5))
    end
    """; edition) == (NTuple{5,Int}, 5, Int)

    @test jl_eval(test_mod, raw"""
    begin
        @generated function f_gen_unnamed_args(::Type{T}, y, ::Type{U}) where {T, U}
            return @legacy_quote_to_syntax :($((T, y, U)))
        end

        f_gen_unnamed_args(Int, UInt8(3), Float64)
    end
    """; edition) == (Int, UInt8, Float64)

    # A closure needs the typevar of `T`, which generated code is lowered without
    @test_throws "`@generated` functions may not contain closures" jl_eval(test_mod, """
    begin
        @generated f_gen_closure(x::T) where {T} = @legacy_quote_to_syntax :(y -> T)
        f_gen_closure(1)
    end
    """; edition)

    @test jl_eval(test_mod, raw"""
    begin
        function f_partially_gen(x::NTuple{N,T}) where {N,T}
            shared = :shared_stuff
            if @generated
                if N == 2
                    error("intentionally broken codegen (will trigger nongen branch)")
                end
                @legacy_quote_to_syntax quote
                    unshared = (:gen, ($x, $N, $T))
                end
            else
                unshared = (:nongen, (typeof(x), N, T))
            end
            (shared, unshared)
        end

        (f_partially_gen((1,2)), f_partially_gen((1,2,3,4,5)))
    end
    """; edition) ==
        ((:shared_stuff, (:nongen, (NTuple{2,Int}, 2, Int))),
         (:shared_stuff, (:gen, (NTuple{5,Int}, 5, Int))))

    @test jl_eval(test_mod, raw"""
    begin
        @generated function f_gen_calls_macros(x::T) where {T}
            s = @raw_str "foo"
            @legacy_quote_to_syntax :(@raw_str $s)
        end
        f_gen_calls_macros(1)
    end
    """; edition) === "foo"
    @test jl_eval(test_mod, raw"""begin
        @generated function calls_versioned_macro(::Type{T}, ::Val{i}) where {T, i}
            i isa Integer || @goto err
            return @legacy_quote_to_syntax :($i)
            @label err
            return @legacy_quote_to_syntax :(0)
        end

        calls_versioned_macro(Tuple{Int}, Val(1))
    end """; edition) == 1

    # (AI) pkgeval reduction: `(. value macroname)` should work
    @test (let m = Module()
               jl_eval(m, :(module RM5b; macro mm(ex); esc(ex); end; end); edition=JL_OLD_EDITION)
               rm = Core.eval(m, :RM5b)
               jl_eval(m, quote
                           @generated function fr5b(x)
                               Expr(:macrocall, Expr(:., $rm, QuoteNode(Symbol("@mm"))),
                                    LineNumberNode(1), :(x[1]))
                           end
                       end; edition=JL_OLD_EDITION)
               jl_eval(m, :(fr5b([7, 8])); edition=JL_OLD_EDITION)
           end) == 7

    @testset "(AI) anonymous args promoted by optional/keyword args" begin
        # A `@generated` method with >=2 anonymous args (`::T` or `_`) whose
        # placeholder slots get promoted to `#arg#` identifiers because the
        # method also has an optional positional or keyword arg used to fail at
        # first call with "function argument name not unique".

        @test jl_eval(test_mod, raw"""
        begin
            @generated function g_anon_opt(x,
                                           ::Val{A}=Val(false),
                                           ::Val{B}=Val(false)) where {A,B}
                @legacy_quote_to_syntax :( (x, A, B) )
            end
            g_anon_opt(1)
        end
        """; edition) === (1, false, false)

        # calling the same function at two different type instantiations
        @test jl_eval(test_mod, raw"""
            (g_anon_opt(1, Val(:a), Val(:b)), g_anon_opt(2.0, Val(3)))
        """; edition) === ((1, :a, :b), (2.0, 3, false))

        # 2 anonymous required args forced by an unrelated keyword arg
        @test jl_eval(test_mod, raw"""
        begin
            @generated function g_anon_kw(::Val{A}, ::Val{B}; kw=1) where {A,B}
                @legacy_quote_to_syntax :( (A, B, kw) )
            end
            g_anon_kw(Val(1), Val(2))
        end
        """; edition) === (1, 2, 1)
        @test jl_eval(test_mod,
            "g_anon_kw(Val(1), Val(2); kw=5)"; edition) === (1, 2, 5)

        # underscore args (also anonymous), forced by a default
        @test jl_eval(test_mod, raw"""
        begin
            @generated function g_anon_underscore(_, _, z=10)
                @legacy_quote_to_syntax :( z )
            end
            g_anon_underscore(:a, :b)
        end
        """; edition) === 10

        # named + anonymous mix, with the body reading the named arg while the
        # generator also uses the where-params
        @test jl_eval(test_mod, raw"""
        begin
            @generated function g_named_anon(a, ::Val{A}, ::Val{B}=Val(0); k=7) where {A,B}
                @legacy_quote_to_syntax :( (a, A, B, k) )
            end
            g_named_anon("hi", Val(1))
        end
        """; edition) === ("hi", 1, 0, 7)

        # single anonymous arg (no collision possible) still works with a kwarg
        @test jl_eval(test_mod, raw"""
        begin
            @generated function g_one_anon(x, ::Val{A}; k=3) where {A}
                @legacy_quote_to_syntax :( (x, A, k) )
            end
            g_one_anon(1, Val(2))
        end
        """; edition) === (1, 2, 3)

        # Pathological: a user arg literally named `#arg#` (the promotion name)
        # must remain a real, body-referenceable slot -- the discriminator is a
        # metadata tag on promoted anonymous args, not a name match.
        @test jl_eval(test_mod, raw"""
        begin
            @generated function g_user_hasharg(var"#arg#", ::Val{A}=Val(0)) where {A}
                @legacy_quote_to_syntax :( (var"#arg#", A) )
            end
            g_user_hasharg(5)
        end
        """; edition) === (5, 0)
    end

    @testset "hygiene in generated functions" begin
        # (AI) A generator whose returned body is a bare macrocall to an
        # old-style macro that re-wraps `esc`'d fragments in a freshly-built,
        # unescaped `Expr` (e.g.  `Base.Cartesian.@nif`), referencing the
        # generated function's own arguments and static parameters. Those
        # escaped references unwind to the generator's base layer, so the
        # synthesized argument/sparam names of the staged method must live in
        # that same layer -- otherwise they resolve as bogus module globals
        # (`UndefVarError`).
        @test jl_eval(test_mod, raw"""
        begin
            @generated function find_first_eq(x, itr::I) where {
                    N, I <: Tuple{Vararg{Any, N}}
                }
                return @legacy_quote_to_syntax :(Base.Cartesian.@nif $(N + 1) d -> (x == getfield(itr, d)) d -> (d) d -> (nothing))
            end
            (find_first_eq(20, (10, 20, 30)), find_first_eq(99, (10, 20, 30)))
        end"""; edition) === (2, nothing)
        @test jl_eval(test_mod, raw"""begin
            @generated function nif_uses_sparam(x, ::Type{T}) where {T}
                return @legacy_quote_to_syntax :(Base.Cartesian.@nif 2 d -> (x isa T) d -> (T) d -> (nothing))
            end
            nif_uses_sparam(1, Int)
        end"""; edition) === Int
    end

    @testset "global assignment in generated body (issue #33243)" begin
        m = Module()
        jl_eval(m, """
        using JuliaLowering: @legacy_quote_to_syntax
        @generated function f33243()
            @legacy_quote_to_syntax :(global x33243 = 2)
        end
        """; edition)
        @test_throws ErrorException jl_eval(m, "f33243()"; edition)
        @test jl_eval(m, "global x33243::Any; (f33243(), x33243)"; edition) === (2, 2)
    end

    @testset "macros in generated body expand in the staging world" begin
        # The generator runs in its definition world, but its result is lowered
        # in the world it is generated for (like flisp, which uses the latest)
        m = Module()
        jl_eval(m, """
        using JuliaLowering: @legacy_quote_to_syntax
        @generated gen_later_macro(x) = @legacy_quote_to_syntax :(@later_macro)
        macro later_macro() @legacy_quote_to_syntax :(1) end
        macro redefined_macro() @legacy_quote_to_syntax :(1) end
        @generated gen_redefined_macro(x) = @legacy_quote_to_syntax :(@redefined_macro)
        macro redefined_macro() @legacy_quote_to_syntax :(2) end
        """; edition)
        @test jl_eval(m, "gen_later_macro(0)"; edition) === 1
        @test jl_eval(m, "gen_redefined_macro(0)"; edition) === 2
    end
end

    genfunc_quote_s = """
    begin
        function f_gen_quote_1(::Tuple{T}) where {T}
            out = @legacy_quote_to_syntax :(:x1,first)
            if @generated
            else
            end
            return out
        end

        f_gen_quote_1((1,))
    end
    """
    @test jl_eval(
        test_mod, genfunc_quote_s; edition=JL_OLD_EDITION) == :(:x1,first)
    @test jl_eval(
        test_mod, genfunc_quote_s; edition=JL_NEW_EDITION) ≈
            @ast_ [:tuple [:inert "x1"::identifier] "first"::identifier]

    genfunc_quote_s = """
    begin
        function f_gen_quote_2(::Tuple{T}) where {T}
            out = nothing
            if @generated
                @legacy_quote_to_syntax :(out = @legacy_quote_to_syntax :(:x2,generated))
            else
                out = (:x2,nongen)
            end
            return out
        end

        f_gen_quote_2((1,))
    end
    """
    @test jl_eval(
        test_mod, genfunc_quote_s; edition=JL_OLD_EDITION) == :(:x2,generated)
    @test jl_eval(
        test_mod, genfunc_quote_s; edition=JL_NEW_EDITION) ≈
            @ast_ [:tuple [:inert "x2"::identifier] "generated"::identifier]

    genfunc_quote_s = """
    begin
        function f_gen_quote_3(::Tuple{T}) where {T}
            if @generated
            else
            end
            return @legacy_quote_to_syntax :(:x4,after)
        end

        f_gen_quote_3((1,))
    end
    """
    @test jl_eval(
        test_mod, genfunc_quote_s; edition=JL_OLD_EDITION) == :(:x4,after)
    @test jl_eval(
        test_mod, genfunc_quote_s; edition=JL_NEW_EDITION) ≈
            @ast_ [:tuple [:inert "x4"::identifier] "after"::identifier]

    genfunc_quote_s = raw"""
    begin
        function f_gen_interpolate(::Tuple{T}) where {T}
            out = :(:x1,first)
            if @generated
                out = @legacy_quote_to_syntax :($out, generated)
            else
                out = @legacy_quote_to_syntax :($out, nongen)
            end
            return out
        end

        f_gen_interpolate((1,))
    end
    """
    @test jl_eval(
        test_mod, genfunc_quote_s; edition=JL_OLD_EDITION) == :((:x1,first),nongen)
    @test jl_eval(
        test_mod, genfunc_quote_s; edition=JL_NEW_EDITION) ≈
            @ast_ [:tuple [:tuple
                             [:inert "x1"::identifier]
                             "first"::identifier]
                   "nongen"::identifier]

    genfunc_quote_s = raw"""
    begin
        @eval function f_gen_eval_quote_1(::Tuple{T}) where {T}
            out = $(Expr(:quote, Expr(:call, :+, 1, Expr(:if, Expr(:generated), 1, 2))))
            if @generated
            else
            end
            return out
        end
        f_gen_eval_quote_1((1,))
    end
    """
    @test jl_eval(
        test_mod, genfunc_quote_s; edition=JL_OLD_EDITION) ==
            :(1 + $(Expr(:if, Expr(:generated), 1, 2)))
    @test jl_eval(
        test_mod, genfunc_quote_s; edition=JL_NEW_EDITION) ==
            :(1 + $(Expr(:if, Expr(:generated), 1, 2)))

    # Test generated function edges to bindings
    # (see also https://github.com/JuliaLang/julia/pull/57230)
    JuliaLowering.include_string(test_mod, raw"""
    const delete_me = 4
    @generated f_generated_return_delete_me() = return quote; delete_me; end
    """)
    @test test_mod.f_generated_return_delete_me() == 4
    Base.delete_binding(test_mod, :delete_me)
    @test_throws UndefVarError test_mod.f_generated_return_delete_me()
end

@testset "pre-desugared meta-generated" begin
    @test jl_eval(test_mod, raw"""
    @eval function meta_generated_form()
        $(Expr(:meta, :generated, Base.identity))
        $(Expr(:meta, :generated_only))
    end
    """, edition=JL_OLD_EDITION) isa Function
end

@testset "Broadcast" begin
    @test JuliaLowering.include_string(test_mod, """
    let x = [1,2], y = [3,4], z = [5,6]
        x .* y .+ z
    end
    """) == [8, 14]

    @test JuliaLowering.include_string(test_mod, """
    let nums = [1, 2, 3]
        string.(nums, base=2; pad=2)
    end
    """) == ["01", "10", "11"]

    @test JuliaLowering.include_string(test_mod, """
    let lhs = [0,0], x = [1,2], y = [3,4], z = [5,6]
        lhs .= x .* y .+ z
        lhs
    end
    """) == [8, 14]

    @test JuliaLowering.include_string(test_mod, """
    [1,2] .+ ([3,4] .< [5,6] .< [7,1])
    """) == [2, 2]

    @test JuliaLowering.include_string(test_mod, """
    let
        x = [0,0,0,0]
        x[begin+1:end-1] .= [1,2] .+ [3,4]
        x
    end
    """) == [0,4,6,0]
end

@testset "method table overlays" begin
    OverlayModule = @newmod()

    @eval OverlayModule Base.Experimental.@MethodTable mt
    @test JL.include_string(OverlayModule, """
        Base.Experimental.@overlay mt function sin(x::Float64); 1; end
    """) isa Method
    @test JL.include_string(OverlayModule, """
        Base.Experimental.@overlay mt cos(x::Float64) = 2
    """) isa Method
    @test JL.include_string(OverlayModule, """
        Base.Experimental.@overlay mt tan(x::T) where {T} = 3
    """) isa Method

    # with keyword arguments, `@overlay` returns the method that takes none of them, but
    # all optional positional arguments (#58700)
    @testset "$run" for run in [fl_eval, jl_eval]
        for (def, argtypes) in [
                :(exp(x::Int8; k) = 1) => Tuple{Int8},
                :(exp(x::Int16, y=1, z=y; k=1, kws...) = 1) => Tuple{Int16, Any, Any},
                :(exp(x::T, y::S...; k::U=1) where {T<:Int32, S, U} = 1) =>
                    Tuple{T, Vararg{S}} where {T<:Int32, S},
                :(@generated exp(x::Int64; k=1) = 1) => Tuple{Int64}]
            m = run(OverlayModule, :(Base.Experimental.@overlay mt $def))
            @test m isa Method
            @test m.sig == Base.signature_type(exp, argtypes)
            @test m in Base.MethodList(OverlayModule.mt)
        end
    end
    let m = JL.include_string(OverlayModule, """
        let v = 1
            Base.Experimental.@overlay mt exp(x::UInt8; k=v) = v
        end
        """)
        @test m isa Method && m.sig == Tuple{typeof(exp), UInt8}
    end

    let ms = Base._methods_by_ftype(
        Tuple{typeof(sin), Float64}, nothing, 1, Base.get_world_counter())
        @test only(ms).method.module === Base.Math
    end
    let ms = Base._methods_by_ftype(
        Tuple{typeof(sin), Float64}, OverlayModule.mt, 1, Base.get_world_counter())
        @test only(ms).method.module === OverlayModule
    end
    let ms = Base._methods_by_ftype(
        Tuple{typeof(sin), Int}, OverlayModule.mt, 1, Base.get_world_counter())
        @test isempty(ms)
    end

    # anything may go in first arg
    @test JL.include_string(OverlayModule, """
        Base.Experimental.@overlay @__MODULE__().mt identity(x::Int) = x
    """) isa Method
    let ms = Base._methods_by_ftype(
        Tuple{typeof(identity), Int}, nothing, 1, Base.get_world_counter())
        @test only(ms).method.module === Base
    end

    # keyword methods in a loop over types and in a loop over method tables
    @eval OverlayModule Base.Experimental.@MethodTable mt2
    JL.include_string(OverlayModule, """
    for T in (Int, String)
        Base.Experimental.@overlay mt abs(x::T; k=1) = (T, k)
    end
    for t in (mt, mt2)
        Base.Experimental.@overlay t abs2(x::Int; k=1) = (x, k)
    end
    """)
    find_method(sig, mt) =
        only(Base._methods_by_ftype(sig, mt, 1, Base.get_world_counter())).method
    @test invoke(abs, find_method(Tuple{typeof(abs), Int}, OverlayModule.mt), 2) == (Int, 1)
    @test invoke(abs, find_method(Tuple{typeof(abs), String}, OverlayModule.mt), "") == (String, 1)
    let ms = [find_method(Tuple{typeof(abs2), Int}, t) for t in (OverlayModule.mt, OverlayModule.mt2)],
        body = only(filter(startswith("#t#kw_body#") ∘ string, names(OverlayModule; all=true))),
        body_sig = Tuple{getglobal(OverlayModule, body), Any, typeof(abs2), Int}
        @test [invoke(abs2, m, 2) for m in ms] == [(2, 1), (2, 1)]
        # Both use the same body method, so it must not be defined again for `mt2`
        # (that would be an error during precompilation)
        @test find_method(body_sig, nothing).primary_world < ms[1].primary_world
    end
end

# Static parameters are visible in the whole signature, so a method for one of
# these names would be added to `TypeVar`, or to the type of one of its fields
@testset "function name that is also a static parameter (#32531)" for edition in (
        JL_OLD_EDITION, JL_NEW_EDITION)
    mod = @newmod()
    Core.eval(mod, :(Base.Experimental.@MethodTable mt))
    n_typevar_methods = length(methods(TypeVar(:T)))
    for ex in Any[
            :(f(::Type{Vector{f}}) where {f} = f),
            :(f() where f = 2),
            :(function f(x::T, y=1)::T where {T, f>:T}; x; end),
            :(f(x; k::f=1) where f = x),
            :(@generated f(x::f) where f = :x),
            :(Base.Experimental.@overlay mt f(x::f) where f = x),
            :(let; global f(x::f) where f = x; end),
            :(T.name(x) where T = x),
            :(T.name.sub(x::T; k=1) where T = x)]
        @test_throws "function name conflicts with static parameter" jl_eval(mod, ex; edition)
    end
    @test length(methods(TypeVar(:T))) == n_typevar_methods

    # Not an error for a local function
    @test jl_lower(mod, :(let; f(x::f) where f = x; end); edition) isa SyntaxTree

    # The names look the same, but the static parameter doesn't hide the function
    jl_eval(mod, Expr(:(=), Expr(:where, Expr(
        :call, GlobalRef(mod, :g), :(x::g)), :g), :((x, g))); edition)
    @test @invokelatest(mod.g(1)) === (1, Int)
    fl_eval(mod, :(macro def(f); :($(esc(f))(x::h) where h = (x, h)); end))
    jl_eval(mod, :(@def h); edition)
    @test @invokelatest(mod.h(1)) === (1, Int)
end

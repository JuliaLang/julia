test_mod = Module(:TestMod)

Base.eval(test_mod, :(struct XX{S,T,U,W} end))

@testset "where" begin
    @test JuliaLowering.include_string(test_mod, """
    Vector{T} where T<:Number
    """) == Vector{T} where T<:Number
    @test JuliaLowering.include_string(test_mod, """
    Vector{T} where T>:Int
    """) == Vector{T} where T>:Int
    @test JuliaLowering.include_string(test_mod, """
    Vector{T} where Int<:T<:Number
    """) == Vector{T} where Int<:T<:Number
    @test JuliaLowering.include_string(test_mod, """
    Vector{T} where Number>:T>:Int
    """) == Vector{T} where Int<:T<:Number

    # with nontrivial type bounds
    @test JuliaLowering.include_string(test_mod, """
    Vector{T} where {T<:(U where U<:(V where V<:Number))}
    """) == Vector{T} where T<:Number
    @test JuliaLowering.include_string(test_mod, """
    Vector{T} where T<:(()->Number)()
    """) == Vector{T} where T<:Number
    @test JuliaLowering.include_string(test_mod, """
    Vector{T} where (()->Int)()<:T<:(()->Number)()
    """) == Vector{T} where Int<:T<:Number

    # multi-layer
    @test JuliaLowering.include_string(test_mod, """
    Vector{T} where {A<:Any, B<:A, C>:B, C<:T<:C}
    """) == Vector{T} where {A, B<:A, C>:B, C<:T<:C}
    @test JuliaLowering.include_string(test_mod, """
    Pair{T, A} where {A<:E<:D, A<:T<:E} where {A<:C<:B, A<:D<:C} where {A, B<:A}
    """) == Pair{T, A} where {A, B<:A, A<:C<:B, A<:D<:C, A<:E<:D, A<:T<:E}
    @test JuliaLowering.include_string(test_mod, """
    Vector{T} where (()->U)()<:T<:(()->U)() where (()->Int)()<:U<:(()->Number)()
    """) == Vector{T} where {Int<:U<:Number, U<:T<:U}

    @testset "implicit whereparams" begin
        @test JuliaLowering.include_string(test_mod, """
        Vector{<:Number}
        """) == Vector{<:Number}
        @test JuliaLowering.include_string(test_mod, """
        Vector{>:Number}
        """) == Vector{>:Number}
        @test JuliaLowering.include_string(test_mod, """
        Vector{<:(()->Number)()}
        """) == Vector{<:Number}
    end
end

@test JuliaLowering.include_string(test_mod, """
XX{Int, <:Integer, Float64, >:AbstractChar}
""") == (test_mod.XX{Int, T, Float64, S} where {T <: Integer, S >: AbstractChar})

@test JuliaLowering.include_string(test_mod, """
abstract type A end
""") === nothing
@test supertype(test_mod.A) === Any
@test isabstracttype(test_mod.A)

@test JuliaLowering.include_string(test_mod, """
abstract type B <: A end
""") === nothing
@test supertype(test_mod.B) === test_mod.A

@test JuliaLowering.include_string(test_mod, """
abstract type C{X} end
""") === nothing

@test JuliaLowering.include_string(test_mod, """
abstract type D{X<:A} end
""") === nothing
@test test_mod.D{test_mod.B} isa Type
@test_throws Exception test_mod.D{Int}

@test JuliaLowering.include_string(test_mod, """
abstract type E <: C{E} end
""") === nothing
@test test_mod.E isa Type

@test JuliaLowering.include_string(test_mod, """
primitive type P <: A 16 end
""") === nothing
@test isconcretetype(test_mod.P)
@test supertype(test_mod.P) === test_mod.A
@test reinterpret(test_mod.P, 0x0001) isa test_mod.P
@test reinterpret(UInt16, reinterpret(test_mod.P, 0x1337)) === 0x1337

@test JuliaLowering.include_string(test_mod, """
struct S1{X,Y} <: A
    x::X
    y::Y
    z
end
""") === nothing
@test !isconcretetype(test_mod.S1)
@test fieldnames(test_mod.S1) == (:x, :y, :z)
@test fieldtypes(test_mod.S1) == (Any, Any, Any)
@test isconcretetype(test_mod.S1{Int,String})
@test fieldtypes(test_mod.S1{Int,String}) == (Int, String, Any)
@test supertype(test_mod.S1) == test_mod.A

@testset "atomic/const fields" begin
    # The parser rejects wrapped const struct fields ("expected assignment after
    # const") which probably shouldn't be the parser's job.
    fl_eval(test_mod, :(macro var"const"(x); esc(Expr(:const, x)); end))

    @gensym S
    @test jl_eval(
        test_mod,
        :(begin
              mutable struct $S
                  @atomic x::Bool
                  @const y::Bool
              end
              $S(true,false).x
          end); edition=JL_NEW_EDITION) == true
    @test fieldnames(getproperty(test_mod, S)) == (:x, :y)
    @test_throws "cannot be changed" jl_eval(
        test_mod, :($S(true,false).y = true); edition=JL_NEW_EDITION)

    @gensym S
    @test jl_eval(
        test_mod,
        :(begin
              mutable struct $S
                  begin
                      begin
                          @atomic x::Bool
                      end
                  end
                  begin
                      begin
                          @const y::Bool
                      end
                  end
              end
              $S(true,false).x
          end); edition=JL_NEW_EDITION) == true
    @test fieldnames(getproperty(test_mod, S)) == (:x, :y)
    @test_throws "cannot be changed" jl_eval(
        test_mod, :($S(true,false).y = true); edition=JL_NEW_EDITION)

    @gensym S
    @test jl_eval(
        test_mod,
        :(begin
              mutable struct $S
                  @static if true
                      # Blocks are expected to be splatted into the struct body
                      begin
                          @atomic x::Bool
                          @const y::Bool
                      end
                  else
                      x::Bool
                      y::Bool
                  end
              end
              $S(true,false).x
          end); edition=JL_NEW_EDITION) == true
    @test fieldnames(getproperty(test_mod, S)) == (:x, :y)
    @test_throws "cannot be changed" jl_eval(test_mod, :($S(true,false).y = true); edition=JL_NEW_EDITION)
end

@testset "placeholder fields" begin
    @test JuliaLowering.include_string(test_mod, """
    mutable struct PlaceholderFields
        _::Int
        __
        const ___
        x
    end
    fieldnames(PlaceholderFields)
    """) === (:_, :__, :___, :x)
    @test fieldtypes(test_mod.PlaceholderFields) == (Int, Any, Any, Any)
    let p = test_mod.PlaceholderFields(1.0, 2, 3, 4)
        @test getfield(p, 1) === 1
        @test getfield(p, 2) === 2
        @test getfield(p, 3) === 3
        @test getfield(p, 4) === 4
        @test_throws "const field" setfield!(p, 3, 0)
    end

    # placeholder field types still apply in `new`
    @test JuliaLowering.include_string(test_mod, """
    struct PlaceholderNew
        _::Int
        PlaceholderNew(x) = new(x)
    end
    getfield(PlaceholderNew(3.0), 1)
    """) === 3
end

# Inner constructors: one field non-Any
@test JuliaLowering.include_string(test_mod, """
struct S2
    x::Int
    y
end
""") === nothing
@test length(methods(test_mod.S2)) == 2
let s = test_mod.S2(42, "hi")
    # exact types
    @test s.x === 42
    @test s.y == "hi"
end
let s = test_mod.S2(42.0, "hi")
    # converted types
    @test s.x === 42
    @test s.y == "hi"
end

# Constructors: All fields Any
@test JuliaLowering.include_string(test_mod, """
struct S3
    x
    y
end
""") === nothing
@test length(methods(test_mod.S3)) == 1
let s = test_mod.S3(42, "hi")
    @test s.x === 42
    @test s.y == "hi"
end

# Inner constructors: All fields Any; dynamically tested against whatever
# S4_Field resolves to
@test JuliaLowering.include_string(test_mod, """
S4_Field = Any # actually Any!

struct S4
    x::S4_Field
    y
end
""") === nothing
@test length(methods(test_mod.S4)) == 1
let s = test_mod.S4(42, "hi")
    @test s.x === 42
    @test s.y == "hi"
end

# Inner & outer constructors; parameterized types
@test JuliaLowering.include_string(test_mod, """
struct S5{U}
    x::U
    y
end
""") === nothing
@test length(methods(test_mod.S5)) == 1
let s = test_mod.S5(42, "hi")
    @test s isa test_mod.S5{Int}
    @test s.x === 42
    @test s.y == "hi"
end
@test length(methods(test_mod.S5{Int})) == 1
let s = test_mod.S5{Int}(42.0, "hi")
    @test s isa test_mod.S5{Int}
    @test s.x === 42
    @test s.y == "hi"
end
let s = test_mod.S5{Any}(42.0, "hi")
    @test s isa test_mod.S5{Any}
    @test s.x === 42.0
    @test s.y == "hi"
end
@test JuliaLowering.include_string(test_mod, """
function S5{Int}(x::Int)
    S5(x, x)
end
""") === nothing
let s = test_mod.S5{Int}(1)
    @test s.x === 1
    @test s.y === 1
    @test s isa test_mod.S5{Int}
end
@test_throws MethodError test_mod.S5{Int}(1.1)
@test JuliaLowering.include_string(test_mod, """
function S5{T}(x, y, z) where {T<:AbstractFloat}
    S5(x, x)
end
""") === nothing
let s = test_mod.S5{Float64}(Float64(1.1), 0, 0)
    @test s.x === 1.1
    @test s.y === 1.1
    @test s isa test_mod.S5{Float64}
end
@test JuliaLowering.include_string(test_mod, """
S5{<:AbstractFloat}(x) = S5(x, x)
""") === nothing
let s = test_mod.S5{<:AbstractFloat}(Float64(1.1))
    @test s.x === 1.1
    @test s.y === 1.1
    @test s isa test_mod.S5{Float64}
end
@test JuliaLowering.include_string(test_mod, """
S5{T}(x::T) where {T<:Real} = S5(x, x)
""") === nothing
let s = test_mod.S5{Real}(pi)
    @test s.x === pi
    @test s.y === pi
    @test s isa test_mod.S5{<:Real}
end
outer_mod = Module()
@test JuliaLowering.include_string(test_mod, """
Base.Vector{T}(x::T) where {S5<:T<:S5} = T[x]
""") === nothing
let v = Base.Vector{test_mod.S5}(test_mod.S5(1,1))
    @test v isa Vector{test_mod.S5}
    @test v[1] === test_mod.S5(1,1)
end

@testset "inner ctor should always include (latestworld)" begin
    @test fl_eval(
        test_mod,
        :(begin
              struct fl_DefaultInnerCtorWorld; x::Int; end
              fl_DefaultInnerCtorWorld(1)
          end)).x == 1
    @test jl_eval(
        test_mod,
        :(begin
              struct jl_DefaultInnerCtorWorld; x::Int; end
              jl_DefaultInnerCtorWorld(1)
          end); edition=JL_NEW_EDITION).x == 1
    @test fl_eval(
        test_mod,
        :(begin
              struct fl_InnerCtorWorld; x::Int; fl_InnerCtorWorld() = new(1); end
              fl_InnerCtorWorld()
          end)).x == 1
    @test jl_eval(
        test_mod,
        :(begin
              struct jl_InnerCtorWorld; x::Int; jl_InnerCtorWorld() = new(1); end
              jl_InnerCtorWorld()
          end); edition=JL_NEW_EDITION).x == 1
end

# Likely not set in stone (the behaviour is odd here), but test to detect changes
@testset "when default inner ctors are generated" begin
    local function test_has_inner_ctor(t)
        @test t(0) isa t
        @test t(0).field == 0
        @test_throws MethodError t(nothing)
    end

    local function test_no_inner_ctor(t)
        @test_throws MethodError t(0)
    end

    @test JL.include_string(test_mod, raw"""
        struct DefaultInnerCtors1
        field::Int
        end
    """) === nothing
    test_has_inner_ctor(test_mod.DefaultInnerCtors1)
    @test fieldnames(test_mod.DefaultInnerCtors1) == (:field,)

    @test JL.include_string(test_mod, raw"""
        struct DefaultInnerCtors2
        "docs"
        field::Int
        end
    """) === nothing
    test_has_inner_ctor(test_mod.DefaultInnerCtors2)
    @test fieldnames(test_mod.DefaultInnerCtors2) == (:field,)

    @test JL.include_string(test_mod, raw"""
        struct DefaultInnerCtors3
        "docs with interpolation $(999)"
        field::Int
        end
    """) === nothing
    test_has_inner_ctor(test_mod.DefaultInnerCtors3)
    @test fieldnames(test_mod.DefaultInnerCtors3) == (:field,)

    @test JL.include_string(test_mod, raw"""
        struct DefaultInnerCtors4
        "docs with interpolation $(999)"
        "docs with interpolation $(999)"
        field::Int
        "docs with interpolation $(999)"
        "docs with interpolation $(999)"
        end
    """) === nothing
    test_has_inner_ctor(test_mod.DefaultInnerCtors4)
    @test fieldnames(test_mod.DefaultInnerCtors4) == (:field,)

    @test JL.include_string(test_mod, raw"""
        struct DefaultInnerCtors5
        field::Int
        0
        end
    """) === nothing
    test_has_inner_ctor(test_mod.DefaultInnerCtors5)
    @test fieldnames(test_mod.DefaultInnerCtors5) == (:field,)

    @test JL.include_string(test_mod, raw"""
        struct DefaultInnerCtors6
        field::Int
        :inert_sym
        end
    """) === nothing
    test_has_inner_ctor(test_mod.DefaultInnerCtors6)
    @test fieldnames(test_mod.DefaultInnerCtors6) == (:field,)

    @test JL.include_string(test_mod, raw"""
        struct DefaultInnerCtors7
        field::Int
        begin; end
        begin; begin; end; end
        end
    """) === nothing
    test_has_inner_ctor(test_mod.DefaultInnerCtors7)
    @test fieldnames(test_mod.DefaultInnerCtors7) == (:field,)

    @test JL.include_string(test_mod, raw"""
        struct NoDefaultInnerCtors1
        field::Int
        identity(1)
        end
    """) === nothing
    test_no_inner_ctor(test_mod.NoDefaultInnerCtors1)
    @test fieldnames(test_mod.NoDefaultInnerCtors1) == (:field,)

    @test JL.include_string(test_mod, raw"""
        struct NoDefaultInnerCtors2
        field::Int
        ()->()
        end
    """) === nothing
    test_no_inner_ctor(test_mod.NoDefaultInnerCtors2)
    @test fieldnames(test_mod.NoDefaultInnerCtors2) == (:field,)

    @test JL.include_string(test_mod, raw"""
        struct NoDefaultInnerCtors3
        field::Int
        NoDefaultInnerCtors3(not,default,too,many,args) = new(1)
        end
    """) === nothing
    test_no_inner_ctor(test_mod.NoDefaultInnerCtors3)
    @test fieldnames(test_mod.NoDefaultInnerCtors3) == (:field,)
    @test length(methods(test_mod.NoDefaultInnerCtors3)) == 1

    @test JL.include_string(test_mod, raw"""
        struct NoDefaultInnerCtors4
        field::Int
        :(inert + code)
        end
    """) === nothing
    test_no_inner_ctor(test_mod.NoDefaultInnerCtors4)
    @test fieldnames(test_mod.NoDefaultInnerCtors4) == (:field,)
end

# User defined inner constructors and helper functions for structs without type params
@test jl_eval(test_mod, """
"struct docs"
struct S6
    x
    S6_f() = new(42)

    "some docs"
    S6() = S6_f()
    S6(x) = new(x)
end
"""; edition=JL_OLD_EDITION) === nothing
let s = test_mod.S6()
    @test s isa test_mod.S6
    @test s.x === 42
end
let s = test_mod.S6(2)
    @test s isa test_mod.S6
    @test s.x === 2
end
@test docstrings_equal(@doc(test_mod.S6), Markdown.doc"struct docs")

# User defined inner constructors and helper functions for structs with type params
@test JuliaLowering.include_string(test_mod, """
struct S7{S,T}
    x::S
    y

    # Cases where full struct type may be deduced and used in body
    S7{Int,String}() = new(10.0, "y1")
    S7{S,T}() where {S,T} = new(10.0, "y2")
    S7{Int,T}() where {T} = new(10.0, "y3")
    (::Type{S7{Int,UInt8}})() = new{Int,UInt8}(10.0, "y4")

    # Cases where new{...} is called
    S7() = new{Int,Int}(10.0, "y5")
    S7{UInt8}() = S7_f()
    S7_f() = new{UInt8,UInt8}(10.0, "y6")
end
""") === nothing
let s = test_mod.S7{Int,String}()
    @test s isa test_mod.S7{Int,String}
    @test s.x === 10
    @test s.y === "y1"
end
let s = test_mod.S7{UInt16,UInt16}()
    @test s isa test_mod.S7{UInt16,UInt16}
    @test s.x === UInt16(10)
    @test s.y === "y2"
end
let s = test_mod.S7{Int,UInt16}()
    @test s isa test_mod.S7{Int,UInt16}
    @test s.x === 10
    @test s.y === "y3"
end
let s = test_mod.S7{Int,UInt8}()
    @test s isa test_mod.S7{Int,UInt8}
    @test s.x === 10
    @test s.y === "y4"
end
let s = test_mod.S7()
    @test s isa test_mod.S7{Int,Int}
    @test s.x === 10
    @test s.y === "y5"
end
let s = test_mod.S7{UInt8}()
    @test s isa test_mod.S7{UInt8,UInt8}
    @test s.x === UInt8(10)
    @test s.y === "y6"
end

# new() with splats and typed fields
@test JuliaLowering.include_string(test_mod, """
struct S8
    x::Int
    y::Float64

    S8(xs, ys) = new(xs..., ys...)
end
""") === nothing
let s = test_mod.S8((10.0,), (20,))
    @test s isa test_mod.S8
    @test s.x === 10
    @test s.y === 20.0
end
# Wrong number of args checked by lowering
@test_throws ArgumentError test_mod.S8((1,), ())
@test_throws ArgumentError test_mod.S8((1,2,3), ())

ex_ssa_double = quote
    init!(l, args...; kwargs...) = l
    mutable struct Logger
        path
        Logger(args...; kwargs...) = init!(new(), args...; kwargs...)
    end
    nameof(typeof(Logger(1; a = 2)))
end
let m = @newmod()
@test jl_eval(m, ex_ssa_double; edition=JL_NEW_EDITION) ==
    fl_eval(m, ex_ssa_double)
end

# empty-curly `new{}()`
@test JuliaLowering.include_string(test_mod, """
struct S_empty_new
    x::Int
    S_empty_new() = new{}(5)
end
""") === nothing
let s = test_mod.S_empty_new()
    @test s isa test_mod.S_empty_new
    @test s.x === 5
end

# flisp doesn't error with kwargs after `;` in `new`
@test jl_eval(test_mod, """
struct S_new_kwargs1
    x
    y
    S_new_kwargs1(args...; kwargs...) = new(args...; kwargs...)
end
S_new_kwargs1(1,2).x
"""; edition=JL_OLD_EDITION) == 1
# ...as long as there are none
@test_throws MethodError test_mod.S_new_kwargs1(1, 2; z=3)
@test jl_eval(test_mod, """
mutable struct S_new_kwargs2
    x::Int
    y
    S_new_kwargs2(x;) = new(x;)
    S_new_kwargs2(x, y; kwargs...) = new(x, y; kwargs...)
    S_new_kwargs2(::Nothing; kwargs...) = new(0; kwargs...)
end
S_new_kwargs2(1.0, 2).x
"""; edition=JL_OLD_EDITION) === 1
@test_throws MethodError test_mod.S_new_kwargs2(1, 2; z=3)
@test_throws MethodError test_mod.S_new_kwargs2(nothing; z=3)
@test !isdefined(test_mod.S_new_kwargs2(1), :y)
@test !isdefined(test_mod.S_new_kwargs2(nothing), :y)
@testset "$call" for call in ("new(; x=1)", "new(; x)", "new(x; y)", "new{}(x; y=1)",
                              "new(x, y; kwargs..., z=1)", "new(args...; z=1)")
    @test_throws "`new` does not accept keyword arguments" jl_eval(test_mod, """
    mutable struct S_new_kwargs3
        x
        y
        S_new_kwargs3(x, y, args...; kwargs...) = $call
    end
    """; edition=JL_OLD_EDITION)
end

# new() with splats and untyped fields
@test JuliaLowering.include_string(test_mod, """
struct S9
    x
    y

    S9(xs) = new(xs...)
end
""") === nothing
let s = test_mod.S9((10.0,20))
    @test s isa test_mod.S9
    @test s.x === 10.0
    @test s.y === 20
end
# Wrong number of args checked by the runtime
@test_throws ArgumentError test_mod.S9((1,))
@test_throws ArgumentError test_mod.S9((1,2,3))

# Nested `new` calls (issue #14477)
@test JuliaLowering.include_string(test_mod, """
struct S14477
    fld::S14477
    S14477() = new(new())
end
inner_fld_isdefined() = isdefined(S14477().fld, :fld)
(isdefined(S14477(), :fld), inner_fld_isdefined())
""") == (true, false)

# Quoted code that looks like a call to `new` is left alone
@testset "quoted `new`" for edition in (JL_OLD_EDITION, JL_NEW_EDITION)
    m = @newmod()
    jl_eval(m, """
    mutable struct S_quoted_new{T}
        x::T
        y
        S_quoted_new{T}(x) where {T} = new(x, :(new(1)))
        global quoted_new() = [:(new()), :(new{Int,Int}(1)), :(new(1, 2, 3)), :(new(x=1))]
    end
    """; edition)
    @test m.S_quoted_new{Int}(0).y == :(new(1))
    @test m.quoted_new() == [:(new()), :(new{Int,Int}(1)), :(new(1, 2, 3)), :(new(x=1))]
    # `new()` in the quoted code does not leave fields uninitialized
    @test Base.unwrap_unionall(m.S_quoted_new).name.n_uninitialized == 0

    # The same for quoted constructor definitions, here as a `SyntaxTree`
    ex = jl_eval(@newmod(), """
    struct S
        x
        S(x) = new(x)
        global quoted_ctor = JuliaLowering.@syntaxinert(function S(x) new(x) end)
    end
    quoted_ctor
    """; edition)
    @test JuliaLowering.est_to_expr(ex[1]) == :(S(x))
end

# Test cases from
# https://github.com/JuliaLang/julia/issues/36104
# https://github.com/JuliaLang/julia/pull/36121
JuliaLowering.include_string(test_mod, """
# issue #36104
module M36104
struct T36104
    v::Vector{M36104.T36104}
end
struct T36104   # check that redefining it works, issue #21816
    v::Vector{T36104}
end
end
""")
@test fieldtypes(test_mod.M36104.T36104) == (Vector{test_mod.M36104.T36104},)
@test_throws ErrorException("expected") JuliaLowering.include_string(test_mod, """struct X36104; x::error("expected"); end""")
@test !isdefined(test_mod, :X36104)
JuliaLowering.include_string(test_mod, "struct X36104; x::Int; end")
@test fieldtypes(test_mod.X36104) == (Int,)
JuliaLowering.include_string(test_mod, "primitive type P36104 8 end")
JuliaLowering.include_string(test_mod, "const orig_P36104 = P36104")
JuliaLowering.include_string(test_mod, "primitive type P36104 16 end")
@test test_mod.P36104 !== test_mod.orig_P36104

# Duplicate field names should be rejected
@test_throws LoweringError JuliaLowering.include_string(test_mod, "struct DupField; x; x; end")
@test_throws LoweringError JuliaLowering.include_string(test_mod, "struct DupField2; x::Int; x::String; end")
@test_throws LoweringError JuliaLowering.include_string(test_mod, "mutable struct DupField3; x; y; x; end")

# Struct with outer constructor where one typevar is constrained by the other
# See https://github.com/JuliaLang/julia/issues/27269)
@test JuliaLowering.include_string(test_mod, """
struct X27269{T, S <: Vector{T}}
    v::Vector{S}
end
""") === nothing
@test test_mod.X27269([[1,2]]) isa test_mod.X27269{Int, Vector{Int}}

# Definition of type-alias with 2+ type-variables
# See https://github.com/JuliaLang/JuliaLowering.jl/issues/123
JuliaLowering.include_string(test_mod, """
struct Foo{T,V,N}; end
const Bar{T,V} = Foo{T,V,1}
""")
@test test_mod.Bar == (test_mod.Foo{T,V,1} where {T,V})

# Global function with new() inside struct
# See https://github.com/JuliaLang/JuliaLowering.jl/issues/131
JuliaLowering.include_string(test_mod, """
struct S131
    x
    global function make_s131()
        new(42)
    end
end
""")
@test test_mod.make_s131() isa test_mod.S131
@test test_mod.make_s131().x == 42

JuliaLowering.include_string(test_mod, """
struct S131b{T}
    x::T
    "documented global function"
    global function make_s131b()
        new{Int}(100)
    end
end
""")
@test test_mod.make_s131b() isa test_mod.S131b{Int}
@test test_mod.make_s131b().x == 100

# Inner constructor with local variable shadowing type parameter
# See https://github.com/aviatesk/JETLS.jl/issues/508
@test JuliaLowering.include_string(test_mod, """
struct ShadowTypeParam{T}
    x::T
    function ShadowTypeParam(x)
        T = typeof(x)  # This should be a new local variable, not capture the type param
        return new{T}(x)
    end
end
""") === nothing
let s = test_mod.ShadowTypeParam(42)
    @test s isa test_mod.ShadowTypeParam{Int}
    @test s.x === 42
end
let s = test_mod.ShadowTypeParam("hello")
    @test s isa test_mod.ShadowTypeParam{String}
    @test s.x === "hello"
end

# Inner kwarg constructor
@test JuliaLowering.include_string(test_mod, """
struct CheckConfig
    field::Int
    function CheckConfig(parg::String; kw::Int = 4)
        new(length(parg) + kw)
    end
    function CheckConfig(optarg1=1, optarg2=10; kw1, kw2 = 1000)
        new(optarg1+optarg2+kw1+kw2)
    end
    function CheckConfig(optarg1=1, optarg2=10; kw1, kw2 = 1000)
        new(optarg1+optarg2+kw1+kw2)
    end
end
""") === nothing

@test isdefined(test_mod, :CheckConfig)

let s = test_mod.CheckConfig("")
    @test s isa test_mod.CheckConfig
    @test s.field == 4
end
let s = test_mod.CheckConfig("";kw=5)
    @test s isa test_mod.CheckConfig
    @test s.field == 5
end
let s = test_mod.CheckConfig(;kw1=100)
    @test s isa test_mod.CheckConfig
    @test s.field == 1111
end
let s = test_mod.CheckConfig(;kw1=100, kw2=0)
    @test s isa test_mod.CheckConfig
    @test s.field == 111
end
let s = test_mod.CheckConfig(0;kw1=100, kw2=0)
    @test s isa test_mod.CheckConfig
    @test s.field == 110
end
let s = test_mod.CheckConfig(0,0;kw1=100)
    @test s isa test_mod.CheckConfig
    @test s.field == 1100
end

let s = test_mod.CheckConfig(;kw1=100)
    @test s isa test_mod.CheckConfig
    @test s.field == 1111
end
let s = test_mod.CheckConfig(;kw1=100, kw2=0)
    @test s isa test_mod.CheckConfig
    @test s.field == 111
end
let s = test_mod.CheckConfig(0;kw1=100, kw2=0)
    @test s isa test_mod.CheckConfig
    @test s.field == 110
end
let s = test_mod.CheckConfig(0,0;kw1=100)
    @test s isa test_mod.CheckConfig
    @test s.field == 1100
end

# typegroup: basic mutual recursion
@test jl_eval(test_mod, """
typegroup
    "foo"
    struct TG_Node
        edges::Vector{TG_Edge}
    end
    struct TG_Edge
        from::TG_Node
        to::TG_Node
    end
end
"""; edition=JL_OLD_EDITION) === nothing
@test fieldtype(test_mod.TG_Node, :edges) == Vector{test_mod.TG_Edge}
@test fieldtype(test_mod.TG_Edge, :from) == test_mod.TG_Node
@test fieldtype(test_mod.TG_Edge, :to) == test_mod.TG_Node
let n1 = test_mod.TG_Node(test_mod.TG_Edge[]),
    n2 = test_mod.TG_Node(test_mod.TG_Edge[]),
    e = test_mod.TG_Edge(n1, n2)
    push!(n1.edges, e)
    @test n1.edges[1].to === n2
end

# typegroup: parametric mutual recursion
@test jl_eval(test_mod, """
typegroup
    struct TG_PNode{T}
        data::T
        edges::Vector{TG_PEdge{T}}
    end
    struct TG_PEdge{T}
        from::TG_PNode{T}
        to::TG_PNode{T}
    end
end
"""; edition=JL_OLD_EDITION) === nothing
@test fieldtype(test_mod.TG_PNode{Int}, :edges) == Vector{test_mod.TG_PEdge{Int}}
@test fieldtype(test_mod.TG_PEdge{String}, :from) == test_mod.TG_PNode{String}

# typegroup: mutable structs
@test jl_eval(test_mod, """
typegroup
    mutable struct TG_MNode
        edges::Vector{TG_MEdge}
    end
    mutable struct TG_MEdge
        from::TG_MNode
        to::TG_MNode
    end
end
"""; edition=JL_OLD_EDITION) === nothing
@test ismutabletype(test_mod.TG_MNode)
@test ismutabletype(test_mod.TG_MEdge)

# typegroup: supertype referencing incomplete type
@test jl_eval(test_mod, """
typegroup
    struct TG_SuperA <: AbstractVector{TG_SuperB}
        data::Vector{TG_SuperB}
    end
    struct TG_SuperB
        a::TG_SuperA
    end
end
"""; edition=JL_OLD_EDITION) === nothing
@test test_mod.TG_SuperA <: AbstractVector{test_mod.TG_SuperB}

# bad test: flisp will scan the struct for assigned fields to throw errors, but
# runs a `flatten-blocks` pass before collecting the real fields, so
# assignment-like fields/ctors can sneak through.  As of #59882, the @doc form
# emits an assignment inside of a block that sneaks through this way.  JL found
# assignments in the actual field list, so `@doc` hit that case.
@test jl_eval(test_mod, Expr(:block,
    Expr(:struct, true, :struct_doc_test, Expr(:block,
        Expr(:(::), :status, :Int),
        Expr(:macrocall, GlobalRef(Core, Symbol("@doc")), LineNumberNode(0), "doc",
            Expr(:function,
                Expr(:call, :struct_doc_test, Expr(:(::), :status, :Integer),
                     Expr(:kw, :headers, Expr(:vect))),
                Expr(:block, Expr(:call, :new, :status)))))),
    Expr(:., Expr(:call, :struct_doc_test, 5), QuoteNode(:status))); edition=JL_NEW_EDITION) == 5

# bad test: flisp does not continue scanning past anything it doesn't recognize
# as a field
@test jl_eval(
    test_mod,
    :(begin
          struct struct_eq_assigns_test
              x::Int
              struct_eq_assigns_test(x) = new(x)
              default = 1
              struct_eq_assigns_test() = new(default)
          end
          (struct_eq_assigns_test(5).x, struct_eq_assigns_test().x)
      end); edition=JL_NEW_EDITION) == (5, 1)

@testset "(AI) inner ctor with return-type annotation and `where`" begin
    # Regression: an inner constructor with BOTH an explicit return-type
    # annotation and a `where` clause used to fail lowering ("No match found"),
    # because `rewrite_ctor_sig` re-wrapped the `where` a second time — nesting
    # it inside the `::` — when it recursed through the return-type branch.
    m = Module()
    JuliaLowering.include_string(m, """
        struct Wrap{T}
            x::T
            function Wrap{T}(x)::Wrap{T} where {T}
                return new{T}(x)
            end
        end
    """)
    w = JuliaLowering.include_string(m, "Wrap{Int}(5)")
    @test w isa m.Wrap{Int}
    @test w.x === 5

    # The return-type annotation performs `convert` (matching flisp): a
    # mismatched annotation only fails at construction time, as a MethodError
    # from the missing `convert`, not as a lowering/type-assert error.
    JuliaLowering.include_string(m, """
        struct W2{T}
            x::T
            function W2{T}(x)::W2{Int} where {T}
                return new{T}(x)
            end
        end
    """)
    @test JuliaLowering.include_string(m, "W2{Int}(3)") isa m.W2{Int}
    @test_throws MethodError JuliaLowering.include_string(m, "W2{String}(\"hi\")")

    # The `where`-bound typevar scopes over the return-type annotation (`::T`).
    JuliaLowering.include_string(m, """
        struct W4{T}
            x::T
            function W4{T}(x)::T where {T}
                return new{T}(x).x
            end
        end
    """)
    @test JuliaLowering.include_string(m, "W4{Int}(9)") === 9

    # Constructor name without curlies, plus return annotation and `where`.
    JuliaLowering.include_string(m, """
        struct B2{T}
            x::T
            function B2(x::T)::B2{T} where {T}
                return new{T}(x)
            end
        end
    """)
    @test JuliaLowering.include_string(m, "B2(7)") isa m.B2{Int}

    # Multiple `where`-bound typevars with subtype bounds (the shape found in
    # FlexiChains that first surfaced this bug).
    JuliaLowering.include_string(m, """
        struct FS{TKey, TIIdx<:Union{Int,Nothing}, TCIdx<:Union{Int,Nothing}, TSIdx<:Real}
            _iter::TIIdx
            _chain::TCIdx
            _stat::TSIdx
            function FS{TKey}(iter::TIIdx, chain::TCIdx, stat::TSIdx)::FS{TKey,TIIdx,TCIdx,TSIdx} where {
                TKey, TIIdx<:Union{Int,Nothing}, TCIdx<:Union{Int,Nothing}, TSIdx<:Real}
                return new{TKey,TIIdx,TCIdx,TSIdx}(iter, chain, stat)
            end
        end
    """)
    @test JuliaLowering.include_string(m, "FS{Symbol}(1, nothing, 2.0)") isa
        m.FS{Symbol, Int, Nothing, Float64}

    # Success path of the return-type `convert` (complements the W2 failure case
    # above): an `::Any` annotation converts by identity, so the constructor
    # still returns the freshly-built struct.  Combined with `where`.
    JuliaLowering.include_string(m, """
        struct WA{T}
            x::T
            function WA{T}(x)::Any where {T}
                return new{T}(x)
            end
        end
    """)
    @test JuliaLowering.include_string(m, "WA{Int}(5)") isa m.WA{Int}
end

@testset "inner ctor with a `where`-typed `Type` self argument" begin
    local test_mod = Module()
    jl_eval(test_mod, """
        struct CTW{T}
            x::T
            (t::(Type{CTW{T}} where T))(x) = new{T}(x)
        end
    """)
    w = jl_eval(test_mod, "CTW{Int}(1)")
    @test w isa test_mod.CTW{Int}
    @test w.x === 1
    @test jl_eval(test_mod, "CTW{Float64}(1)").x === 1.0
end

@testset "(AI) struct fields named with underscores" begin
    # Bug in _defaultctors giving lowering a :lambda
    m = Module()
    JuliaLowering.include_string(m, """
        struct TextItem
            _::String
        end
        struct TwoScores
            _::Int
            __::Int
        end
    """)
    @test JuliaLowering.include_string(m, """TextItem("hi")._""") == "hi"
    t = JuliaLowering.include_string(m, "TwoScores(1, 2)")
    @test (t._, t.__) == (1, 2)
end

# A global should be declared in scope.  the local name should not be
# user-visible (the user may use it in a function arg type)
@testset "struct def in local scope" for edition in (JL_OLD_EDITION, JL_NEW_EDITION)
    @test jl_eval(@newmod(), """
    let
        struct S; x::Int; end
        Core.isdefinedglobal(@__MODULE__, :S)
    end
    """; edition) == true

    @test jl_eval(@newmod(), """
    let
        struct S; x::Int; end
        S(y::UInt) = S(-1)
        S(UInt(1)).x
    end
    """; edition) == -1

    @test jl_eval(@newmod(), """
    let
        struct S; x::Int; end
        S(y::UInt) = S(-1)
        f(arg::S) = arg.x # S should be the global
        f(S(UInt(1)))
    end
    """; edition) == -1

    @test jl_eval(@newmod(), """
    let
        struct S{T}; x::T; end
        S(;y=0) = S{typeof(y)}(y)
        f(::Type{<:S}) = 1
        (f(S{Int}), fieldcount(S{Int}), nameof(typeof(S(;y=2))))
    end
    """; edition) == (1, 1, :S)

    # local captures
    @test jl_eval(@newmod(), """
    let loc = 1
        struct S; x::Int; end
        S(y::Float64) = S(loc += 1)
        S(1).x, S(1.0).x, S(2).x, S(2.0).x, S(3).x, S(3.0).x
    end
    """; edition) == (1, 2, 2, 3, 3, 4)
    @test jl_eval(@newmod(), """
    let loc = 1
        struct S
            x::Int
            S(y::Float64) = new(loc += 1)
        end
        S(1.0).x, S(2.0).x, S(3.0).x
    end
    """; edition) == (2, 3, 4)
end
@testset "nonstruct type def in local scope" for edition in (JL_OLD_EDITION, JL_NEW_EDITION)
    @test jl_eval(test_mod, """
    let
        abstract type AbstractTypeInLocalScope end
        Core.isdefinedglobal(@__MODULE__, :AbstractTypeInLocalScope)
    end
    """; edition) == true

    @test jl_eval(test_mod, """
    let
        primitive type PrimitiveTypeInLocalScope 8 end
        Core.isdefinedglobal(@__MODULE__, :PrimitiveTypeInLocalScope)
    end
    """; edition) == true
end

@testset "(AI) typegroup def in local scope" for edition in (JL_OLD_EDITION, JL_NEW_EDITION)
    @test jl_eval(@newmod(), """
    let
        typegroup
            struct N; x::Int; end
            struct E; f::N; end
        end
        Core.isdefinedglobal(@__MODULE__, :N)
    end
    """; edition) == true

    # A later method whose body refers to the type name.
    @test jl_eval(@newmod(), """
    let
        typegroup
            struct N; x::Int; end
            struct E; f::N; end
        end
        N(y::UInt) = N(-1)
        N(UInt(1)).x
    end
    """; edition) == -1

    # A later method whose signature refers to the type name.
    @test jl_eval(@newmod(), """
    let
        typegroup
            struct N; x::Int; end
            struct E; f::N; end
        end
        N(y::UInt) = N(-1)
        f(arg::N) = arg.x
        f(N(UInt(1)))
    end
    """; edition) == -1
end

@testset "the supertype only sees a placeholder for the type" for eval_ in (jl_eval, fl_eval)
    m = @newmod()
    eval_(m, "const seen = []; see(T) = (push!(seen, T); Any)")
    eval_(m, "abstract type A <: see(A) end")
    eval_(m, "primitive type P <: see(P) 8 end")
    eval_(m, "struct S <: see(S) end")
    @test length(m.seen) == 3
    @test all(T -> T isa TypeVar, m.seen)

    # also if a closure captures it
    eval_(m, "abstract type AC <: (() -> Ref{AC})() end")
    @test supertype(m.AC) === Ref{m.AC}
    eval_(m, "primitive type PC <: (() -> Ref{PC})() 8 end")
    @test supertype(m.PC) === Ref{m.PC}
    eval_(m, "struct SC <: (() -> Ref{SC})() end")
    @test supertype(m.SC) === Ref{m.SC}

    # or in a definition that a macro returns without `esc`
    Core.eval(m, :(macro self(); :(abstract type AM <: Ref{AM} end); end))
    eval_(m, :(@self))
    @test supertype(m.AM) === Ref{m.AM}

    # nor can the size of a primitive type depend on the type
    @test_throws UndefVarError(:PS, :local) eval_(m, "primitive type PS 8 * sizeof(PS) end")
end

@testset "(AI) type def in local scope: name conflicts" for edition in (JL_OLD_EDITION, JL_NEW_EDITION)
    for src in ("""let S = 1
                    struct S; x::Int; end
                end
                """,
                """let A = 1
                    abstract type A end
                end
                """,
                """let P = 1
                    primitive type P 8 end
                end
                """,
                """let N = 1
                    typegroup
                        struct N; x::Int; end
                        struct E; f::N; end
                    end
                end""")
        @test_throws JuliaLowering.LoweringError jl_eval(
            test_mod, src; edition)
    end

    # shadowing is OK
    @test jl_eval(@newmod(), """
    let S = 1
        let
            struct S; x::Int; end
        end
        S
    end
    """; edition) == 1
end

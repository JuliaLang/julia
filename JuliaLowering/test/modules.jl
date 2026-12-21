test_mod = Module()

A = JuliaLowering.include_string(test_mod, """
module A
    function g()
        return "hi"
    end
end
""", "module_test")
@test A isa Module
@test A.g() == "hi"
@test A.include isa Base.IncludeInto
@test A.eval isa Core.EvalInto
@test A.Base === Base
@test A.eval(:(x = -2)) == -2
@test A.x == -2

B = JuliaLowering.include_string(test_mod, """
baremodule B
end
""", "baremodule_test")
@test B.Core === Core
@test !isdefined(B, :include)
@test !isdefined(B, :eval)
@test !isdefined(B, :Base)

# Module init order
Amod = JuliaLowering.include_string(test_mod, """
module A
    init_order = []
    __init__() = push!(init_order, "A")
    module B
        using ..A
        __init__() = push!(A.init_order, "B")
    end
    module C
        using ..A
        __init__() = push!(A.init_order, "C")
        module D
            using ...A
            __init__() = push!(A.init_order, "D")
        end
        module E
            using ...A
            __init__() = push!(A.init_order, "E")
        end
    end
end
""")
@test Amod.init_order == ["B", "D", "E", "C", "A"]

@test_throws LoweringError JuliaLowering.eval(
    test_mod, Expr(:module, true, :NonBlockBody, :x))

@testset "(AI) (top x) resolves x in enclosing top module" begin
    # `x.a` in a top module calls that module's `getproperty`
    @test jl_eval(Module(), """
    baremodule Top
        getproperty(x, f) = (:Top, f)
        ccall(:jl_set_istopmod, Cvoid, (Any, Bool), Top, false)
        f(x) = x.a
    end
    Top.f(1)
    """) == (:Top, :a)
    @test jl_eval(Module(), """
    baremodule Top
        getproperty(x, f) = (:Top, f)
        ccall(:jl_set_istopmod, Cvoid, (Any, Bool), Top, false)
        baremodule Inner
            f(x) = x.a
        end
    end
    Top.Inner.f(1)
    """) == (:Top, :a)

    # Syntax introduced by a macro belongs to the macro's module, not to the
    # module its expansion is lowered in
    @test jl_eval(Module(), """
    baremodule Top
        getproperty(x, f) = (:Top, f)
        ccall(:jl_set_istopmod, Cvoid, (Any, Bool), Top, false)
        macro a(x)
            Expr(:., Expr(:escape, x), QuoteNode(:a))
        end
    end
    f(x) = Top.@a x
    f(1)
    """; edition=JL_OLD_EDITION) == (:Top, :a)

    @test jl_eval(Module(), """
    module NotTop
        macro a(x)
            :(\$(esc(x)).a)
        end
    end
    baremodule Top
        import ..NotTop
        getproperty(x, f) = (:Top, f)
        ccall(:jl_set_istopmod, Cvoid, (Any, Bool), Top, false)
        f(x) = NotTop.@a x
    end
    Top.f((; a=1))
    """; edition=JL_OLD_EDITION) == 1
end

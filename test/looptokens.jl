# This file is a part of Julia. License is MIT: https://julialang.org/license

# An order for the states of a loop that ends

using Test

struct List; head; tail; end
makelist(n) = (l = nothing; for i in 1:n; l = List(i, l); end; l)

@testset "order" begin
    smaller(a, b) = ccall(:jl_state_smaller, Cint, (Any, Any), a, b) != 0
    @test smaller(1, 2) && !smaller(2, 1) && !smaller(1, 1)
    @test smaller(typemax(Int), -1) # unsigned
    @test smaller((), 1) && smaller(5, (1, 1)) && !smaller((), ()) && !smaller(1, (1,)) && smaller(1, (2,))
    @test smaller((1, 9), (2, 0)) && smaller((1, 0), (1, 1)) && !smaller((1, 1), (1, 1))
    @test !smaller(1, 0x02) && !smaller(0x02, 1) # of different types with the same size
    @test smaller(nothing, List(1, nothing)) # a part, of a type of the same size
    @test smaller(Int, Vector{Int}) && smaller(Val(1), Val(2)) && !smaller(Val(2), Val(1))
    @test smaller(((1, 2),), ((1, 3),)) && !smaller(2.0, 2.0)
    @test smaller((1, "a", 1), (1, "b", 0)) === false && smaller((1, "a", 1), (1, "a", 2)) # by the types
    l = makelist(10^5)
    @test smaller(l.tail, l) && !smaller(l, l.tail) && !smaller(l, l)
    @test smaller(makelist(10^5 - 1), l) # egal, and deeper than the stack
    @test !smaller(Ref(1), Ref(2)) && !smaller(Any[1][1:0], Any[1]) # what can change
    # tuples of bits are compared directly, with the same result as their elements
    r = Ref(1)
    small = Any[(a, b) for a in (0x00, 0x01, 0xff), b in (-1, 0, 1)]
    @test all(smaller(a, b) == smaller((a..., r), (b..., r)) for a in small, b in small)
    vals = Any[1, 2, -1, 0x01, 1.0, 'a', "a", :a, nothing, (), (1,), (1, 2), l, l.tail, Int, Vector, Vector{Int}, Val(1), Ref(1), missing, true, false, big(1)]
    @test !any(smaller(a, a) for a in vals)
    @test !any(smaller(a, b) && smaller(b, a) for a in vals, b in vals)
end

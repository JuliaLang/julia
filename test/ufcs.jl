# This file is a part of Julia. License is MIT: https://julialang.org/license

# Uniform function call syntax: `x.f(args...)` calls the property `f` of `x` if there is one,
# and the global function `f(x, args...)` otherwise.

using Test

module UFCSTest

using Test, InteractiveUtils

struct Point
    x::Int
    callback::Function
end
double(p::Point) = 2p.x
addto(p::Point, y; scale=1) = scale * (p.x + y)
callback(p::Point, y) = :global_callback
apply(f::Function, p::Point, y) = f(p.x + y)

const p = Point(3, y -> y + 100)

@testset "basic calls" begin
    @test p.double() == 6
    @test p.addto(4) == 7
    @test p.addto(4; scale=10) == 70
    @test p.addto(4, scale=10) == 70
    args = (4,)
    kws = (; scale=2)
    @test p.addto(args...) == 7
    @test p.addto(args...; kws...) == 14
    @test [3, 1, 2].sort().first() == 1
    @test [1, 2, 3].sum() == 6
    v = [1, 2]
    v.push!(3).push!(4)
    @test v == [1, 2, 3, 4]
    @test Int.typemax() == typemax(Int)
    @test "abc".uppercase() == "ABC"
    @test (1, 2).length() == 2
    @test p.addto.([1, 2, 3]) == [4, 5, 6]
    @test p.addto.([1, 2, 3]; scale=2) == [8, 10, 12]
end

@testset "the property comes first" begin
    @test p.callback(1) == 101
    @test callback(p, 1) === :global_callback
    @test p.callback.([1, 2]) == [101, 102]
    # no property and no function: the error is the one for the property
    @test_throws FieldError p.nosuchname(1)
    @test_throws FieldError p.nosuchname()
end

@testset "do blocks" begin
    # the block stays the first argument of the function
    @test p.apply(1) do v; v * 10; end == 40
    @test [1, 2, 3].map() do v; v^2; end == [1, 4, 9]
    @test [1, 2, 3].sum(; init=10) do v; 2v; end == 22
    # a property is called as it is today
    withblock = (; run = (f, y) -> f(y))
    @test withblock.run(2) do v; v + 1; end == 3
end

@testset "only globals are candidates" begin
    let double = 1
        @test p.double() == 6
    end
    function unassigned_local(q)
        callback = q.callback(1) # `callback` is a local that is not assigned yet
        return callback
    end
    @test unassigned_local(p) == 101
    function unassigned_local2(q)
        double = q.double()
        return double
    end
    @test unassigned_local2(p) == 6
    captured = let
        g = () -> double
        double = p.double()
        g
    end
    @test captured() == 6
end

module Strict
    present(x) = :strict
end
present(x) = :outer
absent(x) = :outer

@testset "modules never fall back" begin
    @test Strict.present(1) === :strict
    @test_throws UndefVarError Strict.absent(1)
    @test Base.sum([1, 2]) == 3
    @test Base.:+(1, 2) == 3
    @test Core.Intrinsics.add_int(1, 2) == 3
end

# a type that overloads `getproperty` and does not say which properties it has
struct Sloppy
    d::Dict{Symbol,Any}
end
Base.getproperty(s::Sloppy, name::Symbol) = getfield(s, :d)[name]
handler(s::Sloppy, y) = :global_handler

# a type that overloads `getproperty` and `propertynames`
struct Named
    d::Dict{Symbol,Any}
end
Base.getproperty(s::Named, name::Symbol) = getfield(s, :d)[name]
Base.propertynames(s::Named) = collect(keys(getfield(s, :d)))
handler(s::Named, y) = :global_handler
other(s::Named, y) = :global_other

# a type that overloads `getproperty` and `hasproperty`
struct Has end
Base.getproperty(::Has, name::Symbol) = y -> (name, y)
Base.hasproperty(::Has, name::Symbol) = name === :yes
no(::Has, y) = :global_no

# properties of a type object
struct Static end
Base.getproperty(::Type{Static}, name::Symbol) = name === :create ? (() -> Static()) : getfield(Static, name)
describe(::Type{Static}) = :described

@testset "types that overload getproperty" begin
    s = Sloppy(Dict{Symbol,Any}(:handler => y -> y + 1))
    @test s.handler(1) == 2
    @test_throws KeyError s.other(1)

    n = Named(Dict{Symbol,Any}(:handler => y -> y + 1))
    @test n.handler(1) == 2
    @test n.other(1) === :global_other
    getfield(n, :d)[:other] = y -> :property_other
    @test n.other(1) === :property_other

    @test Has().yes(1) == (:yes, 1)
    @test Has().no(1) === :global_no

    @test Static.create() === Static()
    # `Static` does not say which properties it has, so every name is a property
    @test_throws FieldError Static.describe()
end

module Hygiene
    helper(x) = (:hygiene, x)
    macro callhelper(x)
        :($(esc(x)).helper())
    end
    macro callhelper_escaped(x)
        esc(:($x.helper()))
    end
    macro callhelper_broadcast(x, ys)
        :($(esc(x)).helper2.($(esc(ys))))
    end
    helper2(x, y) = (:hygiene2, x, y)
    macro define()
        :(Base.getindex(x::$(esc(:Marker)), i::Int) = (:defined, i))
    end
end
struct Marker end
helper(x) = (:outer, x)
Hygiene.@define

@testset "macro hygiene" begin
    @test Hygiene.@callhelper(1) == (:hygiene, 1)
    @test Hygiene.@callhelper_escaped(1) == (:outer, 1)
    @test Hygiene.@callhelper_broadcast(1, [2, 3]) == [(:hygiene2, 1, 2), (:hygiene2, 1, 3)]
    @test Marker()[2] == (:defined, 2)
    # the callee of an expanded call still evaluates as a property access
    let ex = macroexpand(@__MODULE__, :(Hygiene.@callhelper $((; helper = () -> :property))))
        @test Meta.isexpr(ex, :call) && Meta.isexpr(ex.args[1], :.)
        @test Core.eval(@__MODULE__, ex.args[1])() === :property
        @test Core.eval(@__MODULE__, ex) === :property
    end
end

struct A; v::Int; end
struct B; v::Float64; end
value(x::A) = x.v
value(x::B) = x.v
getvalue(x) = x.value()
function sumvalues(xs)
    s = 0.0
    for x in xs
        s += x.value()
    end
    return s
end
callfield(q) = q.callback(1)
qualified(x) = Base.sin(x)
viakw(q) = q.addto(1; scale=2)

domap(xs) = Base.map(xs) do v; v + 1; end
dotmap(xs) = xs.map() do v; v + 1.0; end
kwsum(xs) = xs.sum(; init=0.0) do v; 2v; end
callsome(s::Some) = s.value(1)
struct Untyped; f; end
calluntyped(u::Untyped) = u.f(1)

function has_dotfix(@nospecialize(f), @nospecialize(tt))
    src = only(code_typed(f, tt))[1]
    return any(src.code) do stmt
        s = repr(stmt)
        occursin("DotFix", s) || occursin("dotresolve", s) || occursin("_which", s)
    end
end

@testset "inference" begin
    @test Base.return_types(getvalue, (A,)) == Any[Int]
    @test Base.return_types(getvalue, (B,)) == Any[Float64]
    @test Base.return_types(getvalue, (Union{A,B},)) == Any[Union{Int,Float64}]
    @test Base.return_types(sumvalues, (Vector{Union{A,B}},)) == Any[Float64]
    @test Base.return_types(qualified, (Float64,)) == Any[Float64]
    @test Base.return_types(viakw, (Point,)) == Any[Int]
    @test !has_dotfix(getvalue, (A,))
    @test !has_dotfix(getvalue, (Union{A,B},))
    @test !has_dotfix(callfield, (Point,))
    @test !has_dotfix(qualified, (Float64,))
    @test !has_dotfix(viakw, (Point,))
    # `do` blocks: the block and the arguments keep their types
    @test Base.return_types(domap, (Vector{Int},)) == Any[Vector{Int}]
    @test Base.return_types(dotmap, (Vector{Int},)) == Any[Vector{Float64}]
    @test Base.return_types(kwsum, (Vector{Int},)) == Any[Float64]
    @test !has_dotfix(domap, (Vector{Int},))
    @test !has_dotfix(dotmap, (Vector{Int},))
    # a field decides it without the exact type of the receiver
    @test !has_dotfix(callsome, (Some,))
    @test !has_dotfix(calluntyped, (Untyped,))
    @test Base.infer_return_type() do
        oc = Base.Experimental.@opaque x -> 2x
        callsome(Some(oc))
    end == Int
    xs = Union{A,B}[A(1), B(2.0)]
    @test sumvalues(xs) == 3.0
    @test (@allocated sumvalues(xs)) == 0
    @test Base.return_types((Vector{Int},)) do v; v.sum(); end == Any[Int]
    # the receiver type does not decide it: resolved at run time
    @test getvalue(Base.inferencebarrier(A(4))) == 4
    @test Base.inferencebarrier(p).double() == 6
    @test Base.inferencebarrier(p).callback(1) == 101
end

struct Late; v::Int; end
uselate(x) = x.latefunction()
struct LateProp; v::Int; end
lateprop(x::LateProp) = :function
uselateprop(x) = x.lateprop()

@testset "later definitions" begin
    @test_throws FieldError uselate(Late(1))
    @eval latefunction(x::Late) = x.v + 1
    @test uselate(Late(1)) == 2

    @test uselateprop(LateProp(1)) === :function
    @eval Base.getproperty(x::LateProp, name::Symbol) =
        name === :lateprop ? (() -> :property) : getfield(x, name)
    @test uselateprop(LateProp(1)) === :property
end

hof(xs) = xs.filter(isodd).map(v -> v^2).sum()
hofkw(xs) = xs.sum(abs; init=0.0)
boom(p::Point) = error("boom")
kwboom(p::Point; k=1) = error("boom")
doboom(f, p::Point) = error("boom")
viadot(p) = p.boom()
viakwdot(p) = p.kwboom(; k=2)
viadodot(p) = p.doboom() do; end

@testset "functions that take a function first" begin
    xs = [1, 2, 3, 4]
    @test xs.map(v -> 2v) == [2, 4, 6, 8]
    @test xs.map(+, xs) == [2, 4, 6, 8]
    @test xs.filter(isodd) == [1, 3]
    @test xs.sum(abs2) == 30 && xs.sum() == 10 && xs.sum(abs2; init=1) == 31
    @test xs.any(iseven) && !xs.all(iseven) && xs.count(iseven) == 2 && [true, false].count() == 1
    @test xs.reduce(+) == 10 && xs.foldl(-) == -8 && xs.mapreduce(abs2, +) == 30
    @test xs.findfirst(iseven) == 2 && xs.findall(iseven) == [2, 4] && xs.findnext(iseven, 3) == 4
    @test [true, false, true].findnext(2) == 3
    @test xs.argmax(v -> -v) == 1 && xs.maximum(v -> -v) == -1
    @test "banana".count("an") == 2 && "banana".findfirst("na") == 3:4
    @test [1 2; 3 4].mapslices(sum; dims=1) == [4 6]
    @test zeros(Int, 4).map!(v -> v + 1, xs) == [2, 3, 4, 5]
    let acc = Int[]
        xs.foreach(v -> push!(acc, v))
        @test acc == xs
    end
    # with a `do` block the block is the function, and other arguments follow the receiver
    @test (xs.map(xs) do a, b; a * b; end) == [1, 4, 9, 16]
    @test hof(xs) == 10
    @test Base.return_types(hof, (Vector{Int},)) == Any[Int]
    @test Base.return_types(hofkw, (Vector{Int},)) == Any[Float64]
    @test !has_dotfix(hof, (Vector{Int},)) && !has_dotfix(hofkw, (Vector{Int},))
    @test (@which xs.map(abs)) === which(map, (typeof(abs), Vector{Int}))
    @test (@which xs.mapreduce(abs, +)) === which(mapreduce, (typeof(abs), typeof(+), Vector{Int}))
    @test (@inferred xs.sum(abs)) == 10
end

@testset "backtraces do not show how the function was reached" begin
    for f in (viadot, viakwdot, viadodot, x -> [x].map(boom), x -> [x].sum(boom; init=0))
        bt = try f(p); nothing catch; catch_backtrace() end
        shown = sprint(Base.show_backtrace, bt)
        @test occursin("boom", shown)
        @test !occursin("DotFix", shown) && !occursin("dotdo", shown)
    end
end

@testset "DotFix" begin
    b = Base.dotresolve(p, :addto, @__MODULE__)
    @test b isa Base.DotFix
    @test b(4) == 7
    @test b(4; scale=3) == 21
    @test Base.dotresolve(p, :callback, @__MODULE__) === p.callback
    @test Base.dotresolve(Base, :sum, @__MODULE__) === sum
end

@testset "macros that take a call apart" begin
    @test (@which p.double()) === which(double, (Point,))
    @test (@which p.callback(1)) === which(p.callback, (Int,))
    @test (@which p.apply(1) do v; v; end).name === :apply
    @test (@which Base.sum([1])) === which(sum, (Vector{Int},))
    @test (@code_typed p.double()).second === Int
    @test (@code_typed p.addto(1; scale=2)).second === Int
    @test (@invokelatest p.double()) == 6
    @test (@invokelatest p.addto(4; scale=10)) == 70
    @test (@invokelatest p.callback(1)) == 101
    @test (@inferred p.double()) == 6
    @test (@inferred p.addto(4; scale=10)) == 70
    @test (@inferred Base.sin(0.0)) == 0.0
end

@testset "types with their own `getproperty`" begin
    # these say which properties they have, so other names reach the function
    t = Task(() -> 1)
    @test !t.istaskstarted()
    @test t.state === :runnable
    @test hasproperty(t, :state) && hasproperty(t, :result) && !hasproperty(t, :istaskstarted)
    @test big(1.5).precision() == precision(BigFloat)
    @test hasproperty(big(1.5), :prec) && !hasproperty(big(1.5), :precision)
    @test pairs((a=1, b=2)).length() == 2
    @test Type{Int}.isconcretetype() === false
    @test hasproperty(devnull, :handle) == hasfield(typeof(devnull), :handle)
    for T in (Task, BigFloat)
        @test Base.return_types((T,)) do x; x.string(); end == Any[String]
    end
end

end # module UFCSTest

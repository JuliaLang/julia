# This file is a part of Julia. License is MIT: https://julialang.org/license

# Loops that jump back on a token (`Core.refuel`, `Base.measure`, `Base.@decreasing`)

using Test, Serialization

const FuelError, FuelToken = Core.FuelError, Core.FuelToken
const Compiler = Base.Compiler
const OPTIMIZES = Base.JLOptions().code_coverage == 0 && Base.JLOptions().can_inline == 1

terminates(f, T) = Base.infer_effects(f, T).terminates
foldable(f, T) = Compiler.is_foldable(Base.infer_effects(f, T))
heads(code) = Any[x isa Expr ? x.head : typeof(x) for x in code]
has_token(f, T) = :fueltoken in heads(only(code_lowered(f, T)).code)
coin() = Base.inferencebarrier(true)::Bool

struct List; head; tail; end
makelist(n) = (l = nothing; for i in 1:n; l = List(i, l); end; l)

macro token() Expr(:fueltoken) end

# These run in the interpreter, without inference, and in optimized code
const OPTIONS = ([:(compile=min)], [:(infer=no)], [:(infer=no), :(optimize=0)], [:(optimize=0)], [])
module_with(opts...) = (m = Module(:LoopTokens); Core.eval(m, :(using Test)); isempty(opts) || Core.eval(m, :(Base.Experimental.@compiler_options $(opts...))); m)

# a function with exactly this code
const RAW = Any[]
const RAW_TEMPLATE = only(code_lowered((v, args...) -> args, (Any, Vararg{Any})))
function codeinfo(stmts...; slots=0, template=RAW_TEMPLATE)
    ci = copy(template)
    ci.code = Any[stmts...]
    ci.ssavaluetypes = length(ci.code)
    ci.ssaflags = zeros(UInt32, length(ci.code))
    ci.debuginfo = Core.DebugInfo(:none)
    ci.slotnames = Symbol[ci.slotnames[1:Int(ci.nargs)]; [Symbol(:s, i) for i in 1:slots]]
    ci.slotflags = zeros(UInt8, length(ci.slotnames))
    return ci
end
# with each `S = Expr(:fueltoken)` as the two statements that lowering makes of it
function split_tokens(stmts)
    is_split = Bool[Meta.isexpr(x, :(=)) && Meta.isexpr(x.args[2], :fueltoken) for x in stmts]
    place = cumsum([1; is_split .+ 1])
    renumber(@nospecialize x) = x isa Core.SSAValue ? Core.SSAValue(place[x.id]) : x isa Core.GotoNode ? Core.GotoNode(place[x.label]) :
        x isa Core.GotoIfNot ? Core.GotoIfNot(renumber(x.cond), place[x.dest]) : x isa Core.EnterNode ? Core.EnterNode(place[x.catch_dest]) :
        x isa Core.ReturnNode ? Core.ReturnNode(renumber(x.val)) : x isa Expr ? Expr(x.head, Any[renumber(a) for a in x.args]...) : x
    code = Any[]
    for (i, x) in enumerate(stmts)
        is_split[i] ? push!(code, x.args[2], Expr(:(=), x.args[1], Core.SSAValue(place[i]))) : push!(code, renumber(x))
    end
    return code
end
const SPLIT = Ref(true)
rawcode(stmts...; slots=0) = (push!(RAW, codeinfo((SPLIT[] ? split_tokens(stmts) : stmts)...; slots)); Val(length(RAW)))
raw_generator(world::UInt, source, self, v, args) = copy(RAW[v.parameters[1]])
const RAW_METHOD = Expr(:function, :(raw(v, args...)),
    Expr(:block, Expr(:meta, :generated, raw_generator), Expr(:meta, :generated_only)))
Core.eval(@__MODULE__, RAW_METHOD)
const SSA, Slot, Goto, IfNot, Return = Core.SSAValue, Core.SlotNumber, Core.GotoNode, Core.GotoIfNot, Core.ReturnNode
call(f, args...) = Expr(:call, f, args...)
# The variable `s4` (that is `Slot(4)`) gets a token, and a refueled one
set(slot, x) = Expr(:(=), Slot(slot), x)
token(slot=4) = set(slot, Expr(:fueltoken))
refuel(state, slot=4, from=slot) = set(slot, call(GlobalRef(Core, :refuel), Slot(from), state))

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

@testset "check_descent" begin
    check = Core.check_descent
    @test check(5, nothing) === 5 && check(4, 5) === 4 && check((1, 9), (2, 1)) === (1, 9)
    @test_throws FuelError(5, 5) check(5, 5)
    @test_throws FuelError(nothing, 5) check(nothing, 5)
    @test_throws FuelError(nothing, nothing) check(nothing, nothing)
    @test_throws ArgumentError check(1)
    @test sprint(showerror, FuelError((1, 2), (1, 2))) ==
        "FuelError: a loop has to make its state smaller in each round, but (1, 2) is not smaller than (1, 2)"
    @test sprint(showerror, FuelError(nothing, 1)) == "FuelError: a loop goes on without fuel for its token"
    # what codegen writes out agrees with the runtime
    ok(@nospecialize(f), args...) = try f(args...); true catch e; e isa FuelError || rethrow(); false end
    compiled(a, b) = Core.check_descent(a, b)
    first_or(a, b, first) = Core.check_descent(a, first ? nothing : b)
    @noinline generic(@nospecialize(a), @nospecialize(b)) = Core.check_descent(a, Base.inferencebarrier(b))
    values(T::Type{<:Integer}) = T[0, 1, 2, typemax(T), typemax(T) - 1, typemin(T), typemin(T) + 1]
    values(T::Type{<:AbstractFloat}) = T[0.0, -0.0, 1.0, -1.0, NaN]
    sets = Any[values(T) for T in (Int8, UInt8, Int16, UInt16, Int32, UInt32, Int64, UInt64, Int128, UInt128, Float32, Float64)]
    push!(sets, [false, true], ['a', 'b'], [(a, b) for a in (0x00, 0x01, 0xff) for b in (-1, 0, 1)], [(a, (b, 1.0), c) for a in (1, 2) for b in ('a', 'b') for c in (0x1, 0x2)],
          Any[1, 0x1, (1, 2), nothing, :a, "a"], [ntuple(i -> i == k ? 1 : 0, 12) for k in 1:3], [(), ()], Union{Int,Float64}[1, 2, 1.0, 2.0])
    for vals in sets, a in vals, b in vals
        r = ok(generic, a, b)
        @test ok(compiled, a, b) == r && ok(first_or, a, b, false) == r
        @test ok(first_or, a, b, true) == (a !== nothing)
    end
    effects(T...) = Base.infer_effects(check, T)
    @test Compiler.is_foldable(effects(Int, Int)) && Compiler.is_effect_free(effects(Any, Any)) && !Compiler.is_nothrow(effects(Int, Int))
    @test Compiler.is_nothrow(effects(Int, Nothing)) && !Compiler.is_nothrow(effects(Any, Nothing)) && !Compiler.is_nothrow(effects(Int, Any))
    @test Base.infer_return_type(check, (Int, Any)) === Int && Base.infer_return_type(check, (Nothing, Int)) === Union{}
    @test Base.infer_exception_type(compiled, (Int, Int)) === FuelError
    @test Base.infer_return_type(() -> Core.check_descent(1, 2)) === Int && Base.infer_return_type(() -> Core.check_descent(2, 2)) === Union{}
end

@testset "raw code, $opts, $split" for opts in OPTIONS, split in (false, true)
    SPLIT[] = split
    m = module_with(opts...)
    raw = Core.eval(m, Expr(:toplevel, RAW_METHOD, :raw))
    # what is thrown, where `:dead` and `:foreign` are said by the token itself
    function outcome(f)
        try
            f()
        catch e
            e isa TypeError && e.got isa FuelToken && return :nobool
            e isa FuelError || rethrow()
            e.previous isa FuelToken || return (e.state, e.previous)
            return e.state === nothing ? :foreign : :dead
        end
    end
    T = Slot(4)
    # no fuel at all, and none for the second jump
    v = rawcode(token(), nothing, IfNot(T, 2), Return(1); slots=1)
    @test outcome(() -> raw(v)) === (nothing, nothing)
    v = rawcode(token(), refuel(5), nothing, IfNot(T, 3), Return(1); slots=1)
    @test outcome(() -> raw(v)) === (nothing, 5)
    v = rawcode(token(), refuel(5), nothing, nothing, IfNot(T, 3), Return(1); slots=1)
    @test outcome(() -> raw(v)) === (nothing, 5)
    # the state has to go down
    v = rawcode(token(), refuel(5), IfNot(T, 2), Return(1); slots=1)
    @test outcome(() -> raw(v)) === (5, 5)
    v = rawcode(Expr(:fueltoken), set(4, SSA(1)), refuel(5), IfNot(T, 3), Return(1); slots=1)
    @test outcome(() -> raw(v)) === (5, 5)
    # `nothing` is no state
    v = rawcode(token(), refuel(nothing), IfNot(T, 2), Return(1); slots=1)
    @test outcome(() -> raw(v)) === (nothing, nothing)
    # forwards it is no condition
    v = rawcode(token(), refuel(1), IfNot(T, 5), Return(1), Return(2); slots=1)
    @test outcome(() -> raw(v)) === :nobool
    # Each jump uses up one unit. The new token has those of the old one.
    COUNT = Any[set(5, call(GlobalRef(Core.Intrinsics, :add_int), Slot(5), 1)), Slot(5)]
    v = rawcode(set(5, 0), token(), refuel(9), refuel(8), refuel(7), COUNT..., call(GlobalRef(Core, :(===)), SSA(7), 4),
        IfNot(SSA(8), 11), Return(Slot(5)), IfNot(T, 6), Return(1); slots=2)
    @test raw(v) == 4
    v = rawcode(set(5, 0), token(), refuel(9), refuel(8), refuel(7), COUNT..., call(GlobalRef(Core, :(===)), SSA(7), 5),
        IfNot(SSA(8), 11), Return(Slot(5)), IfNot(T, 6), Return(1); slots=2)
    @test outcome(() -> raw(v)) === (nothing, 7)
    # fuel that depends on the way
    ISODD = call(GlobalRef(Base, :isodd), SSA(3))
    v = rawcode(token(), set(5, 10), Slot(5), ISODD, IfNot(SSA(4), 7), refuel(SSA(3)), Slot(5),
        set(5, call(GlobalRef(Core.Intrinsics, :sub_int), SSA(7), 1)), IfNot(T, 3), Return(1); slots=2)
    @test outcome(() -> raw(v)) === (nothing, nothing)
    # a refuel that throws gives no fuel, and changes nothing
    v = rawcode(token(), refuel(5), Core.EnterNode(7), refuel(6), Expr(:leave, SSA(3)), Return(1),
        Expr(:pop_exception, SSA(3)), refuel(4), nothing, IfNot(T, 9), Return(1); slots=1)
    @test outcome(() -> raw(v)) === (nothing, 4) # the second time
    # the old one is dead
    v = rawcode(token(), refuel(5, 5, 4), refuel(4, 5, 4), Return(1); slots=2)
    @test outcome(() -> raw(v)) === :dead
    v = rawcode(token(), refuel(5, 5, 4), IfNot(Slot(5), 2), Return(1); slots=2) # endless with a token that is only empty
    @test outcome(() -> raw(v)) === :dead
    v = rawcode(token(), refuel(5, 5, 4), nothing, IfNot(T, 3), Return(1); slots=2)
    @test outcome(() -> raw(v)) === (nothing, nothing)
    v = rawcode(Expr(:fueltoken), set(4, SSA(1)), refuel(5), IfNot(T, 2), Return(1); slots=1) # the variable gets the dead one again
    @test outcome(() -> raw(v)) === :dead
    # a token that is made in the loop
    v = rawcode(nothing, token(), refuel(5), IfNot(T, 1), Return(1); slots=1)
    @test outcome(() -> raw(v)) === :foreign
    v = rawcode(nothing, token(), refuel(5), IfNot(T, 2), Return(1); slots=1)
    @test outcome(() -> raw(v)) === :foreign
    # the variable is not defined where it is refueled
    v = rawcode(Goto(3), token(), refuel(1), IfNot(T, 2), Return(1); slots=1)
    @test_throws UndefVarError raw(v)
    # what comes from elsewhere
    FIRST = call(GlobalRef(Core, :getfield), Slot(3), 1)
    v = rawcode(token(), nothing, FIRST, nothing, IfNot(SSA(3), 2), Return(1); slots=1)
    leak = rawcode(token(), refuel(1), T, Return(SSA(3)); slots=1)
    tok = raw(leak)::FuelToken
    @test outcome(() -> raw(v, tok)) === :foreign && raw(v, true) == 1
    @test_throws TypeError raw(v, 1)
    v = rawcode(nothing, FIRST, nothing, IfNot(SSA(2), 1), Return(1); slots=1)
    @test outcome(() -> raw(v, tok)) === :foreign && raw(v, true) == 1 # in a call that has made no token
    # a condition that is `false` at first, and a token later
    v = rawcode(set(5, false), token(), set(6, 5), Goto(10), Slot(6), set(6, call(GlobalRef(Core.Intrinsics, :sub_int), SSA(5), 1)), Slot(6),
        refuel(SSA(7)), set(5, T), Slot(6), call(GlobalRef(Core, :(===)), SSA(10), 0), IfNot(SSA(11), 14), Return(Slot(6)), IfNot(Slot(5), 5), Return(-1); slots=3)
    @test raw(v) === 0
    # a recursive call is another one
    v = rawcode(token(), refuel(3), FIRST, T, call(GlobalRef(Core, :isa), SSA(3), FuelToken), IfNot(SSA(5), 8), IfNot(SSA(3), 2),
        call(Slot(1), Slot(2), SSA(4)), Return(1); slots=1)
    @test outcome(() -> raw(v, 1)) === :foreign
    # inlined, and with a condition that may be a token or a `Bool`
    v = rawcode(token(), refuel(3), FIRST, refuel(2), nothing, IfNot(SSA(3), 5), Return(1); slots=1)
    @test Base.invokelatest(Core.eval(m, :((r, v) -> r(v, true))), raw, v) == 1
    v = rawcode(set(6, 0), token(), refuel(1), set(5, T), nothing, set(6, call(GlobalRef(Core.Intrinsics, :add_int), Slot(6), 1)), Slot(5),
        set(5, true), IfNot(SSA(7), 5), Return(Slot(6)); slots=3)
    @test raw(v) == 2
end

@testset "a token is an object" begin
    define(stmts...; slots=0) = Core.eval(Module(), Expr(:toplevel, Expr(:function, :(raw(v, args...)),
        Expr(:block, Expr(:meta, :generated, Returns(codeinfo(stmts...; slots))), Expr(:meta, :generated_only))), :(raw(1))))
    ID = GlobalRef(Base, :identity)
    TOKEN = Expr(:fueltoken)
    # the statement that makes one cannot say that it is another one
    for bad in Any[(call(ID, TOKEN), Return(1)), (Expr(:fueltoken, 1), Return(1)), (set(4, Expr(:fueltoken, 1)), Return(1)), (Return(TOKEN),),
                   (Core.PiNode(TOKEN, Any), Return(1)), (nothing, IfNot(TOKEN, 1), Return(1))]
        @test_throws ErrorException Base.invokelatest(define, bad...; slots=1)
    end
    @test any(e -> e.kind == "invalid number of expression args", Compiler.validate_code(codeinfo(Expr(:fueltoken, 1), Return(1))))
    @test_throws TypeError Base.invokelatest(define, call(ID, 1), IfNot(SSA(1), 1), Return(1))
    get() = @token
    tok = get()
    @test tok isa FuelToken && tok !== get() && tok === identity(tok)
    # nothing shows what is in it, or makes another one
    @test fieldcount(FuelToken) == 0 && propertynames(tok) == () && !Base.ismutationfree(FuelToken) && !Base.isidentityfree(FuelToken)
    @test_throws MethodError FuelToken()
    @test_throws MethodError copy(tok)
    for f in Any[() -> getfield(tok, 1), () -> setfield!(tok, 1, 1), () -> tok.state, () -> deepcopy(tok), () -> deepcopy(Any[tok]), () -> sizeof(FuelToken),
                 () -> eval(Expr(:new, FuelToken)), () -> ccall(:jl_new_struct_uninit, Any, (Any,), FuelToken), () -> reinterpret(FuelToken, 1),
                 () -> ccall(:jl_new_structv, Any, (Any, Ptr{Any}, UInt32), FuelToken, C_NULL, 0), () -> Serialization.serialize(IOBuffer(), tok)]
        @test_throws Union{ErrorException,BoundsError,FieldError,ArgumentError} f()
    end
    @test sprint(show, tok) == "Core.FuelToken(…)" && sprint(dump, tok) isa String && hash(tok) == hash(tok)
    @test Base.summarysize(tok) == 32
    # anybody can refuel it, once
    new = Core.refuel(tok, (3, 4))
    @test new isa FuelToken && new !== tok
    @test_throws FuelError((1, 2), tok) Core.refuel(tok, (1, 2))
    @test_throws FuelError((3, 4), (3, 4)) Core.refuel(new, (3, 4))
    @test_throws FuelError(nothing, (3, 4)) Core.refuel(new, nothing)
    @test_throws TypeError Core.refuel(1, 1)
    @test_throws ArgumentError Core.refuel(new)
    @test_throws TypeError (new ? 1 : 2)
    @test sprint(showerror, FuelError(1, tok)) == "FuelError: the token has been refueled before, which made a new one of it"
    @test sprint(showerror, FuelError(nothing, tok)) == "FuelError: this call did not make the token in front of the loop that jumps back on it"
    # of many tasks one succeeds
    for _ in 1:100
        token = get()
        @test sum(fetch.([Threads.@spawn(try; Core.refuel(token, 1); 1; catch e; e::FuelError; 0; end) for _ in 1:4])) == 1
    end
    # a finalizer that refuels the token while `refuel` makes the new one
    @test all(1:1000) do i
        token = get()
        won = Ref(false)
        finalizer(_ -> (try; Core.refuel(token, 1); won[] = true; catch; end), Ref(1))
        ok = try; Core.refuel(token, 2); true; catch e; e::FuelError; false; end
        GC.gc(false)
        return ok != won[]
    end
    # a heap snapshot has a name for what it holds
    mktempdir() do dir
        file = joinpath(dir, "tokens")
        code = "using Profile; macro token() Expr(:fueltoken) end; const TOKEN = Core.refuel(@token, Any[1][1:0]); Profile.take_heap_snapshot(ARGS[1]; streaming=true)"
        @test success(pipeline(`$(Base.julia_cmd()) --startup-file=no -e $code $file`; stdout, stderr)) && filesize(file * ".edges") > 0
    end
    # a package cannot keep one, since the calls of the next process are counted from the start
    mktempdir() do dir
        write(joinpath(dir, "KeepsAToken.jl"), """
            module KeepsAToken
            macro token() Expr(:fueltoken) end
            const TOKEN = @token
            end""")
        out = IOBuffer()
        cmd = `$(Base.julia_cmd()) --startup-file=no -e 'pushfirst!(LOAD_PATH, ARGS[1]); pushfirst!(DEPOT_PATH, ARGS[1]); Base.compilecache(Base.identify_package("KeepsAToken"))' $dir`
        @test !success(pipeline(cmd; stdout=out, stderr=out))
        @test occursin("FuelToken cannot be serialized", String(take!(out)))
    end
end

@noinline refuel_elsewhere(tok, args) = Core.refuel(tok, length(args))

@testset "the rule" begin
    T = Slot(4)
    # a token in front of the loop, by hand
    v = rawcode(token(), Slot(3), refuel(SSA(2)), IfNot(T, 2), Return(1); slots=1)
    @test terminates(raw, (typeof(v),))
    # A jump on a token is enough, since it throws if the token is not the right one: one that is made in the loop
    v = rawcode(nothing, token(), refuel(1), IfNot(T, 1), Return(1); slots=1)
    @test terminates(raw, (typeof(v),)) && Base.infer_return_type(raw, (typeof(v),)) === Union{}
    # one that somebody else has refueled, and one from a field
    REFUEL = call(GlobalRef(@__MODULE__, :refuel_elsewhere), T, SSA(2))
    v = rawcode(token(), Slot(3), set(4, REFUEL), IfNot(T, 2), Return(1); slots=1)
    @test terminates(raw, (typeof(v),))
    v = rawcode(token(), call(GlobalRef(Core, :tuple), T), Slot(3), call(GlobalRef(Core, :getfield), SSA(2), 1), IfNot(SSA(4), 3), Return(1); slots=1)
    @test terminates(raw, (typeof(v),))
    # what may be a `Bool` is no token
    COIN = call(GlobalRef(@__MODULE__, :coin))
    v = rawcode(token(), set(4, copy(COIN)), nothing, IfNot(T, 3), Return(1); slots=1)
    @test !terminates(raw, (typeof(v),))
    v = rawcode(token(), copy(COIN), IfNot(SSA(2), 5), set(4, copy(COIN)), T, IfNot(SSA(5), 5), Return(1); slots=1)
    @test !terminates(raw, (typeof(v),))
    v = rawcode(nothing, call(GlobalRef(Core, :getfield), Slot(3), 1), IfNot(SSA(2), 1), Return(1))
    @test !terminates(raw, (typeof(v), Any)) && terminates(raw, (typeof(v), FuelToken)) && Base.infer_exception_type(raw, (typeof(v), FuelToken)) === FuelError
    # the jump can be the last statement
    v = rawcode(call(GlobalRef(Core, :getfield), Slot(3), 1), IfNot(SSA(1), 4), Return(0), token(), nothing, refuel(5), IfNot(T, 5); slots=1)
    @test terminates(raw, (typeof(v), Bool)) && raw(v, true) == 0
    @test_throws FuelError(5, 5) raw(v, false)
    # a plain jump back, also if nothing changes in the loop
    v = rawcode(call(GlobalRef(Core, :getfield), Slot(3), 1), nothing, IfNot(SSA(1), 2), Return(1))
    @test !terminates(raw, (typeof(v), Bool)) && terminates(raw, (typeof(v), FuelToken))
    # `goto` itself, and a handler in front of what throws
    self() = (@label a; @goto a)
    @test !terminates(self, ())
    @test !terminates(raw, (typeof(rawcode(nothing, Goto(2), Return(1))),))
    v = rawcode(Goto(3), Expr(:pop_exception, SSA(3)), Core.EnterNode(2), call(GlobalRef(Base, :error), "again"), Expr(:leave, SSA(3)), Return(1))
    @test !terminates(raw, (typeof(v),))
end

@testset "what the optimizer makes of tokens" begin
    T = Slot(4)
    code(f, types) = only(code_typed(f, types))[1].code
    calls(code) = Any[x.args[1] for x in code if x isa Expr && x.head === :call]
    ccalls(code) = Symbol[(x.args[1]::Expr).args[1].value for x in code if x isa Expr && x.head === :foreigncall]
    # the token of an ordinary loop is its last state
    stuck(n) = (Base.@decreasing n while n > 0; end; n)
    c = code(stuck, (Int,))
    @test GlobalRef(Core, :check_descent) in calls(c) && !(GlobalRef(Core, :refuel) in calls(c)) && isempty(ccalls(c)) && !(:fueltoken in heads(c))
    # Any other is an object, but the code does not say `this call` any more, so it can be inlined
    v = rawcode(set(5, 3), token(), Slot(5), set(5, call(GlobalRef(Core.Intrinsics, :sub_int), SSA(3), 1)), Slot(5),
        call(GlobalRef(Core, :(===)), SSA(5), 0), IfNot(SSA(6), 10), call(GlobalRef(Core, :getfield), Slot(3), 1), Return(SSA(8)),
        refuel(SSA(5), 6, 4), set(4, Slot(6)), IfNot(T, 3), Return(1); slots=3)
    object = Core.eval(@__MODULE__, :(x -> @inline raw($v, x)))
    c = code(object, (Int,))
    @test !OPTIMIZES || GlobalRef(Core, :refuel) in calls(c) && ccalls(c) == [:jl_fuel_frame, :jl_new_fueltoken, :jl_usefuel] && !(:fueltoken in heads(c)) && !(:invoke in heads(c))
    @test Base.invokelatest(object, 7) == 7 && Base.infer_effects(object, (Int,)).terminates
    # A `finally` block is lowered twice, and each copy of a loop in it has a token of its own
    function cleanup(f, n)
        s = 0
        try
            f()
        finally
            for i in 1:n
                try
                    s += i
                    f()
                catch
                    s += 1
                end
            end
        end
        return s
    end
    c = code(cleanup, (typeof(sin), Int))
    @test count(==(:fueltoken), heads(only(code_lowered(cleanup, (typeof(sin), Int))).code)) == 2
    @test !any(name -> startswith(string(name), "jl_"), ccalls(c)) && !(GlobalRef(Core, :refuel) in calls(c)) && cleanup(() -> 1, 3) == 6
    @test !OPTIMIZES || !(GlobalRef(Core, :check_descent) in calls(c))
    # what a program does not name has no name, and the first statement is one of the program
    named(v) = (left = 1; for i in 1:3; v += left; end; v)
    ci = only(code_lowered(named, (Int,)))
    @test count(==(:left), ci.slotnames) == 1 && !(:token in ci.slotnames) && !isa(ci.code[1], Core.NewvarNode)
    # in a loop of the caller each round has a call of its own
    leaks = Any[]
    v = rawcode(token(), call(GlobalRef(Base, :push!), leaks, T), call(GlobalRef(Base, :length), leaks), call(GlobalRef(Core, :(===)), SSA(3), 1),
        call(GlobalRef(Base, :first), leaks), nothing, IfNot(SSA(4), 9), Return(1), IfNot(SSA(5), 6), Return(2); slots=1)
    twice = Core.eval(@__MODULE__, :(function () for i in 1:2; raw($v); end end))
    @test_throws FuelError(nothing, first(leaks)) Base.invokelatest(twice)
    @test length(leaks) == 2
end

struct Keeps; token; end

# (With `--compile=min` no opaque closure can be made of a `CodeInfo`.)
Base.JLOptions().compile_enabled != 3 && @testset "inferred code that is not optimized" begin
    function unoptimized(f, args...)
        types = Any[Core.Typeof(x) for x in args]
        src, rt = only(code_typed(f, Tuple{types...}; optimize=false))
        src = copy(src)
        src.slottypes = Any[Compiler.widenconst(T) for T in src.slottypes]
        src.slottypes[1] = Tuple{}
        src.ssavaluetypes = Any[Compiler.widenconst(T) for T in src.ssavaluetypes]
        return Core.OpaqueClosure(src; sig=Tuple{types...}, rettype=rt, nargs=length(args))(args...)
    end
    loop(n) = (s = 0; for i in 1:n; s += i; end; s)
    @test unoptimized(loop, 4) == 10
    # a token of another call, in code that makes none
    ci = codeinfo(nothing, IfNot(Slot(2), 1), Return(1); template=only(code_lowered(identity, (Any,))))
    foreign = Core.eval(Module(), Expr(:toplevel, Expr(:function, :(foreign(x)),
        Expr(:block, Expr(:meta, :generated, (_...) -> copy(ci)), Expr(:meta, :generated_only))), :foreign))
    tok = @token
    @test_throws FuelError(nothing, tok) Base.invokelatest(foreign, tok)
    @test_throws FuelError(nothing, tok) Base.invokelatest(unoptimized, foreign, tok)
end

@testset "what a refuel does to others" begin
    effects(f, T...) = Base.infer_effects(f, T)
    if OPTIMIZES
        # an ordinary loop has the effects of its body
        sum_to(n) = (s = 0; for i in 1:n; s += i; end; s)
        over(r) = (for i in 1:3; end; r)
        for eff in (effects(sum_to, Int), effects(over, Base.RefValue{Int}))
            @test Compiler.is_consistent(eff) && Compiler.is_effect_free(eff) && Compiler.is_nothrow(eff) && Compiler.is_inaccessiblememonly(eff)
        end
    end
    # but the token of somebody else changes, and nobody refuels it at compile time
    once(t, s) = (Core.refuel(t, s); s)
    eff = effects(once, FuelToken, Int)
    @test !Compiler.is_effect_free(eff) && !Compiler.is_consistent(eff) && !Compiler.is_nothrow(eff) && eff.terminates
    t = @token
    f = Core.eval(Module(), :(() -> $once($t, 50)))
    @test only(code_typed(f, ()))[1].code != Any[Return(50)]
    @test Base.invokelatest(f) == 50
    @test_throws FuelError Base.invokelatest(f)
    # a constant that holds one
    f = Core.eval(Module(), :(const KEEPS = $Keeps($(@token)); () -> ($once(KEEPS.token, 50); 1)))
    @test Base.infer_return_type(f, ()) === Int && Base.invokelatest(f) == 1
    @test_throws FuelError Base.invokelatest(f)
    # a call that is not used is not removed
    unused(t) = (once(t, 1); nothing)
    t = @token
    @test unused(t) === nothing
    @test_throws FuelError unused(t)
end

const while_programs = quote
    const FuelError = Core.FuelError
    throws(f) = try f(); false catch e; e isa FuelError || rethrow(); true end

    function mygcd(a, b)
        Base.@decreasing abs(b) while b != 0
            a, b = b, rem(a, b)
        end
        return abs(a)
    end
    function two_states(n, m)
        k = 0; i = n; j = m
        Base.@decreasing (i, j) while i > 0
            if j > 0
                j -= 1
            else
                i -= 1; j = m
            end
            k += 1
            i == 7 && continue
        end
        return k
    end
    stuck(n) = (Base.@decreasing n while n > 0; end; n)
    grows(n) = (i = 1; Base.@decreasing i while i < n; i += 1; end; i)
    upto(n) = (i = n - 5; k = 0; Base.@decreasing n - i while i <= n; i += 1; k += 1; end; k)
    struct List; head; tail; end
    makelist(n) = (l = nothing; for i in 1:n; l = List(i, l); end; l)
    len(l) = (n = 0; Base.@decreasing l while l !== nothing; l = l.tail; n += 1; end; n)
    keeps_catching(n) = (k = 0; for i in 1:n; k += 1; try; Base.@decreasing 1 while true; end; catch; end; end; k)
    nested_while(n) = (s = 0; i = n; Base.@decreasing i while i > 0; j = i; Base.@decreasing j while j > 0; j -= 1; s += 1; end; i -= 1; end; s)
    unknown(n) = (Base.@decreasing nothing while n > 0; n -= 1; end; n)
    function sometimes(n, known) # a round of which nothing is known is not compared
        k = 0
        Base.@decreasing (known[k + 1] ? n - k : nothing) while k < n
            k += 1
        end
        return k
    end
    function labeled(n)
        i = 0
        Base.@decreasing n - i @label outer while i < n
            i += 1
            for j in 1:n
                j == 2 && continue outer
                i == 4 && break outer
            end
        end
        return i
    end
    # without a state
    le(i, n) = (k = 0; Base.@decreasing while i <= n; i += 1; k += 1; end; k)
    gt(i, n) = (k = 0; Base.@decreasing while i > n; i -= 1; k += 1; end; k)
    ne(i, n, d) = (k = 0; Base.@decreasing while i != n; i += d; k += 1; end; k)
    halve(n) = (k = 0; Base.@decreasing n while n > 0; n >>= 1; k += 1; end; k)
    primitive type UInt24 <: Unsigned 24 end # its size is that of 32 bits
    UInt24(x::Int) = Core.Intrinsics.trunc_int(UInt24, x)
    down24(n) = (k = 0; Base.@decreasing (n, 1) while n !== UInt24(0); n = Core.Intrinsics.sub_int(n, UInt24(1)); k += 1; end; k)
    popall(v) = (k = 0; Base.@decreasing while length(v) > 0; pop!(v); k += 1; end; k)
    andalso(v, x) = (i = 1; Base.@decreasing while (true && i <= length(v)) && v[i] != x; i += 1; end; i)
    once_each(n) = (calls = 0; f() = (calls += 1); Base.@decreasing while f() < n; end; calls)
end
const run_while_programs = quote
    @test mygcd(1071, 462) == 21 && mygcd(-12, 18) == 6 && two_states(3, 4) == 15
    @test throws(() -> stuck(3)) && stuck(0) == 0
    @test throws(() -> grows(5)) && unknown(5) == 0
    @test upto(10) == 6 && throws(() -> upto(typemax(Int))) # it would run forever
    @test len(makelist(1000)) == 1000
    @test keeps_catching(10) == 10 && nested_while(4) == 10 && labeled(6) == 4
    @test sometimes(4, [true, false, false, true]) == 4
    @test le(3, 7) == 5 && le(8, 7) == 0 && le(0x03, 7) == 5 && throws(() -> le(typemax(Int) - 1, typemax(Int))) && gt(5, -5) == 10
    @test ne(0, 5, 1) == 5 && ne(5, 0, -1) == 5 && ne(typemin(Int8), typemin(Int8) + Int8(3), Int8(1)) == 3 && throws(() -> ne(0, 5, 2))
    # a signed and an unsigned side
    @test le(-3, UInt(2)) == 6 && gt(3, UInt(1)) == 2 && ne(Int32(-1), UInt32(1), Int32(1)) == 2 && ne(UInt32(1), Int32(4), 0x00000001) == 3
    # a variable that changes its type
    @test gt(Int8(4), 0x01) == 3 && le(Int32(1), Int32(3)) == 3 && gt(0x05, 0x02) == 3
    @test halve(100) == 7 && halve(Int8(100)) == 7 && halve(0xc8) == 8 && down24(UInt24(5)) == 5
    @test popall([1, 2, 3]) == 3 && andalso([5, 6, 7], 6) == 2 && andalso([5, 6, 7], 0) == 4 && once_each(3) == 3
    @test_throws ArgumentError le(1.0, 3.0)
end
@testset "while, $opts" for opts in OPTIONS
    m = module_with(opts...)
    Core.eval(m, while_programs)
    Core.eval(m, run_while_programs)
end

@testset "@decreasing" begin
    decreasing(ex) = macroexpand(@__MODULE__, ex)
    @test_throws ArgumentError decreasing(:(Base.@decreasing n (for i in 1:3; end)))
    @test_throws ArgumentError decreasing(:(Base.@decreasing n))
    @test_throws ArgumentError decreasing(:(Base.@decreasing while true; end))
    @test_throws ArgumentError decreasing(:(Base.@decreasing while f(n); end))
    ex = Base.remove_linenums!(decreasing(:(Base.@decreasing n - i while i < n; i += 1; end)))
    @test string(ex) == "Base.@decreasing n - i while i < n\n    i += 1\nend"
    # The state is computed at the start of a round, so nothing can jump past that
    err = try
        Core.eval(Module(), :(function f(c, n)
            i = 0
            c && @goto behind
            Base.@decreasing n - i while i < n
                i += 1
                @label inside
                i += 1
            end
            return i
            @label behind
            @goto inside
        end))
    catch err; err; end
    @test occursin("cannot goto label", sprint(showerror, err)) && occursin("inside `@decreasing` loop", sprint(showerror, err))
    # out of it, and from one place in it to another one, it can
    within = Core.eval(Module(), :(function f(n)
        i = k = 0
        Base.@decreasing n - i while i < n
            i += 1
            @label again
            k += 1
            Base.@decreasing 3 - k % 3 while k % 3 != 0; k += 1; k > 100 && @goto out; end
            k % 2 == 0 && @goto again
        end
        @label out
        return (i, k)
    end))
    @test Base.invokelatest(within, 5) == (5, 27)
end

@testset "@decreasing at top level" begin
    m = Module()
    @test Core.eval(m, :(n = 3; Base.@decreasing n while n > 0; global n -= 1; end; n)) == 0
    @test_throws FuelError Core.eval(m, :(n = 3; Base.@decreasing n while n > 0; end; n))
    @test Core.eval(m, :(n = 3; Base.@decreasing while n + 0 > 0; global n -= 1; end; n)) == 0
    @test !any(name -> occursin("##", string(name)), names(m; all=true)) # its variables are no globals
end

const for_programs = quote
    const FuelError = Core.FuelError
    throws(f) = try f(); false catch e; e isa FuelError || rethrow(); true end

    function triangular(n)
        s = 0
        for i in 1:n
            for j in 1:i
                i * j % 7 == 3 && continue
                j > 50 && break
                s += j
            end
        end
        return s
    end
    function triangular_while(n)
        s = 0; i = 1
        while i <= n
            j = 1
            while j <= i
                if i * j % 7 != 3
                    j > 50 && break
                    s += j
                end
                j += 1
            end
            i += 1
        end
        return s
    end
    function find(r, x)
        for i in r
            i == x && return i
        end
        return nothing
    end
    function goto_out(n)
        for i in 1:n, j in 1:n
            i * j == 12 && @goto found
        end
        return nothing
        @label found
        return n
    end
    function goto_around(n) # a loop that is entered again and again
        k = s = 0
        @label again
        for i in 1:n
            s += i
        end
        k += 1
        k < 3 && @goto again
        return s
    end
    function goto_into(n) # the first round jumps into the body
        i = n; k = 0
        @goto inside
        while i > 0
            k += 1
            @label inside
            i -= 1
        end
        return k
    end
    function catching(n)
        s = 0
        for i in 1:n
            try
                isodd(i) && error("odd")
                s += i
            catch
                s += 100
            finally
                s += 1000
            end
        end
        return s
    end
    function leaving(n) # `break`, `continue` and `return` out of a `try`
        s = 0
        for i in 1:n
            try
                i == 2 && continue
                i == 5 && break
                i == 40 && return -1
            finally
                s += i
            end
        end
        return s
    end
    function around(n)
        try
            for i in 1:n
                i == 3 && throw(i)
            end
        catch e
            return e
        end
    end
    function closures(n)
        fs = Any[]
        for i in 1:n
            push!(fs, () -> i)
        end
        return [f() for f in fs]
    end
    paths(n) = n == 0 ? 1 : (s = 0; for i in 1:2; s += paths(n - 1); end; s)
    outer_i(n) = (i = 0; for outer i in 1:n; end; i)
    list(itr) = (s = []; for x in itr; push!(s, x); end; s)
    pairs_(v) = (s = 0; for (i, x) in enumerate(v), (j, y) in pairs(v); s += i * x + j * y; end; s)
    worklist(v) = (for x in v; x > 0 && push!(v, x - 1); end; v)
    vararg(xs...) = (s = 0; for x in xs; s += x; end; s)
    captured(n) = (s = 0; for i in 1:n; f = () -> (s += i); f(); end; s)

    struct Countdown; from::Int; end
    Base.iterate(c::Countdown, n=c.from) = n == 0 ? nothing : (n, n - 1)
    Base.measure(c::Countdown, n) = n
    struct Wrong; end # endless, and its measure is not one
    Base.iterate(::Wrong, i=1) = (i, i + 1)
    Base.measure(::Wrong, i) = unsigned(i)
    struct Undecided; end # says only now and then what is left
    Base.iterate(::Undecided, i=1) = i > 20 ? nothing : (i, i + 1)
    Base.measure(::Undecided, i) = i % 3 == 0 ? 20 - i : nothing
    struct Lexical; n::Int; end # two states
    Base.iterate(l::Lexical, (i, j)=(l.n, 1)) = i == 0 ? nothing : (i, j == 0 ? (i - 1, l.n) : (i, j - 1))
    Base.measure(l::Lexical, state) = state
    # as many packages write it: no type for the state, and more than two components
    struct Untyped; n::Int; end
    Base.iterate(u::Untyped) = u.n == 0 ? nothing : (u.n, u.n - 1)
    Base.iterate(u::Untyped, state) = state == 0 ? nothing : (state, state - 1)
    struct Three; end
    Base.iterate(::Three, i=1) = i > 3 ? nothing : (i, i + 1, "more")
    struct APair; end
    Base.iterate(::APair, i=1) = i > 3 ? nothing : i => i + 1
    # a range whose states are those of another one, so that `last(r) - state` would go around at 0
    struct Shifted <: AbstractUnitRange{Int}; parent::UnitRange{Int}; by::Int; end
    Base.first(s::Shifted) = first(s.parent) + s.by
    Base.last(s::Shifted) = last(s.parent) + s.by
    Base.iterate(s::Shifted, i...) = (y = iterate(s.parent, i...); y === nothing ? nothing : (y[1] + s.by, y[2]))
    rounds(itr, limit=1000) = (k = 0; for x in itr; k += 1; k > limit && return :limit; end; k)
    dynamic(itrs) = (s = 0; for itr in itrs; for x in itr; s += 1; end; end; s)
end
const run_for_programs = quote
    @test triangular(60) == triangular_while(60)
    @test find(1:10, 7) == 7 && find(1:0, 7) === nothing && find(UInt8(250):UInt8(255), 0x0a) === nothing
    @test find(typemin(Int):typemin(Int)+3, typemin(Int) + 2) == typemin(Int) + 2
    @test rounds(typemax(Int)-2:typemax(Int)) == 3 && rounds(typemin(Int8):typemax(Int8)) == 256 && rounds(0x00:0xff) == 256
    @test goto_out(4) == 4 && goto_out(3) === nothing && goto_around(3) == 18 && goto_into(4) == 3
    @test catching(4) == 4206 && leaving(9) == 15 && leaving(4) == 10 && around(5) == 3 && closures(3) == [1, 2, 3]
    @test paths(5) == 32 && outer_i(4) == 4 && captured(4) == 10
    @test list((1, "a", nothing)) == [1, "a", nothing] && list(()) == []
    @test pairs_([1, 2, 3]) == 84 && worklist([3]) == [3, 2, 1, 0] && vararg(1, 2, 3) == 6 && vararg() == 0
    @test rounds(Countdown(5)) == 5 && rounds(Countdown(0)) == 0 && rounds(Undecided()) == 20 && rounds(Lexical(3)) == 10
    @test throws(() -> rounds(Wrong()))
    @test rounds(Untyped(4)) == 4 && rounds(Three()) == 3 && rounds(APair()) == 3
    @test rounds(Shifted(1:3, -2)) == 3 && list(Shifted(1:3, -5)) == -4:-2
    @test dynamic(Any[1:3, (1, 2), [1], "ab", Countdown(2), Untyped(3), 1:2:5, Dict(1 => 2), 5]) == 3 + 2 + 1 + 2 + 2 + 3 + 3 + 1 + 1
    # iterators of Base, whose elements are what they are without the token
    for itr in Any[1:5, 5:1, Base.OneTo(3), Base.Slice(2:4), Base.IdentityUnitRange(-1:1), (1, 'a', 2.0), Memory{Int}(undef, 3) .= 1:3,
                   enumerate(3:5), enumerate([7, 8]), zip(1:3, 4:9), zip([1, 2, 3], 1:9), zip(1:3), zip(1:9, "ab", (1, 2, 3)), (i^2 for i in 1:4), (i^2 for i in [1, 2]),
                   Iterators.filter(iseven, 1:9), Iterators.filter(>(3), Iterators.filter(iseven, 1:9)), Iterators.filter(iseven, [1, 2, 4]),
                   Iterators.filter(iseven, enumerate(1:3) .|> first), zip(Iterators.filter(iseven, 1:9), 0x1:0x3), pairs((a=1, b=2)), pairs([1, 2]),
                   Iterators.reverse(1:3), 1:2:9, 10:-3:1, Dict(1 => 2), "abc", 3, 1.0:0.5:3.0]
        expected = []
        y = iterate(itr)
        while y !== nothing
            push!(expected, y[1])
            y = iterate(itr, y[2])
        end
        @test isequal(list(itr), expected)
    end
end
@testset "for, $opts" for opts in OPTIONS
    m = module_with(opts...)
    Core.eval(m, for_programs)
    Core.eval(m, run_for_programs)
end

# iterators of Base, and the number of their elements
const ITERATORS = Any[
    1:5 => 5, 5:1 => 0, typemin(Int):typemin(Int)+2 => 3, typemax(Int)-2:typemax(Int) => 3, 0x00:0xff => 256, Int128(1):Int128(3) => 3, Base.OneTo(3) => 3, Base.OneTo(0) => 0,
    eachindex([1, 2]) => 2, axes(zeros(2, 3), 2) => 3, keys([1, 2, 3]) => 3, LinearIndices((2, 3)) => 6, LinearIndices((0, 3)) => 0,
    CartesianIndices((4,)) => 4, CartesianIndices((3, 2)) => 6, CartesianIndices((3, 0)) => 0, CartesianIndices((2:3, 0:2, 2)) => 12, CartesianIndices((2, 1, 2, 3)) => 12,
    0.0:0.1:1.0 => 11, 1.0:0.1:0.0 => 0, LinRange(0.0, 1.0, 7) => 7, LinRange(0.0, 1.0, 0) => 0,
    (1, 2, 3) => 3, () => 0, (1, 2.0) => 2, (a=1, b=2) => 2, NamedTuple() => 0, (1 => 2) => 2, Core.svec(1, 2, 3) => 3, Core.svec() => 0, Memory{Int}(undef, 3) => 3,
    codeunits("abc") => 3, codeunits("") => 0, codeunits(SubString("abcd", 2, 3)) => 2,
    view([1, 2, 3, 4], 2:3) => 2, view([1, 2], 2:1) => 0, view(zeros(2, 3), :, 1:2) => 4, view(zeros(2, 3), 1:1, :) => 3, view([1, 2, 3], [3, 1]) => 2,
    pairs((1, 2)) => 2, pairs((a=1, b=2)) => 2, pairs([1, 2]) => 2, pairs(zeros(2, 2)) => 4, pairs(IndexCartesian(), zeros(2, 2)) => 4,
    enumerate(1:3) => 3, zip(1:3, [1, 2]) => 2, zip([1, 2, 3], 1:2) => 2, zip(1:3, (1, 2), 0x1:0x9) => 2,
    (2i for i in 1:3) => 3, (i for i in 1:5 if isodd(i)) => 3, (i * j for i in 1:3, j in 1:2) => 6, (i * j for i in 1:4 for j in 1:i) => 10, (i for i in 1:4 for j in 1:i-2 if j < 2) => 2,
    Iterators.filter(iseven, 1:9) => 4, Iterators.filter(>(3), Iterators.filter(iseven, 1:9)) => 3,
    Iterators.product(1:3, 1:2) => 6, Iterators.product(1:3, 1:0) => 0, Iterators.product(1:0, 1:3) => 0, Iterators.product(1:2, (1, 2), 0x1:0x3) => 12, Iterators.product(1:2, Iterators.product(1:2, 1:2)) => 8,
    Iterators.flatten((1:2, 1:0, 2:4)) => 5, Iterators.flatten((1:0, 1:0)) => 0, Iterators.cycle(1:3, 2) => 6, Iterators.cycle(1:0, 2) => 0,
    Iterators.take(1:9, 4) => 4, Iterators.take([1, 2, 3], 2) => 2, Iterators.take(Iterators.countfrom(1), 5) => 5, Iterators.repeated(1, 3) => 3, Iterators.repeated(1, 0) => 0,
    Iterators.drop(1:5, 2) => 3, Iterators.takewhile(<(3), 1:5) => 2, Iterators.dropwhile(<(3), 1:5) => 3, Iterators.rest(1:5, 2) => 3, Iterators.accumulate(+, 1:4) => 4,
    Iterators.reverse((1, 2, 3)) => 3, Iterators.reverse((a=1, b=2)) => 2]

@testset "the measure of $(repr(itr))" for (itr, n) in ITERATORS
    # If there is a next state, its measure is smaller. A loop asks for less, but `product` and
    # `flatten` make lists of the measures of others.
    function check_measures(itr)
        y = iterate(itr)
        previous = nothing
        rounds = 0
        while y !== nothing
            rounds += 1
            state = Base.measure(itr, y[2])
            state === nothing && return "no measure"
            Core.check_descent(state, previous)
            previous = state
            y = iterate(itr, y[2])
        end
        return rounds
    end
    @test check_measures(itr) == n
    rounds(itr) = (k = 0; for _ in itr; k += 1; end; k)
    @test rounds(itr) == n && Base.infer_effects(rounds, (typeof(itr),)).terminates
end

@testset "right loops do not throw" begin
    rounds(itr) = (k = 0; for _ in itr; k += 1; k > 99 && break; end; k)
    # parts of which the measures have several types, or that have one in some rounds only
    mixed(i) = isodd(i) ? (Int8(1):Int8(2)) : (1:2)
    or_vector(i) = isodd(i) ? (1:2) : [1, 2]
    for (itr, n) in Any[(x for j in 1:2 for i in 1:3 for x in mixed(i)) => 12, (x for j in 1:2 for i in 1:3 for x in (isodd(i) ? (1:2) : CartesianIndices((2, 2)))) => 16,
                        zip((x for i in 1:4 for x in or_vector(i)), 1:100) => 8, zip(1:100, (x for i in 1:4 for x in or_vector(i))) => 8,
                        Iterators.product((x for i in 1:3 for x in mixed(i)), 1:2) => 12, Iterators.flatten((1:2, Int8(1):Int8(2), (1, 2), [1])) => 7]
        @test rounds(itr) == n && length(Any[x for x in itr]) == n && length(collect(itr)) == n
    end
    # a view with states of its own
    array = Core.eval(Module(), quote
        struct FromTheEnd <: AbstractVector{Int}; n::Int; end
        Base.size(r::FromTheEnd) = (r.n,)
        Base.getindex(r::FromTheEnd, i::Int) = i
        Base.IndexStyle(::Type{FromTheEnd}) = IndexLinear()
        Base.iterate(v::SubArray{Int,1,FromTheEnd}, i::Int=length(v)) = i < 1 ? nothing : (v[i], i - 1)
        FromTheEnd(6)
    end)
    @test Base.invokelatest(rounds, Base.invokelatest(view, array, 2:5)) == 4
end

# What the error holds is not kept alive by the compiled code that throws it
@testset "the error is the one that was thrown" begin
    struct NeverSmaller; n::Int; end
    Base.iterate(b::NeverSmaller, i=0) = i < b.n ? (i, i + 1) : nothing
    Base.measure(b::NeverSmaller, i) = (i, 1.0)
    run(b) = (s = 0; for x in b; s += x; end; s)
    keep = Any[]
    @test all(1:10^5) do _
        e = try; run(NeverSmaller(5)); catch e; e; end
        push!(keep, e)
        length(keep) > 1000 && empty!(keep)
        e.state === (2, 1.0) && e.previous === (1, 1.0)
    end
end

@testset "loops in functions that are called with constants" begin
    function flagged(flag, n, x, c)
        s = last = 0
        for k in 1:n
            s += last
            if flag
                last = c
            else
                last = k
            end
        end
        return s
    end
    @test ((n, c, p, wrong, z) -> flagged(true, n, 0, c))(3, 10, 20, 30, 40) == 20
    function two_loops(m, n)
        s = u = 0
        for i in 1:n
            s = 7
        end
        for k in 1:m
            u += k
            m == 1 && break
            s += 0
        end
        return s + u
    end
    @test (n -> two_loops(1, n))(3) == 8
    nested(k, n) = (x = nothing; for i in 1:n; x = (x, k); end; x)
    @test (n -> nested(1, n))(3) == (((nothing, 1), 1), 1)
    # a loop that does not repeat, since its body throws
    function throws_first(x, n, d)
        Base.@decreasing 100 - n while n < 100
            n += div(x, d)
            x = 3
        end
        return n
    end
    throws_first(n, verbose::Bool) = (verbose && println(n); throws_first(3, n, 0))
    @test map(n -> 2throws_first(n, false), [200]) == [400]
    # branches and values behind a loop that are known then
    @inline function try_after(n, check)
        s = 0
        for i in 1:n
            s += i
            s > 100 && return 0
        end
        if check
            try
                return div(7, s)
            catch
                return -1
            end
        end
        return s
    end
    @test map(n -> try_after(n, false), [3]) == [6]
    @inline function assigned_in_try(x, n)
        y = 0
        for i in 1:n
            y ⊻= i
        end
        v = 0
        try
            v = x
            div(1, y)
        catch
        end
        return v
    end
    @test (n -> assigned_in_try(41, n))(0) == 41
    type_after(flag, n) = (for i in 1:n; n -= 1; end; (flag ? 1 : "a", n))
    @test Base.infer_return_type(n -> type_after(true, n), (Int,)) === Tuple{Int,Int}
    @noinline refuse_one(k) = k == 1 ? throw(DomainError(k)) : k
    @inline function throws_after(flag, n, c)
        s = 0
        for i in 1:n
            s += i
        end
        k = flag ? 1 : 2
        x = c == 1 || c == 2 ? refuse_one(k) : 3c
        for i in 1:3
            s += i
        end
        return x, s
    end
    ref = Ref(0)
    throws_after(n, c) = (ref[] = n; throws_after(true, n, c))
    @test (throws_after(3, 5), 0) == ((15, 12), 0)
    @test_throws DomainError(1) throws_after(3, 1)
end

@testset "for at top level" begin
    @test Core.eval(Module(), :(s = 0; for i in 1:3; global s += i; end; s)) == 6
end

@testset "what inference concludes" begin
    sum_to(n) = (s = 0; for i in 1:n; s += i; end; s)
    @test terminates(sum_to, (Int,)) && has_token(sum_to, (Int,))
    stuck(n) = (Base.@decreasing n while n > 0; end; n)
    @test_throws FuelError (() -> stuck(3))()
    # a call that is not used is removed, and one with constants is evaluated
    if OPTIMIZES
        @test foldable(sum_to, (Int,)) && foldable(stuck, (Int,))
        @test only(code_typed(n -> (sum_to(n); n), (Int,)))[1].code == Any[Return(Core.Argument(2))]
        @test only(code_typed(() -> sum_to(1000), ()))[1].code == Any[Return(500500)]
        @test only(code_typed(() -> stuck(3), ()))[2] === Union{}
    end
    loop(itr) = (s = 0; for i in itr; s += 1; end; s)
    for T in (UnitRange{Int}, UnitRange{UInt8}, UnitRange{Int128}, Base.OneTo{Int}, Base.Slice{UnitRange{Int}}, NTuple{4,Int}, Tuple{Int,Float64}, Tuple{Vararg{Int}}, Memory{Int},
              typeof(enumerate(1:2)), Base.Generator{UnitRange{Int},typeof(identity)}, typeof(enumerate(enumerate((1, 2)))),
              typeof(Iterators.filter(iseven, 1:2)), typeof(Iterators.filter(iseven, Iterators.filter(iseven, 1:2))),
              typeof(zip(1:2, [1, 2])), typeof(zip([1, 2], 1:2)))
        @test terminates(loop, (T,))
    end
    for T in (Vector{Int}, Set{Int}, String, UnitRange{BigInt}, AbstractUnitRange{Int}, Any, typeof(zip([1], [2])), typeof(enumerate([1])),
              Iterators.Cycle{UnitRange{Int}}, typeof(Iterators.repeated(1)), typeof(Iterators.countfrom(1)))
        @test !terminates(loop, (T,))
    end
    # reductions and comprehensions, whose loops are in Base
    @test terminates(n -> [i^2 for i in 1:n], (Int,)) && terminates(n -> [i * j for i in 1:n, j in 1:2], (Int,))
    @test terminates(n -> sum(i^2 for i in 1:n), (Int,)) && terminates(n -> any(>(3), 1:n), (Int,)) && terminates(t -> foldl(-, t), (NTuple{40,Int},))
    # semi-concrete evaluation of the loop sees that there is an element
    OPTIMIZES && @test all(f -> Base.infer_effects(f, (Tuple{Int},)).nothrow, (findmin, findmax, argmin, argmax))
    # `@simd`
    function simd(v)
        s = 0.0
        @simd for i in eachindex(v)
            s += @inbounds v[i]
        end
        return s
    end
    @test terminates(simd, (Vector{Float64},)) && terminates(simd, (Matrix{Float64},))

    eachindex_(v) = (s = 0.0; for i in eachindex(v); s += v[i]; end; s)
    @test terminates(eachindex_, (Vector{Float64},))
    # without a measure nothing is left of the token
    @test !any(x -> Meta.isexpr(x, :call) && x.args[1] == GlobalRef(Core, :check_descent), only(code_typed(loop, (Vector{Int},)))[1].code)

    below(n) = (i = 0; Base.@decreasing n - i while i < n; i += 1; end; i)
    @test terminates(below, (Int,))
    unknown(n) = (Base.@decreasing nothing while n > 0; n -= 1; end; n)
    @test !terminates(unknown, (Int,)) && Base.infer_effects(unknown, (Int,)).nothrow
    # a token of the outer loop does not help the inner one, nor the other way round
    inner(n) = (for i in 1:n; while coin(); end; end; n)
    @test !terminates(inner, (Int,))
    outer(n) = (while coin(); for i in 1:n; end; end; n)
    @test !terminates(outer, (Int,))
end

# The other lowering (JuliaLowering is the default, but Base itself is lowered by this one)
if get(ENV, "JULIA_USE_FLISP_LOWERING", "") != "true"
    @testset "flisp lowering" begin
        cmd = addenv(`$(Base.julia_cmd()) --startup-file=no --depwarn=error $(@__FILE__)`, "JULIA_USE_FLISP_LOWERING" => "true")
        @test success(pipeline(cmd; stdout, stderr))
    end
end

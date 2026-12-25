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
    # the token of somebody else changes, and nobody refuels it at compile time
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

# The other lowering (JuliaLowering is the default, but Base itself is lowered by this one)
if get(ENV, "JULIA_USE_FLISP_LOWERING", "") != "true"
    @testset "flisp lowering" begin
        cmd = addenv(`$(Base.julia_cmd()) --startup-file=no --depwarn=error $(@__FILE__)`, "JULIA_USE_FLISP_LOWERING" => "true")
        @test success(pipeline(cmd; stdout, stderr))
    end
end

# This file is a part of Julia. License is MIT: https://julialang.org/license

# Random programs whose outcomes in RCJulia mode have to be the same under each engine, and,
# where the mode completes, the same as in ordinary Julia.
#
#   julia test/rcjulia_fuzz.jl [options]           this process
#   julia test/rcjulia_fuzz.jl --jobs=N [options]  N processes, which are restarted when they crash
#
#   --seeds=1:1000   one program each
#   --loops          programs with loops, too
#   --no-native      do not compare with ordinary Julia
#   --no-redefine    do not redefine functions and compare the old and the new world
#   --show           print each program and its outcomes
#   --time=SECONDS   stop after that time
#
# What differs is made smaller and printed as a program that can be run.

isdefined(Main, :RCJuliaEngines) || @eval Main include("testhelpers/RCJuliaEngines.jl")

module RCJuliaFuzz

using Random
using ..Main.RCJuliaEngines
using ..Main.RCJuliaEngines: outcome_in

# What the programs use. They are evaluated in modules of their own that import these names.
module Prelude
    export FBox, FCons, FNil, FMut, FErr, FPair, FPartial, checked_index, A_MUT, A_GLOBAL, A_CONST, A_CONST_F, A_CONST_T, A_VECTOR, small,
           id, id_noinline, id_opaque, float_bits, with_sign
    struct FBox; a::Int; b::Any; end
    struct FNil end
    struct FCons; head::Any; tail::Union{FCons,FNil}; end
    struct FPair{A,B}; a::A; b::B; end
    struct FPartial; a::Int; b::Int; c::Any; FPartial(a) = new(a); FPartial(a, b) = new(a, b); end # not all fields
    mutable struct FMut; x::Any; end
    struct FErr <: Exception; a::Any; end
    const A_MUT = FMut(1)
    global A_GLOBAL::Int = 1
    const A_CONST = 3
    const A_CONST_F = 0.1
    const A_CONST_T = (1, 2.5, :a)
    const A_VECTOR = [1, 2, 3]
    small(n) = n & 3        # bounds how often something is repeated; the shrinker leaves it alone
    @inline id(x) = x
    @noinline id_noinline(x) = x
    @inline checked_index(t, i) = (@boundscheck 1 <= i <= 2 || throw(BoundsError(t, i)); getfield(t, i, true))
    id_opaque(x) = Base.compilerbarrier(:type, x)
    # which NaN an operation returns is not specified, so do not look at its bits
    float_bits(x) = isnan(x) ? 0 : reinterpret(Int, x)
    with_sign(x, y) = isnan(y) ? x : copysign(x, y)
end

mutable struct Gen
    rng::Xoshiro
    loops::Bool
    functions::Vector{Any}      # what later functions are: (name, parameter types, result type, kind)
    self::Any                   # the function that is being written, if it is recursive
    recursions::Int             # how many more recursive calls it may have
    calls::Int                  # the same for calls of other functions
    vars::Vector{Tuple{Symbol,Symbol}}
    counter::Int
    native::Bool                # whether ordinary Julia has to have the same outcome
    wild::Float64               # how often something goes wrong on purpose
    size::Int                   # how many functions there are
    in_loop::Bool
end

pick(g::Gen, xs) = xs[rand(g.rng, 1:length(xs))]
chance(g::Gen, p) = rand(g.rng) < p
fresh(g::Gen, s=:v) = Symbol(s, g.counter += 1)

const TYPES = (:Int, :Int, :Int, :Float, :Bool, :Tuple, :Box, :List, :Maybe, :Any)
const JULIA_TYPE = Dict(:Int => :Int, :Float => :Float64, :Bool => :Bool, :Tuple => :(Tuple{Int,Int}), :Box => :FBox,
                        :List => :(Union{FCons,FNil}), :Maybe => :(Union{Int,Nothing}), :Any => :Any, :Function => :Any)

function literal(g::Gen, t::Symbol)
    t === :Int && return pick(g, (0, 1, -1, 2, 3, 5, 64, typemax(Int), typemin(Int), :A_CONST))
    t === :Float && return pick(g, (0.0, -0.0, 1.0, 0.1, 1.5, -2.5, 1e308, 5e-324, Inf, NaN, :A_CONST_F))
    t === :Bool && return chance(g, 0.5)
    t === :Tuple && return :(($(literal(g, :Int)), $(literal(g, :Int))))
    t === :Box && return :(FBox($(literal(g, :Int)), $(literal(g, :Any))))
    t === :List && return pick(g, (:(FNil()), :(FCons(1, FNil())), :(FCons(2, FCons(1, FNil())))))
    t === :Maybe && return pick(g, (nothing, literal(g, :Int)))
    chance(g, 0.4) && return literal(g, pick(g, (:Int, :Int, :Float, :Bool, :Tuple, :List)))
    return pick(g, (nothing, QuoteNode(:a), "s", :Int, :(Tuple{Int}), :(()), :A_CONST_T, :(Val(1)), :(FBox(1, 2)), :(FPair(1, 2.0))))
end

variables(g::Gen, t::Symbol) = [v for (v, s) in g.vars if s === t || (t === :Maybe && s === :Int) || (t === :Any && s !== :Function)]

# An operation that the mode refuses. All of them are harmless in ordinary Julia.
trap_expr(g::Gen) = pick(g, (:A_GLOBAL, :(A_MUT.x), :(setfield!(A_MUT, :x, 1)), :(Ref(1)[]), :(FMut(1)), :(Core.current_scope()),
    :(ccall(:jl_ver_major, Cint, ())), :(length(A_VECTOR)), :(A_VECTOR[1]), :(isdefined(A_MUT, :x)), :(isdefinedglobal(Prelude, :A_GLOBAL)),
    :(tuple(A_VECTOR...)), :(Core.Intrinsics.have_fma(Float64)), :(Memory{Int}(undef, 1)), :(objectid(1)), :(invokelatest(id, 1)),
    :(invoke(id, Tuple{Any}, 1)), :(setglobal!(Prelude, :A_GLOBAL, 1)), :(rethrow()), :(Expr(:call))))

function call_expr(g::Gen, t::Symbol, depth::Int)
    if g.size > 0 && g.calls > 0 && chance(g, g.wild / 4)
        # any function, also one that calls this one, with any arguments
        g.calls -= 1
        call = Expr(:call, Symbol(:f, rand(g.rng, 1:g.size)), (expr(g, pick(g, TYPES), depth - 1) for _ in 1:rand(g.rng, 1:3))...)
        return t === :Any ? call : :($call::$(JULIA_TYPE[t]))
    end
    candidates = [f for f in g.functions if f[3] === t || t === :Any]
    (isempty(candidates) || g.calls <= 0) && return literal(g, t)
    g.calls -= 1
    (name, params, _, kind) = pick(g, candidates)
    args = Any[]
    for (i, p) in enumerate(params)
        if i == 1 && kind === :recursive
            push!(args, :(small($(expr(g, :Int, depth - 1)))))
        elseif chance(g, g.wild / 3) # an argument of another type
            push!(args, expr(g, :Any, depth - 1))
        else
            push!(args, expr(g, p, depth - 1))
        end
    end
    kind === :val && (args[1] = :(Val(small($(args[1])))))
    # by a nested call of the mode, in the world before the functions are changed
    kind in (:plain, :recursive, :dispatch) && chance(g, 0.06) && return :(Core._rcjulia_call(WORLD, $name, $(args...)))
    kind === :keyword && return Expr(:call, name, Expr(:parameters, Expr(:kw, :k, pop!(args))), args...)
    kind === :vararg && chance(g, 0.4) && return Expr(:call, name, args[1:end-1]..., Expr(:..., expr(g, :Tuple, depth - 1)))
    return Expr(:call, name, args...)
end

function recursive_call(g::Gen, depth::Int)
    g.recursions -= 1
    (name, params, _, kind) = g.self
    first_arg = chance(g, g.wild) ? pick(g, (:n, :(n + 1), :(n - 2), :(small(n - 1)), :(div(n, 2)))) : :(n - 1)
    saved = g.calls, g.recursions
    rest = Any[expr(g, p, min(depth - 1, 1)) for p in params[2:end]]
    return Expr(:call, name, first_arg, rest...)
end

function expr(g::Gen, t::Symbol, depth::Int)
    vars = variables(g, t)
    (depth <= 0 || chance(g, 0.15)) && return !isempty(vars) && chance(g, 0.8) ? pick(g, vars) : literal(g, t)
    e(s, d=depth - 1) = expr(g, s, d)
    r = rand(g.rng)
    if r < 0.05 && g.self !== nothing && g.recursions > 0 && (t === g.self[3] || t === :Any)
        return recursive_call(g, depth)
    elseif r < 0.15
        return call_expr(g, t, depth)
    elseif r < 0.21
        return :($(e(:Bool)) ? $(e(t)) : $(e(t)))
    elseif r < 0.24
        return :(ifelse($(e(:Bool)), $(e(t)), $(e(t))))
    elseif r < 0.28
        return try_expr(g, t, depth)
    elseif r < 0.31
        return Expr(:let, Expr(:block), block(g, t, depth - 1))
    elseif r < 0.34
        return :($(pick(g, (:id, :id_noinline, :id_opaque)))($(e(t))))
    elseif r < 0.34 + g.wild / 8
        return :($(e(:Any))::$(JULIA_TYPE[t]))
    elseif r < 0.36 + g.wild / 8
        return Expr(:block, chance(g, g.wild / 2) ? trap_expr(g) : e(:Any), e(t))
    elseif r < 0.38 + g.wild / 8
        return :(first(($(e(t)), $(e(:Any)))))
    elseif r < 0.40 + g.wild / 8
        x = fresh(g, :x)
        t2 = pick(g, TYPES)
        arg = e(t2)
        push!(g.vars, (x, t2))
        body = e(t)
        filter!(v -> v[1] !== x, g.vars)
        return :(($x -> $body)($arg))
    end
    if t === :Int
        k = rand(g.rng, 1:27)
        k <= 7 && return Expr(:call, pick(g, (:+, :-, :*, :+, :-, :&, :|, :xor, :min, :max)), e(:Int), e(:Int))
        k <= 9 && return Expr(:call, pick(g, (:div, :rem, :mod, :fld)), e(:Int), e(:Int))
        k == 10 && return Expr(:call, pick(g, (:<<, :>>, :>>>)), e(:Int), e(:Int))
        k == 11 && return Expr(:call, pick(g, (:abs, :-, :~, :sign, :count_ones, :leading_zeros, :bswap)), e(:Int))
        k <= 13 && return :($(e(:Tuple))[$(chance(g, 0.7) ? pick(g, (1, 2)) : e(:Int))])
        k == 14 && return :($(e(:Box)).a)
        k == 15 && return Expr(:call, pick(g, (:(Base.checked_add), :(Base.checked_mul), :(Base.checked_sub))), e(:Int), e(:Int))
        k == 16 && return :(Int($(e(pick(g, (:Bool, :Float, :Any))))))
        k == 17 && return :(nfields($(e(:Any))))
        k == 18 && (m = fresh(g, :m); return :(let $m = $(e(:Maybe)); $m === nothing ? $(e(:Int)) : $m; end))
        if k == 19
            chance(g, 0.5) && return :(float_bits(0.0 + $(e(:Int))))
            g.native = false # the bits of a NaN are not specified
            return :(float_bits($(e(:Float))))
        end
        if k == 20
            g.native = false # what it gives outside of the range is not specified
            return :(unsafe_trunc(Int, $(e(:Float))))
        end
        k == 21 && return :(convert(Int, $(e(pick(g, (:Maybe, :Any, :Float))))))
        k == 22 && return :(Int($(Expr(:call, pick(g, (:+, :-, :*)), :($(e(:Int)) % $(pick(g, (:Int8, :UInt8, :Int16, :UInt32)))), pick(g, (:(Int8(100)), 0x0f))))))
        k == 23 && return :((widemul($(e(:Int)), $(e(:Int))) >> $(pick(g, (0, 1, 64, 127, 200)))) % Int)
        if k == 24
            g.native = false # out of bounds, ordinary Julia has undefined behavior
            i = chance(g, 0.5) ? pick(g, (0, 1, 2, 3)) : e(:Int)
            return pick(g, (:(getfield($(e(:Tuple)), $i, false)), :(@inbounds $(e(:Tuple))[$i]), :(@inbounds checked_index($(e(:Tuple)), $i))))
        elseif k == 25
            g.native = false # what is not set may be anything
            return pick(g, (:(FPartial($(e(:Int))).b), :(let p = FPartial($(e(:Int))); p === FPartial(p.a) ? 1 : 2; end), :(FPartial($(e(:Int)), 1).b)))
        end
        return :(+(map(x -> $(e(:Int)), $(e(:Tuple)))...))
    elseif t === :Float
        k = rand(g.rng, 1:16)
        k <= 6 && return Expr(:call, pick(g, (:+, :-, :*, :/)), e(:Float), e(:Float))
        k == 7 && return :(Float64($(e(pick(g, (:Int, :Int, :Bool, :Any))))))
        k == 8 && return Expr(:call, pick(g, (:min, :max)), e(:Float), e(:Float))
        k == 9 && return Expr(:call, pick(g, (:abs, :-, :(Core.Intrinsics.sqrt_llvm), :(Core.Intrinsics.floor_llvm), :(Core.Intrinsics.rint_llvm))), e(:Float))
        k == 10 && return :(Float64(Float32($(e(:Float)))))
        k == 11 && return :(reinterpret(Float64, $(e(:Int))))
        k == 12 && return :(Float64(Float16($(e(:Float)))))
        if k == 13 || k == 14
            g.native = false # which rounding ordinary Julia uses is not specified
            return k == 13 ? :(muladd($(e(:Float)), $(e(:Float)), $(e(:Float)))) : :(exp($(e(:Float))))
        end
        k == 15 && return :(Float64($(Expr(:call, pick(g, (:+, :*, :/)), :(Float32($(e(:Float)))), :(Float32($(e(:Float))))))))
        return :(with_sign($(e(:Float)), $(e(:Float))))
    elseif t === :Bool
        k = rand(g.rng, 1:12)
        k <= 3 && return Expr(:call, pick(g, (:<, :<=, :(==), :!=, :isless)), e(:Int), e(:Int))
        k <= 5 && return Expr(:call, pick(g, (:<, :<=, :(==), :!=, :isless, :isequal)), e(:Float), e(:Float))
        k <= 7 && return :($(e(:Any)) === $(e(:Any)))
        k == 8 && return :($(e(:Any)) isa $(pick(g, (:Int, :Float64, :Nothing, :FBox, :Tuple, :(Union{Int,Symbol}), :Type, :Exception))))
        k == 9 && return Expr(pick(g, (:&&, :||)), e(:Bool), e(:Bool))
        k == 10 && return :(!$(e(:Bool)))
        k == 11 && return :(isdefined($(e(:Any)), $(pick(g, (1, 2, QuoteNode(:a))))))
        return Expr(:call, pick(g, (:iseven, :isodd)), e(:Int))
    elseif t === :Tuple
        k = rand(g.rng, 1:6)
        k <= 3 && return :(($(e(:Int)), $(e(:Int))))
        k == 4 && return :(map(+, $(e(:Tuple)), $(e(:Tuple))))
        k == 5 && return :(reverse($(e(:Tuple))))
        return :(divrem($(e(:Int)), $(e(:Int))))
    elseif t === :Box
        return :(FBox($(e(pick(g, (:Int, :Int, :Int, :Float)))), $(e(:Any))))
    elseif t === :List
        chance(g, 0.3) && return (l = fresh(g, :l); :(let $l = $(e(:List)); $l isa FNil ? $l : $l.tail; end))
        return :(FCons($(e(:Any)), $(e(:List))))
    elseif t === :Maybe
        return chance(g, 0.3) ? nothing : e(:Int)
    end
    k = rand(g.rng, 1:13)
    k == 13 && return :(FPartial($(e(:Int)), $(e(:Int))).c) # undefined
    k == 1 && return :($(e(:Box)).b)
    k == 2 && return :(typeof($(e(:Any))))
    k == 3 && return :(FPair($(e(:Any)), $(e(:Any))))
    k == 4 && return :(getfield($(e(:Any)), $(pick(g, (1, 2, QuoteNode(:a))))))
    k == 5 && return :((a=$(e(:Any)), b=$(e(:Any))))
    k == 6 && return :(promote($(e(:Int)), $(e(:Float))))
    k == 7 && return :(map(x -> $(e(:Any)), $(e(:Tuple))))
    k == 8 && return :(tuple($(e(:Tuple))..., $(e(:Any))))
    k == 9 && return :(typejoin(typeof($(e(:Any))), typeof($(e(:Any)))))
    return e(pick(g, TYPES))
end

throw_expr(g::Gen, depth::Int) = pick(g, (:(throw(FErr($(expr(g, :Any, depth - 1))))), :(throw(DomainError($(expr(g, :Int, depth - 1))))),
                                          :(error("e")), :(div(1, 0)), :(throw($(literal(g, :Any))))))

function try_expr(g::Gen, t::Symbol, depth::Int)
    body = block(g, t, depth - 1)
    n = length(g.vars)
    var = chance(g, 0.6) ? fresh(g, :e) : false
    var === false || push!(g.vars, (var, :Any))
    handler = chance(g, 0.15) ? Expr(:block, :(rethrow())) :
              var !== false && chance(g, 0.4) ? :($var isa $(pick(g, (:DivideError, :FErr, :BoundsError, :MethodError, :InexactError, :TypeError))) ?
                                                  $(expr(g, t, depth - 1)) : $(chance(g, 0.5) ? :(rethrow()) : expr(g, t, depth - 1))) :
              block(g, t, depth - 1)
    resize!(g.vars, n)
    k = rand(g.rng)
    k < 0.7 && return Expr(:try, body, var, handler)
    finalizer = Expr(:block, chance(g, g.wild / 3) ? throw_expr(g, 1) : expr(g, :Any, 1))
    k < 0.8 && return Expr(:try, body, false, false, finalizer)
    k < 0.9 && return Expr(:try, body, var, handler, finalizer)
    return Expr(:try, body, var, handler, false, block(g, t, depth - 1))
end

function loop_stmt(g::Gen, depth::Int)
    i = fresh(g, :i)
    saved, g.in_loop = g.in_loop, true
    n = length(g.vars)
    calls = (g.calls, g.recursions)
    g.calls, g.recursions = min(g.calls, 1), 0
    push!(g.vars, (i, :Int))
    inner() = [statement(g, depth - 1) for _ in 1:rand(g.rng, 1:2)]
    step = chance(g, g.wild) ? pick(g, (:($i = $i), :($i += 1), :($i = $(expr(g, :Int, 1))), nothing)) : :($i -= 1)
    k = rand(g.rng, 1:4)
    loop = if k == 1
        Expr(:block, :($i = small($(expr(g, :Int, 1)))), Expr(:while, :($i > 0), Expr(:block, inner()..., step)))
    elseif k == 2
        Expr(:block, :($i = small($(expr(g, :Int, 1)))), Expr(:while, true, Expr(:block, :($i <= 0 && break), step, inner()...)))
    elseif k == 3
        Expr(:for, :($i = $(pick(g, (:(small($(expr(g, :Int, 1))):-1:1), :(1:small($(expr(g, :Int, 1)))))))), Expr(:block, inner()...))
    else
        Expr(:for, :($i = $(expr(g, :Tuple, 1))), Expr(:block, inner()...))
    end
    resize!(g.vars, n)
    g.in_loop = saved
    g.calls, g.recursions = min(calls[1], g.calls), calls[2]
    return loop
end

function statement(g::Gen, depth::Int)
    g.loops && depth > 0 && chance(g, g.in_loop ? 0.1 : 0.2) && return loop_stmt(g, depth)
    r = rand(g.rng)
    if g.in_loop && r < 0.12
        return Expr(:&&, expr(g, :Bool, 1), Expr(pick(g, (:break, :continue))))
    elseif r < 0.4
        t = pick(g, TYPES)
        value = expr(g, t, depth)
        v = fresh(g)
        g.in_loop || push!(g.vars, (v, t)) # a variable from inside of a loop is not there after it
        return :($v = $value)
    elseif r < 0.55 && any(v -> v[2] !== :Function && startswith(string(v[1]), "v"), g.vars)
        (v, t) = pick(g, [v for v in g.vars if v[2] !== :Function && startswith(string(v[1]), "v")])
        assign = :($v = $(expr(g, t, depth)))
        return chance(g, 0.5) ? Expr(:if, expr(g, :Bool, depth - 1), Expr(:block, assign)) : assign
    elseif r < 0.55 + g.wild / 4
        return Expr(:&&, expr(g, :Bool, depth - 1), throw_expr(g, depth))
    elseif r < 0.55 + g.wild / 2
        trap = trap_expr(g)
        return chance(g, 0.6) ? Expr(:&&, expr(g, :Bool, depth - 1), Expr(:block, trap)) : trap
    elseif r < 0.60 + g.wild / 2
        return Expr(:&&, expr(g, :Bool, depth - 1), Expr(:return, expr(g, g.self === nothing ? :Any : g.self[3], depth - 1)))
    end
    return expr(g, :Any, depth) # not used
end

function block(g::Gen, t::Symbol, depth::Int)
    n = length(g.vars)
    stmts = Any[statement(g, depth) for _ in 1:rand(g.rng, 0:2)]
    result = expr(g, t, depth)
    resize!(g.vars, n) # what was assigned in a branch need not be there after it
    return Expr(:block, stmts..., result)
end

const KINDS = (:plain, :plain, :plain, :recursive, :recursive, :dispatch, :keyword, :vararg, :val, :generated)

# One or more definitions of the function `name`, which calls only itself and those in `g.functions`
function definition!(g::Gen, name::Symbol, kind::Symbol, params::Vector{Symbol}, result::Symbol)
    names = [Symbol(:p, i) for i in eachindex(params)]
    typed(i) = chance(g, 0.6) ? :($(names[i])::$(JULIA_TYPE[params[i]])) : names[i]
    g.vars = collect(Tuple{Symbol,Symbol}, zip(names, params))
    g.calls, g.recursions, g.self = 2, 0, nothing
    depth = rand(g.rng, 1:3)
    defs = Any[]
    if kind === :recursive
        names[1] = :n
        g.vars[1] = (:n, :Int)
        g.self, g.recursions = (name, params, result, kind), 1 + chance(g, 0.4)
        base = block(g, result, 1)
        step = block(g, result, depth)
        while g.recursions > 0 && chance(g, 0.8) # expressions seldom get one by themselves
            call = recursive_call(g, 2)
            v = fresh(g)
            step = Expr(:block, :($v = $call), pick(g, (step, :($v), Expr(:block, step, v))))
        end
        push!(defs, Expr(:(=), Expr(:call, name, names[1], (typed(i) for i in 2:length(params))...), :(n <= 0 ? $base : $step)))
    elseif kind === :dispatch
        for T in unique(rand(g.rng, [:Int, :Float64, :FBox, :(Union{Int,Nothing}), :(Tuple{Any,Vararg}), :Any], 3))
            g.calls = 1
            g.vars = collect(Tuple{Symbol,Symbol}, zip(names, params))
            g.vars[1] = (names[1], T === :Int ? :Int : T === :Float64 ? :Float : T === :FBox ? :Box : :Any)
            push!(defs, Expr(:(=), Expr(:call, name, :($(names[1])::$T), names[2:end]...), block(g, result, depth)))
        end
    elseif kind === :keyword
        body = block(g, result, depth)
        body = replace_symbol(body, names[end], :k)
        push!(defs, Expr(:(=), Expr(:call, name, Expr(:parameters, Expr(:kw, :k, literal(g, params[end]))), (typed(i) for i in 1:length(params)-1)...), body))
    elseif kind === :vararg
        g.vars[end] = (names[end], :Any)
        push!(defs, Expr(:(=), Expr(:call, name, (typed(i) for i in 1:length(params)-1)..., Expr(:..., names[end])), block(g, result, depth)))
    elseif kind === :val
        names[1] = :N
        g.vars[1] = (:N, :Int)
        push!(defs, Expr(:(=), Expr(:where, Expr(:call, name, :(::Val{N}), (typed(i) for i in 2:length(params))...), :N), block(g, result, depth)))
    elseif kind === :generated
        body = block(g, result, min(depth, 2))
        push!(defs, :(@generated $(Expr(:call, name, names...)) = $(QuoteNode(body))))
    else
        push!(defs, Expr(:(=), Expr(:call, name, (typed(i) for i in eachindex(params))...), block(g, result, depth)))
    end
    for i in eachindex(defs)
        kind === :generated && continue
        r = rand(g.rng)
        r < 0.2 && (defs[i] = :(@inline $(defs[i])))
        0.2 < r < 0.35 && (defs[i] = :(@noinline $(defs[i])))
        if r > 1 - g.wild / 6 # a promise that need not be true
            defs[i] = :(Base.@assume_effects $(QuoteNode(pick(g, (:total, :foldable, :removable, :nothrow, :terminates_globally)))) $(defs[i]))
            g.native = false
        end
    end
    return defs
end
replace_symbol(e, a, b) = e === a ? b : e isa Expr ? Expr(e.head, map(x -> replace_symbol(x, a, b), e.args)...) : e

struct Program
    defs::Vector{Any}
    args::Vector{Tuple}
    native::Bool
    change::Vector{Any} # definitions that replace some of those above
end

const INTS = (0, 1, 2, 3, 7, -1, typemax(Int))
const FLOATS = (0.0, 1.5, -0.0, 0.1, NaN, 1e300)
const ANYS = (1, 2.5, nothing, :a, "s", (1, 2), Prelude.FBox(1, 2), Prelude.FCons(1, Prelude.FNil()), Int, Val(1), missing)

function generate(seed::Integer; loops::Bool=false)
    g = Gen(Xoshiro(seed), loops, Any[], nothing, 0, 0, [], 0, true, 0.0, 0, false)
    g.wild = pick(g, (0.02, 0.1, 0.3))
    if chance(g, 0.05)
        return deep_program(g)
    end
    defs = Any[]
    n = g.size = rand(g.rng, 1:5)
    for i in n:-1:1
        kind = pick(g, KINDS)
        params = Symbol[pick(g, TYPES) for _ in 1:rand(g.rng, 1:3)]
        kind in (:recursive, :val) && (params[1] = :Int)
        result = pick(g, TYPES)
        name = Symbol(:f, i)
        prepend!(defs, definition!(g, name, kind, params, result))
        push!(g.functions, (name, params, result, kind))
    end
    # by which function a definition can be replaced later, with the same callees
    main = definition!(g, :main, :plain, [:Int, :Float, :Any], pick(g, TYPES))
    append!(defs, main)
    change = Any[]
    if chance(g, 0.5)
        k = rand(g.rng, 1:length(g.functions))
        (name, params, result, kind) = g.functions[k]
        g.functions = g.functions[1:k-1]
        change = definition!(g, name, kind, params, result)
    end
    args = Tuple[(pick(g, INTS), pick(g, FLOATS), pick(g, ANYS)) for _ in 1:8]
    return Program(defs, args, g.native, change)
end

# Recursion whose depth is near to the cap on frames
function deep_program(g::Gen)
    leaf = pick(g, (:(0), :(id(0)), :(id_noinline(0)), :(x + 1), :(div(1, x)), :(throw(x)), :(Core.current_scope()), :((id(1); 0)), :(first((x, id(x))))))
    call = pick(g, (:(f1(n - 1, x)), :(f2(n, x)), :(id(f1(n - 1, x))), :(f1(n - 1, id(x))), :(1 + f1(n - 1, x)), :((f1(n - 1, x); x)),
                    :(try f1(n - 1, x) catch; 5 end), :(try f1(n - 1, x) finally id(1) end), :(f1((n - 1, x)...)), :(map(y -> f1(n - 1, y), (x,))),
                    :(let y = f1(n - 1, x); y end)))
    test = pick(g, (:(n == 0), :(Core.Intrinsics.eq_int(n, 0)), :(n <= 0), :(n === 0)))
    inline = pick(g, (Symbol("@inline"), Symbol("@noinline"), nothing))
    mark(e) = inline === nothing ? e : Expr(:macrocall, inline, LineNumberNode(1), e)
    defs = Any[mark(:(f1(n, x) = $test ? $leaf : $call)), mark(:(f2(n, x) = f1(n - 1, x))), :(main(n, x, y) = f1(n, x))]
    args = Tuple[(n, pick(g, (0, 1, 2)), 0) for n in unique([rand(g.rng, 330:335), rand(g.rng, 495:501), 994:1001..., 10^5])]
    return Program(defs, args, true, Any[:(f2(n, x) = id(f1(n - 1, id(x))))])
end

################################################################################################

struct Difference
    kind::Symbol # which pair of runs
    args::Tuple
    runs::Vector{Pair{String,Outcome}}
end

quiet(f) = redirect_stderr(f, devnull)

function load(defs)
    m = Module(:Fuzz)
    Core.eval(m, :(using ..RCJuliaFuzz.Prelude))
    Core.eval(m, :(const Prelude = $Prelude))
    foreach(d -> Core.eval(m, d), defs)
    Core.eval(m, :(const WORLD = $(Base.get_world_counter()))) # they are all defined there, but not this name
    return m
end

"like `same_outcome`, but one NaN is as good as another, and so is the text of an error message"
function same_as_native(mode::Outcome, native::Outcome)
    mode.kind === native.kind || return false
    return loosely(mode.value, native.value)
end
function loosely(@nospecialize(a), @nospecialize(b), depth=0)
    a === b && return true
    typeof(a) === typeof(b) || return false
    a isa Float64 && return isnan(a) && isnan(b)
    a isa Function && return false
    # a condition that is not a Bool: the compiler has another word for the place, :typeassert for :if
    a isa TypeError && return a.expected === b.expected && loosely(a.got, b.got, depth + 1)
    n = nfields(a)
    (n == 0 || depth > 50 || a isa Union{Type,Module,Symbol,String}) && return same_value(a, b)
    return all(i -> isdefined(a, i) == isdefined(b, i) && (!isdefined(a, i) || loosely(getfield(a, i), getfield(b, i), depth + 1)), 1:n)
end

struct Unusable <: Exception; e::Any; end

"the first difference between two runs of the program that have to have the same outcome, or nothing"
function difference(p::Program; native::Bool=true, redefine::Bool=true, first_mode::Int=0, log=nothing, stats=nothing)
    m = try load(p.defs) catch e; throw(Unusable(e)) end
    main = invokelatest(getglobal, m, :main)
    world = Base.get_world_counter()
    modes = has_switch ? [0, 1, 1, 0] : [0, 0]
    first_mode == 0 || (modes = circshift(modes, first_mode))
    name(mode) = mode == 0 ? "interpreted" : "compiled"
    references = Outcome[]
    for args in p.args
        # ordinary Julia comes last, if at all, since the program may not end there
        runs = Pair{String,Outcome}[name(mode) => with_engine(() -> outcome_in(world, main, args...), mode) for mode in modes]
        reference = runs[findfirst(==(0), modes)][2]
        push!(references, reference)
        log === nothing || println(log, "  ", args, ": ", describe(reference))
        stats === nothing || (stats[reference.kind === :trap ? reference.value : reference.kind] = get(stats, reference.kind === :trap ? reference.value : reference.kind, 0) + 1)
        for r in runs
            same_outcome(r[2], reference) || return Difference(:engines, args, runs)
        end
        if native && p.native && reference.kind !== :trap && !involves_machine(reference)
            got = native_outcome(main, args...)
            same_as_native(reference, got) || return Difference(:native, args, [runs; "ordinary Julia" => got])
        end
    end
    if redefine && !isempty(p.change)
        try foreach(d -> Core.eval(m, d), p.change) catch e; throw(Unusable(e)) end
        later = Base.get_world_counter()
        for (args, before) in zip(p.args, references)
            runs = Pair{String,Outcome}["$(name(mode)), after the change" => with_engine(() -> outcome_in(later, main, args...), mode) for mode in modes]
            reference = runs[findfirst(==(0), modes)][2]
            all(r -> same_outcome(r[2], reference), runs) || return Difference(:engines_after, args, runs)
            old = Pair{String,Outcome}["$(name(mode)), after the change, in the old world" => with_engine(() -> outcome_in(world, main, args...), mode) for mode in modes]
            # A name that was not defined is backdated when it gets defined: the old world sees it, today.
            # Only the shrinker makes such programs.
            undefined = before.kind === :throws && before.value isa UndefVarError
            undefined || all(r -> same_outcome(r[2], before), old) || return Difference(:old_world, args, ["before the change" => before; old])
            if native && p.native && reference.kind !== :trap && !involves_machine(reference)
                got = native_outcome(main, args...)
                same_as_native(reference, got) || return Difference(:native_after, args, [runs; "ordinary Julia" => got])
            end
        end
    end
    return nothing
end
involves_machine(o::Outcome) = o.kind === :throws && o.value isa Union{StackOverflowError,OutOfMemoryError}

################################################################################################
# Making programs smaller

function smaller(e)
    e isa Expr || return e === 0 || e === nothing || e isa Union{LineNumberNode,Symbol} ? Any[] : Any[0]
    e.head === :call && e.args[1] === :small && return Any[0, 1, 2, 3]
    out = Any[]
    e.head in (:call, :block, :if, :tuple, :try, :let, :&&, :||, :while, :for, :(::), :curly, :., :ref, :new, :...) && append!(out, (0, 1, nothing))
    start = e.head === :call ? 2 : 1
    for a in e.args[start:end]
        a isa Union{Expr,Symbol,Number} && !(a isa Bool) && !(a isa Expr && a.head in (:parameters, :kw, :..., :(=), :break, :continue)) && push!(out, a)
    end
    if e.head === :block
        for i in eachindex(e.args)
            length(e.args) > 1 && push!(out, Expr(:block, deleteat!(copy(e.args), i)...))
        end
    elseif e.head === :-> || e.head === :while || e.head === :for || e.head === :(=)
        out = Any[]
    elseif e.head === :try && length(e.args) > 3
        push!(out, Expr(:try, e.args[1:3]...))
    end
    return out
end
# all programs that come from replacing one expression in the body of `e`
function variants(e, path=true)
    out = Any[]
    e isa Expr || return smaller(e)
    if e.head === :macrocall
        push!(out, e.args[end])
        for v in variants(e.args[end]); push!(out, Expr(:macrocall, e.args[1:end-1]..., v)); end
        return out
    elseif e.head === :(=) && Meta.isexpr(e.args[1], (:call, :where))
        return Any[Expr(:(=), e.args[1], v) for v in variants(e.args[2])]
    end
    append!(out, smaller(e))
    for i in eachindex(e.args)
        (e.head === :call && i == 1) || (e.head in (:(=), :->, :kw) && i == 1) || (e.head === :try && i == 2) || (e.head === :curly) && continue
        (e.head === :call && i == 1) && continue
        (e.head in (:(=), :->, :kw) && i == 1) && continue
        (e.head === :try && i == 2) && continue
        a = e.args[i]
        a isa QuoteNode && a.value isa Expr && (append!(out, (Expr(e.head, setindex!(copy(e.args), QuoteNode(v), i)...) for v in variants(a.value))); continue)
        for v in variants(a)
            push!(out, Expr(e.head, setindex!(copy(e.args), v, i)...))
        end
    end
    return out
end
weight(e) = e isa Expr ? 1 + sum(weight, e.args; init=0) : e isa QuoteNode ? 1 + weight(e.value) : e === 0 || e === nothing ? 1 : 2

function shrink(p::Program, d::Difference, options; seconds=60)
    stop = time() + seconds
    p = Program(p.defs, [d.args], p.native, d.kind in (:engines, :native) ? Any[] : p.change)
    still(q) = try
        r = difference(q; options...)
        r !== nothing && r.kind === d.kind ? r : nothing
    catch
        nothing
    end
    r = still(p)
    r === nothing && return p, d # it needs what ran before
    d = r
    progress = true
    while progress && time() < stop
        progress = false
        for part in (:defs, :change), i in length(getfield(p, part)):-1:1
            with(list) = part === :defs ? Program(list, p.args, p.native, p.change) : Program(p.defs, p.args, p.native, list)
            old = getfield(p, part)
            i > length(old) && continue
            candidates = Any[with(deleteat!(copy(old), i))]
            for v in sort!(variants(old[i]); by=weight)
                weight(v) < weight(old[i]) && push!(candidates, with(setindex!(copy(old), v, i)))
            end
            for q in candidates
                time() < stop || break
                r = still(q)
                r === nothing && continue
                p, d, progress = q, r, true
                break
            end
        end
    end
    return p, d
end

function report(io::IO, seed, p::Program, d::Difference)
    println(io, "="^20, " seed $seed: ", d.kind)
    for e in p.defs
        println(io, "    ", replace(string(Base.remove_linenums!(deepcopy(e))), "\n" => "\n    "))
    end
    isempty(p.change) || println(io, "    # the change")
    for e in p.change
        println(io, "    ", replace(string(Base.remove_linenums!(deepcopy(e))), "\n" => "\n    "))
    end
    println(io, "    main", d.args)
    for (name, o) in d.runs
        println(io, "  ", rpad(name, 20), " ", describe(o))
    end
    flush(io)
end

function fuzz(seeds; loops=false, native=true, redefine=true, show=false, seconds=Inf, current=nothing, io=stdout)
    options = (; native, redefine)
    stats = Dict{Symbol,Int}()
    found, unusable, count = 0, 0, 0
    calls, errors = compiled_calls(), compiler_errors()
    stop = time() + seconds
    for seed in seeds
        time() < stop || break
        current === nothing || write(current, string(seed))
        count += 1
        p = generate(seed; loops)
        show && foreach(e -> println(io, Base.remove_linenums!(deepcopy(e))), p.defs)
        d = try
            difference(p; options..., first_mode=seed % 3, log=show ? io : nothing, stats)
        catch e
            e isa Unusable || rethrow()
            show && println(io, "unusable: seed $seed: ", first(sprint(showerror, e.e), 300))
            unusable += 1
            nothing
        end
        if compiler_errors() != errors
            # the interpreter ran what could not be compiled, so there is no difference to be seen
            errors = compiler_errors()
            found += 1
            println(io, "="^20, " seed $seed: the compiler failed")
        end
        d === nothing && continue
        found += 1
        q, e = shrink(p, d, (; options..., first_mode=seed % 3))
        report(io, seed, q, e)
    end
    current === nothing || write(current, "done")
    return (; programs=count, found, unusable, compiled=Int(compiled_calls() - calls), stats)
end

function main(args)
    option(name, default) = (i = findfirst(startswith("--$name="), args); i === nothing ? default : args[i][length(name)+4:end])
    flag(name) = "--$name" in args
    lo, hi = parse.(Int, split(option("seeds", "1:1000"), ":"))
    jobs = parse(Int, option("jobs", "1"))
    if jobs == 1
        println("engines: ", engine_report(), "; loops: ", has_loops ? "run" : "always trap")
        file = option("current", "")
        r = fuzz(lo:hi; loops=flag("loops"), native=!flag("no-native"), redefine=!flag("no-redefine"), show=flag("show"),
                 seconds=parse(Float64, option("time", "Inf")), current=isempty(file) ? nothing : file)
        println("programs $(r.programs), differences $(r.found), unusable $(r.unusable), compiled calls $(r.compiled)")
        println("outcomes ", join(("$k $v" for (k, v) in sort!(collect(r.stats); by=x -> -x[2])), ", "))
        return r.found == 0 ? 0 : 1
    end
    others = filter(a -> !startswith(a, "--jobs=") && !startswith(a, "--seeds="), args)
    # a process keeps all of its programs, so each gets only so many
    stop = time() + parse(Float64, option("time", "Inf"))
    results = asyncmap(lo:500:hi; ntasks=jobs) do from
        to = min(from + 499, hi)
        text = IOBuffer()
        crashed = 0
        while from <= to && time() < stop
            mktemp() do file, _
                out = IOBuffer()
                p = run(pipeline(ignorestatus(`$(Base.julia_cmd()) --startup-file=no $(@__FILE__) --seeds=$from:$to --current=$file $others`); stdout=out, stderr=out))
                s = String(take!(out))
                state = read(file, String)
                if state == "done"
                    write(text, s)
                    from = to + 1
                else
                    crashed += 1
                    println(text, "="^20, " seed $state: THE PROCESS ENDED (", p.exitcode, ", signal ", p.termsignal, ")\n", last(s, 3000))
                    from = something(tryparse(Int, state), to) + 1
                end
            end
        end
        s = String(take!(text))
        foreach(l -> startswith(l, r"engines: |programs |outcomes ") || isempty(l) || println(l), split(s, '\n'))
        flush(stdout)
        s, crashed
    end
    programs, found, unusable, compiled = 0, 0, 0, 0
    stats = Dict{String,Int}()
    for (s, _) in results
        for l in split(s, '\n')
            if (m = match(r"^programs (\d+), differences (\d+), unusable (\d+), compiled calls (\d+)", l)) !== nothing
                programs += parse(Int, m[1]); found += parse(Int, m[2]); unusable += parse(Int, m[3]); compiled += parse(Int, m[4])
            elseif startswith(l, "outcomes ")
                for kv in split(chopprefix(l, "outcomes "), ", "; keepempty=false)
                    k, v = split(kv, ' ')
                    stats[k] = get(stats, k, 0) + parse(Int, v)
                end
            end
        end
    end
    println("engines: ", engine_report(), "; loops: ", has_loops ? "run" : "always trap")
    println("programs $programs, differences $found, unusable $unusable, crashes $(sum(last, results)), compiled calls $compiled")
    println("outcomes ", join(("$k $v" for (k, v) in sort!(collect(stats); by=x -> -x[2])), ", "))
    return found == 0 && sum(last, results) == 0 ? 0 : 1
end

end # module

if abspath(PROGRAM_FILE) == @__FILE__
    exit(RCJuliaFuzz.main(ARGS))
end

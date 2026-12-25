# This file is a part of Julia. License is MIT: https://julialang.org/license

#=
Loop tokens
===========

`%t = Expr(:fueltoken)` makes an object that a loop needs to go on, `tok = Core.refuel(tok, state)`
moves it on to a new one, or throws unless `state` is smaller than that of the last `refuel`, and
`goto h if not tok` jumps back, which uses up the fuel of `tok`, or throws. See the comment at
`jl_f_refuel` in builtins.c for why such a loop ends: the jump throws unless this call made the token by
a statement in front of `h`. So inference does not need to know where the token of a jump comes from.

It looks for that only to make the code fast. Nothing but this function knows the token of an ordinary
loop (see `private_loop_tokens`). So nobody can see what `refuel` does to the old token, and
`convert_loop_tokens!` puts the last state in the place of the token when inference is done. The other
tokens stay objects.
=#

is_fueltoken_def(code::Vector{Any}, pc::Int) = 1 ≤ pc ≤ length(code) && isexpr(code[pc], :fueltoken)

# Whether a jump back on a condition of the type `T` can be one on a loop token. The conditions of `if`
# and `while` are not concerned, since these jump forwards.
may_be_fueltoken(@nospecialize(T)) = hasintersect(widenconst(T), Core.FuelToken)

"""
    private_loop_tokens(code::Vector{Any}, cfg::CFG, nargs::Int, unreachable::BitSet)

Find the loop tokens of which nothing remains but the last state (or return `nothing`). This is what a
loop is lowered to. Such a token is held by one variable `S`, after

    %t = Expr(:fueltoken)
    S = %t

in the same block, without another use of `%t`, and nothing else is ever done with `S` but
- `S = Core.refuel(S, state)`, where the `state` cannot throw,
- `goto h if not S`, where `h` stands behind `%t`, but not behind the jump, and with such a `refuel` in
  front of it in the same block.
So there is no other way to the old token, whose fuel and state have moved, and each jump has fuel.
"""
function private_loop_tokens(code::Vector{Any}, cfg::CFG, nargs::Int, unreachable::BitSet)
    slots = makers = nothing # the variables, each with the statement that makes its token, or 0 if there is another use
    for pc = 1:length(code)
        pc in unreachable && continue
        stmt = code[pc]
        isexpr(stmt, :(=), 2) || continue
        S, t = stmt.args
        isa(S, SlotNumber) && isa(t, SSAValue) && is_fueltoken_def(code, t.id) || continue
        slots === nothing && (slots = IdDict{Int,Int}(); makers = IdDict{Int,Int}())
        is_ok = S.id > nargs && !haskey(slots, S.id) && !haskey(makers, t.id) &&
            t.id < pc && block_for_inst(cfg, t.id) == block_for_inst(cfg, pc)
        haskey(makers, t.id) && (slots[makers[t.id]] = 0)
        slots[S.id] = is_ok ? t.id : 0
        makers[t.id] = S.id
    end
    slots === nothing && return nothing
    for pc = 1:length(code)
        pc in unreachable && continue
        stmt = code[pc]
        if isexpr(stmt, :(=), 2) && (S = stmt.args[1]; isa(S, SlotNumber)) && haskey(slots, S.id)
            rhs = stmt.args[2]
            if is_refuel_of(rhs, S.id)
                mark_token_uses!(slots, makers, (rhs::Expr).args[3]) # the state can be a token, too
            elseif !(isa(rhs, SSAValue) && haskey(makers, rhs.id))
                slots[S.id] = 0
                mark_token_uses!(slots, makers, rhs)
            end
        elseif isa(stmt, GotoIfNot) && (S = stmt.cond; isa(S, SlotNumber)) && haskey(slots, S.id)
            slots[S.id] < stmt.dest ≤ pc && has_fuel_in_block(code, cfg, S.id, pc) || (slots[S.id] = 0)
        elseif !isa(stmt, NewvarNode)
            mark_token_uses!(slots, makers, stmt)
        end
    end
    found = Int[]
    stmts = BitSet()
    for (S, t) in slots
        t == 0 && continue
        push!(found, S)
        push!(stmts, t)
    end
    isempty(found) && return nothing
    for pc = 1:length(code)
        stmt = code[pc]
        S = isexpr(stmt, :(=), 2) ? stmt.args[1] : isa(stmt, GotoIfNot) ? stmt.cond : nothing
        isa(S, SlotNumber) && get(slots, S.id, 0) != 0 && push!(stmts, pc)
    end
    return PrivateLoopTokens(found, stmts)
end

# Whether `ex` is `Core.refuel(S, state)`, where the state cannot throw
function is_refuel_of(@nospecialize(ex), slot::Int)
    isexpr(ex, :call, 3) || return false
    f, tok, state = ex.args
    f === Core.refuel || (isa(f, GlobalRef) && f.name === :refuel && f.mod === Core) || return false
    isa(tok, SlotNumber) && tok.id == slot || return false
    return isa(state, SSAValue) || !(isa(state, Expr) || isa(state, SlotNumber) || isa(state, Argument) || isa(state, GlobalRef))
end

function has_fuel_in_block(code::Vector{Any}, cfg::CFG, slot::Int, jump::Int)
    for pc = (jump - 1):-1:first(cfg.blocks[block_for_inst(cfg, jump)].stmts)
        stmt = code[pc]
        if isexpr(stmt, :(=), 2)
            lhs = stmt.args[1]
            isa(lhs, SlotNumber) && lhs.id == slot && return is_refuel_of(stmt.args[2], slot)
        elseif isa(stmt, NewvarNode)
            stmt.slot.id == slot && return false
        end
    end
    return false
end

# Another use of a token, or of its variable, in `x`
function mark_token_uses!(slots::IdDict{Int,Int}, makers::IdDict{Int,Int}, @nospecialize(x))
    if isa(x, SlotNumber)
        haskey(slots, x.id) && (slots[x.id] = 0)
    elseif isa(x, SSAValue)
        haskey(makers, x.id) && (slots[makers[x.id]] = 0)
    elseif isa(x, Expr)
        for a in x.args
            mark_token_uses!(slots, makers, a)
        end
    elseif isa(x, GotoIfNot)
        mark_token_uses!(slots, makers, x.cond)
    elseif isa(x, ReturnNode) || isa(x, PiNode) || isa(x, UpsilonNode)
        isdefined(x, :val) && mark_token_uses!(slots, makers, x.val)
    elseif isa(x, EnterNode)
        isdefined(x, :scope) && mark_token_uses!(slots, makers, x.scope)
    elseif isa(x, PhiNode) || isa(x, PhiCNode)
        for i in 1:length(x.values)
            isassigned(x.values, i) && mark_token_uses!(slots, makers, x.values[i])
        end
    end
    return nothing
end

"""
    convert_loop_tokens!(ci::CodeInfo, sv::OptimizationState) -> insertions::Union{Nothing,IdDict{Int,Vector{Any}}}

Lower the loop tokens in inferred code, so that the optimizer does not have to know them.

The variable of a private token gets the last state instead: `S = %t` becomes `S = nothing`,
`S = Core.refuel(S, state)` becomes `S = Core.check_descent(state, S)`, and the jump is a plain one.

The other tokens stay objects. What names the call and the statements of its code becomes a call of the
runtime with these as numbers, because the optimizer moves statements and inlines functions: an inlined
callee has a variable of its own for its number, and what it counts is the statements before that.
Some of this has to be inserted before the statements with the indices in `insertions`, as
a list of statements, each with its type and its effects.
"""
function convert_loop_tokens!(ci::CodeInfo, sv::OptimizationState)
    code = ci.code
    is_concerned = false
    for pc = 1:length(code)
        pc in sv.unreachable && continue
        stmt = code[pc]
        if isexpr(stmt, :(=), 2) ? isexpr(stmt.args[2], :fueltoken) : isexpr(stmt, :fueltoken)
            is_concerned = true
        elseif isa(stmt, GotoIfNot)
            is_concerned = has_flag(ci.ssaflags[pc], IR_FLAG_USEFUEL)
        end
        is_concerned && break
    end
    is_concerned || return nothing
    private = private_loop_tokens(code, sv.cfg, Int(ci.nargs), sv.unreachable)
    private === nothing || convert_private_loop_tokens!(ci, sv, private)
    insertions = frame = nothing
    for pc = 1:length(code)
        pc in sv.unreachable && continue
        stmt = code[pc]
        ex = isexpr(stmt, :(=), 2) ? stmt.args[2] : stmt
        if isexpr(ex, :fueltoken)
            frame === nothing && (frame = add_slot!(ci, sv, LOOP_FRAME_NAME, UInt64, false))
            before = Any[Expr(:(=), frame, runtime_call(:jl_fuel_frame, UInt64, svec(UInt64), frame)),
                         UInt64, Effects(EFFECTS_TOTAL; consistent=ALWAYS_FALSE)]
            make = runtime_call(:jl_new_fueltoken, Any, svec(UInt64, UInt), frame, UInt(pc))
            code[pc] = ex === stmt ? make : Expr(:(=), stmt.args[1], make)
        elseif isa(stmt, GotoIfNot) && has_flag(ci.ssaflags[pc], IR_FLAG_USEFUEL)
            condt = argextype(stmt.cond, ci, sv.sptypes, sv.slottypes) # for a variable, all that it ever holds
            frame === nothing && (frame = add_slot!(ci, sv, LOOP_FRAME_NAME, UInt64, false))
            use = runtime_call(:jl_usefuel, Bool, svec(Any, UInt64, UInt), stmt.cond, frame, UInt(stmt.dest))
            effects = Effects(EFFECTS_THROWS; consistent=ALWAYS_FALSE, effect_free=ALWAYS_FALSE, inaccessiblememonly=ALWAYS_FALSE)
            if hasintersect(widenconst(condt), Bool) && !(pc + 1 in sv.unreachable)
                cond = add_slot!(ci, sv, LOOP_CONDITION_NAME, Bool, true)
                before = Any[Expr(:(=), cond, use), Bool, effects]
                code[pc] = GotoIfNot(cond, stmt.dest)
                ci.ssaflags[pc] &= ~IR_FLAG_USEFUEL
            else
                before = Any[use, Bool, effects]
                always_jump!(ci, sv, pc, stmt.dest)
            end
        else
            continue
        end
        insertions === nothing && (insertions = IdDict{Int,Vector{Any}}())
        insertions[pc] = before
    end
    return insertions
end

function convert_private_loop_tokens!(ci::CodeInfo, sv::OptimizationState, private::PrivateLoopTokens)
    code = ci.code
    ssavaluetypes = ci.ssavaluetypes::Vector{Any}
    statetypes = Any[Nothing for _ = 1:length(private.slots)]
    for pc in private.stmts
        pc in sv.unreachable && continue
        stmt = code[pc]
        if isexpr(stmt, :fueltoken)
            code[pc] = nothing
            ssavaluetypes[pc] = Nothing
            continue
        elseif isa(stmt, GotoIfNot)
            ssavaluetypes[pc] === Bottom || always_jump!(ci, sv, pc, stmt.dest)
            continue
        end
        S, rhs = (stmt::Expr).args
        if isexpr(rhs, :call)
            state = rhs.args[3]
            typ = widenconst(argextype(state, ci, sv.sptypes, sv.slottypes))
            i = findfirst(==((S::SlotNumber).id), private.slots)::Int
            statetypes[i] = tmerge(statetypes[i], typ)
            code[pc] = Expr(:(=), S, Expr(:call, GlobalRef(Core, :check_descent), state, S))
            # if this is `Bottom`, then the state is always `nothing`
            ssavaluetypes[pc] === Bottom || (ssavaluetypes[pc] = argextype(state, ci, sv.sptypes, sv.slottypes))
        else
            code[pc] = Expr(:(=), S, nothing)
            ssavaluetypes[pc] = Nothing
        end
    end
    for i = 1:length(private.slots)
        slot, typ = private.slots[i], statetypes[i]
        sv.slottypes[slot] = typ
        for state in sv.bb_states
            state === nothing && continue
            vt = state.vartable[slot]
            vt.typ === Bottom || (state.vartable[slot] = VarState(typ, vt.ssadef, vt.undef))
        end
    end
    return nothing
end

# No edge remains that is never taken
function always_jump!(ci::CodeInfo, sv::OptimizationState, pc::Int, dest::Int)
    block = block_for_inst(sv.cfg, pc)
    if block < length(sv.cfg.blocks) && block_for_inst(sv.cfg, dest) != block + 1
        cfg_delete_edge!(sv.cfg, block, block + 1)
    end
    ci.code[pc] = GotoNode(dest)
    ci.ssaflags[pc] = (ci.ssaflags[pc] & ~IR_FLAG_USEFUEL) | IR_FLAG_NOTHROW
    return nothing
end

runtime_call(name::Symbol, @nospecialize(rt), argtypes::SimpleVector, @nospecialize(args...)) =
    Expr(:foreigncall, Expr(:tuple, QuoteNode(name)), rt, argtypes, 0, QuoteNode(:ccall), args...)

# The number of the call that runs, and whether a jump back is not taken
const LOOP_FRAME_NAME = Symbol("#loop frame#")
const LOOP_CONDITION_NAME = Symbol("#loop condition#")

# A variable that is not `undef` is 0 when the function is entered (see `construct_ssa!`)
function add_slot!(ci::CodeInfo, sv::OptimizationState, name::Symbol, @nospecialize(typ), undef::Bool)
    ci.slotnames = push!(copy(ci.slotnames), name)
    ci.slotflags = push!(copy(ci.slotflags), 0x00)
    push!(sv.slottypes, typ)
    for state in sv.bb_states
        state === nothing || push!(state.vartable, VarState(undef ? Bottom : typ, typemin(Int), undef))
    end
    return SlotNumber(length(ci.slotflags))
end

# This file is a part of Julia. License is MIT: https://julialang.org/license

# Showing that the state of a loop goes down
#
# A loop that is known to end hands a state to `Core.check_descent` in each round, which throws
# unless it is smaller than that of the round before (see looptokens.jl):
#
#     %21 = φ (#10 => nothing, #15 => %36)
#     %36 = Core.check_descent(%24, %21)
#
# This file shows for ordinary loops that it never throws, so that it can be deleted, and the loop
# is what it would be without it.
#
# What is claimed here has to hold for all inputs, wrap-around included: a program from which a
# check was deleted wrongly runs on where it should have thrown. So everything rests on
#
#   1. the equations of the IR: each value is what its statement computes from its operands,
#   2. the branches that control has passed,
#   3. one rule of arithmetic, `is_refuted` below,
#
# and on nothing that a type or a function promises (a `StepRange` may have a `stop` that its step
# never hits, as far as this file is concerned). The answer to everything else is "no".
#
# How: let `h` be the head of the loop. We write the state of a round in terms of the values that
# the phi nodes of `h` had in the round BEFORE, by putting in what came around the back edge.
# Then both states speak about the same values, at the same moment, and so do the branches that
# were passed in both rounds. What remains is a question about numbers modulo 2^n.

const DescentInt = Union{Int8,Int16,Int32,Int64,Int128,UInt8,UInt16,UInt32,UInt64,UInt128}

# --- Numbers ---

# A sum of multiples of atoms (indices of `Descent.atoms`) and a constant, modulo `mask + 1`. The
# terms are sorted by atom, and no coefficient is zero. An atom stands for its low bits, if it has
# more than `mask`.
struct LinearSum
    terms::Vector{Pair{Int,UInt128}}
    constant::UInt128
    mask::UInt128
end

LinearSum(constant::UInt128, mask::UInt128) = LinearSum(Pair{Int,UInt128}[], constant & mask, mask)
LinearSum(atom::Int, mask::UInt128) = LinearSum(Pair{Int,UInt128}[Pair{Int,UInt128}(atom, UInt128(1))], UInt128(0), mask)

# a + factor * b
function sum_add(a::LinearSum, b::LinearSum, factor::UInt128)
    mask = a.mask
    terms = Pair{Int,UInt128}[]
    i = j = 1
    while i <= length(a.terms) || j <= length(b.terms)
        if j > length(b.terms) || (i <= length(a.terms) && a.terms[i].first < b.terms[j].first)
            push!(terms, a.terms[i])
            i += 1
            continue
        end
        atom = b.terms[j].first
        coef = b.terms[j].second * factor
        if i <= length(a.terms) && a.terms[i].first == atom
            coef += a.terms[i].second
            i += 1
        end
        j += 1
        coef &= mask
        iszero(coef) || push!(terms, Pair{Int,UInt128}(atom, coef))
    end
    return LinearSum(terms, (a.constant + b.constant * factor) & mask, mask)
end
sum_sub(a::LinearSum, b::LinearSum) = sum_add(a, b, a.mask) # the mask is -1
sum_shift(a::LinearSum, by::UInt128) = LinearSum(a.terms, (a.constant + by) & a.mask, a.mask)
sum_constant(a::LinearSum) = isempty(a.terms) ? a.constant : nothing

function same_terms(a::Vector{Pair{Int,UInt128}}, b::Vector{Pair{Int,UInt128}})
    length(a) == length(b) || return false
    for i = 1:length(a)
        a[i].first == b[i].first && a[i].second == b[i].second || return false
    end
    return true
end
same_sum(a::LinearSum, b::LinearSum) = a.mask == b.mask && a.constant == b.constant && same_terms(a.terms, b.terms)

# `low ≤ high`, as unsigned numbers. In other words: `low + (high - low) == high` for the natural
# numbers that these three sums stand for, without wrap-around. This is all that is ever used.
struct SumOrder
    low::LinearSum
    high::LinearSum
end

# A sum is ±key + offset, where the key is a sum without a constant
struct SumKey
    key::Int # 0: there are no terms
    negated::Bool
    offset::UInt128
end

mutable struct SumRanges
    const keys::Vector{Vector{Pair{Int,UInt128}}}
    const masks::Vector{UInt128}
    # What each key can be: `from, from + 1, …, from + extent`, modulo `mask + 1`
    const from::Vector{UInt128}
    const extent::Vector{UInt128}
    changed::Bool
end
SumRanges() = SumRanges(Vector{Pair{Int,UInt128}}[], UInt128[], UInt128[], UInt128[], false)

function sum_key!(R::SumRanges, a::LinearSum)
    (; terms, mask) = a
    isempty(terms) && return SumKey(0, false, a.constant)
    negated = terms[1].second > ((mask >> 1) + UInt128(1))
    if negated
        terms = Pair{Int,UInt128}[Pair{Int,UInt128}(t.first, (-t.second) & mask) for t in terms]
    end
    for i = 1:length(R.keys)
        R.masks[i] == mask && same_terms(R.keys[i], terms) && return SumKey(i, negated, a.constant)
    end
    push!(R.keys, terms)
    push!(R.masks, mask)
    push!(R.from, UInt128(0))
    push!(R.extent, mask)
    return SumKey(length(R.keys), negated, a.constant)
end

# The smallest and the largest number that `k` can be
function key_bounds(R::SumRanges, k::SumKey, mask::UInt128)
    k.key == 0 && return Pair{UInt128,UInt128}(k.offset, k.offset)
    from, extent = R.from[k.key], R.extent[k.key]
    k.negated && (from = (-(from + extent)) & mask)
    from = (from + k.offset) & mask
    extent > mask - from && return Pair{UInt128,UInt128}(UInt128(0), mask) # it goes around
    return Pair{UInt128,UInt128}(from, from + extent)
end

# Add that `k` is one of `low, …, high`. Returns whether that is impossible.
function key_restrict!(R::SumRanges, k::SumKey, low::UInt128, high::UInt128, mask::UInt128)
    low > high && return true
    k.key == 0 && return !(low ≤ k.offset ≤ high)
    extent = high - low
    extent == mask && return false
    from = (low - k.offset) & mask
    k.negated && (from = (-(from + extent)) & mask)
    # Intersect 0:s with r:(r+extent), after moving both by the old `from`
    s = R.extent[k.key]
    r = (from - R.from[k.key]) & mask
    around = extent > mask - r
    if around && r ≤ s
        # It has two parts. Stay with the smaller of the two that are given.
        if extent < s
            R.from[k.key], R.extent[k.key] = from, extent
            R.changed = true
        end
    elseif around
        t = min(s, extent - (mask - r) - UInt128(1))
        t == s && return false
        R.extent[k.key] = t
        R.changed = true
    else
        r > s && return true
        t = min(s, r + extent) - r
        iszero(r) && t == s && return false
        R.from[k.key], R.extent[k.key] = (R.from[k.key] + r) & mask, t
        R.changed = true
    end
    return false
end

"""
    is_refuted(facts...) -> Bool

Whether the `facts` cannot all be true, for any values of the atoms. Each fact `low ≤ high` is the
equation `low + step == high` for natural numbers. We narrow what the three can be, one fact at a
time, until one of them can be nothing.
"""
function is_refuted(factlists::Vector{Vector{SumOrder}})
    R = SumRanges()
    eqs = Tuple{SumKey,SumKey,SumKey,UInt128}[]
    for facts in factlists, fact in facts
        low, step, high = sum_key!(R, fact.low), sum_key!(R, sum_sub(fact.high, fact.low)), sum_key!(R, fact.high)
        for eq in eqs
            # a ≤ b and b ≤ a
            eq[1] === high && eq[3] === low && eq[4] === fact.low.mask || continue
            key_restrict!(R, step, UInt128(0), UInt128(0), fact.low.mask) && return true
        end
        push!(eqs, (low, step, high, fact.low.mask))
    end
    for _ = 1:6
        R.changed = false
        for (low, step, high, mask) in eqs
            (a, b), (c, d), (e, f) = key_bounds(R, low, mask), key_bounds(R, step, mask), key_bounds(R, high, mask)
            # a..b + c..d == e..f
            (f < c || f < a || a > mask - c || (b ≤ mask - d && b + d < e)) && return true
            key_restrict!(R, low, max(a, e > d ? e - d : UInt128(0)), min(b, f - c), mask) && return true
            key_restrict!(R, step, max(c, e > b ? e - b : UInt128(0)), min(d, f - a), mask) && return true
            key_restrict!(R, high, max(e, a + c), b > mask - d ? f : min(f, b + d), mask) && return true
        end
        R.changed || return false
    end
    return false
end

# --- Values ---

# Something that is not taken apart: the value of `args[1]` if `op` is `nothing`, otherwise what
# `op` gives for `args` (sums, indices of atoms, constants). A value of a loop is a different one
# in each round; `moment` tells them apart, see `Moment`.
struct DescentAtom
    op::Any
    args::Vector{Any}
    moment::Int
end

# A point in the run of the program, at which we speak about its values. Those of the loop with
# the head `head` belong to this moment, and those outside of the loop to `outer`. What a phi node
# of the head stands for is known if we know what the loop did before: then control came from the
# block `pred`, at the moment `prev`.
struct Moment
    id::Int
    head::Int
    outer::Union{Nothing,Moment}
    prev::Union{Nothing,Moment}
    pred::Int
    # Other blocks that several edges lead to, and the predecessor from which control came
    entered::Vector{Pair{Int,Int}}
end

mutable struct Descent
    const ir::IRCode
    const domtree::DomTree
    const atoms::Vector{DescentAtom}
    const moments::Vector{Moment}
    const always::Vector{SumOrder} # what the operations say, since they were carried out
    const facts::Vector{SumOrder}  # what the branches say
    budget::Int
end
Descent(ir::IRCode, domtree::DomTree) =
    Descent(ir, domtree, DescentAtom[], Moment[], SumOrder[], SumOrder[], 1500)

# We may look at things that happen only in some runs, such as one more round of an inner loop. What
# is learned from that has to be forgotten afterwards.
struct DescentMark
    always::Int
    facts::Int
    entered::Vector{Int}
end
mark(A::Descent) = DescentMark(length(A.always), length(A.facts), Int[length(m.entered) for m in A.moments])
function forget!(A::Descent, since::DescentMark)
    resize!(A.always, since.always)
    resize!(A.facts, since.facts)
    for i = 1:length(A.moments)
        resize!(A.moments[i].entered, i ≤ length(since.entered) ? since.entered[i] : 0)
    end
    return
end

function moment!(A::Descent, head::Int, outer::Union{Nothing,Moment}, prev::Union{Nothing,Moment}=nothing, pred::Int=0)
    m = Moment(length(A.moments) + 1, head, outer, prev, pred, Pair{Int,Int}[])
    push!(A.moments, m)
    return m
end

# The moment to which the values of the block `bb` belong
function moment_of(A::Descent, m::Moment, bb::Int)
    while m.head != 0 && !dominates(A.domtree, m.head, bb)
        m = m.outer::Moment
    end
    return m
end

function same_atom(a::DescentAtom, b::DescentAtom)
    a.op === b.op && a.moment == b.moment && length(a.args) == length(b.args) || return false
    for i = 1:length(a.args)
        x, y = a.args[i], b.args[i]
        same = isa(x, LinearSum) && isa(y, LinearSum) ? same_sum(x, y) : x === y
        same || return false
    end
    return true
end

function atom!(A::Descent, atom::DescentAtom)
    for i = 1:length(A.atoms)
        same_atom(A.atoms[i], atom) && return i
    end
    push!(A.atoms, atom)
    return length(A.atoms)
end
# a value about which nothing is known, not even that it is the same when asked again
unknown_atom!(A::Descent) = (push!(A.atoms, DescentAtom(:unknown, Any[], length(A.atoms))); length(A.atoms))

bits_mask(@nospecialize T) = (n = 8 * Core.sizeof(T); n == 128 ? typemax(UInt128) : (UInt128(1) << n) - UInt128(1))
int_bits(x::DescentInt) = (x % UInt128) & bits_mask(typeof(x))

function descent_int_type(A::Descent, @nospecialize(x))
    T = widenconst(argextype(x, A.ir))
    return isa(T, DataType) && T <: DescentInt && isconcretetype(T) ? T : nothing
end

function int_constant(A::Descent, @nospecialize(x))
    typ = argextype(x, A.ir)
    return isa(typ, Const) && isa(typ.val, DescentInt) ? int_bits(typ.val) : nothing
end

# The index of the value that comes from the block `pred`, or 0 if there is none
function phi_operand(phi::PhiNode, pred::Int)
    for i = 1:length(phi.edges)
        phi.edges[i] == pred && return isassigned(phi.values, i) ? i : 0
    end
    return 0
end

# The value that a phi node of the block `bb` has at `m`, and when that is, if we know it.
function phi_source!(A::Descent, m::Moment, bb::Int, ssa::SSAValue, phi::PhiNode)
    if bb == m.head
        m.prev === nothing && return nothing
        i = phi_operand(phi, m.pred)
        return i == 0 ? nothing : Pair{Moment,Any}(m.prev, phi.values[i])
    end
    for (block, pred) in m.entered
        block == bb || continue
        i = phi_operand(phi, pred)
        return i == 0 ? nothing : Pair{Moment,Any}(m, phi.values[i])
    end
    count = 0
    pred = 0
    itself = false
    local val::Any = nothing
    for i = 1:length(phi.edges)
        isassigned(phi.values, i) || continue
        x = caught_value(A, phi.values[i])
        x === ssa && (itself = true; continue)
        count > 0 && x !== val && return nothing
        val, pred = x, Int(phi.edges[i])
        count += 1
    end
    if count == 1 && !itself && pred != 0 && !dominates(A.domtree, bb, pred)
        # The other edges leave it undefined, but we are asked because it is used
        enter!(A, m, bb, pred)
        return Pair{Moment,Any}(m, val)
    elseif count > 0 && (!isa(val, SSAValue) || strictly_dominates_block(A, val, bb))
        return Pair{Moment,Any}(m, val)
    end
    return nothing
end
# What a variable that a `try` did not change is in the `catch`: a φᶜ node with only one source
function caught_value(A::Descent, @nospecialize(x))
    isa(x, SSAValue) || return x
    def = A.ir[x][:stmt]
    isa(def, PhiCNode) && length(def.values) == 1 && isassigned(def.values, 1) || return x
    source = def.values[1]
    isa(source, SSAValue) && dominates(A.domtree, block_for_inst(A.ir, source.id), block_for_inst(A.ir, x.id)) || return x
    upsilon = A.ir[source][:stmt]
    return isa(upsilon, UpsilonNode) && isdefined(upsilon, :val) ? upsilon.val : x
end
strictly_dominates_block(A::Descent, x::SSAValue, bb::Int) =
    (b = block_for_inst(A.ir, x.id); b != bb && dominates(A.domtree, b, bb))

# The number `x` at the moment `m`, modulo `mask + 1`. This is only to be asked about values that
# the program uses at that moment.
function descent_sum(A::Descent, m::Moment, @nospecialize(x), mask::UInt128, depth::Int=0)
    c = int_constant(A, x)
    c === nothing || return LinearSum(c, mask)
    isa(x, SSAValue) && depth < 30 || return LinearSum(plain_atom!(A, m, x), mask)
    bb = block_for_inst(A.ir, x.id)
    m = moment_of(A, m, bb)
    def = A.ir[x][:stmt]
    if isa(def, PiNode)
        return descent_sum(A, m, def.val, mask, depth + 1)
    elseif isa(def, PhiCNode)
        val = caught_value(A, x)
        val === x || return descent_sum(A, m, val, mask, depth + 1)
    elseif isa(def, PhiNode)
        source = phi_source!(A, m, bb, x, def)
        source === nothing || return descent_sum(A, source.first, source.second, mask, depth + 1)
    elseif isexpr(def, :call) && length(def.args) ≥ 2
        s = call_sum(A, m, def, mask, depth + 1)
        s === nothing || return s
        atom = operation_atom!(A, m, def, depth + 1)
        atom == 0 || return LinearSum(atom, mask)
    end
    return LinearSum(atom!(A, DescentAtom(nothing, Any[first_same_phi(A, x)], m.id)), mask)
end

function call_sum(A::Descent, m::Moment, def::Expr, mask::UInt128, depth::Int)
    f = singleton_type(argextype(def.args[1], A.ir))
    nargs = length(def.args) - 1
    if isa(f, IntrinsicFunction)
        if nargs == 2 && (f === Intrinsics.bitcast || f === Intrinsics.trunc_int || f === Intrinsics.zext_int || f === Intrinsics.sext_int)
            from = descent_int_type(A, def.args[3])
            from === nothing && return nothing
            frommask = bits_mask(from)
            a = descent_sum(A, m, def.args[3], min(mask, frommask), depth)
            mask ≤ frommask && return a
            f === Intrinsics.zext_int || f === Intrinsics.sext_int || return nothing
            s = LinearSum(atom!(A, DescentAtom(f, Any[a], 0)), mask)
            half = f === Intrinsics.sext_int ? (frommask >> 1) + UInt128(1) : UInt128(0)
            always!(A, sum_shift(s, half), LinearSum(frommask, mask))
            return s
        end
        T = descent_int_type(A, def.args[2])
        T === nothing && return nothing
        a = descent_sum(A, m, def.args[2], mask, depth)
        zero = LinearSum(UInt128(0), mask)
        one = UInt128(1)
        f === Intrinsics.neg_int && return sum_sub(zero, a)
        f === Intrinsics.not_int && return sum_shift(sum_sub(zero, a), mask) # -a - 1
        nargs == 2 && descent_int_type(A, def.args[3]) !== nothing || return nothing
        if f === Intrinsics.add_int || f === Intrinsics.sub_int
            b = descent_sum(A, m, def.args[3], mask, depth)
            return sum_add(a, b, f === Intrinsics.add_int ? one : mask)
        elseif f === Intrinsics.mul_int
            b = descent_sum(A, m, def.args[3], mask, depth)
            ca, cb = sum_constant(a), sum_constant(b)
            cb === nothing || return sum_add(zero, a, cb)
            ca === nothing || return sum_add(zero, b, ca)
            return nothing
        end
        full = bits_mask(T)
        mask == full || return nothing # what follows is not determined by the low bits
        k = int_constant(A, def.args[3])
        if f === Intrinsics.shl_int
            k !== nothing && k < 128 && one << k ≤ mask && return sum_add(zero, a, one << k)
        elseif f === Intrinsics.lshr_int || f === Intrinsics.ashr_int
            k !== nothing && 0 < k < 128 && one << k ≤ mask || return nothing
            s = LinearSum(atom!(A, DescentAtom(f, Any[a, one << k], 0)), mask)
            if f === Intrinsics.lshr_int
                always!(A, s, a)
                always!(A, s, LinearSum(mask >> k, mask))
            else
                always!(A, sum_shift(s, (mask >> 1 + one) >> k), LinearSum(mask >> k, mask))
            end
            return s
        elseif f === Intrinsics.udiv_int || f === Intrinsics.checked_udiv_int
            k !== nothing && k ≥ 2 || return nothing
            s = LinearSum(atom!(A, DescentAtom(Intrinsics.udiv_int, Any[a, k], 0)), mask)
            always!(A, s, a)
            always!(A, s, LinearSum(div(mask, k), mask))
            return s
        elseif f === Intrinsics.sdiv_int || f === Intrinsics.checked_sdiv_int
            k !== nothing && 2 ≤ k ≤ mask >> 1 || return nothing
            s = LinearSum(atom!(A, DescentAtom(Intrinsics.sdiv_int, Any[a, k], 0)), mask)
            largest = div(mask >> 1 + one, k)
            always!(A, sum_shift(s, largest), LinearSum(largest + largest, mask))
            return s
        elseif f === Intrinsics.urem_int || f === Intrinsics.checked_urem_int
            # The division was made, so `b` is not zero
            b = descent_sum(A, m, def.args[3], mask, depth)
            s = LinearSum(atom!(A, DescentAtom(Intrinsics.urem_int, Any[a, b], 0)), mask)
            always!(A, s, a)
            always!(A, s, b)
            always!(A, LinearSum(one, mask), sum_sub(b, s))
            return s
        elseif f === Intrinsics.srem_int || f === Intrinsics.checked_srem_int
            b = descent_sum(A, m, def.args[3], mask, depth)
            k = sum_constant(b)
            if k !== nothing && k > mask >> 1
                b = sum_sub(zero, b) # the sign of the divisor does not matter
                k = b.constant
            end
            s = LinearSum(atom!(A, DescentAtom(Intrinsics.srem_int, Any[a, b], 0)), mask)
            if k !== nothing && 2 ≤ k ≤ mask >> 1
                always!(A, sum_shift(s, k - one), LinearSum(k + k - UInt128(2), mask))
            end
            return s
        elseif f === Intrinsics.and_int || f === Intrinsics.or_int
            b = descent_sum(A, m, def.args[3], mask, depth)
            s = LinearSum(atom!(A, DescentAtom(f, Any[a, b], 0)), mask)
            for x in (a, b)
                f === Intrinsics.and_int ? always!(A, s, x) : always!(A, x, s)
            end
            return s
        end
    elseif f === getfield || is_fixed_length(A, f, def)
        i = f === getfield ? constant_field(A, def) : 0
        source = i == 0 ? nothing : field_source!(A, m, def.args[2], Int[i])
        source === nothing || return descent_sum(A, source.first, source.second, mask, depth)
        atom = value_atom!(A, m, def, depth)
        atom == 0 && return nothing
        s = LinearSum(atom, mask)
        if f !== getfield
            # An object that is longer has no place in memory
            always!(A, s, LinearSum(UInt128(typemax(Int) >> 1), mask))
        elseif mask == bits_mask(Int) && is_memory_length(A, def)
            always!(A, s, LinearSum(UInt128(typemax(Int)), mask))
        end
        return s
    end
    return nothing
end

# Calls that tell how long an object is whose length never changes
is_fixed_length(A::Descent, @nospecialize(f), def::Expr) = length(def.args) == 2 &&
    (f === nfields || f === Core._svec_len ||
     f === Core.sizeof && widenconst(argextype(def.args[2], A.ir)) === String)

function is_memory_length(A::Descent, def::Expr)
    T = widenconst(argextype(def.args[2], A.ir))
    fld = argextype(def.args[3], A.ir)
    return T <: GenericMemory && isa(fld, Const) && (fld.val === :length || fld.val === 1)
end

function fact!(A::Descent, low::LinearSum, high::LinearSum)
    length(A.facts) < 60 && push!(A.facts, SumOrder(low, high))
    return
end

function always!(A::Descent, low::LinearSum, high::LinearSum)
    for fact in A.always
        same_sum(fact.low, low) && same_sum(fact.high, high) && return
    end
    push!(A.always, SumOrder(low, high))
    return
end

# The atom for `x`, whatever its type is
function plain_atom!(A::Descent, m::Moment, @nospecialize(x), depth::Int=0)
    typ = argextype(x, A.ir)
    isa(typ, Const) && return atom!(A, DescentAtom(Const, Any[typ.val], 0))
    isa(x, Argument) && return atom!(A, DescentAtom(nothing, Any[x], 0))
    isa(x, SSAValue) || return unknown_atom!(A) # a global variable, for example
    bb = block_for_inst(A.ir, x.id)
    m = moment_of(A, m, bb)
    if depth < 30
        def = A.ir[x][:stmt]
        if isa(def, PiNode)
            return plain_atom!(A, m, def.val, depth + 1)
        elseif isa(def, PhiCNode)
            val = caught_value(A, x)
            val === x || return plain_atom!(A, m, val, depth + 1)
        elseif isa(def, PhiNode)
            source = phi_source!(A, m, bb, x, def)
            source === nothing || return plain_atom!(A, source.first, source.second, depth + 1)
        elseif isexpr(def, :call) && length(def.args) ≥ 2
            atom = value_atom!(A, m, def, depth + 1)
            atom == 0 && (atom = operation_atom!(A, m, def, depth + 1))
            atom == 0 || return atom
        end
    end
    return atom!(A, DescentAtom(nothing, Any[first_same_phi(A, x)], m.id))
end

# Fields that never change, and how many there are; 0 for everything else
function value_atom!(A::Descent, m::Moment, def::Expr, depth::Int)
    f = singleton_type(argextype(def.args[1], A.ir))
    if is_fixed_length(A, f, def)
        return atom!(A, DescentAtom(f, Any[plain_atom!(A, m, def.args[2], depth)], 0))
    elseif f === getfield
        i = constant_field(A, def)
        i == 0 && return 0
        source = field_source!(A, m, def.args[2], Int[i])
        source === nothing || return plain_atom!(A, source.first, source.second, depth)
        return atom!(A, DescentAtom(getfield, Any[plain_atom!(A, m, def.args[2], depth), i], 0))
    end
    return 0
end

# The index of the field that this `getfield` reads, if it is known and the field never changes, or 0
function constant_field(A::Descent, def::Expr)
    length(def.args) ≥ 3 || return 0
    T = unwrap_unionall(widenconst(argextype(def.args[2], A.ir)))
    fld = argextype(def.args[3], A.ir)
    isa(T, DataType) && isa(fld, Const) || return 0
    i = fld.val
    if isa(i, Symbol)
        T.name === Tuple.name && return 0
        isconcretetype(T) || T <: GenericMemory || return 0
        i = fieldindex(T, i, false)
    elseif isa(i, Int)
        T.name === Tuple.name || isconcretetype(T) || return 0
    end
    isa(i, Int) && i ≥ 1 || return 0
    ismutabletype(T) && !isconst(T, i) && return 0
    return i
end

# The operand that became the field `i` where `def` makes an object
function field_operand(A::Descent, @nospecialize(def), i::Int)
    isexpr(def, :new) || is_known_call(def, Core.tuple, A.ir) || return nothing
    def = def::Expr
    i < length(def.args) || return nothing
    x = def.args[i + 1]
    isconcretetype(widenconst(argextype(x, A.ir))) || return nothing
    return x
end

# A field of a field of … `x`, by the indices in `path`: go to where the object was made
function without_wrapper(A::Descent, @nospecialize(x), path::Vector{Int})
    for _ = 1:30
        if !isempty(path)
            typ = argextype(x, A.ir)
            if isa(typ, Const)
                obj = typ.val
                !ismutabletype(typeof(obj)) && path[1] ≤ nfields(obj) && isdefined(obj, path[1]) || break
                x, path = QuoteNode(getfield(obj, path[1])), path[2:end]
                continue
            end
        end
        isa(x, SSAValue) || break
        def = A.ir[x][:stmt]
        if isa(def, PiNode)
            x = def.val
        elseif isempty(path)
            break
        elseif is_known_call(def, getfield, A.ir)
            i = constant_field(A, def::Expr)
            i == 0 && break
            x, path = (def::Expr).args[2], pushfirst!(copy(path), i)
        else
            val = field_operand(A, def, path[1])
            val === nothing && break
            x, path = val, path[2:end]
        end
    end
    return Pair{Any,Vector{Int}}(x, path)
end

# Which value is in the field `path` of `x` at the moment `m`, and when that is, if we know it
function field_source!(A::Descent, m::Moment, @nospecialize(x), path::Vector{Int})
    for _ = 1:30
        x, path = without_wrapper(A, x, path)
        isempty(path) && return Pair{Moment,Any}(m, x)
        isa(x, SSAValue) || return nothing
        bb = block_for_inst(A.ir, x.id)
        m = moment_of(A, m, bb)
        def = A.ir[x][:stmt]
        if isa(def, PhiCNode)
            val = caught_value(A, x)
            val === x && return nothing
            x = val
        elseif isa(def, PhiNode)
            source = phi_source!(A, m, bb, x, def)
            if source === nothing
                # Perhaps the field is also in a variable of its own
                for idx in A.ir.cfg.blocks[bb].stmts
                    y = SSAValue(idx)
                    isa(A.ir[y][:stmt], PhiNode) || break
                    descent_int_type(A, y) === nothing && continue
                    is_same_value(A, x, path, y, Int[], SamePhis[]) && return Pair{Moment,Any}(m, y)
                end
                return nothing
            end
            m, x = source.first, source.second
        else
            return nothing
        end
    end
    return nothing
end

struct SamePhis
    x::Int
    path::Vector{Int}
    y::Int
    ypath::Vector{Int}
end

# Whether two phi nodes of a block, or fields of these, always have the same value: when each edge
# brings the same value for both. What is asked is supposed to hold where a loop leads back to
# it, since it then did in the round before.
function is_same_value(A::Descent, @nospecialize(x), path::Vector{Int}, @nospecialize(y), ypath::Vector{Int}, supposed::Vector{SamePhis})
    (A.budget -= 1) > 0 || return false
    x, path = without_wrapper(A, x, path)
    y, ypath = without_wrapper(A, y, ypath)
    if x === y
        return same_path(path, ypath)
    elseif isempty(path) && isempty(ypath)
        tx, ty = argextype(x, A.ir), argextype(y, A.ir)
        isa(tx, Const) && isa(ty, Const) && tx.val === ty.val && return true
    end
    isa(x, SSAValue) && isa(y, SSAValue) || return false
    dx, dy = A.ir[x][:stmt], A.ir[y][:stmt]
    isa(dx, PhiNode) && isa(dy, PhiNode) && block_for_inst(A.ir, x.id) == block_for_inst(A.ir, y.id) || return false
    for this in supposed
        this.x == x.id && this.y == y.id && same_path(this.path, path) && same_path(this.ypath, ypath) && return true
    end
    push!(supposed, SamePhis(x.id, path, y.id, ypath))
    for k = 1:length(dx.edges)
        isassigned(dx.values, k) || continue
        l = phi_operand(dy, Int(dx.edges[k]))
        l == 0 && return false
        is_same_value(A, dx.values[k], path, dy.values[l], ypath, supposed) || return false
    end
    # An edge that brings a value for `y` only
    for l = 1:length(dy.edges)
        isassigned(dy.values, l) && phi_operand(dx, Int(dy.edges[l])) == 0 && return false
    end
    return true
end

function same_path(a::Vector{Int}, b::Vector{Int})
    length(a) == length(b) || return false
    for i = 1:length(a)
        a[i] == b[i] || return false
    end
    return true
end

# The passes before this one make a variable of its own for each use of a field, so there can be
# several phi nodes with the same value. The first one stands for all of them.
function first_same_phi(A::Descent, x::SSAValue)
    isa(A.ir[x][:stmt], PhiNode) || return x
    for idx = first(A.ir.cfg.blocks[block_for_inst(A.ir, x.id)].stmts):x.id-1
        y = SSAValue(idx)
        isa(A.ir[y][:stmt], PhiNode) || continue
        is_same_value(A, x, Int[], y, Int[], SamePhis[]) && return y
    end
    return x
end

# An operation on integers that we know nothing else about: it gives the same for the same numbers
function operation_atom!(A::Descent, m::Moment, def::Expr, depth::Int)
    f = singleton_type(argextype(def.args[1], A.ir))
    if isa(f, IntrinsicFunction)
        is_pure_intrinsic_infer(f) && !contains_is(_INCONSISTENT_INTRINSICS, f) || return 0
    elseif !(f === Core.ifelse || f === (===))
        return 0
    end
    depth < 30 && (A.budget -= 1) > 0 || return 0
    args = Any[f]
    for i = 2:length(def.args)
        x = def.args[i]
        typ = argextype(x, A.ir)
        if !(isa(typ, Const) && isa(typ.val, Type))
            T = widenconst(typ)
            T === Bool || descent_int_type(A, x) !== nothing || return 0
        end
        push!(args, plain_atom!(A, m, x, depth + 1))
    end
    return atom!(A, DescentAtom(:operation, args, 0))
end

# --- What the branches say ---

# At `m`, control had come to the block `bb` from its predecessor `pred`. This is not a back edge,
# so nothing that `pred` can see has changed since.
function enter!(A::Descent, m::Moment, bb::Int, pred::Int)
    for (block, _) in m.entered
        block == bb && return
    end
    push!(m.entered, Pair{Int,Int}(bb, pred))
    assume_entry!(A, m, bb, pred)
    return
end
function assume_entry!(A::Descent, m::Moment, bb::Int, pred::Int)
    assume_edge!(A, m, pred, bb)
    assume_path!(A, m, pred, A.domtree.idoms_bb[bb])
    return
end

# The branches that control has passed on the way from the block `stop` to `bb`, which it dominates
function assume_path!(A::Descent, m::Moment, bb::Int, stop::Int)
    while bb != stop && bb != 0 && (A.budget -= 1) > 0
        preds = A.ir.cfg.blocks[bb].preds
        length(preds) == 1 && preds[1] != 0 && assume_edge!(A, m, preds[1], bb)
        bb = A.domtree.idoms_bb[bb]
    end
    return
end

function assume_edge!(A::Descent, m::Moment, pred::Int, bb::Int)
    stmt = A.ir[SSAValue(last(A.ir.cfg.blocks[pred].stmts))][:stmt]
    isa(stmt, GotoIfNot) && stmt.dest != pred + 1 && assume!(A, m, stmt.cond, bb != stmt.dest)
    return
end

# The value of the condition `x`, if it is the same on all ways (the optimizer does not see that
# if one of these is a jump back)
function bool_constant(A::Descent, @nospecialize(x))
    found = nothing
    work = Any[x]
    seen = Int[]
    while !isempty(work)
        x = pop!(work)
        typ = argextype(x, A.ir)
        if isa(typ, Const)
            val = typ.val
            isa(val, Bool) && (found === nothing || found === val) || return nothing
            found = val
            continue
        end
        isa(x, SSAValue) || return nothing
        x.id in seen && continue
        length(seen) < 30 && (A.budget -= 1) > 0 || return nothing
        push!(seen, x.id)
        def = A.ir[x][:stmt]
        if isa(def, PiNode)
            push!(work, def.val)
        elseif isa(def, PhiNode)
            for i = 1:length(def.values)
                isassigned(def.values, i) && push!(work, def.values[i])
            end
        else
            return nothing
        end
    end
    return found
end

function assume!(A::Descent, m::Moment, @nospecialize(cond), val::Bool, depth::Int=0)
    known = bool_constant(A, cond)
    if known !== nothing
        # Control did not come this way, for example since an iterator has one type in all rounds
        known === !val && fact!(A, LinearSum(UInt128(1), UInt128(1)), LinearSum(UInt128(0), UInt128(1)))
        return
    end
    isa(cond, Argument) && return bool_fact!(A, atom!(A, DescentAtom(nothing, Any[cond], 0)), val)
    isa(cond, SSAValue) && depth < 30 || return
    bb = block_for_inst(A.ir, cond.id)
    m = moment_of(A, m, bb)
    def = A.ir[cond][:stmt]
    if isa(def, PiNode)
        assume!(A, m, def.val, val, depth + 1)
    elseif isa(def, PhiNode)
        source = nothing
        if bb == m.head || any(entry::Pair{Int,Int} -> entry.first == bb, m.entered)
            source = phi_source!(A, m, bb, cond, def)
        else
            # Which edges can it have been?
            pred = 0
            for i = 1:length(def.edges)
                isassigned(def.values, i) || continue
                bool_constant(A, def.values[i]) === !val && continue
                pred == 0 || return
                pred = Int(def.edges[i])
                source = Pair{Moment,Any}(m, def.values[i])
            end
            (pred == 0 || dominates(A.domtree, bb, pred)) && return
            enter!(A, m, bb, pred)
        end
        source === nothing || assume!(A, source.first, source.second, val, depth + 1)
    elseif isexpr(def, :call)
        assume_call!(A, m, def, val, depth + 1)
    end
    return
end

# A condition that is not taken apart: an atom that is 0 or 1
bool_fact!(A::Descent, atom::Int, val::Bool) = (a = LinearSum(atom, UInt128(1));
    val ? fact!(A, LinearSum(UInt128(1), UInt128(1)), a) : fact!(A, a, LinearSum(UInt128(0), UInt128(1))))

function assume_call!(A::Descent, m::Moment, def::Expr, val::Bool, depth::Int)
    f = singleton_type(argextype(def.args[1], A.ir))
    if f === isa && length(def.args) == 3
        # An object has the same type at all times
        T = argextype(def.args[3], A.ir)
        isa(T, Const) && bool_fact!(A, atom!(A, DescentAtom(isa, Any[plain_atom!(A, m, def.args[2], depth), T.val], 0)), val)
        return
    end
    if f === Intrinsics.not_int && length(def.args) == 2
        return assume!(A, m, def.args[2], !val, depth)
    end
    length(def.args) == 3 || return
    x, y = def.args[2], def.args[3]
    if f === Intrinsics.and_int || f === Intrinsics.or_int
        tx, ty = argextype(x, A.ir), argextype(y, A.ir)
        if isa(tx, Const) || isa(ty, Const)
            other = isa(tx, Const) ? tx.val : (ty::Const).val
            other === (f === Intrinsics.and_int) && assume!(A, m, isa(tx, Const) ? y : x, val, depth)
        elseif val == (f === Intrinsics.and_int)
            assume!(A, m, x, val, depth)
            assume!(A, m, y, val, depth)
        else
            assume_either!(A, m, x, y, val, depth)
        end
        return
    end
    if f === (===) || f === Intrinsics.eq_int || f === Intrinsics.ne_int
        f === Intrinsics.ne_int && (val = !val)
        for (a, b) in (Pair{Any,Any}(x, y), Pair{Any,Any}(y, x))
            t = argextype(a, A.ir)
            if isa(t, Const) && isa(t.val, Bool)
                widenconst(argextype(b, A.ir)) === Bool && assume!(A, m, b, val == t.val, depth)
                return
            end
        end
    end
    T = descent_int_type(A, x)
    T !== nothing && T === descent_int_type(A, y) || return
    mask = bits_mask(T)
    signed = f === Intrinsics.slt_int || f === Intrinsics.sle_int
    signed || f === Intrinsics.ult_int || f === Intrinsics.ule_int ||
        f === (===) || f === Intrinsics.eq_int || f === Intrinsics.ne_int || return
    assume_order!(A, f, descent_sum(A, m, x, mask), descent_sum(A, m, y, mask), signed, val)
    # The same for two narrow numbers that were extended to be compared, such as in `n > 0` for an `Int8`
    ext, from = Intrinsics.bitcast, nothing
    for z in (x, y)
        def, _ = extension(A, m, z)
        def === nothing && continue
        S = descent_int_type(A, def.args[3])
        S === nothing || ((ext, from) = (singleton_type(argextype(def.args[1], A.ir)), S))
    end
    from === nothing && return
    mask, wide = bits_mask(from), mask
    mask < wide || return
    a, b = narrow_sum(A, m, x, ext, mask, wide, depth), narrow_sum(A, m, y, ext, mask, wide, depth)
    a === nothing || b === nothing ||
        assume_order!(A, f, a, b, signed && ext === Intrinsics.sext_int, val)
    return
end

function assume_order!(A::Descent, @nospecialize(f), a::LinearSum, b::LinearSum, signed::Bool, val::Bool)
    mask = a.mask
    if f === (===) || f === Intrinsics.eq_int || f === Intrinsics.ne_int
        if val
            fact!(A, sum_sub(a, b), LinearSum(UInt128(0), mask))
        else
            fact!(A, LinearSum(UInt128(1), mask), sum_sub(a, b))
        end
        return
    end
    if signed
        half = (mask >> 1) + UInt128(1)
        a, b = sum_shift(a, half), sum_shift(b, half)
    end
    strict = f === Intrinsics.slt_int || f === Intrinsics.ult_int
    val || ((a, b, strict) = (b, a, !strict))
    fact!(A, a, b)
    strict && fact!(A, LinearSum(UInt128(1), mask), sum_sub(b, a))
    return
end

# The statement that makes `x` from a number of a narrower type, and the moment to which it belongs
function extension(A::Descent, m::Moment, @nospecialize(x))
    for _ = 1:10
        isa(x, SSAValue) || break
        def = A.ir[x][:stmt]
        if isa(def, PiNode)
            x = def.val
        elseif isexpr(def, :call) && length(def.args) == 3 &&
                (is_known_call(def, Intrinsics.sext_int, A.ir) || is_known_call(def, Intrinsics.zext_int, A.ir))
            return Pair{Union{Nothing,Expr},Moment}(def, moment_of(A, m, block_for_inst(A.ir, x.id)))
        else
            break
        end
    end
    return Pair{Union{Nothing,Expr},Moment}(nothing, m)
end

# The number modulo `mask + 1` of which `x` is the extension by `ext`. Both ways to extend a number keep
# the order of any two of them: of signed numbers if it is `sext_int`, and always as unsigned numbers. What
# `zext_int` gives is not negative, so a signed comparison of that is an unsigned one, too.
function narrow_sum(A::Descent, m::Moment, @nospecialize(x), @nospecialize(ext), mask::UInt128, wide::UInt128, depth::Int)
    c = int_constant(A, x)
    if c !== nothing
        high = ext === Intrinsics.sext_int && c & (mask >> 1 + UInt128(1)) != 0 ? wide & ~mask : UInt128(0)
        return c & ~mask == high ? LinearSum(c, mask) : nothing
    end
    def, m = extension(A, m, x)
    def === nothing && return nothing
    is_known_call(def, ext, A.ir) || return nothing
    S = descent_int_type(A, def.args[3])
    S !== nothing && bits_mask(S) == mask || return nothing
    return descent_sum(A, m, def.args[3], mask, depth)
end

# One of `x` and `y` is `val`: what holds in both cases
function assume_either!(A::Descent, m::Moment, @nospecialize(x), @nospecialize(y), val::Bool, depth::Int)
    since = mark(A)
    assume!(A, m, x, val, depth)
    first = A.facts[since.facts+1:end]
    forget!(A, since)
    assume!(A, m, y, val, depth)
    second = A.facts[since.facts+1:end]
    forget!(A, since)
    length(first) + length(second) ≤ 8 || return
    for (one, other) in ((first, second), (second, first)), fact in one
        is_refuted(Vector{SumOrder}[other, not_ordered(fact.low, fact.high)]) && fact!(A, fact.low, fact.high)
    end
    return
end

# high < low
not_ordered(low::LinearSum, high::LinearSum) =
    SumOrder[SumOrder(high, low), SumOrder(LinearSum(UInt128(1), low.mask), sum_sub(low, high))]

# --- Comparing two states ---

is_impossible(A::Descent, extra::Vector{SumOrder}) = is_refuted(Vector{SumOrder}[A.facts, A.always, extra])

is_different(A::Descent, a::LinearSum, b::LinearSum) =
    is_impossible(A, SumOrder[SumOrder(sum_sub(a, b), LinearSum(UInt128(0), a.mask))])

const NOT_KNOWN, IS_ORDERED, IS_SMALLER = 0, 1, 2

# Whether `a < b` or at least `a ≤ b` is known, as unsigned numbers
function compare_sums(A::Descent, a::LinearSum, b::LinearSum, depth::Int=0)
    same_sum(a, b) && return IS_ORDERED
    result = is_impossible(A, not_ordered(a, b)) ? IS_ORDERED : NOT_KNOWN
    result == IS_ORDERED && is_different(A, a, b) && return IS_SMALLER
    depth < 4 && (A.budget -= 5) > 0 || return result
    # a ≤ c ≤ b
    for facts in (A.facts, A.always), i = 1:length(facts)
        fact = facts[i]
        same_sum(fact.low, a) || continue
        rest = compare_sums(A, fact.high, b, depth + 1)
        rest == NOT_KNOWN && continue
        rest == IS_SMALLER || is_different(A, a, fact.high) && (rest = IS_SMALLER)
        rest == IS_SMALLER && return IS_SMALLER
        result = IS_ORDERED
    end
    if length(a.terms) == 1 && isone(a.terms[1].second) && iszero(a.constant)
        atom = A.atoms[a.terms[1].first]
        result = max(result, compare_quotient(A, atom, a, b, depth))
        result == IS_SMALLER && return IS_SMALLER
        if atom.op === Intrinsics.sext_int || atom.op === Intrinsics.zext_int
            # Two numbers that were extended in the same way are in the order in which they were before
            if length(b.terms) == 1 && isone(b.terms[1].second) && iszero(b.constant)
                other = A.atoms[b.terms[1].first]
                x, y = atom.args[1]::LinearSum, other.args[1]
                if other.op === atom.op && isa(y, LinearSum) && x.mask == y.mask
                    result = max(result, compare_sums(A, x, y, depth + 1))
                    result == IS_SMALLER && return IS_SMALLER
                end
            end
        end
    end
    # a == b - (c + 1), and c < b
    less = sum_shift(sum_sub(b, a), a.mask)
    if !isempty(less.terms) && !same_sum(less, a) && compare_sums(A, less, b, depth + 2) == IS_SMALLER
        return IS_SMALLER
    end
    return max(result, compare_loop(A, a, b, depth))
end

is_not_negative(A::Descent, a::LinearSum) =
    is_impossible(A, SumOrder[SumOrder(LinearSum(a.mask >> 1 + UInt128(1), a.mask), a)])

# `a` is x / k, which is less than x unless x is 0 (or negative), or x % y, which is less than y
function compare_quotient(A::Descent, atom::DescentAtom, a::LinearSum, b::LinearSum, depth::Int)
    (; op, args) = atom
    if op === Intrinsics.lshr_int || op === Intrinsics.udiv_int || op === Intrinsics.ashr_int || op === Intrinsics.sdiv_int
        x = args[1]::LinearSum
        x.mask == a.mask || return NOT_KNOWN
        op === Intrinsics.lshr_int || op === Intrinsics.udiv_int || is_not_negative(A, x) || return NOT_KNOWN
        compare_sums(A, x, b, depth + 1) == NOT_KNOWN && return NOT_KNOWN
        return is_different(A, x, LinearSum(UInt128(0), a.mask)) ? IS_SMALLER : IS_ORDERED
    elseif op === Intrinsics.srem_int
        y = args[2]::LinearSum
        y.mask == a.mask && is_not_negative(A, y) && is_not_negative(A, a) || return NOT_KNOWN
        return compare_sums(A, y, b, depth + 1) == NOT_KNOWN ? NOT_KNOWN : IS_SMALLER
    end
    return NOT_KNOWN
end

# If `a` depends on a loop that was run on the way: when it does not grow in that loop, it is at
# most what it was when the loop began. This is how the loop of a filter ends the one around it.
function compare_loop(A::Descent, a::LinearSum, b::LinearSum, depth::Int)
    (; ir, domtree) = A
    for (atom, _) in a.terms
        (; op, args, moment) = A.atoms[atom]
        op === nothing && moment > 1 || continue
        x = args[1]
        isa(x, SSAValue) && isa(ir[x][:stmt], PhiNode) || continue
        m = A.moments[moment]
        head = block_for_inst(ir, x.id)
        head == m.head && continue
        entry = 0
        backs = Int[]
        for pred in ir.cfg.blocks[head].preds
            if pred != 0 && dominates(domtree, head, pred)
                push!(backs, pred)
            else
                entry == 0 && pred != 0 || return NOT_KNOWN
                entry = pred
            end
        end
        isempty(backs) && continue
        start = replace_phis(A, a, head, m, m, entry)
        start === nothing && return NOT_KNOWN
        if is_not_growing(A, a, m, head, backs, depth)
            order = compare_sums(A, start, b, depth + 1)
            order == NOT_KNOWN || return order
        end
        # What comes after that loop may have made it smaller still
        by = sum_constant(sum_sub(b, start))
        by === nothing && (by = UInt128(1)) # there may be another loop around that one
        iszero(by) && return NOT_KNOWN
        before = sum_shift(a, by)
        order = compare_sums(A, a, before, 4)
        order == NOT_KNOWN || is_not_growing(A, before, m, head, backs, depth) || return NOT_KNOWN
        order == NOT_KNOWN && return NOT_KNOWN
        rest = compare_sums(A, sum_shift(start, by), b, depth + 1)
        return rest == NOT_KNOWN ? NOT_KNOWN : max(order, rest)
    end
    return NOT_KNOWN
end

function is_not_growing(A::Descent, a::LinearSum, m::Moment, head::Int, backs::Vector{Int}, depth::Int)
    for pred in backs
        since = mark(A)
        now = moment!(A, head, m)
        this = replace_phis(A, a, head, m, now, 0)
        next = replace_phis(A, a, head, m, now, pred)
        assume_edge!(A, now, pred, head)
        assume_path!(A, now, pred, head)
        ok = this !== nothing && next !== nothing && compare_sums(A, next, this, depth + 1) != NOT_KNOWN
        forget!(A, since)
        ok || return false
    end
    return true
end

# `a` with the phi nodes of the block `head`, as they are at `m`, replaced by what they are at
# `now` (if `pred` is 0), or by what comes from the block `pred` then.
function replace_phis(A::Descent, a::LinearSum, head::Int, m::Moment, now::Moment, pred::Int)
    (; ir) = A
    result = LinearSum(a.constant, a.mask)
    for (atom, coef) in a.terms
        (; op, args, moment) = A.atoms[atom]
        term = LinearSum(atom, a.mask)
        if op === nothing && moment == m.id
            x = args[1]
            if isa(x, SSAValue) && block_for_inst(ir, x.id) == head
                phi = ir[x][:stmt]
                isa(phi, PhiNode) || return nothing
                if pred != 0
                    i = phi_operand(phi, pred)
                    i == 0 && return nothing
                    term = descent_sum(A, now, phi.values[i], a.mask)
                else
                    term = descent_sum(A, now, x, a.mask)
                end
            end
        end
        result = sum_add(result, term, coef)
    end
    return result
end

# --- One loop ---

# A block with several edges, and the one that we suppose was taken at the moment with this number
const DescentCase = Tuple{Int,Int,Int}

struct DescentLoop
    head::Int
    check::Int          # the statement that compares the states
    states::Vector{Any} # its new state, compared from the left
end

const MOMENT_OUTSIDE, MOMENT_OLD, MOMENT_NEW = 1, 2, 3

# Whether the state is smaller if the loop was entered again from `pred`
function is_smaller_after(ir::IRCode, domtree::DomTree, loop::DescentLoop, pred::Int, cases::Vector{DescentCase}, budget::RefValue{Int})
    (budget[] -= 1) ≥ 0 || return false
    A = Descent(ir, domtree)
    (; head) = loop
    outside = moment!(A, 0, nothing)
    old = moment!(A, head, outside)
    new = moment!(A, head, outside, old, pred)
    for (id, bb, from) in cases
        push!(A.moments[id].entered, Pair{Int,Int}(bb, from))
    end
    for (id, bb, from) in cases
        assume_entry!(A, A.moments[id], bb, from)
    end
    olds, news = LinearSum[], LinearSum[]
    for x in loop.states
        T = descent_int_type(A, x)
        T === nothing && break
        push!(olds, descent_sum(A, old, x, bits_mask(T)))
        push!(news, descent_sum(A, new, x, bits_mask(T)))
    end
    assume_edge!(A, old, pred, head)
    assume_path!(A, old, pred, 0)
    assume_path!(A, new, block_for_inst(ir, loop.check), head)
    split = 0
    for i = 1:length(olds)
        order = compare_sums(A, news[i], olds[i])
        order == IS_SMALLER && return true
        order == IS_ORDERED && continue
        # This speaks about every round, so it cannot be used for one way through the loop
        if all(case::DescentCase -> case[1] == MOMENT_OUTSIDE, cases)
            order = compare_multiples(A, loop, news[i], olds[i])
            order == IS_SMALLER && return true
        end
        split = i
        break
    end
    isempty(cases) || is_impossible(A, SumOrder[]) && return true # it was never entered this way
    split == 0 && return false
    # Look at each edge by itself
    length(cases) < 6 || return false
    case = split_case(A, LinearSum[news[split], olds[split]])
    is_used = true
    if case === nothing && !isempty(cases)
        # Perhaps this case cannot be, and what says so depends on another edge
        case = split_case(A, LinearSum[fact.high for fact in A.facts])
        is_used = false
    end
    case === nothing && return false
    phi = ir[case.second][:stmt]::PhiNode
    bb = block_for_inst(ir, case.second.id)
    is_used || length(phi.edges) == length(ir.cfg.blocks[bb].preds) || return false
    for i = 1:length(phi.edges)
        if !isassigned(phi.values, i)
            is_used || return false
            continue # the state is defined, so control did not come from there
        end
        push!(cases, (case.first, bb, Int(phi.edges[i])))
        ok = is_smaller_after(ir, domtree, loop, pred, cases, budget)
        pop!(cases)
        ok || return false
    end
    return true
end

# Whether control never comes to the check in the round after one that ended with a jump back from
# `pred`. If that holds for each such jump that passes the check by, then it never comes there again.
function is_never_after(ir::IRCode, domtree::DomTree, loop::DescentLoop, pred::Int)
    A = Descent(ir, domtree)
    (; head) = loop
    outside = moment!(A, 0, nothing)
    old = moment!(A, head, outside)
    new = moment!(A, head, outside, old, pred)
    assume_edge!(A, old, pred, head)
    assume_path!(A, old, pred, 0)
    assume_path!(A, new, block_for_inst(ir, loop.check), head)
    return is_impossible(A, SumOrder[])
end

# The first phi node in `sums` that joins branches, and its moment
function split_case(A::Descent, sums::Vector{LinearSum})
    for sum in sums, (atom, _) in sum.terms
        (; op, args, moment) = A.atoms[atom]
        if op === nothing
            x = args[1]
            isa(x, SSAValue) && isa(A.ir[x][:stmt], PhiNode) || continue
            1 ≤ moment ≤ MOMENT_NEW || continue
            bb = block_for_inst(A.ir, x.id)
            all(pred -> pred != 0 && !dominates(A.domtree, bb, pred), A.ir.cfg.blocks[bb].preds) || continue
            return Pair{Int,SSAValue}(moment, x)
        elseif op !== :unknown && op !== Const
            inner = LinearSum[]
            for i = 1:(op === getfield ? 1 : length(args))
                x = args[i]
                isa(x, Int) && (x = LinearSum(x, sum.mask))
                isa(x, LinearSum) && push!(inner, x)
            end
            isempty(inner) && continue
            case = split_case(A, inner)
            case === nothing || return case
        end
    end
    return nothing
end

# The state goes down by `c` in each round, and the loop ends when it is 0, not when it is below `c`.
# That is right if the state is a multiple of `c`: it is one at the beginning, and if it is not 0,
# then `old - c` does not wrap around and is a multiple of `c` again.
function compare_multiples(A::Descent, loop::DescentLoop, new::LinearSum, old::LinearSum)
    (; ir, domtree) = A
    c = sum_constant(sum_sub(old, new))
    c !== nothing && 2 ≤ c ≤ old.mask >> 1 || return NOT_KNOWN
    is_different(A, old, LinearSum(UInt128(0), old.mask)) || return NOT_KNOWN
    # `old` has to be a function of the phi nodes of the head
    for (atom, _) in old.terms
        is_constant_in_loop(A, atom) && continue
        (; op, args, moment) = A.atoms[atom]
        op === nothing && moment == MOMENT_OLD || return NOT_KNOWN
        x = args[1]
        isa(x, SSAValue) && block_for_inst(ir, x.id) == loop.head && isa(ir[x][:stmt], PhiNode) || return NOT_KNOWN
    end
    entry = back = 0
    for pred in ir.cfg.blocks[loop.head].preds
        if pred != 0 && dominates(domtree, loop.head, pred)
            back == 0 || return NOT_KNOWN
            back = pred
        else
            entry == 0 && pred != 0 || return NOT_KNOWN
            entry = pred
        end
    end
    start = replace_phis(A, old, loop.head, A.moments[MOMENT_OLD], A.moments[MOMENT_OUTSIDE], entry)
    start === nothing && return NOT_KNOWN
    assume_edge!(A, A.moments[MOMENT_OUTSIDE], entry, loop.head)
    return is_multiple(A, start, c) ? IS_SMALLER : NOT_KNOWN
end

function is_constant_in_loop(A::Descent, atom::Int)
    (; op, args, moment) = A.atoms[atom]
    op === nothing && return moment ≤ MOMENT_OUTSIDE
    isa(op, Builtin) && !isa(op, IntrinsicFunction) && return is_constant_in_loop(A, args[1]::Int)
    op === Const && return true
    op === :unknown && return false
    op === :operation && return all(i -> is_constant_in_loop(A, args[i]::Int), 2:length(args))
    for x in args
        isa(x, LinearSum) || continue
        for (inner, _) in x.terms
            is_constant_in_loop(A, inner) || return false
        end
    end
    return true
end

is_power_of_2(c::UInt128) = iszero(c & (c - UInt128(1))) # for `c` ≠ 0

# Whether the number that `a` stands for is a multiple of `c`
function is_multiple(A::Descent, a::LinearSum, c::UInt128)
    k = sum_constant(a)
    k === nothing || return iszero(rem(k, c))
    is_impossible(A, SumOrder[SumOrder(LinearSum(UInt128(1), a.mask), a)]) && return true # it is 0
    for (atom, coef) in a.terms
        (; op, args) = A.atoms[atom]
        op === Intrinsics.urem_int || op === Intrinsics.srem_int || continue
        x, by = args[1]::LinearSum, args[2]::LinearSum
        x.mask == a.mask && sum_constant(by) === c || continue
        if is_power_of_2(c)
            # Wrapping around does not change what is left when `c` divides
            a = sum_add(sum_sub(a, sum_add(LinearSum(UInt128(0), a.mask), LinearSum(atom, a.mask), coef)), x, coef)
        elseif same_sum(sum_add(a, LinearSum(atom, a.mask), UInt128(1)), x)
            # x - rem(x, c), which is between 0 and x if x is not negative
            return op === Intrinsics.urem_int || is_impossible(A, SumOrder[SumOrder(LinearSum(a.mask >> 1 + UInt128(1), a.mask), x)])
        end
    end
    is_power_of_2(c) && iszero(rem(a.constant, c)) || return false
    for (_, coef) in a.terms
        iszero(rem(coef, c)) || return false
    end
    return true
end

# What `x` is behind the nodes that stand for one and the same value: π, and φ and φᶜ with one source
function value_source(A::Descent, @nospecialize(x), depth::Int=0)
    isa(x, SSAValue) && depth < 10 && (A.budget -= 1) > 0 || return x
    def = A.ir[x][:stmt]
    if isa(def, PiNode)
        return value_source(A, def.val, depth + 1)
    elseif isa(def, PhiCNode)
        val = caught_value(A, x)
        return val === x ? x : value_source(A, val, depth + 1)
    elseif isa(def, PhiNode)
        local val::Any = nothing
        for i = 1:length(def.edges)
            isassigned(def.values, i) || return x
            source = value_source(A, def.values[i], depth + 1)
            i > 1 && source !== val && return x
            val = source
        end
        isa(val, SSAValue) && strictly_dominates_block(A, val, block_for_inst(A.ir, x.id)) && return val
    end
    return x
end

"""
    is_descent_nothrow(ir::IRCode, domtree::DomTree, check::Int, states::Vector{Any}, previous) -> Bool

Whether the statement `check` never throws. It compares the numbers `states`, from the left, with
`previous`, which are those of the last time that it ran, or `nothing`. The answer is `true` only if
that is so for all inputs.
"""
function is_descent_nothrow(ir::IRCode, domtree::DomTree, check::Int, states::Vector{Any}, @nospecialize(previous))
    A = Descent(ir, domtree)
    for x in states
        descent_int_type(A, x) === nothing && return false
    end
    widenconst(argextype(previous, ir)) === Nothing && return true
    previous = value_source(A, previous)
    isa(previous, SSAValue) || return false
    phi = ir[previous][:stmt]
    isa(phi, PhiNode) || return false
    # Each edge into the head of the loop brings `nothing`, or the state of the round that ends there.
    # The latter is defined by a statement in the loop, so this is a back edge. Or it brings what was
    # there before: this round did not come to the check, so none may that comes after it.
    loop = DescentLoop(block_for_inst(ir, previous.id), check, states)
    budget = RefValue{Int}(24)
    for i = 1:length(phi.edges)
        isassigned(phi.values, i) || return false
        val = value_source(A, phi.values[i])
        widenconst(argextype(val, ir)) === Nothing && continue
        if val === previous
            is_never_after(ir, domtree, loop, Int(phi.edges[i])) || return false
            continue
        end
        val === SSAValue(check) || return false
        is_smaller_after(ir, domtree, loop, Int(phi.edges[i]), DescentCase[], budget) || return false
    end
    return true
end

# The numbers that a state consists of
function descent_states(ir::IRCode, @nospecialize(state))
    widenconst(argextype(state, ir)) <: Tuple || return Any[without_extension(ir, state)]
    while isa(state, SSAValue)
        def = ir[state][:stmt]
        if isa(def, PiNode)
            state = def.val
        elseif is_known_call(def, Core.tuple, ir)
            return Any[without_extension(ir, x) for x in (def::Expr).args[2:end]]
        else
            break
        end
    end
    return Any[state]
end

# The same statement extends the state in each round, which does not change the order
function without_extension(ir::IRCode, @nospecialize(x))
    while isa(x, SSAValue)
        def = ir[x][:stmt]
        if isa(def, PiNode)
            x = def.val
        elseif is_known_call(def, Intrinsics.zext_int, ir) && length((def::Expr).args) == 3
            x = (def::Expr).args[3]
        else
            break
        end
    end
    return x
end

"""
    descent_elim_pass!(ir::IRCode) -> made_changes::Bool

Delete each `Core.check_descent` that never throws: what is left of it is the state.
"""
function descent_elim_pass!(ir::IRCode)
    made_changes = false
    domtree = nothing
    stmts = ir.stmts.stmt
    for idx = 1:length(stmts)
        stmt = stmts[idx]
        isexpr(stmt, :call) && length(stmt.args) == 3 && is_known_call(stmt, Core.check_descent, ir) || continue
        state, previous = stmt.args[2], stmt.args[3]
        domtree === nothing && (domtree = construct_domtree(ir))
        is_descent_nothrow(ir, domtree, idx, descent_states(ir, state), previous) || continue
        inst = ir[SSAValue(idx)]
        inst[:stmt] = state
        inst[:flag] |= IR_FLAGS_REMOVABLE | IR_FLAG_CONSISTENT | IR_FLAG_NOUB
        forget_previous!(ir, idx, previous)
        made_changes = true
    end
    return made_changes
end

# The state of the round before is a variable that nobody reads any more. Its phi nodes go away by
# themselves, but not if a `try` in the loop keeps the variable for the `catch`, in a φᶜ node.
function forget_previous!(ir::IRCode, check::Int, @nospecialize(previous))
    nodes = carrier_nodes(ir, previous, check)
    nodes === nothing && return
    has_phic = false
    for idx in nodes
        has_phic |= isa(ir[SSAValue(idx)][:stmt], PhiCNode)
    end
    has_phic || return
    forget_nodes!(ir, nodes)
    return
end

# The φ, φᶜ, ϒ and π nodes that hand on the value of `x`, if nothing goes into them but `nothing`
# and what the statement `check` gives. Otherwise `nothing`.
function carrier_nodes(ir::IRCode, @nospecialize(x), check::Int)
    nodes = BitSet()
    work = Any[x]
    while !isempty(work)
        x = pop!(work)
        if isa(x, SSAValue)
            x.id == check && continue
            x.id in nodes && continue
            stmt = ir[x][:stmt]
            if isa(stmt, PhiNode) || isa(stmt, PhiCNode)
                push!(nodes, x.id)
                for i = 1:length(stmt.values)
                    isassigned(stmt.values, i) && push!(work, stmt.values[i])
                end
                continue
            elseif isa(stmt, PiNode) || isa(stmt, UpsilonNode)
                push!(nodes, x.id)
                isdefined(stmt, :val) && push!(work, stmt.val)
                continue
            end
        end
        typ = argextype(x, ir)
        isa(typ, Const) && typ.val === nothing || return nothing
    end
    return nodes
end

# Delete `nodes`, if nobody else uses them
function forget_nodes!(ir::IRCode, nodes::BitSet)
    for idx = 1:length(ir.stmts)
        idx in nodes && continue
        for ur in userefs(ir[SSAValue(idx)][:stmt])
            x = ur[]
            isa(x, SSAValue) && x.id in nodes && return
        end
    end
    for idx in nodes
        ir[SSAValue(idx)][:stmt] = nothing
    end
    return
end

# Whether a loop token may still throw
function has_descent_check(ir::IRCode)
    for stmt in ir.stmts.stmt
        isexpr(stmt, :call) && is_known_call(stmt, Core.check_descent, ir) && return true
    end
    return false
end

"""
    forget_descent_exceptions!(ir::IRCode, result::InferenceResult)
    forget_descent_exceptions!(frames, cycleid::Int, besides_descent::Vector{Any})

Once no check is left, a function throws what it would throw without them, which inference has recorded
in `exc_besides_descent`. The functions of a cycle call each other, so what each of them throws
is only known when no check is left in any of them.
"""
function forget_descent_exceptions!(ir::IRCode, result::InferenceResult)
    exct = result.exc_besides_descent
    exct === nothing && return
    has_descent_check(ir) || restore_exceptions!(result, exct)
    return
end
function forget_descent_exceptions!(frames::Vector{AbsIntState{I}}, cycleid::Int, besides_descent::Vector{Any}) where {I<:AbstractInterpreter}
    all(@nospecialize(exct) -> exct === nothing, besides_descent) && return
    for frameid = cycleid:length(frames)
        opt = (frames[frameid]::InferenceState).result.src
        isa(opt, OptimizationState) || return
        optresult = opt.optresult
        optresult === nothing && return
        has_descent_check(optresult.ir) && return
    end
    for frameid = cycleid:length(frames)
        exct = besides_descent[frameid - cycleid + 1]
        exct === nothing || restore_exceptions!((frames[frameid]::InferenceState).result, exct)
    end
    return
end

# Keep `optimize` from doing this for one function of a cycle alone
function take_descent_exceptions!(frames::Vector{AbsIntState{I}}, cycleid::Int) where {I<:AbstractInterpreter}
    besides_descent = Any[]
    for frameid = cycleid:length(frames)
        result = (frames[frameid]::InferenceState).result
        push!(besides_descent, result.exc_besides_descent)
        result.exc_besides_descent = nothing
    end
    return besides_descent
end

function restore_exceptions!(result::InferenceResult, @nospecialize(exct))
    result.exc_result = exct
    if exct === Bottom
        result.ipo_effects = Effects(result.ipo_effects; nothrow=true)
    end
    return
end

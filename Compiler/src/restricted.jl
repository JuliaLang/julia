# This file is a part of Julia. License is MIT: https://julialang.org/license

# Code for RCJulia mode (`Core._rcjulia_call`), in which only what is `:foldable` by construction runs
#
# The interpreter defines what a call does under the mode, and the code that is made here has to have the
# same outcome: the value, the exception, or which operation traps. The mode is a property of
# the interpreter (`is_restricted`), and its results are cached under the owner `:rcjulia`, so inference
# and optimization are the ordinary ones, except that
#  - annotations do not count, since the runtime checks everything instead of believing it
#    (`prepare_restricted!`, `RESTRICTED_EFFECTS`);
#  - before the optimizer runs, each operation that may trap becomes a call of the C function that
#    checks it, `Core._rc_apply(op, args...)`. Only operations that are known to need no
#    check are left to the optimizer and to codegen (`is_restricted_inline`). So there is
#    nothing left that an optimization could take for harmless (`explicit_restricted!`);
#  - no call is `:nothrow`, because any call may trap: it may be one frame too many, or not follow
#    the order of recursion. So calls only go away by inlining them, or, if the arguments are
#    constants, by running them under the mode (`fold_restricted_call`);
#  - the frame of a body that is inlined is one that the code of the caller hides. `RestrictedInfo`
#    says which ones these are, and codegen emits a guard for them (see "compiled code" in
#    src/interpreter.c). A body that still makes calls is only inlined if nothing that it calls can
#    come back to its method, and its statements keep the number of hidden frames around them
#    (`IR_FLAG_RESTRICTED_DEPTH_SHIFT`).

const RESTRICTED_OWNER = :rcjulia

is_restricted(::AbstractInterpreter) = false
is_restricted(interp::NativeInterpreter) = interp.inf_params.cache_owner === RESTRICTED_OWNER

# What is known about every call under the mode
const RESTRICTED_EFFECTS = Effects(EFFECTS_TOTAL; nothrow=false, reset_safe=ALWAYS_FALSE)

# flags of `RestrictedInfo`; the first three have names in src/interpreter.c as well
const RESTRICTED_RECORD    = 0x1 # the frame needs a record in `rc_frames`
const RESTRICTED_REFUSED   = 0x2 # there is no code: every call is interpreted
const RESTRICTED_PRIMITIVE = 0x4 # the source of the method calls nothing but builtins
const RESTRICTED_LEAF      = 0x8 # the code makes no call any more
const RESTRICTED_FOLDABLE  = 0x10 # the edges of the code cover everything that its result depends on
const RESTRICTED_DESCENDS  = 0x20 # it has no record, but calls its own method at smaller types

"""
    RestrictedInfo

What the runtime and the callers have to know about code for RCJulia mode:
- `hidden`: the method instances whose frames the code does not show, because they were inlined (without
  those of methods that never call a function, which are never active when something is called)
- `height`: how many frames the code stands for at most, one on the other, its own included
- `flags`: see `RESTRICTED_RECORD` and the others
- `reach`: the methods that can run at or below a frame of this code (see `may_reach`), or `nothing` if that is not
  known, because something is called that inference did not resolve. It contains the methods of this frame and of the
  hidden ones, and the `CodeInstance`s that the code calls

It is kept in the `analysis_results` of the `CodeInstance`, as a `SimpleVector` that starts with the owner.
"""
struct RestrictedInfo
    hidden::SimpleVector
    height::Int
    flags::Int
    reach::Union{Nothing,SimpleVector}
end
has_restricted_flag(info::RestrictedInfo, flag::UInt8) = (info.flags & Int(flag)) != 0

function get_restricted_info(result::Union{InferenceResult,CodeInstance})
    isdefined(result, :analysis_results) || return nothing
    info = traverse_analysis_results(result) do @nospecialize result
        return result isa SimpleVector && length(result) == 5 && result[1] === RESTRICTED_OWNER ? result : nothing
    end
    info === nothing && return nothing
    return RestrictedInfo(info[2]::SimpleVector, info[3]::Int, info[4]::Int,
                          info[5]::Union{Nothing,SimpleVector})
end
set_restricted_info!(result::InferenceResult, info::RestrictedInfo) =
    stack_analysis_result!(result, svec(RESTRICTED_OWNER, info.hidden, info.height, info.flags, info.reach))
get_restricted_info(result::LocalInferenceResult) =
    get_restricted_info(result.proof isa CodeInstance ? result.proof : result.result)

# Whether a read of `g` in `world` gives the value of a constant (the others are mutable state, or
# undefined, or were defined only after this world)
function is_restricted_global(g::GlobalRef, world::UInt)
    binding = convert(Core.Binding, g)
    access = walk_binding_partition(binding, lookup_binding_partition(world, binding), world, false).second
    return !access.depwarn && is_restricted_partition(access.partition)
end
function is_restricted_partition(partition::Core.BindingPartition)
    kind = binding_kind(partition)
    return is_defined_const_binding(kind) && kind !== PARTITION_KIND_BACKDATED_CONST
end

#############################
# the source before inference
#############################

# The source that the interpreter runs under the mode
function retrieve_restricted_code_info(mi::MethodInstance, world::UInt)
    def = mi.def
    isa(def, Method) || return nothing
    # Without the generated code, `retrieve_code_info` would fall back to another body
    hasgenerator(def) && get_staged(mi, world) === nothing && return nothing
    src = retrieve_code_info(mi, world)
    src === nothing && return nothing
    # A generator can return what is not valid as lowered code. The interpreter runs that.
    isempty(validate_code(mi, src)) || return nothing
    any(is_odd_pinode, src.code) && return nothing
    prepare_restricted!(src)
    return src
end

# recognized by its identity, since a program that calls this builtin itself is refused for that
const _RESTRICTED_BACKEDGE_TRAP = Expr(:call, GlobalRef(Core, :_rc_trap), QuoteNode(:backedge))

# The interpreter evaluates what is in a `PiNode` as it does an operand: a node of another kind is just a value there. As a statement,
# it would be more. Only generated code can have that.
function is_odd_pinode(@nospecialize stmt)
    isa(stmt, PiNode) || return false
    val = stmt.val
    return isa(val, Union{Expr,Symbol,LineNumberNode,GotoNode,GotoIfNot,ReturnNode,EnterNode,Core.NewvarNode,
                          PiNode,PhiNode,PhiCNode,UpsilonNode,Core.BindingPartition})
end

function prepare_restricted!(src::CodeInfo)
    code = src.code
    if has_jump_backwards(code)
        # the interpreter refuses this when it is called, whether the jump is taken or not
        length(code) == 1 && error("the last statement is not a jump")
        for i = 1:length(code)
            code[i] = nothing
            src.ssaflags[i] = IR_FLAG_NULL
        end
        code[1] = _RESTRICTED_BACKEDGE_TRAP
        code[end] = ReturnNode(nothing)
        return nothing
    end
    for i = 1:length(code)
        stmt = code[i]
        if isa(stmt, Expr)
            if stmt.head === :inbounds || stmt.head === :purity
                stmt = nothing
            else
                stmt = always_boundscheck(stmt)
            end
            code[i] = stmt
        elseif isa(stmt, PiNode)
            # The interpreter does not look at the type, and what a generator returns can have a wrong one. (And later passes
            # do not expect a `PiNode` in lowered code, whatever its type.)
            code[i] = stmt.val
        end
        # what the statement is said to do by `@inbounds` and `@assume_effects`
        src.ssaflags[i] &= IR_FLAG_INLINE | IR_FLAG_NOINLINE
    end
    src.propagate_inbounds = false
    return nothing
end

function has_jump_backwards(code::Vector{Any})
    for i = 1:length(code)
        stmt = code[i]
        dest = isa(stmt, GotoNode) ? stmt.label : isa(stmt, GotoIfNot) ? stmt.dest :
               isa(stmt, EnterNode) ? stmt.catch_dest : 0
        0 < dest <= i && return true
    end
    return false
end

# `Expr(:boundscheck)` is `true`, wherever it stands
function always_boundscheck(ex::Expr)
    ex.head === :boundscheck && return true
    for i = 1:length(ex.args)
        arg = ex.args[i]
        if isa(arg, Expr)
            ex.args[i] = always_boundscheck(arg)
        end
    end
    return ex
end

# `getfield(x, i, false)` promises that `i` is in bounds. That is checked here. (With four arguments, the third one
# has to be an order, and the runtime function looks at all of them.)
function drop_restricted_boundscheck(arginfo::ArgInfo)
    (; fargs, argtypes) = arginfo
    length(argtypes) == 4 && widenconst(argtypes[4]) === Bool || return arginfo
    return ArgInfo(fargs === nothing ? nothing : fargs[1:end-1], argtypes[1:end-1])
end

##############################
# which operations need checks
##############################

const _RESTRICTED_INLINE_BUILTINS = Any[
    tuple, svec, typeof, isa, <:, Core.ifelse, typeassert, nfields, Core.sizeof, Core.bitsizeof, fieldtype,
    Core.has_free_typevars, donotdelete, throw, Core.throw_methoderror, Core._compute_sparams, applicable, memoryrefoffset]

# Intrinsics that trap, or whose behavior is undefined in LLVM for some arguments where the
# runtime has a result, or an error
const _RESTRICTED_CHECKED_INTRINSICS = Any[
    Intrinsics.pointerref, Intrinsics.pointerset, Intrinsics.atomic_fence, Intrinsics.atomic_pointerref,
    Intrinsics.atomic_pointerset, Intrinsics.atomic_pointerswap, Intrinsics.atomic_pointermodify,
    Intrinsics.atomic_pointerreplace, Intrinsics.cglobal, Intrinsics.llvmcall, Intrinsics.have_fma,
    Intrinsics.cpu_supports, Intrinsics.fma_float,
    Intrinsics.sdiv_int, Intrinsics.srem_int, Intrinsics.udiv_int, Intrinsics.urem_int]

const _RESTRICTED_CHECKED_DIVISIONS = Any[
    Intrinsics.checked_sdiv_int, Intrinsics.checked_udiv_int, Intrinsics.checked_srem_int, Intrinsics.checked_urem_int]

"""
    is_restricted_inline(f, argtypes) -> Bool

Whether codegen may emit the builtin or intrinsic `f` as in ordinary code: it does not trap for these
arguments, and what is emitted has the outcome that the runtime function has. Everything
else is a call of the runtime function, which is always correct.
"""
function is_restricted_inline(@nospecialize(f), argtypes::Vector{Any})
    for a in argtypes
        isvarargtype(a) && return false
    end
    n = length(argtypes)
    if isa(f, IntrinsicFunction)
        if contains_is(_RESTRICTED_CHECKED_INTRINSICS, f)
            return is_restricted_const_division(f, argtypes)
        elseif contains_is(_RESTRICTED_CHECKED_DIVISIONS, f)
            n == 2 || return false
            t = widenconst(argtypes[1])
            return isprimitivetype(t) && t === widenconst(argtypes[2])
        end
        return intrinsic_nothrow(f, argtypes)
    elseif contains_is(_RESTRICTED_INLINE_BUILTINS, f)
        return true
    elseif f === Core._svec_len
        # (of anything else, this would read the first word)
        return n == 1 && widenconst(argtypes[1]) === SimpleVector
    elseif f === Core._svec_ref
        return n == 2 && widenconst(argtypes[1]) === SimpleVector && widenconst(argtypes[2]) === Int
    elseif f === compilerbarrier
        return n == 2 && compilerbarrier_nothrow(argtypes[1], nothing)
    elseif f === apply_type
        # `apply_type_nothrow` does not know all the errors. This one was evaluated.
        return apply_type_tfunc(SimpleInferenceLattice.instance, argtypes) isa Const
    elseif f === (===)
        return n == 2 && (has_flat_egal(argtypes[1]) || has_flat_egal(argtypes[2]))
    elseif f === getfield || f === isdefined
        n == 2 || return false
        t = widenconst(argtypes[1])
        isconcretetype(t) || return false
        t = t::DataType
        ismutabletype(t) || return true
        name = argtypes[2]
        isa(name, Const) || return false
        idx = try_compute_fieldidx(t, name.val)
        return idx !== nothing && isconst(t, idx)
    end
    return false
end

# Whether `Expr(:new, T, ...)` does not trap (see `jl_rc_check_new`)
is_restricted_new(@nospecialize T) =
    isconcretetype(T) && !ismutabletype(T) && !isprimitivetype(T) && (T::DataType).name !== typename(GenericMemoryRef)

# these divisions are only undefined for some divisors
function is_restricted_const_division(@nospecialize(f), argtypes::Vector{Any})
    f === Intrinsics.sdiv_int || f === Intrinsics.srem_int || f === Intrinsics.udiv_int ||
        f === Intrinsics.urem_int || return false
    length(argtypes) == 2 || return false
    divisor = argtypes[2]
    isa(divisor, Const) || return false
    t = typeof(divisor.val)
    isprimitivetype(t) && t === widenconst(argtypes[1]) || return false
    return !eq_int(divisor.val, trunc_or_sext_int(t, 0)) && !eq_int(divisor.val, trunc_or_sext_int(t, -1))
end
trunc_or_sext_int(@nospecialize(t::Type), x::Int) =
    primitive_bitsizeof(t) < primitive_bitsizeof(Int) ? trunc_int(t, x) :
    primitive_bitsizeof(t) == primitive_bitsizeof(Int) ? bitcast(t, x) : sext_int(t, x)

# Whether `===` with a value of this type compares the data of one object, or identity. For others
# the runtime follows references, for which it may not use the C stack under the mode.
function has_flat_egal(@nospecialize t)
    t = widenconst(t)
    isconcretetype(t) || return false
    t === Symbol && return true
    (t === String || t === SimpleVector || iskindtype(t)) && return false
    return isbitstype(t) || ismutabletype(t)
end

# `===` of two constants, which inference evaluates, without using C stack in proportion to their depth
function restricted_egal_tfunc(argtypes::Vector{Any})
    length(argtypes) == 3 || return nothing
    a, b = argtypes[2], argtypes[3]
    isa(a, Const) && isa(b, Const) || return nothing
    return Const(ccall(:jl_rc_egal, Cint, (Any, Any), a.val, b.val) != 0)
end

# Whether values of this type contain a `BFloat16` that codegen would keep in a register. To put one there can
# change the bits of a NaN, on machines without instructions for this type.
function has_inline_bfloat(@nospecialize t)
    t = widenconst(t)
    t === Core.BFloat16 && return true
    isa(t, Union) && return has_inline_bfloat(t.a) || has_inline_bfloat(t.b)
    isconcretetype(t) && !ismutabletype(t) || return false
    for i = 1:datatype_nfields(t)
        ft = fieldtype(t, i)
        # (others are references, also to objects of this type)
        allocatedinline(ft) && has_inline_bfloat(ft) && return true
    end
    return false
end

# Builtins that ask the method table or a binding, for which there may be no edge, or that have a new
# identity each time
function is_restricted_foldable(@nospecialize(f), argtypes::Vector{Any})
    if f === applicable || f === Core._typevar || f === Core.getglobal || f === Core.isdefinedglobal ||
            f === Core.getglobal_partition || f === Core.isdefinedglobal_partition || f === Core.get_binding_type
        return false
    elseif f === getfield || f === isdefined
        return !isempty(argtypes) && !isvarargtype(argtypes[1]) && !hasintersect(widenconst(argtypes[1]), Module)
    end
    return true
end

# Builtins that call a function, for which the frame has to be complete
is_restricted_call(@nospecialize f) = !isa(f, Builtin) || f === Core._apply_iterate || f === Core._rcjulia_call

####################
# the inferred source
####################

const _RESTRICTED_TRAP_HEADS = (:foreigncall, :cfunction, :foreignglobal, :new_opaque_closure, :copyast, :method)
const _RESTRICTED_FREE_HEADS = (:static_parameter, :throw_undef_if_not, :gc_preserve_begin, :gc_preserve_end,
    :leave, :pop_exception, :meta, :inline, :noinline, :aliasscope, :popaliasscope, :loopinfo, :code_coverage_effect)

restricted_apply(@nospecialize(f), args...) = Expr(:call, GlobalRef(Core, :_rc_apply), f, args...)

# Replace what needs a check by a call of the function that makes it, with the type that inference
# found, which holds for every call that returns.
function explicit_restricted!(src::CodeInfo, sv::OptimizationState)
    state = sv.inlining.restricted::RestrictedState
    world = get_inference_world(sv.inlining.interp)
    hasgenerator(sv.linfo.def::Method) && (state.primitive = false)
    for i = 1:length(src.code)
        if i in sv.unreachable
            # inference did not look at what this calls
            state.primitive = false
            continue
        end
        stmt = src.code[i]
        rhs = isexpr(stmt, :(=)) ? stmt.args[2] : stmt
        new = explicit_restricted(rhs, i, src, sv, state, world)
        if state.refused
            return nothing
        elseif new !== rhs
            src.ssaflags[i] &= ~(IR_FLAGS_EFFECTS | IR_FLAGS_NEEDS_EA | IR_FLAG_RSIIMO)
            sv.stmt_info[i] = NoCallInfo()
            src.code[i] = rhs === stmt ? new : Expr(:(=), stmt.args[1], new)
        end
    end
    return nothing
end

function explicit_restricted(@nospecialize(stmt), idx::Int, src::CodeInfo, sv::OptimizationState,
                             state::RestrictedState, world::UInt)
    if isa(stmt, GlobalRef)
        is_restricted_global(stmt, world) && return stmt
        return restricted_apply(GlobalRef(Core, :getglobal), stmt.mod, QuoteNode(stmt.name))
    elseif isa(stmt, ReturnNode)
        isdefined(stmt, :val) && check_restricted_operand!(state, stmt.val, world)
        return stmt
    elseif isa(stmt, GotoIfNot)
        check_restricted_operand!(state, stmt.cond, world)
        return stmt
    elseif isa(stmt, EnterNode)
        isdefined(stmt, :scope) && check_restricted_operand!(state, stmt.scope, world)
        return stmt
    elseif !isa(stmt, Expr)
        if isa(stmt, PiNode) || isa(stmt, PhiNode) || isa(stmt, PhiCNode) || isa(stmt, UpsilonNode) ||
           isa(stmt, Core.BindingPartition) || isa(stmt, Symbol)
            state.refused = true # generated code can have these
        end
        return stmt
    end
    head = stmt.head
    if stmt === _RESTRICTED_BACKEDGE_TRAP
        return copy(stmt)
    elseif contains_is(_RESTRICTED_TRAP_HEADS, head)
        # this does not evaluate the arguments
        return Expr(:call, GlobalRef(Core, :_rc_trap), QuoteNode(head))
    elseif head === :call || head === :new || head === :splatnew
        for a in stmt.args
            check_restricted_operand!(state, a, world)
        end
    end
    if head === :call
        return explicit_restricted_call(stmt, idx, src, sv, state, world)
    elseif head === :new || head === :splatnew
        T = instanceof_tfunc(argextype(stmt.args[1], src, sv.sptypes))[1]
        # (what is read from a field that was not given is not the same everywhere)
        if is_restricted_new(T) && has_flag(src.ssaflags[idx], IR_FLAG_NOTHROW) &&
                (head === :splatnew || length(stmt.args) == 1 + datatype_nfields(T))
            return stmt
        end
        return Expr(:call, GlobalRef(Core, :_rc_new), head === :splatnew, stmt.args...)
    elseif head === :the_exception
        # generated code can have this outside of a `catch` block
        return Expr(:foreigncall, Expr(:tuple, QuoteNode(:jl_rc_the_exception)), Any, svec(), 0, QuoteNode(:ccall))
    elseif head === :isdefined
        x = stmt.args[1]
        isa(x, SlotNumber) || isa(x, Argument) || isexpr(x, :static_parameter) || (state.refused = true)
    elseif head === :throw_undef_if_not
        check_restricted_operand!(state, stmt.args[2], world)
    elseif head === :gc_preserve_begin
        for a in stmt.args
            check_restricted_operand!(state, a, world)
        end
    elseif !contains_is(_RESTRICTED_FREE_HEADS, head)
        state.refused = true
    end
    return stmt
end

# An operand that is evaluated in place, and may trap: this would need a statement of its own. (Generated
# code can even have nested calls, which the interpreter runs.)
function check_restricted_operand!(state::RestrictedState, @nospecialize(x), world::UInt)
    if (isa(x, GlobalRef) && !is_restricted_global(x, world)) || isa(x, Core.BindingPartition) || isa(x, Symbol) ||
            (isa(x, Expr) && x.head !== :static_parameter)
        state.refused = true
    end
    return nothing
end

function explicit_restricted_call(stmt::Expr, idx::Int, src::CodeInfo, sv::OptimizationState,
                                  state::RestrictedState, world::UInt)
    f = singleton_type(argextype(stmt.args[1], src, sv.sptypes))
    if !isa(f, Builtin)
        state.primitive = false
        return stmt
    elseif state.primitive && (is_restricted_call(f) || !is_restricted_callee_constant(stmt.args[1], src))
        state.primitive = false
    end
    args = stmt.args[2:end]
    argtypes = Any[argextype(a, src, sv.sptypes) for a in args]
    if f === getfield && length(args) == 3 && widenconst(argtypes[3]) === Bool
        # see `drop_restricted_boundscheck`
        pop!(args)
        pop!(argtypes)
    end
    was_foldable = state.foldable
    is_restricted_foldable(f, argtypes) || (state.foldable = false)
    if f === Core._apply_iterate
        is_restricted_splat(argtypes) && return stmt
    elseif f === Core.getglobal
        if length(args) == 2 && isa(argtypes[1], Const) && isa(argtypes[2], Const)
            (mod, name) = (argtypes[1].val, argtypes[2].val)
            if isa(mod, Module) && isa(name, Symbol)
                g = GlobalRef(mod, name)
                if is_restricted_global(g, world)
                    state.foldable = was_foldable # inference has an edge for this one
                    return g
                end
            end
        end
    elseif is_restricted_inline(f, argtypes)
        return length(args) == length(stmt.args) - 1 ? stmt : Expr(:call, stmt.args[1], args...)
    end
    return restricted_apply(stmt.args[1], args...)
end

# whether every specialization of the method calls the same function here
function is_restricted_callee_constant(@nospecialize(callee), src::CodeInfo)
    if isa(callee, SSAValue)
        callee = src.code[callee.id]
    end
    return isa(callee, GlobalRef) || isa(callee, Builtin) || isa(callee, QuoteNode)
end

# Whether the inliner may flatten this `_apply_iterate(iterate, f, args...)`: `f` is not a builtin
# that would need a check, and all of the arguments are what the mode can splat
function is_restricted_splat(argtypes::Vector{Any})
    length(argtypes) >= 2 || return false
    f = singleton_type(argtypes[2])
    f === nothing && return false
    isa(f, Builtin) && f !== tuple && f !== svec && return false
    for i = 3:length(argtypes)
        t = widenconst(argtypes[i])
        t !== Union{} && (t <: Tuple || t <: Core.NamedTuple || t === SimpleVector) || return false
    end
    return true
end

#############
# the inliner
#############

restricted_height(state::RestrictedState) = state.height + 1

# Whether the frame of `mi`, whose code has the given `info`, may be hidden in the code that `state`
# is about. All the calls that it stands for have to be permitted by what is known now.
function may_hide_frames(state::RestrictedState, mi::MethodInstance, info::Union{Nothing,RestrictedInfo})
    info === nothing && return false
    (has_restricted_flag(info, RESTRICTED_RECORD) || has_restricted_flag(info, RESTRICTED_REFUSED)) && return false
    # What it calls is only known to be smaller than this frame. If this were hidden, it could be compared with
    # another one.
    has_restricted_flag(info, RESTRICTED_DESCENDS) && return false
    # `throw_undef_if_not` of an inlined body would not say that this is a static parameter
    validate_sparams(mi.sparam_vals) || return false
    leaf = has_restricted_flag(info, RESTRICTED_LEAF)
    method = state.mi.def
    nsame = 0
    smaller = other = true
    for i = 0:length(info.hidden)
        h = i == 0 ? mi : info.hidden[i]::MethodInstance
        i == 0 && has_restricted_flag(info, RESTRICTED_PRIMITIVE) && continue
        h.def === method || continue
        nsame += 1
        permit = ccall(:jl_rc_types_permit, Cint, (Any, Any), h, state.mi)
        smaller &= (permit & 1) != 0
        other &= (permit & 2) != 0
    end
    # If these are nested in one another, the order between them was checked where they were
    # hidden, but there the outermost one was one of them, and now it is the frame of `state.mi`.
    # That only matters if they are permitted for having other types.
    # If the code still makes calls, these can only be compared with the innermost frame of their method.
    return nsame == 0 || (leaf && (other || (nsame == 1 && smaller)))
end

# The statements of a body that is about to be inlined get one frame more around them
function add_restricted_frame!(ir::IRCode)
    for i = 1:length(ir.stmts)
        ir.stmts[i][:flag] += one(UInt32) << IR_FLAG_RESTRICTED_DEPTH_SHIFT
    end
    @assert isempty(ir.new_nodes)
    return nothing
end

function hide_frames!(state::RestrictedState, mi::MethodInstance, info::RestrictedInfo)
    state.height = max(state.height, info.height)
    has_restricted_flag(info, RESTRICTED_FOLDABLE) || (state.foldable = false)
    has_restricted_flag(info, RESTRICTED_PRIMITIVE) || contains_is(state.hidden, mi) || push!(state.hidden, mi)
    for h in info.hidden
        contains_is(state.hidden, h) || push!(state.hidden, h)
    end
    return nothing
end

#######################
# constants as arguments
#######################

# Nested constant propagation uses the stack, about 25 kB for each level. No result under the mode is as good as one
# that is `:nothrow`, so there is always a reason to try, down any chain of calls that were inferred before.
const RESTRICTED_MAX_CONSTPROP_DEPTH = 40

function is_constprop_too_deep(sv::AbsIntState)
    isa(sv, InferenceState) || return true
    depth = 0
    for frame in sv.callstack
        isa(frame, InferenceState) && is_constproped(frame) && (depth += 1)
    end
    return depth >= RESTRICTED_MAX_CONSTPROP_DEPTH
end

# How many calls the interpreter may make to find the result of one
const RESTRICTED_MAX_FOLD_CALLS = 200

# A call with constant arguments, and what it returns. Its frames count as hidden ones.
struct RestrictedFoldResult <: InferredCallResult
    edge::CodeInstance
    proof::InferenceProof
    value::Any
    info::RestrictedInfo
    RestrictedFoldResult(edge::CodeInstance, proof::InferenceProof, @nospecialize(value), info::RestrictedInfo) =
        new(edge, proof, value, info)
end

# Run a call with constant arguments under the mode. If it returns, that is what it does each time, provided that
# the frames that it took are permitted where the result is used.
function fold_restricted_call(interp::AbstractInterpreter, result::MethodCallResult, @nospecialize(f),
                              arginfo::ArgInfo)
    (; edge, call_result) = result
    edge === nothing && return nothing
    info = get_restricted_info(edge)
    info !== nothing && has_restricted_flag(info, RESTRICTED_FOLDABLE) || return nothing
    f !== nothing && is_all_const_arg(arginfo, #=start=#2) || return nothing
    args = collect_const_args(arginfo, #=start=#2)
    pushfirst!(args, f)
    mis = Any[]
    ret = ccall(:jl_rc_fold, Any, (UInt, Int, Any, Any), get_inference_world(interp), RESTRICTED_MAX_FOLD_CALLS, args, mis)
    ret === nothing && return nothing
    ret = ret::SimpleVector
    value, height = ret[1], ret[2]::Int
    is_inlineable_constant(value) || return nothing
    hidden = Any[]
    for mi in mis
        mi = mi::MethodInstance
        # leave out what never calls a function, if that is known
        ci = get(code_cache(interp), mi, nothing)
        if isa(ci, CodeInstance)
            info = get_restricted_info(ci)
            info !== nothing && has_restricted_flag(info, RESTRICTED_PRIMITIVE) && continue
        end
        push!(hidden, mi)
    end
    info = RestrictedInfo(svec(hidden...), height, Int(RESTRICTED_PRIMITIVE | RESTRICTED_LEAF | RESTRICTED_FOLDABLE), svec())
    proof = call_result === nothing ? edge : inference_proof(call_result)
    return ConstCallResult(Const(value), Bottom, RestrictedFoldResult(edge, proof, value, info), RESTRICTED_EFFECTS)
end

function handle_restricted_fold!(cases::Vector{InliningCase}, result::RestrictedFoldResult, match::MethodMatch,
                                 @nospecialize(info::CallInfo), state::InliningState)
    (; edge) = result
    restricted = state.restricted::RestrictedState
    mi = get_ci_mi(edge)
    et = InliningEdgeTracker(state)
    add_inlining_edge!(et, edge)
    add_inference_proof!(et.edges, result.proof, edge)
    if may_hide_frames(restricted, mi, result.info)
        hide_frames!(restricted, mi, result.info)
        case = ConstantCase(quoted(result.value))
    else
        case = compileable_specialization(edge, RESTRICTED_EFFECTS, et, info, state)
        case === nothing && return false
    end
    push!(cases, InliningCase(match.spec_types, case))
    return true
end

#########################
# the code after inlining
#########################

# The largest sum of what the values of a function take up on the stack. The cap on frames is
# there so that the C stack is enough, and the interpreter allocates large values.
const RESTRICTED_MAX_FRAME_SIZE = 4096

# Make the calls that are left explicit, find out what they can reach, and check the order of a
# method that calls itself.
#
# A record of this frame is needed if it may have to be compared with one that is not seen here. Of
# the calls of this method that are, those of the same method instance are checked in front of the call, and
# those at smaller types are permitted in any case.
function finalize_restricted!(ir::IRCode, sv::OptimizationState)
    state = sv.inlining.restricted::RestrictedState
    mi = state.mi
    method = mi.def::Method
    world = get_inference_world(sv.inlining.interp)
    leaf = true
    open = false   # something is called that is not known
    record = false # what is called may come back to this method, and may have to be compared with this frame
    descends = false # a method instance of the same method is called, at smaller types
    reach = Any[method]
    for h in state.hidden # these run here, too
        m = (h::MethodInstance).def
        contains_is(reach, m) || push!(reach, m)
    end
    itself = Int[]
    framesize = argsize = 0
    for t in ir.argtypes
        argsize += restricted_stack_size(t)
        has_inline_bfloat(t) && (state.refused = true)
    end
    for i = 1:length(ir.stmts)
        inst = ir[SSAValue(i)]
        framesize += restricted_stack_size(inst[:type])
        has_inline_bfloat(inst[:type]) && (state.refused = true)
        stmt = inst[:stmt]
        isa(stmt, Expr) || continue
        if stmt.head === :invoke
            leaf = false
            callee = stmt.args[1]
            if !isa(callee, CodeInstance)
                restricted_apply!(inst, stmt.args[2:end])
                open = true
                continue
            end
            target = get_ci_mi(callee)
            if target === mi
                push!(itself, i)
                continue
            end
            info = get_restricted_info(callee)
            if info === nothing || info.reach === nothing
                open = true # it is in a cycle with this method, or calls something unknown
                continue
            end
            if !contains_is(reach, callee) && may_reach(callee, method)
                # What the target hides may only be permitted because its key is not larger than that of the
                # outermost frame of the method, which could be this one.
                if target.def === method && !has_restricted_flag(info, RESTRICTED_RECORD) &&
                        !hides_method(info, method) &&
                        (ccall(:jl_rc_types_permit, Cint, (Any, Any), target, mi) & 1) != 0
                    descends = true
                else
                    record = true
                end
            end
            has_restricted_flag(info, RESTRICTED_FOLDABLE) || (state.foldable = false)
            contains_is(reach, callee) || push!(reach, callee)
        elseif stmt.head === :call
            f = singleton_type(argextype(stmt.args[1], ir))
            if f === Core._rc_apply
                if is_restricted_call(singleton_type(argextype(stmt.args[2], ir)))
                    leaf = false
                    open = true
                end
            elseif !isa(f, Builtin)
                restricted_apply!(inst, stmt.args)
                leaf = false
                open = true
            elseif f === Core._apply_iterate
                restricted_apply!(inst, stmt.args)
                leaf = false
                open = true
            elseif !is_restricted_builtin(f)
                # the inliner wrote this one
                argtypes = Any[argextype(stmt.args[j], ir) for j = 2:length(stmt.args)]
                is_restricted_inline(f, argtypes) || restricted_apply!(inst, stmt.args)
            end
        end
    end
    height = restricted_height(state)
    if !isempty(itself)
        if !open && !record && has_static_restricted_key(mi, method)
            for i in itself
                check_restricted_descent!(ir, i, ir[SSAValue(i)][:stmt]::Expr, mi)
            end
            height += 1 # so that this order is only asked for if there is room for the call
        else
            record = true
        end
    end
    framesize += (open || record) ? 2argsize : argsize # the record has a copy
    framesize > RESTRICTED_MAX_FRAME_SIZE && (state.refused = true)
    flags = 0
    descends && (flags |= Int(RESTRICTED_DESCENDS))
    (open || record) && (flags |= Int(RESTRICTED_RECORD))
    !open && state.foldable && (flags |= Int(RESTRICTED_FOLDABLE))
    leaf && (flags |= Int(RESTRICTED_LEAF))
    state.primitive && (flags |= Int(RESTRICTED_PRIMITIVE))
    return RestrictedInfo(svec(state.hidden...), height, flags, open ? nothing : svec(reach...))
end

function restricted_stack_size(@nospecialize t)
    t = widenconst(t)
    isconcretetype(t) && !ismutabletype(t) || return 0
    sz = Int(datatype_layoutsize(t))
    return sz > 128 ? sz : 0
end

function hides_method(info::RestrictedInfo, method::Method)
    for h in info.hidden
        (h::MethodInstance).def === method && return true
    end
    return false
end

# Whether a frame of `method` can be at or below one of `callee`
function may_reach(callee::CodeInstance, method::Method)
    seen = IdSet{CodeInstance}()
    push!(seen, callee)
    worklist = CodeInstance[callee]
    while !isempty(worklist)
        info = get_restricted_info(pop!(worklist))
        info === nothing && return true
        reach = info.reach
        reach === nothing && return true
        for i = 1:length(reach)
            x = reach[i]
            if isa(x, CodeInstance)
                x in seen && continue
                push!(seen, x)
                push!(worklist, x)
            elseif x === method
                return true
            end
        end
    end
    return false
end

is_restricted_builtin(@nospecialize f) =
    f === Core._rc_apply || f === Core._rc_descend || f === Core._rc_new || f === Core._rc_trap

function restricted_apply!(inst::Instruction, args::Vector{Any})
    inst[:stmt] = restricted_apply(args...)
    inst[:info] = NoCallInfo()
    inst[:flag] &= ~(IR_FLAGS_EFFECTS | IR_FLAGS_NEEDS_EA | IR_FLAG_RSIIMO)
    return nothing
end

# Whether all calls of `mi` have the same key (see "re-entry at other types" in src/interpreter.c), so that
# one that is made by another has to decrease
function has_static_restricted_key(mi::MethodInstance, method::Method)
    method.isva && return false
    types = mi.specTypes
    isa(types, DataType) || return false
    for i = 1:length(types.parameters)
        t = types.parameters[i]
        isvarargtype(t) && return false
        if isType(t)
            # (a `TypeEq` has more than one instance)
            isTypeEgal(t) && !has_free_typevars(type_parameter(t)) || return false
        else
            isconcretetype(t) && !(t <: Type) || return false
        end
    end
    return true
end

# In front of statement `idx`, which calls `mi` from its own code: check that the arguments decrease,
# in the order of `rc_args_smaller` in src/interpreter.c, of which this leaves out what is known.
function check_restricted_descent!(ir::IRCode, idx::Int, invoke::Expr, mi::MethodInstance)
    types = (mi.specTypes::DataType).parameters
    newargs, oldargs = Any[], Any[]
    smaller = false
    for i = 1:length(types)
        t = types[i]
        a = invoke.args[i + 1]
        (isType(t) || issingletontype(t) || a === Argument(i)) && continue
        if is_restricted_part(ir, a, i, t)
            smaller = true
            break
        end
        push!(newargs, a)
        push!(oldargs, Argument(i))
    end
    if !isempty(newargs)
        check = Expr(:call, GlobalRef(Core, :_rc_descend), smaller, newargs..., oldargs...)
    elseif smaller
        return nothing
    else
        check = Expr(:call, GlobalRef(Core, :_rc_trap), QuoteNode(:recursion))
    end
    insert_node!(ir, idx, NewInstruction(check, Nothing))
    return nothing
end

# Whether `a` was read from a field of argument `i`, and both have type `t`
function is_restricted_part(ir::IRCode, @nospecialize(a), i::Int, @nospecialize(t))
    (isbitstype(t) || ismutabletype(t) || datatype_nfields(t) > 1024) && return false
    while isa(a, SSAValue)
        a = ir[a][:stmt]
        if isa(a, PiNode)
            a = a.val
        end
    end
    isexpr(a, :call) && length(a.args) == 3 || return false
    return a.args[2] === Argument(i) && singleton_type(argextype(a.args[1], ir)) === getfield
end

# Code that only the interpreter can run. It is never entered (see `rc_admit`).
function refused_restricted_ir(sv::OptimizationState)
    src = copy(sv.src)
    src.code = Any[Expr(:call, GlobalRef(Core, :_rc_trap), QuoteNode(:refused)), ReturnNode()]
    src.ssavaluetypes = Any[Union{}, Union{}]
    src.ssaflags = UInt32[IR_FLAG_NULL, IR_FLAG_NULL]
    src.debuginfo = DebugInfo(sv.linfo)
    ir = inflate_ir!(src, sv.sptypes, sv.slottypes[1:Int(src.nargs)])
    ir.debuginfo.def = sv.linfo
    return ir
end

###############################
# the pipeline of the optimizer
###############################

function optimize_restricted(interp::AbstractInterpreter, opt::OptimizationState, caller::InferenceResult)
    state = opt.inlining.restricted::RestrictedState
    explicit_restricted!(opt.src, opt)
    local ir::IRCode
    info = nothing
    if !state.refused
        ir = convert_to_ircode!(opt.src, opt)
        ir = slot2reg(ir, opt.src, opt)
        ir = compact!(ir)
        ir = ssa_inlining_pass!(ir, opt.inlining, false)
        ir = compact!(ir)
        info = finalize_restricted!(ir, opt)
        ir = compact!(ir)
        ir = sroa_pass!(ir, opt.inlining)
        ir = reformulate_globals_pass!(ir, opt)
        ir, made_changes = adce_pass!(ir, opt.inlining)
        made_changes && (ir = compact!(ir, true))
        recheck_restricted!(ir)
        if is_asserts()
            verify_ir(ir, true, false, optimizer_lattice(interp), opt.linfo)
            verify_linetable(ir.debuginfo, length(ir.stmts))
        end
        verify_restricted(ir, get_inference_world(interp))
    end
    if state.refused
        ir = refused_restricted_ir(opt)
        info = nothing
    end
    if info === nothing
        info = RestrictedInfo(svec(), 1, Int(RESTRICTED_RECORD | RESTRICTED_REFUSED), nothing)
    end
    set_restricted_info!(caller, info)
    finishopt!(interp, opt, ir)
    return nothing
end

##############
# the verifier
##############

# An operand can have a wider type now than when it was looked at, since the passes replace
# a value by one that it was made of. Then the operation has to be checked after all.
function recheck_restricted!(ir::IRCode)
    for i = 1:length(ir.stmts)
        inst = ir[SSAValue(i)]
        stmt = inst[:stmt]
        isexpr(stmt, :call) || continue
        f = singleton_type(argextype(stmt.args[1], ir))
        isa(f, Builtin) && !is_restricted_builtin(f) || continue
        argtypes = Any[argextype(stmt.args[j], ir) for j = 2:length(stmt.args)]
        is_restricted_inline(f, argtypes) || restricted_apply!(inst, stmt.args)
    end
    return nothing
end

"""
    verify_restricted(ir::IRCode, world::UInt)

Check that each statement of the final code is one that may run under RCJulia mode, and that there is no loop. The
error is one of the compiler, not of the program: it is reported, and the interpreter runs the method.
"""
function verify_restricted(ir::IRCode, world::UInt)
    is_acyclic(ir.cfg) || error("the code for RCJulia mode has a loop")
    for i = 1:length(ir.stmts)
        stmt = ir[SSAValue(i)][:stmt]
        is_verified_restricted(stmt, ir, world) ||
            error("the code for RCJulia mode has a statement that is not allowed")
    end
    return nothing
end

function is_acyclic(cfg::CFG)
    nblocks = length(cfg.blocks)
    forward = true
    for bb = 1:nblocks, succ in cfg.blocks[bb].succs
        forward &= succ > bb
    end
    forward && return true
    # The inliner can put a block in front of one that jumps to it. Take away the blocks that nothing jumps to, until
    # none is left.
    npreds = zeros(Int, nblocks)
    for bb = 1:nblocks, succ in cfg.blocks[bb].succs
        npreds[succ] += 1
    end
    worklist = Int[]
    for bb = 1:nblocks
        npreds[bb] == 0 && push!(worklist, bb)
    end
    ntaken = 0
    while !isempty(worklist)
        bb = pop!(worklist)
        ntaken += 1
        for succ in cfg.blocks[bb].succs
            npreds[succ] -= 1
            npreds[succ] == 0 && push!(worklist, succ)
        end
    end
    return ntaken == nblocks
end

function is_verified_restricted(@nospecialize(stmt), ir::IRCode, world::UInt)
    if isa(stmt, Expr)
        head = stmt.head
        if head === :invoke || head === :call || head === :new || head === :splatnew
            for a in stmt.args
                is_verified_restricted_operand(a, world) || return false
            end
        end
        if head === :invoke
            callee = stmt.args[1]
            return isa(callee, CodeInstance) && callee.owner === RESTRICTED_OWNER
        elseif head === :call
            f = singleton_type(argextype(stmt.args[1], ir))
            isa(f, Builtin) || return false
            is_restricted_builtin(f) && return true
            return is_restricted_inline(f, Any[argextype(stmt.args[j], ir) for j = 2:length(stmt.args)])
        elseif head === :new || head === :splatnew
            T = instanceof_tfunc(argextype(stmt.args[1], ir))[1]
            return is_restricted_new(T)
        elseif head === :foreigncall
            name = stmt.args[1]
            isexpr(name, :tuple) && length(name.args) == 1 || return false
            name = name.args[1]
            return isa(name, QuoteNode) && name.value === :jl_rc_the_exception
        end
        return head === :isdefined || contains_is(_RESTRICTED_FREE_HEADS, head)
    end
    for ur in userefs(stmt)
        is_verified_restricted_operand(ur[], world) || return false
    end
    return is_verified_restricted_operand(stmt, world)
end

function is_verified_restricted_operand(@nospecialize(x), world::UInt)
    if isa(x, GlobalRef)
        return is_restricted_global(x, world)
    elseif isa(x, Core.BindingPartition)
        return is_restricted_partition(x)
    end
    return !isa(x, Symbol)
end

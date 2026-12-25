# This file is a part of Julia. License is MIT: https://julialang.org/license

# Tests for RCJulia — restricted-capability evaluation mode
# (`Core._rcjulia_call`): an execution mode that is `:foldable` by
# construction. Operations requiring a withheld capability throw
# CapabilityError instead of executing.

using Test

pcall(f, args...) = Core._rcjulia_call(Base.get_world_counter(), f, args...)

# Helpers defined at toplevel so they have stable method identities.
rc_add(x, y) = x + y
rc_tuplen(t) = nfields(t)
struct RCJuliaParams{R,C} end
rc_paramprod(::Type{P}) where {P} = (P.parameters[1]::Int) * (P.parameters[2]::Int)
rc_throws(x) = x < 0 ? throw(DomainError(x, "negative")) : x
rc_loop(n) = (s = 0; for i = 1:n; s += i; end; s)
rc_splat(t) = tuple(t...)
rc_gen(::Val{N}) where {N} = ntuple(identity, Val(N))
rc_reads_global() = RCJULIA_NONCONST_GLOBAL
rc_reads_const() = RCJULIA_CONST_GLOBAL
rc_closure_call(f, x) = f(x)
rc_nested_call(w, f) = Core._rcjulia_call(w, f)

# recursion shapes, exercising the well-founded order
rc_countdown(n) = n <= 0 ? 0 : rc_countdown(n - 1)            # bits value decreases
rc_countup(n) = n >= 10 ? n : rc_countup(n + 1)               # bits value increases
rc_same(x) = rc_same(x)                                       # egal re-entry
rc_below_zero(n) = n == -3 ? 0 : rc_below_zero(n - 1)         # crosses into negative bits
rc_fact(n) = n <= 1 ? 1 : n * rc_fact(n - 1)
rc_peel(t) = t === () ? 0 : rc_peel(Base.tail(t))             # typeof(t) shrinks structurally
rc_val_descent(::Val{0}) = 0
rc_val_descent(::Val{N}) where {N} = rc_val_descent(Val(N - 1)) # type parameter decreases
rc_ttail(::Type{T}) where {T<:Tuple} = Tuple{Base.argtail(T.parameters...)...}
rc_tdesc(::Type{T}) where {T<:Tuple} =                        # type argument shrinks structurally
    T === Tuple{} ? 0 : 1 + rc_tdesc(rc_ttail(T))
rc_mutual_a(n) = n <= 0 ? 0 : rc_mutual_b(n)
rc_mutual_b(n) = rc_mutual_a(n - 1)

global RCJULIA_NONCONST_GLOBAL::Int = 1
const RCJULIA_CONST_GLOBAL = 42

mutable struct RCJuliaMutable
    x::Int
end
struct RCJuliaImmutable
    x::Int
end
mutable struct RCJuliaMutableConst
    const c::Int
    x::Int
end

# Two generations of a method, with the world in between captured (at
# toplevel, so later statements see the redefinition).
rc_redefined() = 1
const RCJULIA_WORLD1 = Base.get_world_counter()
rc_redefined() = 2
const RCJULIA_WORLD2 = Base.get_world_counter()

@testset "basic evaluation" begin
    @test pcall(rc_add, 1, 2) === 3
    @test pcall(rc_add, 1.5, 2.5) === 4.0
    @test pcall(tuple, 1, 2) === (1, 2)
    @test pcall(rc_tuplen, (1, 2, 3)) === 3
    @test pcall(typeof, 1) === Int
    @test pcall(===, 1, 1) === true
    # construction of immutables is legal
    @test pcall(RCJuliaImmutable, 7) === RCJuliaImmutable(7)
    @test pcall(getfield, RCJuliaImmutable(7), :x) === 7
    # type computation
    @test pcall(Core.apply_type, NTuple, 3, Float64) === NTuple{3,Float64}
    @test pcall(fieldtype, RCJuliaImmutable, 1) === Int
end

@testset "const fields of mutable objects are readable" begin
    # `const` fields never change after construction, so reading them is
    # consistent; this is also what admits set-once runtime metadata such as
    # DataType.parameters (the computed-field-types use case)
    @test pcall(rc_paramprod, RCJuliaParams{2,3}) === 6
    let m = RCJuliaMutableConst(1, 2)
        @test pcall(getfield, m, :c) === 1
        @test pcall(isdefined, m, :c) === true
        @test_throws CapabilityError pcall(getfield, m, :x)
        @test_throws CapabilityError pcall(isdefined, m, :x)
    end
end

@testset "tuple splatting and generated functions" begin
    @test pcall(rc_splat, (1, 2, 3)) === (1, 2, 3)
    # generated function expansion is always permitted; the expanded code
    # then executes under the mode
    @test pcall(rc_gen, Val(3)) === (1, 2, 3)
    # splatting an array reads mutable memory
    let a = [1, 2, 3]
        @test_throws CapabilityError pcall(rc_splat, a)
    end
end

@testset "consistent throwing is permitted" begin
    @test pcall(rc_throws, 1) === 1
    @test_throws DomainError pcall(rc_throws, -1)
    @test_throws DivideError pcall(div, 1, 0)
    # after an exception propagates out, the mode is fully exited
    @test RCJULIA_NONCONST_GLOBAL === 1
end

@testset "mutable memory reads are trapped" begin
    let m = RCJuliaMutable(1)
        @test_throws CapabilityError pcall(getfield, m, :x)
        @test_throws CapabilityError pcall(isdefined, m, :x)
    end
    let a = [1, 2, 3]
        @test_throws CapabilityError pcall(getindex, a, 1)
        @test_throws CapabilityError pcall(length, a)
    end
end

@testset "mutation and mutable allocation are trapped" begin
    let m = RCJuliaMutable(1)
        @test_throws CapabilityError pcall(setfield!, m, :x, 2)
        @test m.x === 1
    end
    @test_throws CapabilityError pcall(RCJuliaMutable, 1)
    @test_throws CapabilityError pcall(Vector{Int}, undef, 3)
    @test_throws CapabilityError pcall(push!, Int[], 1)
    # string building goes through IOBuffer/Memory
    @test_throws CapabilityError pcall(string, 1, "x")
end

@testset "globals" begin
    @test pcall(rc_reads_const) === 42
    @test pcall(getglobal, @__MODULE__, :RCJULIA_CONST_GLOBAL) === 42
    @test_throws CapabilityError pcall(rc_reads_global)
    @test_throws CapabilityError pcall(getglobal, @__MODULE__, :RCJULIA_NONCONST_GLOBAL)
    @test_throws CapabilityError pcall(setglobal!, @__MODULE__, :RCJULIA_NONCONST_GLOBAL, 2)
    @test pcall(isdefinedglobal, @__MODULE__, :RCJULIA_CONST_GLOBAL) === true
    @test pcall(isdefinedglobal, @__MODULE__, :this_name_is_not_defined_anywhere) === false
    @test_throws CapabilityError pcall(isdefinedglobal, @__MODULE__, :RCJULIA_NONCONST_GLOBAL)
    @test_throws UndefVarError pcall(getglobal, @__MODULE__, :this_name_is_not_defined_anywhere)
end

@testset "well-founded recursion" begin
    # loops have backedges: iteration must be expressed as recursion
    @test_throws CapabilityError pcall(rc_loop, 3)
    # value recursion with decreasing bits is permitted
    @test pcall(rc_countdown, 5) === 0
    @test pcall(rc_fact, 5) === 120
    # increasing bits is not a decrease in the order
    @test_throws CapabilityError pcall(rc_countup, 0)
    # egal re-entry is guaranteed divergent under consistency
    @test_throws CapabilityError pcall(rc_same, 1)
    # the bits order is unsigned: -1 is larger than 0
    @test_throws CapabilityError pcall(rc_below_zero, 0)
    # structurally smaller types: tuple peeling and type-argument descent
    @test pcall(rc_peel, (1, 2, 3)) === 0
    @test pcall(rc_tdesc, Tuple{Int,Int,Int}) === 3
    # descent through distinct specializations (decreasing type parameter)
    @test pcall(rc_val_descent, Val(10)) === 0
    # mutual recursion, each method decreasing per occurrence
    @test pcall(rc_mutual_a, 5) === 0
    # the physical frame cap fires deterministically before stack overflow
    @test_throws CapabilityError pcall(rc_val_descent, Val(2000))
    let err = try pcall(rc_val_descent, Val(2000)); nothing catch e; e end
        @test err isa CapabilityError && err.op === :depth_limit
    end
    let err = try pcall(rc_countup, 0); nothing catch e; e end
        @test err isa CapabilityError && err.op === :recursion
    end
end

@testset "world-mutating and impure operations are trapped" begin
    @test_throws CapabilityError pcall(Core.eval, @__MODULE__, :(1 + 1))
    @test_throws CapabilityError pcall(Core.invokelatest, rc_add, 1, 2)
    @test_throws CapabilityError pcall(Core.finalizer, identity, RCJuliaMutable(1))
    @test_throws CapabilityError pcall(Core.current_scope)
    @test_throws CapabilityError pcall(Core._expr, :call, :f)
    @test_throws CapabilityError pcall(print, "hello")
    @test_throws CapabilityError pcall(time_ns)
end

@testset "world freezing" begin
    # a frozen world sees the definitions of that world
    @test Core._rcjulia_call(RCJULIA_WORLD1, rc_redefined) === 1
    @test Core._rcjulia_call(RCJULIA_WORLD2, rc_redefined) === 2
    @test pcall(rc_redefined) === 2
    # nesting may lower the frozen world...
    @test Core._rcjulia_call(RCJULIA_WORLD2, rc_nested_call, RCJULIA_WORLD1, rc_redefined) === 1
    # ...but not raise it
    @test_throws CapabilityError Core._rcjulia_call(RCJULIA_WORLD1, rc_nested_call, RCJULIA_WORLD2, rc_redefined)
end

@testset "closures and higher-order calls" begin
    @test pcall(rc_closure_call, x -> x + 1, 1) === 2
    @test pcall(map, x -> 2x, (1, 2, 3)) === (2, 4, 6)
end

@testset "CapabilityError" begin
    @test CapabilityError <: Exception
    err = try
        pcall(rc_loop, 1)
        nothing
    catch e
        e
    end
    @test err isa CapabilityError
    @test err.op === :backedge
    @test occursin("RCJulia", sprint(showerror, err))
    # the trap is deterministic; the exception is egal across replays
    err2 = try pcall(rc_loop, 1); nothing catch e; e end
    @test err === err2
end

@testset "every builtin and intrinsic has decided RCJulia semantics" begin
    # This test is the audited classification of ALL builtins and intrinsics
    # for RCJulia mode. When adding a builtin or intrinsic, you must decide
    # its RCJulia semantics and add it to exactly one set below (and, for
    # trapped operations, add the corresponding `jl_check_rc` in the runtime).

    # Builtins that execute under the mode (their semantics are consistent in
    # a frozen world, or their C implementation performs no restricted
    # operation).
    BUILTIN_ALLOWED = Set([
        "_compute_sparams", "_rcjulia_call", "_svec_len", "_svec_ref",
        "_typevar", "applicable", "apply_type", "bitsizeof", "compilerbarrier",
        "donotdelete", "fieldtype", "get_binding_type", "===", "isa", "<:",
        "ifelse", "intrinsic_call", "memoryrefnew", "memoryrefoffset",
        "nfields", "sizeof", "svec", "throw", "throw_methoderror", "tuple",
        "typeassert", "typeof", "has_free_typevars",
    ])
    # Builtins that execute conditionally: legal on immutable/`const`/
    # tuple-splat operands, CapabilityError otherwise.
    BUILTIN_CONDITIONAL = Set([
        "getfield", "getglobal", "getglobal_partition", "isdefined",
        "isdefinedglobal", "isdefinedglobal_partition", "_apply_iterate",
        "_rethrow",
    ])
    # Builtins that always throw CapabilityError under the mode. (Those that start with `_rc_`
    # are for compiled code, which calls them without asking whether it may.)
    BUILTIN_TRAPPED = Set([
        "_rc_apply", "_rc_descend", "_rc_new", "_rc_trap",
        "_abstracttype", "_call_in_world_total", "_equiv_typedef", "_expr",
        "_import", "_new_cancel_source", "_primitivetype", "_setsuper!",
        "_structtype", "_task", "_typebody!", "_using", "cancellation_point!",
        "const_memoryrefget", "current_scope", "declare_const",
        "declare_global", "define_method", "depwarn_binding",
        "finalizer", "invoke", "invoke_in_world", "invokelatest", "memorynew",
        "memoryref_isassigned", "memoryrefget", "memoryrefmodify!",
        "memoryrefreplace!", "memoryrefset!", "memoryrefsetonce!",
        "memoryrefunset!", "memoryrefswap!", "modifyfield!", "modifyglobal!",
        "modifyglobal_partition", "replaceglobal_partition",
        "setglobal_partition", "setglobalonce_partition",
        "swapglobal_partition", "unsafe_memoryrefload",
        "unsafe_memoryrefstore!", "opaque_closure_call", "replacefield!", "replaceglobal!", "setfield!",
        "setfieldonce!", "setglobal!", "setglobalonce!", "swapfield!",
        "swapglobal!", "task_result_type",
    ])
    classified = union(BUILTIN_ALLOWED, BUILTIN_CONDITIONAL, BUILTIN_TRAPPED)
    @test isempty(intersect(BUILTIN_ALLOWED, BUILTIN_TRAPPED))
    @test isempty(intersect(BUILTIN_CONDITIONAL, BUILTIN_TRAPPED))
    # every builtin reachable as a Core binding is classified; classification
    # is by function identity (via the canonical creation name), so alias
    # bindings such as `Core.getproperty === Core.getfield` and
    # `Core._call_latest === Core.invokelatest` inherit their target's semantics
    for n in names(Core; all=true)
        isdefined(Core, n) || continue
        f = getglobal(Core, n)
        f isa Core.Builtin || continue
        @test string(nameof(f)) in classified
    end
    # and the classification exactly matches the full builtin table when the
    # runtime sources are available (covers builtins not bound in Core, such
    # as opaque_closure_call)
    proto = joinpath(@__DIR__, "..", "src", "builtin_proto.h")
    if isfile(proto)
        tbl = Set(m.captures[1] for m in eachmatch(r"XX\(\w+,\s*\"([^\"]+)\"\)", read(proto, String)))
        @test tbl == classified
    end

    # Intrinsics that always throw CapabilityError under the mode: pointer
    # and atomic memory access, machine queries, library symbol lookup, and
    # native-code execution.
    INTRINSIC_TRAPPED = Set([
        :pointerref, :pointerset, :atomic_fence, :atomic_pointerref,
        :atomic_pointerset, :atomic_pointerswap, :atomic_pointermodify,
        :atomic_pointerreplace, :cglobal, :cpu_supports, :have_fma, :llvmcall,
    ])
    # All other intrinsics are value-deterministic and allowed. (The
    # fast-math aliases and `muladd_float` share the strict runtime
    # implementations, and code that is compiled for the mode is pinned to those
    # semantics.
    # The hidden `cglobal_auto` shares `cglobal`'s trap.)
    INTRINSIC_ALLOWED = Set([
        :abs_float, :add_float, :add_float_fast, :add_int, :add_ptr, :and_int,
        :ashr_int, :bitcast, :bswap_int, :ceil_llvm, :checked_sadd_int,
        :checked_sdiv_int, :checked_smul_int, :checked_srem_int,
        :checked_ssub_int, :checked_uadd_int, :checked_udiv_int,
        :checked_umul_int, :checked_urem_int, :checked_usub_int,
        :copysign_float, :ctlz_int, :ctpop_int, :cttz_int, :div_float,
        :div_float_fast, :eq_float, :eq_float_fast, :eq_int, :flipsign_int,
        :floor_llvm, :fma_float, :fpext, :fpiseq, :fptosi, :fptoui, :fptrunc,
        :le_float, :le_float_fast, :lshr_int, :lt_float, :lt_float_fast,
        :max_float, :max_float_fast, :min_float, :min_float_fast, :mul_float,
        :mul_float_fast, :mul_int, :muladd_float, :ne_float, :ne_float_fast,
        :ne_int, :neg_float, :neg_float_fast, :neg_int, :not_int, :or_int,
        :rint_llvm, :sdiv_int, :sext_int, :shl_int, :sitofp, :sle_int,
        :slt_int, :sqrt_llvm, :sqrt_llvm_fast, :srem_int, :sub_float,
        :sub_float_fast, :sub_int, :sub_ptr, :trunc_int, :trunc_llvm,
        :udiv_int, :uitofp, :ule_int, :ult_int, :urem_int, :xor_int,
        :zext_int,
    ])
    @test isempty(intersect(INTRINSIC_ALLOWED, INTRINSIC_TRAPPED))
    intr_classified = union(INTRINSIC_ALLOWED, INTRINSIC_TRAPPED)
    for n in names(Core.Intrinsics; all=true)
        isdefined(Core.Intrinsics, n) || continue
        getglobal(Core.Intrinsics, n) isa Core.IntrinsicFunction || continue
        @test n in intr_classified
    end

    # spot-check that the trapped intrinsics actually trap (before touching
    # their operands)
    p = Ptr{Int}(0)
    @test_throws CapabilityError pcall(Core.Intrinsics.pointerref, p, 1, 1)
    @test_throws CapabilityError pcall(Core.Intrinsics.pointerset, p, 1, 1, 1)
    @test_throws CapabilityError pcall(Core.Intrinsics.atomic_pointerref, p, :monotonic)
    @test_throws CapabilityError pcall(Core.Intrinsics.atomic_fence, :seq_cst, :system)
    @test_throws CapabilityError pcall(Core.Intrinsics.have_fma, Float64)
    @test_throws CapabilityError pcall(Core.Intrinsics.cpu_supports, :sse2)
    @test_throws CapabilityError pcall(Core.Intrinsics.cglobal, :jl_n_threads, Int)
    @test_throws CapabilityError pcall(Core.Intrinsics.llvmcall)
end

# quoted `Expr` literals materialize fresh mutable ASTs (copyast) and trap;
# quoted immutables (QuoteNode of a Symbol) are plain values and are fine
rc_quoted_expr() = :(1 + 2)
rc_quoted_sym() = :a_symbol
@testset "quoted AST literals" begin
    @test_throws CapabilityError pcall(rc_quoted_expr)
    @test pcall(rc_quoted_sym) === :a_symbol
end

# A trap is not an exception of the program, so no code of the program may handle it
@generated rc_cancelled_generator() = throw(Base.CANCEL_REQUEST_SAFE)
rc_handle_catch(f) = try f() catch; -1 end
rc_handle_catch_var(f) = try f() catch e; e end
rc_handle_else(f) = try f() catch; -1 else 1 end
rc_handle_finally(f) = try f() finally rc_add(1, 2) end
rc_handle_finally_return(f) = try return f() finally return -1 end
rc_handle_finally_throw(f) = try f() finally throw(DomainError(1)) end
rc_handle_replace(f) = try (try f() catch; throw(DomainError(1)) end) catch; -1 end
rc_handle_frames(f) = rc_handle_catch(() -> rc_handle_else(() -> rc_handle_catch_var(f)))
rc_handle_nested_entry(w, f) = try Core._rcjulia_call(w, f) catch; -1 end
rc_handle_nested_entries(w, f) =
    try Core._rcjulia_call(w, rc_handle_nested_entry, w, f) catch; -1 end
rc_measure_depth(n) = n == 0 ? 0 : (try 1 + rc_measure_depth(n - 1) catch; 0 end)
rc_trap_backedge() = rc_loop(3)
rc_trap_recursion() = rc_same(1)
rc_trap_depth() = rc_val_descent(Val(2000))
rc_trap_new() = Ref(1)
rc_trap_foreigncall() = time_ns()
rc_trap_builtin() = Core.current_scope()
@generated function rc_gen_own_trap()
    # a mode entry made by a generator is not nested in the mode that expands it
    op = try
        Core._rcjulia_call(Base.tls_world_age(), rc_loop, 3)
    catch e
        e.op
    end
    return QuoteNode(op)
end
rc_trapped_op(f, args...) = try pcall(f, args...); nothing catch e; e isa CapabilityError ? e.op : e end
@testset "traps cannot be handled inside the mode" begin
    world = Base.tls_world_age()
    for (trap, op) in ((rc_reads_global, :getglobal), (rc_trap_backedge, :backedge),
                       (rc_trap_recursion, :recursion), (rc_trap_depth, :depth_limit),
                       (rc_trap_new, :new), (rc_trap_foreigncall, :foreigncall),
                       (rc_trap_builtin, :current_scope))
        @test rc_trapped_op(trap) === op
        for handle in (rc_handle_catch, rc_handle_catch_var, rc_handle_else, rc_handle_finally,
                       rc_handle_finally_return, rc_handle_finally_throw, rc_handle_replace,
                       rc_handle_frames)
            @test rc_trapped_op(handle, trap) === op
        end
        @test rc_trapped_op(rc_handle_nested_entry, world, trap) === op
        @test rc_trapped_op(rc_handle_nested_entries, world, trap) === op
        # the mode is exited completely
        @test RCJULIA_NONCONST_GLOBAL === 1
        @test Base.tls_world_age() === world
        @test isempty(current_exceptions())
    end
    # so neither is the frame cap observable
    @test pcall(rc_measure_depth, 100) === 100
    @test rc_trapped_op(rc_measure_depth, 2000) === :depth_limit
    # an exception that the program throws itself can be handled, whatever its type is
    @test pcall(rc_handle_catch, () -> div(1, 0)) === -1
    @test pcall(rc_handle_catch_var, () -> throw(CapabilityError(:x))) === CapabilityError(:x)
    @test pcall(rc_gen_own_trap) === :backedge
    # a condition of the machine is not reproducible
    @test_throws StackOverflowError pcall(rc_handle_catch, () -> throw(StackOverflowError()))
    @test_throws InterruptException pcall(rc_handle_catch, () -> throw(InterruptException()))
    # an interruption, as it arrives while a generator runs
    @test_throws Base.CancellationRequest pcall(rc_handle_catch, () -> throw(Base.CANCEL_REQUEST_SAFE))
    @test_throws Base.CancellationRequest pcall(rc_handle_catch, rc_cancelled_generator)
end

rc_rethrow_same(f) = try f() catch; rethrow() end
rc_rethrow_other(f) = try f() catch; rethrow(DomainError(2)) end
rc_rethrow_callee(f) = try f() catch; rc_rethrow_now() end
rc_rethrow_now() = rethrow()
rc_rethrow_nested_entry(w) = try div(1, 0) catch; Core._rcjulia_call(w, rethrow) end
rc_handled_rethrow(f) = try rc_rethrow_same(f) catch e; e end
rc_handled_finally(f) = try rc_handle_finally(f) catch e; e end
rc_rethrow_after_handled() = (try div(1, 0) catch; end; rethrow())
@generated rc_gen_the_exception() = Expr(:the_exception)
@testset "rethrowing" begin
    throws() = div(1, 0)
    @test_throws DivideError pcall(rc_rethrow_same, throws)
    @test_throws DivideError pcall(rc_rethrow_callee, throws)
    @test_throws DomainError(2) pcall(rc_rethrow_other, throws)
    @test_throws DivideError pcall(rc_handle_finally, throws)
    @test_throws DomainError(1) pcall(rc_handle_finally_throw, throws)
    @test pcall(rc_handle_finally_return, throws) === -1
    @test pcall(rc_handled_rethrow, throws) === DivideError()
    @test pcall(rc_handled_finally, throws) === DivideError()
    @test pcall(rc_handled_finally, () -> 1) === 1
    # what the caller of the mode is handling is not visible
    try
        error("outside")
    catch
        @test rc_trapped_op(rethrow) === :_rethrow
        @test rc_trapped_op(rethrow, DivideError()) === :_rethrow
        @test rc_trapped_op(rc_gen_the_exception) === :the_exception
        @test rc_trapped_op(rc_rethrow_after_handled) === :_rethrow
        @test_throws DivideError pcall(rc_rethrow_same, throws)
    end
    @test rc_trapped_op(rethrow) === :_rethrow
    @test rc_trapped_op(rc_rethrow_nested_entry, Base.tls_world_age()) === :_rethrow
    @test rc_trapped_op(rc_rethrow_same, rc_reads_global) === :getglobal
end

rc_kw(x; by=1, scale=1) = (x + by) * scale
rc_kw_required(x; by) = x + by
rc_kw_slurp(x; by=1, kws...) = (x, by, values(kws))
rc_kw_typed(x; by::Int=1) = x + by
rc_kw_callers() = (rc_kw(1), rc_kw(1; by=2), rc_kw(1; scale=5, by=2), rc_kw(1; (by=3,)...),
                   rc_kw(1; (by=3,)..., scale=2))
@testset "keyword arguments" begin
    @test pcall(rc_kw_callers) === rc_kw_callers() === (2, 3, 15, 4, 8)
    @test pcall(() -> rc_kw_required(1; by=2)) === 3
    @test_throws UndefKeywordError pcall(rc_kw_required, 1)
    @test pcall(() -> rc_kw_slurp(1; by=2, a=3, b=4)) === (1, 2, (a=3, b=4))
    @test pcall(() -> rc_kw_slurp(1; a=3)) === (1, 1, (a=3,))
    @test_throws TypeError pcall(() -> rc_kw_typed(1; by=2.0))
    # an unsupported keyword argument is a MethodError, as outside of the mode
    unsupported() = rc_kw(1; other=2)
    err = try pcall(unsupported) catch e; e end
    @test err isa MethodError
    @test err.f === Core.kwcall && err.args === ((other=2,), rc_kw, 1)
    # the helpers themselves
    for an in ((), (:a,), (:a, :b, :c)), bn in ((), (:a,), (:b,), (:c, :a), (:a, :b, :c), (:x,))
        @test pcall(Base.diff_names, an, bn) === Base.diff_names(an, bn) === Tuple(n for n in an if !any(==(n), bn))
        @test pcall(in, :b, an) === in(:b, an) === any(==(:b), an)
    end
    # neither the native stack nor the frame cap limits the number of names
    many = [Symbol(:n, i) for i in 1:1500]
    for n in (7, 8, 9, 16, 17, 24, 33, 129, 1500)
        an = (many[1:n]...,)
        for x in (:other, many[1], many[(n + 1) ÷ 2], many[n])
            @test pcall(in, x, an) === in(x, an) === (x in many[1:n])
        end
        for bn in ((:other,), (:n1, :n3), (many[n], :n2))
            @test pcall(Base.diff_names, an, bn) === Base.diff_names(an, bn) === (setdiff(many[1:n], bn)...,)
        end
        @test pcall(Base.diff_names, an, an) === Base.diff_names(an, an) === ()
    end
    @test Base.diff_names((:a, :b, :a, :c, :c), (:b,)) === (:a, :a, :c, :c)
    @test Base.infer_return_type(Base.diff_names, Tuple{Tuple{Vararg{Symbol}}, Tuple{Vararg{Symbol}}}) === Tuple{Vararg{Symbol}}
end

struct RCJuliaParametric{A,B}
    x::Vector{A}
    y::B
end
struct RCJuliaPhantom{A,B}
    x::A
end
@testset "type queries" begin
    queries = (isprimitivetype, isbitstype, isconcretetype, isabstracttype, isstructtype,
               ismutabletype, Base.isdispatchtuple, Base.ismutationfree, Base.isidentityfree)
    types = (Int, Float64, Bool, String, Symbol, Any, Number, Union{}, Union{Int,Nothing}, DataType,
             Vector, Vector{Int}, Array, Complex, Complex{Int}, Val{1}, Tuple, Tuple{}, Tuple{Int,Int},
             Tuple{Number}, NTuple{2}, @NamedTuple{a::Int}, NamedTuple, Ptr{Int}, Ref, Memory{Int},
             RCJuliaMutable, RCJuliaImmutable, RCJuliaParametric, RCJuliaParametric{Int,Int},
             RCJuliaParametric{Int}, Type, 1)
    for T in types, q in queries
        @test pcall(q, T) === q(T)
    end
    @test pcall(Base.unwrap_unionall, Dict) === Base.unwrap_unionall(Dict) === Dict.body.body
    # some flags are set only once the layout is computed, which here was not needed before
    @test pcall(Base.ismutationfree, RCJuliaPhantom{Int}) === true
    @test sizeof(RCJuliaPhantom{Int}) == sizeof(Int)
    @test pcall(Base.ismutationfree, RCJuliaPhantom{Int}) === true
    # `layout` is an address, and `types` and `super` need not be there
    @test rc_trapped_op(getfield, Int, :layout) === :getfield
    @test rc_trapped_op(getfield, Int, :types) === :getfield
    @test rc_trapped_op(getfield, Int, :super) === :getfield
    @test rc_trapped_op(isdefined, Int, :types) === :isdefined
end

@testset "integer operations that query types" begin
    for (f, args...) in ((>>, 1, 2), (<<, -5, 3), (>>>, -5, 3), (>>, 1, -2), (<, 1, 0x02), (<, -1, 0x02),
                         (==, -1, 0xffffffffffffffff), (>=, 0x01, 2), (unsigned, 1), (signed, 0x01),
                         (reinterpret, Float64, 1), (Char, 97), (codepoint, 'a'), (+, 'a', 1),
                         (isless, 1.0, NaN))
        @test pcall(f, args...) === f(args...)
    end
end

struct RCJuliaPair
    a::Any
    b::Any
end
rc_swap(x, y) = rc_swap(y, x)
@testset "comparing deeply nested values" begin
    # a stack overflow would depend on the machine and on the caller
    rightnested(n, x) = (for i in 1:n; x = RCJuliaPair(i, x); end; x)
    leftnested(n, x) = (for i in 1:n; x = RCJuliaPair((x, i), Core.svec(i, "$i", Int)); end; x)
    svecnested(n, x) = (for i in 1:n; x = Core.svec(x, i); end; x)
    for nested in (rightnested, leftnested, svecnested)
        a, b, c = nested(2 * 10^5, 1), nested(2 * 10^5, 1), nested(2 * 10^5, 2)
        @test pcall(===, a, b)
        @test !pcall(===, a, c)
        # the check of the recursion order compares arguments, too
        @test rc_trapped_op(rc_swap, a, b) === :recursion
        @test rc_trapped_op(rc_swap, a, c) === :recursion
    end
    world = Base.tls_world_age()
    egal_in_mode(@nospecialize(x), @nospecialize(y)) = Core._rcjulia_call(world, ===, x, y)
    # the result is the same as that of `===` outside the mode
    vals = Any[1, 1.0, 0.0, -0.0, NaN, "a", "ab", :a, nothing, missing, (), (1,), (1, 2), (1, "a"), (a=1,),
               RCJuliaPair(1, 2), RCJuliaPair(1, (1, "a")), RCJuliaMutable(1), RCJuliaMutable(1), Some(1),
               Core.svec(), Core.svec(1, "a"), Int, Vector, Vector{Int}, Tuple{Int}, Union{Int,Nothing},
               QuoteNode(:a), QuoteNode((1, "a")), GlobalRef(Main, :x), Base, [1], big(1), 1 => "a",
               Base.RefValue{Any}(1), Vararg{Int}, Some{Union{Int,Nothing}}(1), Some{Union{Int,Nothing}}(nothing)]
    copies = map(x -> x isa Union{Module,Type,Symbol,Core.TypeofVararg} ? x : deepcopy(x), vals)
    for x in vals, y in Iterators.flatten((vals, copies))
        @test egal_in_mode(x, y) === (x === y)
    end
end

rc_apply1(f, x) = f(x)
rc_twice_nested() = rc_apply1(y -> rc_apply1(z -> z + 1, y), 1)
rc_map_nested(t) = map(x -> map(y -> y + 1, x), t)
rc_ping_types(::Type{T}, x) where {T} = rc_ping_types(T === Int ? Float64 : Int, x)
rc_grow_types(::Type{T}) where {T} = rc_grow_types(Tuple{T})
rc_grow_val(::Val{x}) where {x} = rc_grow_val(Val((x, 1)))
rc_reset(n, x) = n == 0 ? rc_reset(100, (x,)) : rc_reset(n - 1, x)
rc_sideways(n, x) = x isa Int ? rc_sideways(n, 1.0) : rc_sideways(n + 1, 1)
rc_visit_one(::Type{T}) where {T} = T === Int ? rc_visit_one(Float64) : T === Float64 ? rc_visit_one(Int8) : :done
@testset "re-entering a method at other types" begin
    # `convert` is re-entered to make a `Float64` zero
    @test pcall(convert, Int, 3.0) === 3
    @test_throws InexactError pcall(convert, Int, 3.5)
    @test pcall(convert, Float32, 1//2) === 0.5f0
    @test pcall(floor, Int, 3.5) === 3
    @test pcall(isqrt, 17) === 4
    @test pcall(rc_twice_nested) === 2
    @test pcall(rc_map_nested, ((1, 2), (3, 4))) === ((2, 3), (4, 5))
    @test pcall(rc_visit_one, Int) === :done
    # but not at the types of an active frame, or at ever larger types
    @test rc_trapped_op(rc_ping_types, Int, 1) === :recursion
    @test rc_trapped_op(rc_grow_types, Int) === :recursion
    @test rc_trapped_op(rc_grow_val, Val(1)) === :recursion
    @test rc_trapped_op(rc_reset, 3, 1) === :recursion
    @test rc_trapped_op(rc_sideways, 1, 1) === :recursion
    @test rc_trapped_op(rc_countup, 0) === :recursion
    @test rc_trapped_op(rc_same, 1) === :recursion
end

abstract type RCJuliaTree end
struct RCJuliaLeaf <: RCJuliaTree end
struct RCJuliaNode <: RCJuliaTree
    left::RCJuliaTree
    value::Int
    right::RCJuliaTree
end
struct RCJuliaNil{T} end
struct RCJuliaCons{T}
    head::T
    tail::Union{RCJuliaCons{T},RCJuliaNil{T}}
end
struct RCJuliaHolder
    node::RCJuliaPair # stored inline
end
struct RCJuliaVal{N}
    x::Any
end
rc_mirror(t::RCJuliaTree) = t isa RCJuliaLeaf ? t : RCJuliaNode(rc_mirror(t.right), t.value, rc_mirror(t.left))
rc_mirror2(t::RCJuliaLeaf) = t
rc_mirror2(t::RCJuliaNode) = RCJuliaNode(rc_mirror2(t.right), t.value, rc_mirror2(t.left))
rc_length(l) = l isa RCJuliaNil ? 0 : 1 + rc_length(l.tail)
rc_lastpart(x) = x isa RCJuliaHolder ? rc_lastpart(x.node) : x isa RCJuliaPair ? rc_lastpart(x.b) : x
rc_rebuild(t::RCJuliaTree) = rc_rebuild(t isa RCJuliaLeaf ? t : RCJuliaNode(t.left, t.value, t.right))
rc_rotate(t) = rc_rotate(RCJuliaNode(t.right, t.value, t.left))
rc_grow_tree(t) = rc_grow_tree(RCJuliaNode(t, 1, t))
# descends by the size of the type, then into a field of a larger type
rc_wrap_unwrap(x) = x isa RCJuliaPair ? rc_wrap_unwrap(x.a) : rc_wrap_unwrap(RCJuliaPair(x, 1))
# descends by the parameter of the type, then into a field with a larger parameter
rc_param_cycle(x::RCJuliaVal{N}) where {N} = N == 2 ? rc_param_cycle(x.x) : rc_param_cycle(RCJuliaVal{2}(x))
rc_param_cycle(x::RCJuliaHolder) = rc_param_cycle(x.node.a)
rc_through_mutable(r) = rc_through_mutable(r.a[])
rc_far(x, y, done) = done ? 0 : rc_far(y, y, true)
struct RCJuliaInlineHolder{T}
    part::T
    rest::Any
end
# the second re-entry is at the types of the first call, so only the order permits it
rc_part_of(x, y, k) = k == 0 ? 0 : rc_part_of(y, x, k - 1)
@testset "structural recursion" begin
    full(d) = d == 0 ? RCJuliaLeaf() : RCJuliaNode(full(d - 1), d, full(d - 1))
    mirror(t) = t isa RCJuliaLeaf ? t : RCJuliaNode(mirror(t.right), t.value, mirror(t.left))
    t = RCJuliaNode(full(6), 0, RCJuliaNode(full(2), 1, full(5)))
    @test pcall(rc_mirror, t) === mirror(t) !== t
    @test pcall(rc_mirror2, t) === mirror(t)
    list(n) = foldl((l, i) -> RCJuliaCons{Int}(i, l), 1:n; init=RCJuliaNil{Int}())
    @test pcall(rc_length, list(300)) === 300
    @test pcall(rc_lastpart, RCJuliaHolder(RCJuliaPair(1, RCJuliaHolder(RCJuliaPair(1, 7))))) === 7
    # an egal re-entry, and one with another value that is not a part
    @test rc_trapped_op(rc_rebuild, t) === :recursion
    @test rc_trapped_op(rc_rebuild, RCJuliaLeaf()) === :recursion
    @test rc_trapped_op(rc_rotate, t) === :recursion
    @test rc_trapped_op(rc_grow_tree, t) === :recursion
    # descending by types and by parts in turns must not be a cycle
    @test rc_trapped_op(rc_wrap_unwrap, Val(1)) === :recursion
    @test rc_trapped_op(rc_param_cycle, RCJuliaVal{3}(1)) === :recursion
    @test rc_trapped_op(rc_param_cycle, RCJuliaVal{2}(RCJuliaHolder(RCJuliaPair(RCJuliaVal{3}(1), 1)))) === :recursion
    # what a mutable object refers to is not a part (and cannot be read anyway)
    @test rc_trapped_op(rc_through_mutable, RCJuliaPair(Ref{Any}(RCJuliaPair(1, 1)), 1)) === :getfield
    # the search for a part is bounded, so one that is too far away is not found
    far(n) = foldl((x, _) -> RCJuliaPair(x, x), 1:n; init=RCJuliaPair(1, 1))
    @test pcall(rc_far, far(8), RCJuliaPair(1, 1), false) === 0
    @test rc_trapped_op(rc_far, far(12), RCJuliaPair(1, 1), false) === :recursion
    # it does not matter how the part is stored, or whether it is the same object
    for x in (true, false, nothing, 1, 'a', 1.5, :a, "a", RCJuliaImmutable(1))
        for holder in (RCJuliaInlineHolder(x, 0), RCJuliaPair(x, 0))
            @test pcall(rc_part_of, x, RCJuliaPair(holder, 0), 2) === 0
        end
    end
    @test rc_trapped_op(rc_part_of, true, RCJuliaPair(RCJuliaInlineHolder(false, 0), 0), 2) === :recursion
    @test rc_trapped_op(rc_part_of, nothing, RCJuliaPair(RCJuliaInlineHolder(missing, 0), 0), 2) === :recursion
    pairs(n) = foldl((x, i) -> RCJuliaPair(i, x), 1:n; init="end")
    @test pcall(rc_far, RCJuliaPair(1, RCJuliaPair(pairs(4), pairs(5))), pairs(5), false) === 0
    @test rc_trapped_op(rc_far, RCJuliaPair(1, RCJuliaPair(pairs(4), pairs(5))), RCJuliaPair(1, pairs(4)), false) === :recursion
end

# What code is made for the mode. (That it has the outcomes of the interpreter is the subject of rcjulia_compiled.jl.)
module RCJuliaCodegen
    using Test
    using Base.Compiler: Compiler, NativeInterpreter, InferenceParams, AnalysisResults
    const CapabilityError = Core.CapabilityError
    pcall(f, args...) = Core._rcjulia_call(Base.get_world_counter(), f, args...)
    set_compile(setting) = ccall(:jl_rc_set_compile, Cint, (Cint,), setting)
    restricted_interp() = NativeInterpreter(Base.get_world_counter(); inf_params=InferenceParams(; cache_owner=:rcjulia))
    function restricted_code(f, T)
        ci = Base.method_instance(f, T).cache
        while true
            ci.owner === :rcjulia && return ci
            ci = ci.next
        end
    end
    info(f, T) = Compiler.get_restricted_info(restricted_code(f, T))
    has_flag(f, T, flag) = Compiler.has_restricted_flag(info(f, T), flag)
    typed(f, T) = only(Base.code_typed(f, T; interp=restricted_interp()))
    count_calls(src, name) = count(src.code) do stmt
        Meta.isexpr(stmt, :call) && stmt.args[1] === GlobalRef(Core, name)
    end
    invokes(src) = [Base.get_ci_mi(stmt.args[1]).def.name for stmt in src.code if Meta.isexpr(stmt, :invoke)]

    leaf(x) = x + 1
    calls_leaf(x) = leaf(x) * 2
    @noinline noinline_leaf(x) = x + 1
    calls_noinline(x) = noinline_leaf(x) * 2
    calls_twice(x) = calls_noinline(x) + 1
    countdown(n) = n == 0 ? 0 : countdown(n - 1)
    lex(a, b, c) = b == 0 ? c : lex(a, b - 1, c + 1)
    count_same(n) = n == 0 ? 0 : count_same(n)
    struct Node; next::Union{Node,Nothing}; end
    list_length(l::Nothing) = 0
    list_length(l::Node) = 1 + list_length(l.next)
    make_list(n) = n == 0 ? nothing : Node(make_list(n - 1))
    even(n) = n == 0 ? true : odd(n - 1)
    odd(n) = n == 0 ? false : even(n - 1)
    dynamic(x) = leaf(Base.compilerbarrier(:type, x))
    reads_mutable(r) = (r[]; 1)
    keyword(x; by=1, scale=2) = (x + by) * scale
    calls_keyword(x) = keyword(x; scale=3)
    fact(n) = n <= 1 ? 1 : n * fact(n - 1)
    folds() = fact(10)
    folds_too_long() = fact_long(1000)
    fact_long(n) = n <= 1 ? 1 : fact_long(n - 1)
    folds_trap() = Core.current_scope()
    folds_at(n) = n == 0 ? fact(10) : folds_at(n - 1)
    loops(n) = (while n > 0; n -= 1; end; n)
    huge(t::NTuple{600,Int}) = t[1]
    makes_huge(x) = huge(ntuple(_ -> x, Val(600)))
    @inline function hides_map(x)
        map(y -> y + x, (1, 2))
    end
    map_in_map(x) = map(z -> hides_map(z), (x, x))

    @testset "code for the mode" begin
        last = set_compile(1)
        try
            # frames that are inlined are hidden, and counted
            @test pcall(calls_leaf, 1) === 4
            @test isempty(invokes(typed(calls_leaf, Tuple{Int})[1]))
            @test info(calls_leaf, Tuple{Int}).height == 3
            @test has_flag(calls_leaf, Tuple{Int}, Compiler.RESTRICTED_LEAF)
            # also if they still make a call
            @test pcall(calls_twice, 1) === 5
            @test invokes(typed(calls_twice, Tuple{Int})[1]) == [:noinline_leaf]
            @test !has_flag(calls_twice, Tuple{Int}, Compiler.RESTRICTED_LEAF)
            @test !has_flag(calls_twice, Tuple{Int}, Compiler.RESTRICTED_RECORD)
            # methods that call nothing but builtins cannot conflict with anything
            @test pcall(+, 1, 2) === 3
            @test has_flag(+, Tuple{Int,Int}, Compiler.RESTRICTED_PRIMITIVE)
            @test !isempty(info(calls_leaf, Tuple{Int}).hidden)
            # the order of recursion: what is the same is not compared
            @test pcall(countdown, 5) === 0
            @test count_calls(typed(countdown, Tuple{Int})[1], :_rc_descend) == 1
            @test !has_flag(countdown, Tuple{Int}, Compiler.RESTRICTED_RECORD)
            @test pcall(lex, 1, 5, 1) === 6
            check = only(filter(s -> Meta.isexpr(s, :call) && s.args[1] === GlobalRef(Core, :_rc_descend), typed(lex, Tuple{Int,Int,Int})[1].code))
            @test check.args[2] === false && check.args[5:6] == [Core.Argument(3), Core.Argument(4)]
            @test_throws CapabilityError(:recursion) pcall(count_same, 1)
            @test count_calls(typed(count_same, Tuple{Int})[1], :_rc_descend) == 0
            # a field of an immutable is smaller, whatever its value is
            @test pcall(list_length, make_list(20)) === 20
            @test count_calls(typed(list_length, Tuple{Node})[1], :_rc_descend) == 0
            @test !has_flag(list_length, Tuple{Node}, Compiler.RESTRICTED_RECORD)
            # frames that something below may be compared with
            @test pcall(even, 10) === true
            @test has_flag(even, Tuple{Int}, Compiler.RESTRICTED_RECORD)
            @test pcall(dynamic, 1) === 2
            @test has_flag(dynamic, Tuple{Int}, Compiler.RESTRICTED_RECORD)
            @test count_calls(typed(dynamic, Tuple{Int})[1], :_rc_apply) == 1
            # what traps is not removed, although its result is not used
            @test_throws CapabilityError(:getfield) pcall(reads_mutable, Ref(1))
            # folding, by running the call in the mode
            @test pcall(folds) === 3628800
            @test typed(folds, Tuple{})[1].code == [Core.ReturnNode(3628800)]
            @test info(folds, Tuple{}).height == 12 # `fact` ten times, and `<=` in the last of these
            @test pcall(calls_keyword, 1) === 6
            @test isempty(invokes(typed(calls_keyword, Tuple{Int})[1]))
            @test_throws CapabilityError(:depth_limit) pcall(folds_too_long)
            @test_throws CapabilityError(:current_scope) pcall(folds_trap)
            # the frames of what was folded count: `folds_at(n)` needs n + 1 + 10
            for n in (980, 988, 989, 990, 998)
                fits = n + 2 + 10 <= 1000 # (`==` is one, too, and `<=` in the last frame of `fact`)
                @test (try pcall(folds_at, n) catch e; e end) === (fits ? 3628800 : CapabilityError(:depth_limit))
            end
            # a loop is compiled to its trap
            @test_throws CapabilityError(:backedge) pcall(loops, 0)
            @test typed(loops, Tuple{Int})[2] === Union{}
            # a large frame is left to the interpreter
            @test pcall(makes_huge, 1) === 1
            # one `map` below another one, at other types: larger ones are refused
            @test (try pcall(map_in_map, 1) catch e; e end) === (try (set_compile(0); pcall(map_in_map, 1)) catch e; e finally set_compile(1) end)
        finally
            set_compile(last)
        end
    end

    @testset "the builtins of compiled code are not for programs" begin
        for f in (Core._rc_apply, Core._rc_descend, Core._rc_new, Core._rc_trap)
            for setting in (0, 1)
                last = set_compile(setting)
                @test (try pcall(f, :a, 1) catch e; e end) === CapabilityError(nameof(f))
                @test (try pcall(x -> f(:a, x), 1) catch e; e end) === CapabilityError(nameof(f))
                set_compile(last)
            end
            @test_throws ErrorException f(:a, 1)
        end
        # and its code cannot be called from outside
        pcall(leaf, 1)
        @test_throws "RCJulia mode" invoke(leaf, restricted_code(leaf, Tuple{Int}), 1)
        # also if the compiler knows which code it is
        code = restricted_code(calls_noinline, Tuple{Int})
        invokes_code = @eval x -> invoke(calls_noinline, $code, x)
        @test_throws "RCJulia mode" Base.invokelatest(invokes_code, 1)
        @test Base.infer_return_type(invokes_code, Tuple{Int}) === Union{}
        # nor does ordinary code use it
        pcall(noinline_leaf, 1)
        @test Base.invokelatest(noinline_leaf, 1) === 2
        @test get(Base.Compiler.code_cache(NativeInterpreter()), Base.method_instance(noinline_leaf, Tuple{Int}), nothing) !==
              restricted_code(noinline_leaf, Tuple{Int})
    end

    only_with_type(x, T) = x isa Int ? T : nothing
    passes_type(x) = Base.compilerbarrier(:type, only_with_type)(x, Int)
    varargs(xs...) = length(xs)
    @testset "the cache in new worlds" begin
        function count_restricted()
            n = 0
            for f in (only_with_type, varargs, not_inferred), m in methods(f), mi in Base.specializations(m)
                ci = isdefined(mi, :cache) ? mi.cache : nothing
                while ci !== nothing
                    n += ci.owner === :rcjulia
                    ci = isdefined(ci, :next) ? ci.next : nothing
                end
            end
            return n
        end
        # code that was compiled for a more general signature, or that there cannot be, is found again
        # after definitions that have nothing to do with it
        @eval module NoInference
            Base.Experimental.@compiler_options infer=no
            not_inferred(x) = x + 1
        end
        not_inferred = @eval NoInference.not_inferred
        run() = (Base.invokelatest(pcall, passes_type, 1), Base.invokelatest(pcall, varargs, 1, 2.0, :a), Base.invokelatest(pcall, not_inferred, 1))
        @test run() === (Int, 3, 2)
        n = count_restricted()
        world = Base.get_world_counter()
        for i in 1:20
            @eval unrelated() = $i
            @test run() === (Int, 3, 2)
        end
        @test count_restricted() == n
        @eval only_with_type(x, T) = x isa Int ? (T, 1) : nothing
        @eval varargs(xs...) = length(xs) + 1
        @test run() === ((Int, 1), 4, 2)
        @test Core._rcjulia_call(world, passes_type, 1) === Int
        @test Core._rcjulia_call(world, varargs, 1, 2.0, :a) === 3
    end

    first_in_mode(x) = x * 3 + 1
    @testset "ordinary code that is compiled after the mode ran it is not compiled again" begin
        pcall(first_in_mode, 1)
        @test (@timed Base.invokelatest(first_in_mode, 1)).recompile_time == 0
    end

    @testset "command line options that ordinary code obeys" begin
        script = """
            f(t, i) = @inbounds t[i]
            g(a, b, c) = @fastmath (a + b) + c - a
            pcall(f, args...) = Core._rcjulia_call(Base.get_world_counter(), f, args...)
            print((try pcall(f, (1, 2), 3) catch e; e end) === BoundsError((1, 2), 3), pcall(g, 1e16, 1.0, -1e16) === ((1e16 + 1.0) - 1e16) - 1e16)
        """
        cmd = `$(Base.julia_cmd()) --startup-file=no --check-bounds=no --math-mode=fast -e $script`
        @test read(cmd, String) == "truetrue"
    end
end

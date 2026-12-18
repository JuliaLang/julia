# This file is a part of Julia. License is MIT: https://julialang.org/license

export threadid, nthreads, @threads, @spawn,
       threadpool, nthreadpools

public Condition, threadpoolsize, ngcthreads

"""
    Threads.threadid([t::Task])::Int

Get the ID number of the current thread of execution, or the thread of task
`t`. The master thread has ID `1`.

# Examples
```julia-repl
julia> Threads.threadid()
1

julia> Threads.@threads for i in 1:4
          println(Threads.threadid())
       end
4
2
5
4

julia> Threads.threadid(Threads.@spawn "foo")
2
```

!!! note
    The thread that a task runs on may change if the task yields, which is known as [`Task Migration`](@ref man-task-migration).
    For this reason in most cases it is not safe to use `threadid([task])` to index into, say, a vector of buffers or stateful
    objects.
"""
threadid() = Int(ccall(:jl_threadid, Int16, ())+1)

# lower bound on the largest threadid()
"""
    Threads.maxthreadid()::Int

Get a lower bound on the number of threads (across all thread pools) available
to the Julia process, with atomic-acquire semantics. The result will always be
greater than or equal to [`threadid()`](@ref) as well as `threadid(task)` for
any task you were able to observe before calling `maxthreadid`.
"""
maxthreadid() = Int(unsafe_load(cglobal(:jl_n_threads, Cint), :acquire))

"""
    Threads.nthreads(:default | :interactive)::Int

Get the current number of threads within the specified thread pool. The threads in `:interactive`
have id numbers `1:nthreads(:interactive)`, and the threads in `:default` have id numbers in
`nthreads(:interactive) .+ (1:nthreads(:default))`.

See also `BLAS.get_num_threads` and `BLAS.set_num_threads` in the [`LinearAlgebra`](@ref
man-linalg) standard library, and `nprocs()` in the [`Distributed`](@ref man-distributed)
standard library and [`Threads.maxthreadid()`](@ref).
"""
nthreads(pool::Symbol) = threadpoolsize(pool)

function _nthreads_in_pool(tpid::Int8)
    p = unsafe_load(cglobal(:jl_n_threads_per_pool, Ptr{Cint}))
    return Int(unsafe_load(p, tpid + 1))
end

function _tpid_to_sym(tpid::Int8)
    if tpid == 0
        return :interactive
    elseif tpid == 1
        return :default
    elseif tpid == -1
        return :foreign
    else
        throw(ArgumentError(LazyString("Unrecognized threadpool id ", tpid)))
    end
end

function _sym_to_tpid(tp::Symbol)
    if tp === :interactive
        return Int8(0)
    elseif tp === :default
        return Int8(1)
    elseif tp == :foreign
        return Int8(-1)
    else
        throw(ArgumentError(LazyString("Unrecognized threadpool name `", tp, "`")))
    end
end

"""
    Threads.threadpool(tid = threadid())::Symbol

Return the specified thread's threadpool; either `:default`, `:interactive`, or `:foreign`.
"""
function threadpool(tid = threadid())
    tpid = ccall(:jl_threadpoolid, Int8, (Int16,), tid-1)
    return _tpid_to_sym(tpid)
end

"""
    Threads.threadpooldescription(tid = threadid())::String

Return the specified thread's threadpool name with extended description where appropriate.
"""
function threadpooldescription(tid = threadid())
    threadpool_name = threadpool(tid)
    if threadpool_name == :foreign
        # TODO: extend tls to include a field to add a description to a foreign thread and make this more general
        n_others = nthreads(:interactive) + nthreads(:default)
        # Assumes GC threads come first in the foreign thread pool
        if tid > n_others && tid <= n_others + ngcthreads()
            return "foreign: gc"
        end
    end
    return string(threadpool_name)
end

"""
    Threads.nthreadpools()::Int

Return the number of threadpools currently configured.
"""
nthreadpools() = Int(unsafe_load(cglobal(:jl_n_threadpools, Cint)))

"""
    Threads.threadpoolsize(pool::Symbol = :default)::Int

Get the number of threads available to the default thread pool (or to the
specified thread pool).

See also: `BLAS.get_num_threads` and `BLAS.set_num_threads` in the
[`LinearAlgebra`](@ref man-linalg) standard library, and `nprocs()` in the
[`Distributed`](@ref man-distributed) standard library.
"""
function threadpoolsize(pool::Symbol = :default)
    if pool === :default || pool === :interactive
        tpid = _sym_to_tpid(pool)
    elseif pool == :foreign
        error("Threadpool size of `:foreign` is indeterminant")
    else
        error("invalid threadpool specified")
    end
    return _nthreads_in_pool(tpid)
end

"""
    threadpooltids(pool::Symbol)

Return a vector of IDs of threads in the given pool.
"""
function threadpooltids(pool::Symbol)
    ni = _nthreads_in_pool(Int8(0))
    if pool === :interactive
        return collect(1:ni)
    elseif pool === :default
        return collect(ni+1:ni+_nthreads_in_pool(Int8(1)))
    else
        error("invalid threadpool specified")
    end
end

"""
    Threads.ngcthreads()::Int

Return the number of GC threads currently configured.
This includes both mark threads and concurrent sweep threads.
"""
ngcthreads() = Int(unsafe_load(cglobal(:jl_n_gcthreads, Cint))) + 1

# `fun` is captured by the scope closure and, inside it, by every task closure. Lowering
# only keeps a `@nospecialize` argument untyped for a direct capture (#58426), not for the
# nested one, so hold it in a struct with an untyped field. Then the closures and the runner
# have the same types at every `@threads` site and compile once into the sysimage.
# The cost is one dynamic dispatch per task at start.
struct _ThreadsFun
    fun
end

# Isolate the dynamic dispatch so that `--trim` checks the loop body at each call of the
# runner, where its type is known. The runner must stay out of line for that call to exist.
@noinline _threads_call(tfun::_ThreadsFun, i::Int) = tfun.fun(i)

@noinline Base.@nospecializeinfer function threading_run(@nospecialize(fun), static::Bool)
    tfun = _ThreadsFun(fun)
    if static && ccall(:jl_in_threaded_region, Cint, ()) != 0
        error("`@threads :static` cannot be used concurrently or nested")
    end
    ccall(:jl_enter_threaded_region, Cvoid, ())
    n = threadpoolsize()
    tid_offset = threadpoolsize(:interactive)
    tasks = Vector{Task}(undef, n)
    # The workers run in a new dynamic scope carrying the token of a fresh
    # cancellation source, so that cancellation of the enclosing scope reaches
    # every worker through the token tree.
    src = Base.CancellationTokenSource(Base.default_cancel_token())
    tok = Base.CancellationToken(src)
    cr = nothing
    try
        Base.ScopedValues.with(Base.CANCEL_TOKEN => tok) do
            for i = 1:n
                t = Task(() -> _threads_call(tfun, i)) # pass in tid
                t.sticky = static
                if static
                    ccall(:jl_set_task_tid, Cint, (Any, Cint), t, tid_offset + i-1)
                else
                    # TODO: this should be the current pool (except interactive) if there
                    # are ever more than two pools.
                    _result = ccall(:jl_set_task_threadpoolid, Cint, (Any, Int8), t, _sym_to_tpid(:default))
                    @assert _result == 1 "_result != 1"
                end
                tasks[i] = t
                schedule(t)
            end
        end
        for i = 1:n
            r = Base._wait(tasks[i], tok; cancel_value=true)
            if r isa Base.CancellationRequest
                # Our own scope was cancelled; the workers observe the same
                # cancellation through the tree. Await their unwind rather
                # than unwinding out of the `@threads` while workers are
                # still running; a severity escalation completes these
                # teardown waits (value-mode) and is adopted, re-arming
                # them (at ABANDON_ALL the workers were frozen; nothing to
                # wait for).
                cr = r
                sev = Base.severity(r)
                for j = i:n
                    while sev < Base.CANCEL_REQUEST_ABANDON_ALL.request
                        r2 = Base._wait(tasks[j], tok; min_severity=sev + 0x01,
                                        cancel_value=true)
                        r2 isa Base.CancellationRequest || break
                        cr = r2
                        sev = Base.severity(r2)
                    end
                end
                break
            end
        end
    finally
        ccall(:jl_exit_threaded_region, Cvoid, ())
    end
    failed_tasks = filter!(istaskfailed, tasks)
    if !isempty(failed_tasks)
        throw(CompositeException(map(TaskFailedException, failed_tasks)))
    end
    # The block's scope was cancelled but every worker happened to complete
    # cleanly - the request must still surface at this cancellation-aware
    # boundary rather than be swallowed.
    cr === nothing || throw(cr)
end

# Helper to generate the threading run call. Keep the expansion free of `ccall`s: a
# foreigncall in a top-level thunk forces the whole thunk through codegen, even under
# `--compile=min`, so a top-level `@threads` would otherwise make the interpreter
# unusable for everything around it.
function _threading_run_expr(schedule)
    :(threading_run(threadsfor_fun, $(schedule === :static)))
end

function _threadsfor(iter, lbody, schedule)
    lidx = iter.args[1]         # index
    range = iter.args[2]
    esc_range = esc(range)
    func = if schedule === :greedy
        greedy_func(esc_range, lidx, lbody)
    else
        default_func(esc_range, lidx, lbody)
    end
    quote
        local threadsfor_fun
        $func
        $(_threading_run_expr(schedule))
        nothing
    end
end

function _threadsfor_multi_iterator(body, iterators, condition, schedule, result_type, flatten)
    vars = [iter.args[1] for iter in iterators]
    ranges = [iter.args[2] for iter in iterators]

    tuple_var = gensym("iter_tuple")
    assignments = [:($(vars[i]) = $(tuple_var)[$i]) for i in 1:length(vars)]
    # Use let blocks so destructured variables are local to each iteration,
    # avoiding data races when multiple threads execute the body concurrently.
    new_body = Expr(:let, Expr(:block, assignments...), body)
    new_condition = if condition === true
        true
    else
        Expr(:let, Expr(:block, assignments...), condition)
    end

    # The product has the shape of the serial comprehension, so the result takes its
    # shape from it, and each iterator expression is evaluated once.
    product_expr = Expr(:call, GlobalRef(Base.Iterators, :product), ranges...)
    synthetic_iter = :($(tuple_var) = $(product_expr))

    return _threadsfor_single_iterator(new_body, synthetic_iter, new_condition, schedule; result_type, flatten)
end

function _threadsfor_comprehension(gen::Expr, schedule, result_type=nothing)
    # `[f(x, y) for x in a for y in b(x)]`: the outer generator's body is the inner iterator,
    # whose elements are collected in order. The work is split over the outer iterator.
    flatten = gen.head === :flatten
    if flatten
        gen = gen.args[1]
    end
    @assert gen.head === :generator "gen.head === :generator"

    body = gen.args[1]

    # Check if the second arg is a filter (handles both single and multi-loop with filters)
    iter_or_filter = gen.args[2]
    if isa(iter_or_filter, Expr) && iter_or_filter.head === :filter
        condition = iter_or_filter.args[1]
        iterators = iter_or_filter.args[2:end]
    else
        condition = true
        iterators = gen.args[2:end]
    end
    if length(iterators) == 1
        return _threadsfor_single_iterator(body, iterators[1], condition, schedule; result_type, flatten)
    else
        return _threadsfor_multi_iterator(body, iterators, condition, schedule, result_type, flatten)
    end
end

# A one-argument function computing the body, so that a destructuring loop variable such as
# `(a, b)` becomes a destructuring argument rather than two arguments. It is all user code,
# so it is escaped as a whole.
_comprehension_body_func(lidx, body) = esc(Expr(:->, Expr(:tuple, lidx), Expr(:block, body)))

# The element type inferred for the serial comprehension over `iter`, as `collect` infers it
# before widening unions, so that every result fits and an empty result gets the serial type.
# `pred` is the filter function, or `true` without a filter. The serial iterator is built as
# lowering builds it, only for its type.
function _comprehension_eltype_expr(lidx, body, pred, flatten, iter)
    src = pred === true ? iter : :(Base.Filter($pred, $iter))
    gen = :(Base.Generator($(_comprehension_body_func(lidx, body)), $src))
    flatten && (gen = :(Base.Flatten($gen)))
    return :(Base._return_type(Base._iterator_upper_bound, Tuple{typeof($gen)}))
end

# The filter as a separate function of the item, as in a serial comprehension, so that an
# assignment to the loop variable in the condition does not reach the body.
_comprehension_pred_expr(lidx, condition) =
    condition === true ? nothing : :(local pred = $(_comprehension_body_func(lidx, condition)))
_comprehension_test_expr(condition) = condition === true ? true : :(pred(item))

# Add the results for one item to `dest` with `add!` (`push!` or `put!`).
_comprehension_add_expr(add!, dest, esc_body, flatten) =
    flatten ? :(for v in $esc_body; $add!($dest, v); end) : :($add!($dest, $esc_body))

# Give an untyped comprehension result the element type a serial comprehension would have.
# `ET` is the inferred element type the result was allocated with.
function _comprehension_result(result::AbstractArray, @nospecialize(ET))
    if isempty(result)
        T = Base.promote_typejoin_union(ET)
        return eltype(result) === T ? result : similar(result, T)
    end
    isconcretetype(ET) && return result
    T = _comprehension_widened_eltype(result, typeof(first(result)), firstindex(result) + 1)
    return eltype(result) === T ? result : copyto!(similar(result, T), result)
end

# Widen `T` over the elements from linear index `i` on, as a serial `collect` does. The scan
# is specialized on `T`, so `el isa T` stays cheap, and restarts only when `T` widens.
function _comprehension_widened_eltype(result::AbstractArray, ::Type{T}, i::Int) where T
    for j in i:lastindex(result)
        el = @inbounds result[j]
        el isa T || return _comprehension_widened_eltype(result, Base.promote_typejoin(T, typeof(el)), j + 1)
    end
    return T
end

function _threadsfor_single_iterator(body, iterator, condition, schedule; result_type=nothing, flatten=false)
    lidx = iterator.args[1]
    range = iterator.args[2]
    esc_range = esc(range)

    if schedule === :greedy
        return greedy_comprehension_expr(esc_range, lidx, body, condition, schedule, result_type, flatten)
    elseif condition === true && !flatten
        # One result per item: pre-allocate and write directly
        return _threadsfor_comprehension_fast(esc_range, lidx, body, schedule, result_type)
    else
        return default_comprehension_expr(esc_range, lidx, body, condition, schedule, result_type, flatten)
    end
end

# Fast path for non-filtered, non-greedy comprehensions: pre-allocate and write directly.
# Non-AbstractArray iterators (e.g. Iterators.flatten) are collected into an array
# because the parallel work distribution indexes into items with r[i].
# AbstractArrays and Tuples are used directly to preserve their index space (e.g. OffsetArrays).
function _threadsfor_comprehension_fast(esc_range, lidx, body, schedule, result_type)
    esc_lidx = esc(lidx)
    esc_body = esc(body)
    work_dist = _work_distribution_code()
    ET_expr = result_type === nothing ?
        _comprehension_eltype_expr(lidx, body, true, false, :iter) : esc(result_type)
    final_expr = result_type === nothing ? :(_comprehension_result(result, _ET)) : :result
    return quote
        let iter = $esc_range
        local items = iter isa Union{Tuple, AbstractArray} ? iter : collect(iter)
        local _ET = $ET_expr
        local result = similar(Vector{_ET}, axes(items))
        if !isempty(items)
            let items = items, result = result
            local threadsfor_fun
            function threadsfor_fun(tid = 1)
                # Reads: items, tid. Defines: r, loop_first, loop_last.
                $work_dist
                for i = loop_first:loop_last
                    local $esc_lidx = @inbounds r[i]
                    @inbounds result[i] = $esc_body
                end
            end
            $(_threading_run_expr(schedule))
            end
        end
        $final_expr
        end
    end
end


function greedy_func(itr, lidx, lbody)
    quote
        let iter = $itr, c = Channel{eltype(iter)}(threadpoolsize(), spawn=true) do ch
            for item in iter
                put!(ch, item)
            end
        end
        function threadsfor_fun(tid)
            for item in c
                local $(esc(lidx)) = item
                $(esc(lbody))
            end
        end
        end
    end
end

function greedy_comprehension_expr(esc_range, lidx, body, condition, schedule, result_type, flatten)
    esc_lidx = esc(lidx)
    esc_body = esc(body)
    pred = condition === true ? true : :pred
    ET_expr = result_type === nothing ?
        _comprehension_eltype_expr(lidx, body, pred, flatten, :iter) : esc(result_type)
    vals_expr = result_type === nothing ?
        :(_comprehension_result(collect(result_channel), _ET)) : :(collect(result_channel))
    # With one result per item, the result has the shape of the iterator as in a serial
    # comprehension, although the elements are in arrival order.
    shape_expr = !flatten && condition === true ?
        :(Base.IteratorSize(iter) isa Base.HasShape ? reshape(vals, axes(iter)) : vals) : :vals
    quote
        let iter = $esc_range
            $(_comprehension_pred_expr(lidx, condition))
            local _ET = $ET_expr
            local c = Channel{eltype(iter)}(threadpoolsize(), spawn=true) do ch
                for item in iter
                    put!(ch, item)
                end
            end
            local result_channel = Channel{_ET}(Inf)
            local threadsfor_fun
            function threadsfor_fun(tid)
                for item in c
                    if $(_comprehension_test_expr(condition))
                        local $esc_lidx = item
                        $(_comprehension_add_expr(:put!, :result_channel, esc_body, flatten))
                    end
                end
            end
            $(_threading_run_expr(schedule))
            close(result_channel)
            local vals = $vals_expr
            $shape_expr
        end
    end
end

# Helper function to generate work distribution code
function _work_distribution_code()
    quote
        r = items # Load into local variable
        lenr = length(r)
        # divide loop iterations among threads
        len, rem = divrem(lenr, threadpoolsize())
        # not enough iterations for all the threads?
        if len == 0
            if tid > rem
                return
            end
            len, rem = 1, 0
        end
        # compute this thread's iterations
        loop_first = firstindex(r) + ((tid-1) * len)
        loop_last = loop_first + len - 1
        # distribute remaining iterations evenly
        if rem > 0
            if tid <= rem
                loop_first = loop_first + (tid-1)
                loop_last = loop_last + tid
            else
                loop_first = loop_first + rem
                loop_last = loop_last + rem
            end
        end
    end
end

function default_func(itr, lidx, lbody)
    work_dist = _work_distribution_code()
    quote
        let items = $itr
        function threadsfor_fun(tid = 1)
            # Reads: items, tid. Defines: r, loop_first, loop_last.
            $work_dist
            for i = loop_first:loop_last
                local $(esc(lidx)) = @inbounds r[i]
                $(esc(lbody))
            end
        end
        end
    end
end

function default_comprehension_expr(esc_range, lidx, body, condition, schedule, result_type, flatten)
    esc_lidx = esc(lidx)
    esc_body = esc(body)
    pred = condition === true ? true : :pred
    work_dist = _work_distribution_code()
    ET_expr = result_type === nothing ?
        _comprehension_eltype_expr(lidx, body, pred, flatten, :iter) : esc(result_type)
    final_expr = result_type === nothing ? :(_comprehension_result(result, _ET)) : :result
    quote
        let iter = $esc_range
        local items = iter isa Union{Tuple, AbstractArray} ? iter : collect(iter)
        $(_comprehension_pred_expr(lidx, condition))
        local _ET = $ET_expr
        # One buffer per task-id; tasks process contiguous ranges so concatenating
        # in tid order preserves iteration order without a sort step.
        local local_bufs = [Vector{_ET}() for _ in 1:threadpoolsize()]
        let items = items, local_bufs = local_bufs
        local threadsfor_fun
        function threadsfor_fun(tid = 1)
            # Reads: items, tid. Defines: r, loop_first, loop_last.
            $work_dist
            local buf = local_bufs[tid]
            for i = loop_first:loop_last
                local item = @inbounds r[i]
                if $(_comprehension_test_expr(condition))
                    local $esc_lidx = item
                    $(_comprehension_add_expr(:push!, :buf, esc_body, flatten))
                end
            end
        end
        $(_threading_run_expr(schedule))
        end
        local result = vcat(local_bufs...)::Vector{_ET}
        $final_expr
        end
    end
end

"""
    Threads.@threads [schedule] for ... end
    Threads.@threads [schedule] [expr for ... end]
    Threads.@threads [schedule] T[expr for ... end]

A macro to execute a `for` loop or array comprehension in parallel. The iteration space is distributed to
coarse-grained tasks. This policy can be specified by the `schedule` argument. The
execution of the loop waits for the evaluation of all iterations.

For `for` loops, the macro executes the loop body in parallel but does not return a value.
For array comprehensions, the macro executes the comprehension in parallel and returns
the collected results as an array.

Tasks spawned by `@threads` are scheduled on the `:default` threadpool. This means that
`@threads` will not use threads from the `:interactive` threadpool, even if called from
the main thread or from a task in the interactive pool. The `:default` threadpool is
intended for compute-intensive parallel workloads.

See also: [`@spawn`](@ref Threads.@spawn) and
`pmap` in [`Distributed`](@ref man-distributed).
For more information on threadpools, see the chapter on [threadpools](@ref man-threadpools).

# Extended help

## Semantics

Unless stronger guarantees are specified by the scheduling option, the loop executed by
`@threads` macro have the following semantics.

The `@threads` macro executes the loop body in an unspecified order and potentially
concurrently. It does not specify the exact assignments of the tasks and the worker threads.
The assignments can be different for each execution. The loop body code (including any code
transitively called from it) must not make any assumptions about the distribution of
iterations to tasks or the worker thread in which they are executed. The loop body for each
iteration must be able to make forward progress independent of other iterations and be free
from data races. As such, invalid synchronizations across iterations may deadlock while
unsynchronized memory accesses may result in undefined behavior.

For example, the above conditions imply that:

- A lock taken in an iteration *must* be released within the same iteration.
- Communicating between iterations using blocking primitives like `Channel`s is incorrect.
- Write only to locations not shared across iterations (unless a lock or atomic operation is
  used).
- Unless the `:static` schedule is used, the value of [`threadid()`](@ref Threads.threadid)
  may change even within a single iteration. See [`Task Migration`](@ref man-task-migration).

!!! note
    The number of tasks created by `@threads` depends on the number of threads. Since each
    task has its own random number stream (see `Random.TaskLocalRNG`), results that use the
    default random number generator can change with the number of threads, even when it is
    seeded (and with the `:greedy` scheduler, they can also vary between runs). For results
    that do not depend on the number of threads, spawn one task per iteration (e.g.
    `@sync for x in xs; Threads.@spawn f(x); end`) or use a separate, explicitly seeded
    random number generator for each iteration.

## Schedulers

Without the scheduler argument, the exact scheduling is unspecified and varies across Julia
releases. Currently, `:dynamic` is used when the scheduler is not specified.

!!! compat "Julia 1.5"
    The `schedule` argument is available as of Julia 1.5.

### `:dynamic` (default)

`:dynamic` scheduler executes iterations dynamically to available worker threads. Current
implementation assumes that the workload for each iteration is uniform. However, this
assumption may be removed in the future.

This scheduling option is merely a hint to the underlying execution mechanism. However, a
few properties can be expected. The number of `Task`s used by `:dynamic` scheduler is
bounded by a small constant multiple of the number of available worker threads
([`Threads.threadpoolsize()`](@ref)). Each task processes contiguous regions of the
iteration space. Thus, `@threads :dynamic for x in xs; f(x); end` is typically more
efficient than `@sync for x in xs; @spawn f(x); end` if `length(xs)` is significantly
larger than the number of the worker threads and the run-time of `f(x)` is relatively
smaller than the cost of spawning and synchronizing a task (typically less than 10
microseconds).

!!! compat "Julia 1.8"
    The `:dynamic` option for the `schedule` argument is available and the default as of Julia 1.8.

### `:greedy`

`:greedy` scheduler spawns up to [`Threads.threadpoolsize()`](@ref) tasks, each greedily working on
the given iterated values as they are produced. As soon as one task finishes its work, it takes
the next value from the iterator. Work done by any individual task is not necessarily on
contiguous values from the iterator. The given iterator may produce values forever, only the
iterator interface is required (no indexing).

This scheduling option is generally a good choice if the workload of individual iterations
is not uniform/has a large spread.

!!! compat "Julia 1.11"
    The `:greedy` option for the `schedule` argument is available as of Julia 1.11.

### `:static`

`:static` scheduler creates one task per thread and divides the iterations equally among
them, assigning each task specifically to each thread. In particular, the value of
[`threadid()`](@ref Threads.threadid) is guaranteed to be constant within one iteration.
Specifying `:static` is an error if used from inside another `@threads` loop or from a
thread other than 1.

!!! note
    `:static` scheduling exists for supporting transition of code written before Julia 1.3.
    In newly written library functions, `:static` scheduling is discouraged because the
    functions using this option cannot be called from arbitrary worker threads.

## Examples

### For loops

To illustrate of the different scheduling strategies, consider the following function
`busywait` containing a non-yielding timed loop that runs for a given number of seconds.

```julia-repl
julia> function busywait(seconds)
            tstart = time_ns()
            while (time_ns() -% tstart) / 1e9 < seconds
            end
        end

julia> @time begin
            Threads.@spawn busywait(5)
            Threads.@threads :static for i in 1:Threads.threadpoolsize()
                busywait(1)
            end
        end
6.003001 seconds (16.33 k allocations: 899.255 KiB, 0.25% compilation time)

julia> @time begin
            Threads.@spawn busywait(5)
            Threads.@threads :dynamic for i in 1:Threads.threadpoolsize()
                busywait(1)
            end
        end
2.012056 seconds (16.05 k allocations: 883.919 KiB, 0.66% compilation time)
```

The `:dynamic` example takes 2 seconds since one of the non-occupied threads is able
to run two of the 1-second iterations to complete the for loop.

### Array comprehensions

The `@threads` macro also supports array comprehensions, which return the collected results.
The result has the same element type and shape as the serial comprehension. Array
comprehensions preserve element order for `:static` and `:dynamic` (default) scheduling.
The `:greedy` scheduler does not guarantee element order, since tasks consume work items as
they become available. Multi-dimensional comprehensions preserve the dimensions of the
original comprehension (e.g., `[f(i,j) for i in 1:n, j in 1:m]` returns an `n×m` matrix).
Typed comprehensions (`T[expr for ...]`) are also supported and return an array with the
specified element type. In a comprehension with several `for` clauses, such as
`[f(i,j) for i in 1:n for j in 1:i]`, the work is divided over the outermost iterator.

A comprehension with one `for` clause and no filter, scheduled with `:static` or `:dynamic`,
writes into a pre-allocated result, which is the fastest form.

!!! tip "Performance tip"
    For best performance, use typed comprehensions (`T[expr for ...]`) when the element type
    is known. Untyped comprehensions use the compiler's inferred element type; if that is not
    a concrete type, the results are copied to the element type a serial comprehension
    would produce, which may be slower.

!!! warning
    The body expression of a threaded comprehension may execute on any thread and may
    migrate between threads. Do not rely on [`threadid()`](@ref Threads.threadid) or
    [`task_local_storage()`](@ref) returning consistent values within the body expression.

```julia-repl
julia> Threads.@threads [i^2 for i in 1:5] # Simple comprehension
5-element Vector{Int64}:
   1
   4
   9
  16
  25

julia> Threads.@threads [i^2 for i in 1:5 if iseven(i)] # Filtered comprehension
2-element Vector{Int64}:
   4
  16

julia> Threads.@threads [i + j for i in 1:3, j in 1:3] # Multiple loops
3×3 Matrix{Int64}:
 2  3  4
 3  4  5
 4  5  6

julia> Threads.@threads Float64[i^2 for i in 1:5] # Typed comprehension
5-element Vector{Float64}:
  1.0
  4.0
  9.0
 16.0
 25.0
```

When the iterator doesn't have a known length, such as a channel, the `:greedy` scheduling
option can be used.
```julia-repl
julia> c = Channel(5, spawn=true) do ch
           foreach(i -> put!(ch, i), 1:5)
       end;

julia> Threads.@threads :greedy [i^2 for i in c if iseven(i)]
2-element Vector{Int64}:
  4
 16

julia> # Non-indexable iterators are also supported
       Threads.@threads [i for i in Iterators.flatten([1:3, 4:6])]
6-element Vector{Int64}:
 1
 2
 3
 4
 5
 6
```
"""
macro threads(args...)
    na = length(args)
    if na == 2
        sched, ex = args
        if sched isa QuoteNode
            sched = sched.value
        elseif sched isa Symbol
            # for now only allow quoted symbols
            sched = nothing
        end
        if sched !== :static && sched !== :dynamic && sched !== :greedy
            throw(ArgumentError("unsupported schedule argument in @threads"))
        end
    elseif na == 1
        sched = :default
        ex = args[1]
    else
        throw(ArgumentError("wrong number of arguments in @threads"))
    end
    if isa(ex, Expr) && (ex.head === :comprehension || ex.head === :typed_comprehension)
        # Handle array comprehensions (typed and untyped)
        if ex.head === :typed_comprehension
            return _threadsfor_comprehension(ex.args[2], sched, ex.args[1])
        else
            return _threadsfor_comprehension(ex.args[1], sched)
        end
    elseif isa(ex, Expr) && ex.head === :for
        # Handle for loops
        if !(ex.args[1] isa Expr && ex.args[1].head === :(=))
            throw(ArgumentError("nested outer loops are not currently supported by @threads"))
        end
        return _threadsfor(ex.args[1], ex.args[2], sched)
    else
        throw(ArgumentError("@threads requires a `for` loop or comprehension expression"))
    end
end

function _spawn_set_thrpool(t::Task, tp::Symbol)
    tpid = _sym_to_tpid(tp)
    if tpid == -1 || _nthreads_in_pool(tpid) == 0
        tpid = _sym_to_tpid(:default)
    end
    _result = ccall(:jl_set_task_threadpoolid, Cint, (Any, Int8), t, tpid)
    @assert _result == 1 "_result != 1"
    nothing
end

"""
    Threads._spawn_set_fair(t::Task, fair::Bool)

Set the class of `t`, a task that has not started, as `Threads.@spawn fair=...` does:
`fair = true` marks it as a root of request work, `fair = false` opts it out (it and what it
spawns are not request work of a marked task that makes it runnable). Only a `:default` task
gets a class, for `true` and `false` alike: the pool is read here, so call this after the task's
pool is set, as `@spawn` does. A task whose pool is set after the call keeps what the call wrote:
nothing if its pool was not `:default` then (a hand-built `Task` starts in its creator's pool),
and otherwise a class that the scheduler clears, with no effect, if the task is in another pool
at its first enqueue.
"""
function _spawn_set_fair(t::Task, fair::Bool)
    Base.istaskstarted(t) && throw(ArgumentError("cannot mark a task that has started"))
    ccall(:jl_get_task_threadpoolid, Int8, (Any,), t) == Base.Partr.f_tpid || return nothing
    Base.Partr.set_sched_class!(t, fair ? Base.Partr.C_F : Base.Partr.C_STOCK)
    return nothing
end

const _SPAWN_FORMS = "@spawn takes `fair=` right before or right after the threadpool: `@spawn [:pool] [fair=x] expr` or `@spawn [fair=x] [:pool] expr`"

"""
    Threads.@spawn [:default|:interactive|:samepool] [fair=true|false] expr

Create a [`Task`](@ref) and [`schedule`](@ref) it to run on any available
thread in the specified threadpool: `:default`, `:interactive`, or `:samepool`
to use the same as the caller. `:default` is used if unspecified. The task is
allocated to a thread once one becomes available. To wait for the task to
finish, call [`wait`](@ref) on the result of this macro, or call
[`fetch`](@ref) to wait and then obtain its return value.

Values can be interpolated into `@spawn` via `\$`, which copies the value
directly into the constructed underlying closure. This allows you to insert
the _value_ of a variable, isolating the asynchronous code from changes to
the variable's value in the current task.

`fair=true` (any expression that evaluates to a `Bool`) marks the task as a root of request
work. While anything in the process is marked, marked `:default` tasks start in approximately
the order they were spawned, the tasks they make runnable are served as theirs, and while other
tasks are waiting too a thread gives that work one half of its time. `fair=false` keeps the
task, and what it spawns, out of the request work of a marked task that spawns it. Use it for
work that outlives the task that spawns it, such as a background loop, a cache warmer or a queue
consumer: spawned plainly from a marked task, such work is that task's request work for its whole
life and is served ahead of newly marked tasks. Only `:default` tasks take either; in another
threadpool the keyword does nothing. `fair=` may come before or after the threadpool argument.
A sticky task, such as one created by [`@async`](@ref) or a `Task` scheduled as it was
constructed, is never request work: it runs from its thread's own queue, as it does without the
keyword. With nothing marked the scheduler's order is unchanged.

!!! warning
    This interface is experimental and subject to change or removal without notice. The name of
    the `fair` keyword and its form may change in a later version.

!!! note
    The thread that the task runs on may change if the task yields, therefore `threadid()` should not
    be treated as constant for a task. See [`Task Migration`](@ref man-task-migration), and the broader
    [multi-threading](@ref man-multithreading) manual for further important caveats.
    See also the chapter on [threadpools](@ref man-threadpools).

!!! compat "Julia 1.3"
    This macro is available as of Julia 1.3.

!!! compat "Julia 1.4"
    Interpolating values via `\$` is available as of Julia 1.4.

!!! compat "Julia 1.9"
    A threadpool may be specified as of Julia 1.9.

!!! compat "Julia 1.12"
    The same threadpool may be specified as of Julia 1.12.

!!! compat "Julia 1.15"
    The `fair` keyword is available as of Julia 1.15.

# Examples
```julia-repl
julia> t() = println("Hello from ", Threads.threadid());

julia> tasks = fetch.([Threads.@spawn t() for i in 1:4]);
Hello from 1
Hello from 1
Hello from 3
Hello from 4
```
"""
macro spawn(args...)
    tp = QuoteNode(:default)
    # `fair=` is absent (no class is written), or one argument right before or right after the
    # threadpool; the last argument is always the expression, whatever its form.
    haskw = false
    fair = false
    na = length(args)
    ikw = 0
    for i in 1:(na - 1)
        a = args[i]
        if a isa Expr && a.head === :(=)
            a.args[1] === :fair ||
                throw(ArgumentError(LazyString("unsupported keyword in @spawn: ", a.args[1])))
            ikw == 0 && na <= 3 || throw(ArgumentError(_SPAWN_FORMS))
            ikw = i
        end
    end
    if ikw != 0
        haskw = true
        fair = args[ikw].args[2]
        args = (args[1:ikw - 1]..., args[ikw + 1:na]...)
        na -= 1
    end
    if na == 2
        ttype, ex = args
        if ttype isa QuoteNode
            ttype = ttype.value
            if !in(ttype, (:interactive, :default, :samepool))
                throw(ArgumentError(LazyString("unsupported threadpool in @spawn: ", ttype)))
            end
            tp = QuoteNode(ttype)
        else
            tp = ttype
        end
    elseif na == 1
        ex = args[1]
    else
        throw(ArgumentError("wrong number of arguments in @spawn"))
    end

    letargs = Base._lift_one_interp!(ex)

    thunk = Base.replace_linenums!(:(()->($(esc(ex)))), __source__)
    var = esc(Base.sync_varname)
    quote
        let $(letargs...)
            local task = Task($thunk)
            task.sticky = false
            local tp = $(esc(tp))
            if tp == :samepool
                tp = Threads.threadpool()
            end
            _spawn_set_thrpool(task, tp)
            $(haskw ? :(_spawn_set_fair(task, $(esc(fair)))) : nothing)
            if $(Expr(:islocal, var))
                put!($var, task)
            end
            schedule(task)
            task
        end
    end
end

# This is a stub that can be overloaded for downstream structures like `Channel`
function foreach end

# Scheduling traits that can be employed for downstream overloads
abstract type AbstractSchedule end
struct StaticSchedule <: AbstractSchedule end
struct FairSchedule <: AbstractSchedule end

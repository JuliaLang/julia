# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test

function run_gctest(file)
    let cmd = `$(Base.julia_cmd()) --depwarn=error --rr-detach --startup-file=no $file`
        @testset for test_nthreads in (1, 2, 4)
            @testset for test_nithreads in (0, 1)
                @testset for concurrent_sweep in (0, 1)
                    new_env = copy(ENV)
                    new_env["JULIA_NUM_THREADS"] = "$test_nthreads,$test_nithreads"
                    new_env["JULIA_NUM_GC_THREADS"] = "$(test_nthreads),$(concurrent_sweep)"
                    @test success(run(pipeline(setenv(cmd, new_env), stdout = stdout, stderr = stderr)))
                end
            end
        end
    end
end

function run_nonzero_page_utilization_test()
    GC.gc()
    page_utilization = Base.gc_page_utilization_data()
    # at least one of the pools should have nonzero page_utilization
    @test any(page_utilization .> 0)
end

function run_pg_size_test()
    page_size = @ccall jl_get_pg_size()::UInt64
    # supported page sizes: 4KB and 16KB
    @test page_size == (1 << 12) || page_size == (1 << 14)
end

function issue_54275_alloc_string()
    String(UInt8['a' for i in 1:10000000])
end

function issue_54275_test()
    GC.gc(true)
    baseline = Base.gc_live_bytes()
    live_bytes_has_grown_too_much = false
    for _ in 1:10
        issue_54275_alloc_string()
        GC.gc(true)
        if Base.gc_live_bytes() - baseline > 1_000_000
            live_bytes_has_grown_too_much = true
            break
        end
    end
    @test !live_bytes_has_grown_too_much
end

function full_sweep_reasons_test()
    GC.gc()
    reasons = Base.full_sweep_reasons()
    @test reasons[:FULL_SWEEP_REASON_FORCED_FULL_SWEEP] >= 1
    @test keys(reasons) == Set(Base.FULL_SWEEP_REASONS)
end

# run with `JULIA_TEST_FAILFAST=1 GC_STRESS=1 make test-revise-gc` for a more-exhaustive test config
function run_gc_aba_sweep_crash_oracle()
    stress = get(ENV, "GC_STRESS", "") == "1"
    smoke_nthreads = Sys.WORD_SIZE == 32 ? min(max(Sys.CPU_THREADS, 2), 4) : min(max(Sys.CPU_THREADS, 2), 8)
    smoke_ngcthreads = Sys.WORD_SIZE == 32 ? 1 : min(max(Sys.CPU_THREADS ÷ 2, 1), 4)
    smoke_iters = Sys.WORD_SIZE == 32 ? 10_000 : 50_000
    nthreads = parse(Int, get(ENV, "JULIA_GC_ABA_SWEEP_THREADS",
        string(stress ? min(max(4 * Sys.CPU_THREADS, 8), 64) : smoke_nthreads)))
    ngcthreads = parse(Int, get(ENV, "JULIA_GC_ABA_SWEEP_GCTHREADS",
        string(stress ? min(max(Sys.CPU_THREADS, 2), 8) : smoke_ngcthreads)))
    iters = something(tryparse(Int, get(ENV, "JULIA_GC_ABA_SWEEP_ITERS", "")),
        stress ? 24_000_000 : smoke_iters)
    heap_hint = get(ENV, "JULIA_GC_ABA_HEAP_HINT", "32M")
    timeout_s = something(tryparse(Float64, get(ENV, "JULIA_GC_ABA_SWEEP_TIMEOUT", "")),
        stress ? 300.0 : 60.0)
    attempts = something(tryparse(Int, get(ENV, "JULIA_GC_ABA_SWEEP_ATTEMPTS", "")),
        stress ? 20 : 1)
    seed = 0x9e3779b9

    prog = """
        sizefor(t) = (4, 6, 8, 12, 16, 24, 32, 48)[(t & 7) + 1]

        @noinline function hammer(seed, iters, wsize)
            r = seed
            acc = 0
            a = Vector{Int}(undef, wsize)
            b = Vector{Int}(undef, wsize)
            for i in 1:iters
                r = xor(r, r << 13); r = xor(r, r >> 7); r = xor(r, r << 17)
                c = Vector{Int}(undef, wsize)
                @inbounds c[1] = i
                @inbounds c[wsize] = r
                acc += @inbounds a[1] + b[wsize]
                a = b
                b = c
            end
            return acc
        end

        function main()
            tasks = Vector{Task}(undef, Threads.nthreads())
            s = 0
            for t in 1:Threads.nthreads()
                tasks[t] = Threads.@spawn hammer(reinterpret(Int, UInt($(seed))) * t + 1, $iters, sizefor(t))
            end
            for t in tasks
                s += fetch(t)
            end
            println("GC_ABA_DONE iterations=$iters checksum=\$(s)")
            return s
        end

        main()
        exit(0)
    """

    cmd = `$(Base.julia_cmd()) --depwarn=error --startup-file=no -t $nthreads --gcthreads=$ngcthreads,1 --heap-size-hint=$heap_hint -e $prog`
    rerun_cmd = "JULIA_GC_ABA_SWEEP_THREADS=$nthreads JULIA_GC_ABA_SWEEP_GCTHREADS=$ngcthreads JULIA_GC_ABA_SWEEP_ITERS=$iters JULIA_GC_ABA_HEAP_HINT=$heap_hint JULIA_GC_ABA_SWEEP_TIMEOUT=$timeout_s JULIA_GC_ABA_SWEEP_ATTEMPTS=$attempts make test-revise-gc"

    function run_with_timeout(cmd, timeout_s)
        output_file = tempname()
        proc = open(output_file, "w") do output
            run(pipeline(ignorestatus(cmd); stdout=output, stderr=output), wait=false)
        end
        deadline = time() + timeout_s
        timed_out = false
        while !process_exited(proc)
            if time() >= deadline
                timed_out = true
                kill(proc)
                break
            end
            sleep(0.1)
        end
        wait(proc)
        output = read(output_file, String)
        rm(output_file; force=true)
        return (; ok=!timed_out && success(proc), timed_out, output)
    end

    result = nothing
    attempt = 0
    for i in 1:attempts
        attempt = i
        result = run_with_timeout(cmd, timeout_s)
        result.ok || break
    end
    done_match = match(r"GC_ABA_DONE iterations=(\d+)", result.output)
    iterations_before_failure = done_match === nothing ? "unknown (configured iters=$iters)" : done_match.captures[1]
    cpu_model = isempty(Sys.cpu_info()) ? "unknown" : Sys.cpu_info()[1].model
    kernel = try readchomp(`uname -srvm`) catch; "$(Sys.KERNEL) $(Sys.MACHINE)" end
    runtime_versions = "julia=$(VERSION) git=$(Base.GIT_VERSION_INFO.commit_short)"
    library_versions = "llvm=$(isdefined(Base, :libllvm_version) ? Base.libllvm_version : "unknown")"
    scheduler_settings = "julia_threads=$nthreads gc_threads=$ngcthreads,1 cpu_threads=$(Sys.CPU_THREADS)"
    gc_settings = "heap_size_hint=$heap_hint gcthreads=$ngcthreads,1"
    timing_thresholds = "timeout_s=$timeout_s attempts=$attempts"
    input_size = "iters=$iters size_classes=(4,6,8,12,16,24,32,48)"

    if !result.ok
        @error "GC concurrent sweep reuse crash oracle failed" cmd rerun_cmd nthreads ngcthreads attempt attempts cpu_model gpu_model="unknown" kernel runtime_versions library_versions gc_settings scheduler_settings timing_thresholds input_size random_seed=string(seed, base=16) iterations_before_failure timed_out=result.timed_out output=result.output
    end
    @test result.ok
end

# !!! note:
#     Since we run our tests on 32bit OS as well we confine ourselves
#     to parameters that allocate about 512MB of objects. Max RSS is lower
#     than that.
@testset "GC threads" begin
    run_gctest("gc/binarytree.jl")
    run_gctest("gc/linkedlist.jl")
    run_gctest("gc/objarray.jl")
    run_gctest("gc/chunks.jl")
    run_gctest("gc/old_array_chunks.jl")
    run_gctest("gc/copyto.jl")
end

@testset "errno survives allocation" begin
    # The threads contend for the allocator's locks, and `:static` keeps each task on its
    # thread (errno is per-thread) between setting errno and reading it back.
    prog = """
        Threads.@threads :static for _ in 1:Threads.nthreads()
            keep = Vector{Vector{UInt8}}(undef, 2000) # keeps the allocations from being optimized out
            for i in eachindex(keep)
                Libc.errno(0xc0ffee)
                keep[i] = Vector{UInt8}(undef, 1024)
                Libc.errno() == 0xc0ffee || exit(1)
            end
        end
        """
    cmd = `$(Base.julia_cmd()) --depwarn=error --startup-file=no -t16 -e $prog`
    @test success(cmd)
end

# GC and backtrace() must handle finalizer-list frames while finalizers run.
# Counters are atomic because finalizers may run on different threads.
const FIN_CFUNC_RAN = Threads.Atomic{Int}(0)
const FIN_JULIA_RAN = Threads.Atomic{Int}(0)
const FIN_NESTED_RAN = Threads.Atomic{Int}(0)
const FIN_BACKTRACE_FRAMES = Threads.Atomic{Int}(0)

fin_cfunc_callback(::Ptr{Cvoid}) = (Threads.atomic_add!(FIN_CFUNC_RAN, 1); nothing)
const FIN_CFUNC_PTR = @cfunction(fin_cfunc_callback, Cvoid, (Ptr{Cvoid},))

fin_julia_callback(@nospecialize(_)) = (Threads.atomic_add!(FIN_JULIA_RAN, 1); nothing)
fin_nested_callback(@nospecialize(_)) = (Threads.atomic_add!(FIN_NESTED_RAN, 1); nothing)
fin_collect_callback(@nospecialize(_)) = (GC.gc(true); nothing)
fin_backtrace_callback(@nospecialize(_)) = (FIN_BACKTRACE_FRAMES[] = length(backtrace()); nothing)

# Not inlined, so that the objects are unreachable once this returns.
@noinline function register_finalizer_batch(n)
    for i in 1:n
        # mix @cfunction finalizers, which are tagged in the list, with untagged Julia ones
        finalizer(isodd(i) ? FIN_CFUNC_PTR : fin_julia_callback, Ref(i))
    end
    finalizer(fin_collect_callback, Ref(0))
    finalizer(fin_backtrace_callback, Ref(0))
    nested = Ref(0)
    finalizer(fin_nested_callback, nested)
    finalizer(_ -> finalize(nested), Ref(0))
    nothing
end

@testset "collection during finalization" begin
    n = 200
    FIN_CFUNC_RAN[] = 0
    FIN_JULIA_RAN[] = 0
    FIN_NESTED_RAN[] = 0
    FIN_BACKTRACE_FRAMES[] = 0
    register_finalizer_batch(n)
    GC.gc(true)
    GC.gc(true)
    GC.gc(true)
    @test FIN_CFUNC_RAN[] == count(isodd, 1:n)
    @test FIN_JULIA_RAN[] == count(iseven, 1:n)
    # finalize() called from a finalizer runs a nested batch
    @test FIN_NESTED_RAN[] == 1
    # stack walking works while a finalizer-list frame is installed
    @test FIN_BACKTRACE_FRAMES[] > 0
end

# Quick collections must see stores into old WeakRefs, whether the new value
# dies young or survives.
mutable struct WeakRefBox
    x::Int
end
@noinline function old_weakrefs(n)
    vals = [WeakRefBox(i) for i in 1:n]
    wrs = [WeakRef(v) for v in vals]
    GC.gc(true); GC.gc(false); GC.gc(false)
    return vals, wrs
end
@noinline store_young_weakref!(wr) = (wr.value = WeakRefBox(-1); nothing)
@noinline function store_young_weakrefs!(held, wrs)
    for wr in wrs
        v = WeakRefBox(0)
        push!(held, v)
        wr.value = v
    end
end
@noinline weakrefs_hold(wrs, vals) = all(i -> wrs[i].value === vals[i], eachindex(wrs, vals))
@noinline weakrefs_cleared(wrs) = all(wr -> wr.value === nothing, wrs)

function weakref_generations_test()
    vals, wrs = old_weakrefs(100)
    foreach(store_young_weakref!, wrs)
    GC.gc(false)
    @test weakrefs_cleared(wrs)

    vals, wrs = old_weakrefs(100)
    held = WeakRefBox[]
    store_young_weakrefs!(held, wrs)
    for _ in 1:4
        GC.gc(false)
        @test weakrefs_hold(wrs, held)
    end
    empty!(held)
    GC.gc(true); GC.gc(true)
    @test weakrefs_cleared(wrs)
end

#FIXME: Issue #57103 disabling tests for MMTk, since
# they rely on information that is specific to the stock GC.
@static if Base.USING_STOCK_GC
@testset "GC page metrics" begin
    run_nonzero_page_utilization_test()
    run_pg_size_test()
end

@testset "issue-54275" begin
    issue_54275_test()
end

@testset "Full GC reasons" begin
    full_sweep_reasons_test()
end

@testset "WeakRef generations" begin
    weakref_generations_test()
end

@testset "GC concurrent sweep reuse stress smoke" begin
    run_gc_aba_sweep_crash_oracle()
end

@testset "GC Always Full" begin
    prog = "using Test;\n
        for _ in 1:10; GC.gc(); end;\n
        reasons = Base.full_sweep_reasons();\n
        @test reasons[:FULL_SWEEP_REASON_SWEEP_ALWAYS_FULL] >= 10;"
    cmd = `$(Base.julia_cmd()) --depwarn=error --startup-file=no --gc-sweep-always-full -e $prog`
    @test success(cmd)
end
end

# The only pointer of an element is more than a batch of the array scan into it on 32-bit.
struct FarPointerElem
    pad::NTuple{8000,Int32}
    p::Any
end
@testset "old array of elements with a far pointer" begin
    a = Vector{FarPointerElem}(undef, 4)
    GC.gc(true); GC.gc(true); GC.gc(true)
    @test length(a) == 4
end

@testset "Base.GC docstrings" begin
    @test isempty(Docs.undocumented_names(GC))
end

#testset doesn't work here because this needs to run in top level
#Check that we ensure objects in toplevel exprs are rooted
global dims54422 = [] # allocate the Binding
GC.gc(); GC.gc(); # force the binding to be old
GC.enable(false); # prevent new objects from being old
@eval begin
    Base.Experimental.@force_compile # use the compiler
    dims54422 = $([])
    nothing
end
GC.enable(true); GC.gc(false) # incremental collection
@test typeof(dims54422) == Vector{Any}
@test isempty(dims54422)

@testset "buffers from libc malloc" begin
    # `jl_readuntil` reads a line longer than its inline buffer into a libc-malloc'd buffer that
    # the GC takes over as a `Memory`
    line = repeat("JuliaLang is a GitHub organization.", 100)
    mktemp() do path, io
        write(io, line, "\n")
        close(io)
        @test readline(path) == line
    end
    # `unsafe_wrap` with `own=true`, also when empty or of zero-size elements
    let a = unsafe_wrap(Array, Ptr{Float64}(Libc.malloc(16)), 0; own=true),
        b = unsafe_wrap(Array, Ptr{Nothing}(Libc.malloc(16)), 3; own=true),
        c = unsafe_wrap(Array, Ptr{UInt8}(Libc.malloc(4000)), 4000; own=true)
        @test isempty(a)
        @test length(b) == 3
        fill!(c, UInt8('a'))
        @test String(c) == "a"^4000
    end
    GC.gc()
    # C libraries use `jl_malloc` etc. as allocator hooks, and may already hold memory from libc
    let p = Libc.malloc(16)
        unsafe_store!(Ptr{Int}(p), 42)
        p = ccall(:jl_realloc, Ptr{Cvoid}, (Ptr{Cvoid}, Csize_t), p, 4096)
        @test unsafe_load(Ptr{Int}(p)) == 42
        ccall(:jl_free, Cvoid, (Ptr{Cvoid},), p)
        p = ccall(:jl_malloc, Ptr{Cvoid}, (Csize_t,), 16)
        @test p != C_NULL
        Libc.free(p)
    end
end

# Issue #65995: JuliaLICM must not hoist write barriers across in-loop safepoints
# or speculatively above null/undef guards.
mutable struct LICMBox65995
    v::Any
end
struct LICMMaybeParent65995
    b::LICMBox65995
    LICMMaybeParent65995() = new()
end
struct LICMMaybeChild65995
    v::Any
    LICMMaybeChild65995() = new()
end
@noinline licm_young_gc_65995() = GC.gc(false)
@noinline licm_clear_box_65995!(box::LICMBox65995) = (box.v = nothing; nothing)
@noinline function licm_store_after_gc_65995!(box::LICMBox65995, n::Int)
    child = fill(1.5, 12)
    weak = WeakRef(child)
    for _ in 1:n
        licm_young_gc_65995()
        box.v = child
    end
    return weak
end
@noinline function licm_store_before_gc_65995!(box::LICMBox65995, n::Int)
    child = fill(1.5, 12)
    weak = WeakRef(child)
    for i in 1:n
        box.v = child
        if i == 1
            licm_clear_box_65995!(box)
            licm_young_gc_65995()
        end
    end
    return weak
end
@noinline function licm_undef_parent_65995!(mp::LICMMaybeParent65995, x, n::Int)
    for _ in 1:n
        if isdefined(mp, :b)
            mp.b.v = x
        end
    end
end
@noinline function licm_undef_parent_while_65995!(mp::LICMMaybeParent65995, x)
    i = 1
    while isdefined(mp, :b) && i <= 5
        mp.b.v = x
        i += 1
    end
end
@noinline function licm_undef_child_65995!(box::LICMBox65995, mc::LICMMaybeChild65995, n::Int)
    for _ in 1:n
        if isdefined(mc, :v)
            box.v = mc.v
        end
    end
end
@noinline function licm_cond_local_child_65995!(box::LICMBox65995, flag::Bool, n::Int)
    if flag
        x = fill(1.5, 12)
    end
    for _ in 1:n
        if flag
            box.v = x
        end
    end
end
@testset "JuliaLICM write barrier hoisting (#65995)" begin
    for ngc in (1, 2)
        for _ in 1:5
            box = LICMBox65995(nothing)
            for _ in 1:ngc
                GC.gc(false)
            end
            weak = licm_store_after_gc_65995!(box, 1)
            GC.gc(false)
            @test weak.value !== nothing
            @test box.v isa Vector{Float64} && box.v == fill(1.5, 12)
            box.v = nothing
        end
    end
    for _ in 1:5
        box = LICMBox65995(nothing)
        GC.gc(false); GC.gc(false)
        weak = licm_store_before_gc_65995!(box, 2)
        GC.gc(false)
        @test weak.value !== nothing
        @test box.v isa Vector{Float64} && box.v == fill(1.5, 12)
        box.v = nothing
    end
    mp = LICMMaybeParent65995()
    licm_undef_parent_65995!(mp, [1.0], 5)
    licm_undef_parent_while_65995!(mp, [1.0])
    box = LICMBox65995(nothing)
    GC.gc(false); GC.gc(false)
    licm_undef_child_65995!(box, LICMMaybeChild65995(), 5)
    licm_cond_local_child_65995!(box, false, 5)
    @test box.v === nothing
end

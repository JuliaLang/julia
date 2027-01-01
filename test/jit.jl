# This file is a part of Julia. License is MIT: https://julialang.org/license

using Core: CodeInstance, MethodInstance
using Test

struct TestOwner end
const owner = TestOwner()

function compile_no_deps(f, argtypes)
    @nospecialize
    mi = Base.method_instance(f, argtypes)
    source, _ = only(code_typed(f, argtypes))
    ci = CodeInstance(
        mi, owner, source.rettype, #=exctype=#Any, #=inferred_const=#nothing,
        #=inferred=#nothing, #=const_flags=#Int32(0), source.min_world,
        #=max_world=#typemax(UInt), #=effects=#UInt32(0),
        #=analysis_results=#nothing, source.debuginfo, source.edges
    )
    # Insert the CI into the global cache (necessary before adding to JIT)
    ccall(:jl_mi_cache_insert, Cvoid, (Any, Any), mi, ci)
    ccall(:jl_add_codeinsts_to_jit, Cvoid, (Any, Any), Any[ci], Any[source])
    ci
end

function check_edges_not_compiled(ci::CodeInstance, target)
    @nospecialize
    for e in ci.edges
        e isa CodeInstance || continue
        e.def isa MethodInstance || continue
        e.def.def isa Method || continue
        if e.def.def.sig <: Tuple{typeof(target), Vararg}
            e.invoke == Ptr{Nothing}(0) || return false
            e.specptr == Ptr{Nothing}(0) || return false
        end
    end
    true
end

# Test fptr1 -> tojlinvoke trampoline
module M1
    @noinline foo(xs...) = xs[2]
    bar(x) = 2*foo(x, x, x, x, x, x)
end
ci = compile_no_deps(M1.bar, (Int,))
@test check_edges_not_compiled(ci, M1.foo)
@test invoke(M1.bar, ci, 100) == 200

# Test specsig -> tojlinvoke trampoline
module M2
    @noinline foo(x) = x+100
    bar(x) = 2*foo(x)
end
ci = compile_no_deps(M2.bar, (Int,))
@test check_edges_not_compiled(ci, M2.foo)
@test invoke(M2.bar, ci, 5) == 210

# Compilation batches must stay closed under invoke edges whose CodeInstance is
# globally cached but whose source is only visible to another interpreter:
# `return_types` infers `bar` (and its edge `foo`) into the global cache without
# compiling anything, so the subsequent `precompile` batch sees `foo` as a
# sourceless cached edge. It must compile `foo` alongside `bar` rather than
# linking the call as a permanently-boxing `tojlinvoke` trampoline.
module M3
    @noinline foo(x) = x+1
    bar(x) = foo(x)
end
Base.return_types(M3.bar, (Int,))
let mi = Base.method_instance(M3.foo, (Int,))
    ci = mi.cache
    # Precondition for the scenario: inference cached foo's CodeInstance without
    # compiling it. If this fails, the setup no longer produces a sourceless
    # cached edge and the test needs a new way to construct one.
    @test ci isa CodeInstance
    @test ci.invoke == Ptr{Nothing}(0)
    @test precompile(M3.bar, (Int,))
    @test ci.invoke != Ptr{Nothing}(0)
    @test ci.specptr != Ptr{Nothing}(0)
end

# A call to a foreign CodeInstance without code must not run the native method
# instead, and must use the code once its owner adds it to the JIT.
module M4
    @noinline foo(x) = x+1
    bar(x) = foo(x)
    baz(x) = x+100
    @noinline sp(@nospecialize(x::Vector{T})) where {T} = T
end
function foreign_ci(f, argtypes, source_f)
    @nospecialize
    # `method_instance` requires a dispatch tuple, which `(Vector,)` is not
    mi = only(Base.method_instances(f, argtypes, Base.get_world_counter()))
    source, _ = only(code_typed(source_f, argtypes))
    ci = CodeInstance(
        mi, owner, source.rettype, #=exctype=#Any, #=inferred_const=#nothing,
        #=inferred=#nothing, #=const_flags=#Int32(0), source.min_world,
        #=max_world=#typemax(UInt), #=effects=#UInt32(0),
        #=analysis_results=#nothing, source.debuginfo, source.edges
    )
    ccall(:jl_mi_cache_insert, Cvoid, (Any, Any), mi, ci)
    ci, source
end
# an opaque closure that calls `f` through an `:invoke` of `ci`
function invoke_oc(ci, f, argtypes)
    @nospecialize
    ir, _ = only(Base.code_ircode(M4.bar, argtypes))
    ir.stmts.stmt[findfirst(s -> Meta.isexpr(s, (:invoke, :call)), ir.stmts.stmt)] =
        Expr(:invoke, ci, f, Core.Argument(2))
    ir.argtypes[1] = Tuple{}
    Core.OpaqueClosure(ir)
end
let (ci, source) = foreign_ci(M4.foo, (Int,), M4.baz)
    oc = invoke_oc(ci, M4.foo, (Int,))
    @test_throws "Failed to invoke or compile external codeinst" oc(1)
    ccall(:jl_add_codeinsts_to_jit, Cvoid, (Any, Any), Any[ci], Any[source])
    @test oc(1) == 101
end
# same for a callee that needs its static parameters at run time
let (ci, _) = foreign_ci(M4.sp, (Vector,), M4.sp)
    oc = invoke_oc(ci, M4.sp, (Vector,))
    @test_throws "Failed to invoke or compile external codeinst" oc([1])
end

# When runtime dispatch caches compiled code onto an exact-signature
# MethodInstance by copying it from the widened compileable MethodInstance
# (`copy_to_mi_cache`), a specsig specptr must not be adopted: it is ABI'd to
# the widened signature, and the copy would advertise
# JL_CI_FLAGS_INVOKE_MATCHES_SPECPTR without JL_CI_FLAGS_SPECPTR_SPECIALIZED,
# tripping the flag-consistency assert in `JuliaOJIT::linkCISymbol` when a
# batch later links a call target to it. Only the boxed-ABI invoke wrapper may
# be copied.
@noinline copyspecsig(@nospecialize(x)) = x === nothing ? 0 : 1
let m = only(methods(copyspecsig))
    # the exact (non-normalized) specialization runtime dispatch would mint
    mi = ccall(:jl_specializations_get_linfo, Ref{MethodInstance},
               (Any, Any, Any), m, Tuple{typeof(copyspecsig), Int}, Core.svec())
    args = Any[1]
    # TRIGGER_FOREIGN forces the copy onto `mi` even for matching sparams
    @test ccall(:jl_invoke, Any, (Any, Ptr{Any}, UInt32, Any),
                copyspecsig, args, length(args), mi) === 1
    known_invokes = Ptr{Cvoid}[
        unsafe_load(cglobal(:jl_fptr_args_addr, Ptr{Cvoid})),
        unsafe_load(cglobal(:jl_fptr_const_return_addr, Ptr{Cvoid})),
        unsafe_load(cglobal(:jl_fptr_sparam_addr, Ptr{Cvoid})),
        unsafe_load(cglobal(:jl_fptr_interpret_call_addr, Ptr{Cvoid})),
        unsafe_load(cglobal(:jl_fptr_wait_for_compiled_addr, Ptr{Cvoid})),
    ]
    for spec in Base.specializations(m)
        ci = isdefined(spec, :cache, :acquire) ? (@atomic :acquire spec.cache) : nothing
        while ci isa CodeInstance
            flags = @atomic :acquire ci.flags
            invoke = @atomic :acquire ci.invoke
            specptr = @atomic :acquire ci.specptr
            if !iszero(flags & 0x02) && invoke != C_NULL && specptr != C_NULL
                # INVOKE_MATCHES_SPECPTR requires SPECPTR_SPECIALIZED to agree
                # with the invoke pointer's api
                @test (invoke ∉ known_invokes) == !iszero(flags & 0x01)
            end
            ci = isdefined(ci, :next, :acquire) ? (@atomic :acquire ci.next) : nothing
        end
    end
end

# External symbol renames must keep JITLink's external symbol map consistent.
@testset "JITLink external symbol rename" begin
    jitlink_rename_resolve(chunks, i, x) =
        jitlink_rename_resolve(Base.tail(chunks), i,
            map(tuple, x, i[1] === Colon() ? (1, (), 1) : (1, 1, ())))
    jitlink_rename_resolve(::Tuple{}, i, x) = x
    function jitlink_rename_reproducer(i)
        x = jitlink_rename_resolve(Base.inferencebarrier(true) ? (1,) :
            map(+, Tuple([]), (1, 1)), i, ((), (), ()))
        y = Base.inferencebarrier(true) ? :a : :b
        if y === :a; elseif y === :b
            jitlink_rename_reproducer(x[3])
        else
            0[x[2]]
        end
    end
    @test precompile(jitlink_rename_reproducer, (Tuple{Colon},))
end

# Each `eval` must compile (because of the ccall) a top-level thunk.  The
# CodeInstance for this thunk becomes garbage-collectable after being invoked,
# but before returning, because of wait().  If the invoke must return for the
# CodeInstance address to be unregistered from the JIT, this will crash.  Credit
# to @vtjnash for this example.
function test_gc_codeinst()
    for i=1:10000
        @async eval(:(ccall(:sqrt, Float64, (Float64,), $i); wait()))
        i % 100 == 0 && GC.gc()
    end
    true
end
@test test_gc_codeinst()

# A small cache must evict in bounded transactions and still exit with writes pending.
@testset "object-cache bounded eviction and shutdown" begin
    mktempdir() do dir
        logfile = joinpath(dir, "objcache.log")
        script = """
            function compile(range)
                for i in range
                    f = Symbol(:objcache_eviction_, i)
                    @eval \$f(x) = x + \$i
                    @eval \$f(1)
                end
            end
            compile(1:600)
            enabled = ccall(:jl_objcache_kv_enabled, Cint, ()) != 0
            if enabled
                # The writer works through its queue in order, so once this entry is stored
                # the evictions above are done, however far the writer had fallen behind.
                ccall(:jl_objcache_kv_put, Cint, (Cstring, Ptr{UInt8}, Csize_t, Ptr{UInt8}, Csize_t),
                      "eviction-test", "key", 3, "value", 5)
                for _ in 1:1200
                    ccall(:jl_objcache_kv_get, Any, (Cstring, Ptr{UInt8}, Csize_t),
                          "eviction-test", "key", 3) === nothing || break
                    sleep(0.1)
                end
            end
            # exit with these writes still pending
            compile(601:700)
            print(enabled ? "enabled" : "disabled")
        """
        cmd = addenv(
            `$(Base.julia_cmd()) --startup-file=no --color=no -e $script`,
            "JULIA_OBJCACHE" => "1",
            "JULIA_OBJCACHE_PATH" => joinpath(dir, "cache"),
            "JULIA_OBJCACHE_CAPACITY" => string(512 << 10),
            "JULIA_OBJCACHE_LOG" => logfile,
        )
        outpath = joinpath(dir, "stdout")
        errpath = joinpath(dir, "stderr")
        completed = ok = false
        open(outpath, "w") do stdout
            open(errpath, "w") do stderr
                proc = run(pipeline(cmd; stdout, stderr), wait=false)
                completed = timedwait(() -> process_exited(proc), 180; pollint=0.05) === :ok
                process_running(proc) && kill(proc, Base.SIGKILL)
                wait(proc)
                ok = completed && success(proc)
            end
        end
        if !ok
            @info "object-cache child failed" stdout=read(outpath, String) stderr=read(errpath, String)
        end
        @test completed
        @test ok
        status = read(outpath, String)
        @test status in ("enabled", "disabled")
        lines = isfile(logfile) ? readlines(logfile) : String[]
        nevicted = count(startswith("evict,"), lines)
        if status == "disabled"
            @test_skip false
        else
            @test nevicted > 0
            batches = [parse(Int, split(line, ',')[2]) for line in lines
                       if startswith(line, "evict_batch,")]
            @test length(batches) > 1
            @test all(n -> 1 <= n <= 64, batches)
        end
    end
end

# The default database belongs to one target; an explicit path is used verbatim.
@testset "object-cache per-target directory" begin
    mktempdir() do depot
        script = "print(ccall(:jl_objcache_kv_enabled, Cint, ()) != 0)"
        cmd = addenv(
            `$(Base.julia_cmd()) --startup-file=no -e $script`,
            "JULIA_DEPOT_PATH" => depot,
            "JULIA_OBJCACHE" => "1",
            "JULIA_OBJCACHE_PATH" => nothing,
        )
        enabled = read(cmd, String)
        @test enabled in ("true", "false")
        if enabled == "false"
            @test_skip false
        else
            cachedir = joinpath(depot, "cache", "v$(VERSION.major).$(VERSION.minor)", "objcache-lmdb1")
            entries = readdir(cachedir)
            @test length(entries) == 1
            targetdir = joinpath(cachedir, only(entries))
            @test isfile(joinpath(targetdir, "data.mdb"))
            @test isfile(joinpath(targetdir, "lock.mdb"))
            @test !isfile(joinpath(cachedir, "data.mdb"))

            explicit = joinpath(depot, "explicit")
            @test read(addenv(cmd, "JULIA_OBJCACHE_PATH" => explicit), String) == "true"
            @test isfile(joinpath(explicit, "data.mdb"))
            @test isfile(joinpath(explicit, "lock.mdb"))
        end
    end
end

# A system crash can leave the cache's meta page pointing to pages that a lost commit
# overwrote, or past the end of the file. Julia must then disable the cache and name its
# directory, instead of hanging, crashing or loading the wrong object code.
@testset "object-cache damaged by a crash" begin
    # the offsets below are for LMDB 1.0's 64-bit on-disk format
    Sys.WORD_SIZE == 64 && mktempdir() do dir
        kv = """
            enabled() = ccall(:jl_objcache_kv_enabled, Cint, ()) != 0
            get(key) = ccall(:jl_objcache_kv_get, Any, (Cstring, Ptr{UInt8}, Csize_t),
                             "corruption-test", key, sizeof(key))
            function put(key, value)
                ccall(:jl_objcache_kv_put, Cint, (Cstring, Ptr{UInt8}, Csize_t, Ptr{UInt8}, Csize_t),
                      "corruption-test", key, sizeof(key), value, sizeof(value))
                # wait until the writer stored the entry
                for _ in 1:600
                    get(key) === nothing || return get(key) == value
                    sleep(0.05)
                end
                return false
            end
            value = repeat(b"objcache-corruption-test", 4096) # several overflow pages
        """
        # prints "disabled" if caching is unavailable here
        put_script = kv * """
            print(!enabled() ? "disabled" : put("key", b"value") && put("big", value))
        """
        get_script = kv * """
            missed = get("big") === nothing
            print(enabled(), " ", missed)
        """
        function run_julia(cache, script)
            cmd = addenv(`$(Base.julia_cmd()) --startup-file=no -e $script`,
                         "JULIA_OBJCACHE" => "1", "JULIA_OBJCACHE_PATH" => cache)
            out, err = Pipe(), Pipe()
            proc = run(pipeline(cmd; stdout=out, stderr=err), wait=false)
            close(out.in); close(err.in)
            outt = @async read(out, String)
            errt = @async read(err, String)
            completed = timedwait(() -> process_exited(proc), 120; pollint=0.05) === :ok
            process_running(proc) && kill(proc, Base.SIGKILL)
            wait(proc)
            return completed && success(proc), fetch(outt), fetch(errt)
        end
        function with_page(f, path, page)
            open(path, "r+") do io
                ps = Int(psize(io))
                seek(io, page)
                buf = read(io, ps)
                f(buf)
                seek(io, page)
                write(io, buf)
            end
        end
        function psize(io)
            seek(io, 0x30)
            return read(io, UInt32)
        end
        # a root page according to the newest meta page: of the main database, or of
        # the free-page database, which only write transactions read
        function meta_root(path, off)
            open(path) do io
                rd(off, T) = (seek(io, off); read(io, T))
                ps = Int(psize(io))
                _, meta = maximum((rd(m + 0x98, UInt64), m) for m in (0, ps))
                return Int(rd(meta + off, UInt64)) * ps
            end
        end
        main_root(path) = meta_root(path, 0x88)
        free_root(path) = meta_root(path, 0x58)
        # the root page of the "objcache" database, from its record in the main database
        function objcache_root(path)
            open(path) do io
                ps = Int(psize(io))
                seek(io, main_root(path))
                page = read(io, ps)
                # the record (an MDB_db, with md_root last) follows the name, with its
                # terminating NUL, padded to an even length (10 bytes)
                rec = first(findfirst(b"objcache\0", page)) + 10
                return Int(reinterpret(UInt64, page[rec+40:rec+47])[1]) * ps
            end
        end
        # give the page the txnid of a lost commit, far ahead of any snapshot
        stamp!(buf) = (buf[9:16] .= reinterpret(UInt8, [typemax(UInt64) >> 2]); buf)
        cases = [
            # LMDB reports this one as MDB_BAD_TXN
            "database root reused" => path -> with_page(stamp!, path, objcache_root(path)),
            # With a database's name hidden, the cache creates it in a write transaction
            # while holding its lock; LMDB used to modify the root in place there,
            # through its read-only map.
            "root reused, databases missing" => path -> with_page(path, main_root(path)) do buf
                stamp!(buf)
                buf[last(findfirst(b"objcache", buf))] = UInt8('X')
            end,
            # LMDB modifies a sub-page in place whatever its txnid
            "root marked as a sub-page, databases missing" => path -> with_page(path, main_root(path)) do buf
                flags = reinterpret(UInt16, view(buf, 0x13:0x14))
                flags[1] |= 0x40 # P_SUBP
                buf[last(findfirst(b"objcache", buf))] = UInt8('X')
            end,
            # a lookup used to accept the reused pages as the entry's value
            "value reused" => function (path)
                ps = Int(open(psize, path))
                offset = first(findfirst(b"objcache-corruption-test", read(path))) - 1
                with_page(stamp!, path, offset ÷ ps * ps)
            end,
            # pages missing past the end of the file make mdb_env_open fail
            "truncated" => path -> open(io -> truncate(io, 2 * psize(io)), path, "r+"),
        ]
        # Only the writer reads the free-page database, so it must report that damage
        # itself: the script queues one write and then only polls the notice.
        writer_script = kv * """
            ccall(:jl_objcache_kv_put, Cint, (Cstring, Ptr{UInt8}, Csize_t, Ptr{UInt8}, Csize_t),
                  "corruption-test", "new", 3, "new", 3)
            disabled() = ccall(:jl_objcache_disabled_notice, Ptr{UInt8}, ()) != C_NULL
            for _ in 1:600
                disabled() && break
                sleep(0.05)
            end
            print(disabled())
        """
        @testset "free pages reused, found by the writer" begin
            cache = joinpath(dir, "writer")
            ok, stored, err = run_julia(cache, put_script)
            @test ok
            if stored == "disabled"
                @test_skip false
            else
                @test stored == "true"
                path = joinpath(cache, "data.mdb")
                with_page(stamp!, path, free_root(path))
                ok, out, err = run_julia(cache, writer_script)
                @test ok
                @test out == "true"
                @test count("appears to be corrupted", err) == 1
                @test occursin(cache, err)
                @test occursin("MDB_CORRUPTED", err)
            end
        end
        for (name, damage!) in cases
            @testset "$name" begin
                cache = joinpath(dir, replace(name, r"\W+" => "-"))
                ok, stored, err = run_julia(cache, put_script)
                @test ok
                if stored == "disabled"
                    @test_skip false
                else
                    @test stored == "true"
                    damage!(joinpath(cache, "data.mdb"))
                    ok, out, err = run_julia(cache, get_script)
                    @test ok
                    @test out == "false true"
                    @test occursin("appears to be corrupted", err)
                    @test occursin(cache, err)
                    name == "database root reused" && @test occursin("MDB_BAD_TXN", err)
                end
            end
        end
        # LMDB does not notice a change inside a value: the entry must be compiled and
        # stored again, instead of linked
        @testset "object code damaged" begin
            cache = joinpath(dir, "object")
            path = joinpath(cache, "data.mdb")
            name = "objcache_damaged_object"
            script = kv * """
                $name(x) = x + 1
                print($name(1))
                stored() = findfirst(b"$name", read($(repr(path)))) !== nothing
                enabled() && print(" ", timedwait(stored, 30; pollint=0.05))
            """
            ok, out, err = run_julia(cache, script)
            @test ok
            if out == "2"
                @test_skip false
            else
                @test out == "2 ok"
                data = read(path)
                for r in findall(codeunits(name), data)
                    data[r] .= UInt8('X')
                end
                write(path, data)
                ok, out, err = run_julia(cache, script)
                @test ok
                @test out == "2 ok"
                @test isempty(err)
            end
        end
    end
end

# `Base.Experimental.prune_objcache` removes the entries not used recently and writes a
# smaller copy of the cache.
@testset "object-cache pruning" begin
    mktempdir() do dir
        cache = joinpath(dir, "cache")
        julia(args...; path=cache) = addenv(`$(Base.julia_cmd()) --startup-file=no $args`,
                                            "JULIA_OBJCACHE" => "1", "JULIA_OBJCACHE_PATH" => path)
        kv_get = """ccall(:jl_objcache_kv_get, Any, (Cstring, Ptr{UInt8}, Csize_t), "prune-test", "key", 3)"""
        # a large entry, so that removing it clearly shrinks the file
        put_script = """
            value = fill(0x2a, 4 << 20)
            ccall(:jl_objcache_kv_put, Cint, (Cstring, Ptr{UInt8}, Csize_t, Ptr{UInt8}, Csize_t),
                  "prune-test", "key", 3, value, length(value))
            # the write is queued, so wait until it is stored
            for _ in 1:600
                $kv_get === nothing || break
                sleep(0.1)
            end
            print($kv_get !== nothing)
        """
        has_entry(path=cache) = read(julia("-e", "print($kv_get !== nothing)"; path), String) == "true"
        prune(out, age) = read(julia("-e", "print(Base.Experimental.prune_objcache($(repr(out)); age=$age))"), String)

        if read(julia("-e", put_script), String) != "true"
            @test_skip false # the cache is disabled here
            return
        end
        full_size = filesize(joinpath(cache, "data.mdb"))

        # nothing is older than an hour, so the copy keeps every entry
        kept = joinpath(dir, "kept")
        @test prune(kept, 3600) == "0"
        @test has_entry()
        @test has_entry(kept)

        # entries cannot age during a test, so remove them all with a cutoff in the future
        pruned = joinpath(dir, "pruned")
        @test parse(Int, prune(pruned, -10^6)) > 0
        @test !has_entry()
        # removing entries does not shrink the cache itself, only the copy
        @test filesize(joinpath(cache, "data.mdb")) >= full_size
        @test filesize(joinpath(pruned, "data.mdb")) < full_size ÷ 2
        # the copy works as a cache
        @test !has_entry(pruned)
        @test read(julia("-e", put_script; path=pruned), String) == "true"

        # an existing copy is not overwritten
        out = IOBuffer()
        cmd = julia("-e", "print(Base.Experimental.prune_objcache($(repr(pruned))))")
        p = run(pipeline(ignorestatus(cmd); stdout=out, stderr=out))
        msg = String(take!(out))
        @test !success(p)
        @test occursin("already exists", msg)
    end

    @test read(addenv(`$(Base.julia_cmd()) --startup-file=no -e "print(Base.Experimental.prune_objcache(mktempdir()))"`,
                      "JULIA_OBJCACHE" => "0"), String) == "nothing"
end

# Processes that open a cache at the same time all get to use it, and exit together.
@testset "object-cache shared by processes" begin
    mktempdir() do dir
        script = "print(ccall(:jl_objcache_kv_enabled, Cint, ()) != 0 ? 'y' : 'n'); readline()"
        cmd = addenv(`$(Base.julia_cmd()) --startup-file=no -e $script`,
                     "JULIA_OBJCACHE" => "1", "JULIA_OBJCACHE_PATH" => dir)
        procs = [open(cmd, "r+") for _ in 1:4]
        enabled = all(p -> read(p, Char) == 'y', procs)
        foreach(p -> close(p.in), procs)
        foreach(wait, procs)
        @test all(success, procs)
        if !enabled
            @test_skip false # the cache is disabled here
            return
        end
        # the files LMDB's flock() lock backend locks, which Apple and the BSDs use
        if Sys.isbsd()
            @test isfile(joinpath(dir, "lock.mdb-rlock"))
            @test isfile(joinpath(dir, "lock.mdb-wlock"))
        end
    end
end

# Once the file has its full size, its free pages are scattered. Large values must still fit.
@testset "object-cache large values in a full database" begin
    mktempdir() do dir
        function run_fill(capacity, code)
            script = """
                put(key, val, old...) = @ccall gc_safe=true jl_objcache_kv_put_sync("full-test"::Cstring,
                    key::Ptr{UInt8}, sizeof(key)::Csize_t, val::Ptr{UInt8}, length(val)::Csize_t, (!isempty(old))::Cint,
                    something(old..., C_NULL)::Ptr{UInt8}, (isempty(old) ? 0 : length(old[1]))::Csize_t)::Cint
                get(key) = ccall(:jl_objcache_kv_get, Any, (Cstring, Ptr{UInt8}, Csize_t), "full-test", key, sizeof(key))
                if ccall(:jl_objcache_kv_enabled, Cint, ()) == 0
                    print("disabled")
                    exit()
                end
                $code
                """
            cmd = addenv(`$(Base.julia_cmd()) --startup-file=no -e $script`, "JULIA_OBJCACHE" => "1",
                "JULIA_CODE_CACHE" => "0", "JULIA_OBJCACHE_PATH" => dir, "JULIA_OBJCACHE_CAPACITY" => string(capacity))
            return read(cmd, String)
        end
        fill_with(keys) = "for i in $keys; put(string(i), rand(UInt8, rand(4_000:30_000))) == 1 || error(\"not written\"); end"
        # The file can have twice the capacity. The second session can't make it any larger.
        if run_fill(8 << 20, fill_with(1:450)) == "disabled"
            @test_skip false # the native code cache is disabled here
            return
        end
        size = filesize(joinpath(dir, "data.mdb"))
        out = run_fill(size ÷ 2, """
            $(fill_with(1001:1500))
            sleep(1.1) # what was used in the same second is evicted in any order
            a, b, c = rand(UInt8, 1_000_000), rand(UInt8, 600_000), rand(UInt8, 100)
            print(put("large", a) == 1 && get("large") == a, " ")
            print(put("large", b, c) == -1 && get("large") == a, " ") # not what is stored
            print(put("large", b, a) == 1 && get("large") == b, " ")
            print(put("large", c, b) == 1 && get("large") == c, " ")
            # what the writer thread writes, like native code
            d = rand(UInt8, 200_000)
            ccall(:jl_objcache_kv_put, Cint, (Cstring, Ptr{UInt8}, Csize_t, Ptr{UInt8}, Csize_t),
                "full-test", "queued", 6, d, length(d))
            print(timedwait(() -> get("queued") == d, 10))
            """)
        @test out == "true true true true ok"
        @test filesize(joinpath(dir, "data.mdb")) <= size + 2^16
    end
end

# The index keeps no more images than its limit, even when each one needs the one before it.
@testset "code cache index limit" begin
    C = Base.CodeCache
    chain = [C.SavedImage(UInt128(i), i == 1 ? UInt128[] : UInt128[i - 1]) for i in 1:C.MAX_IMAGES + 1]
    @test length(C.prune!(copy(chain), chain[end:end])) == C.MAX_IMAGES
    fresh = [C.SavedImage(UInt128(i), UInt128[]) for i in 1:C.MAX_IMAGES + 1]
    @test length(C.prune!(copy(fresh), fresh)) == C.MAX_IMAGES
end

# What the save at exit compiles is not traced, as writing that could block the exit.
@testset "code cache and --trace-compile" begin
    mktempdir() do dir
        trace = joinpath(dir, "trace")
        script = """
            @eval Base.CodeCache bytes(x::Vector{UInt128}) = collect(reinterpret(UInt8, x)) # its callers compile again
            f(x) = sum(sin, x) + length(string(x))
            f(rand(3))
            """
        cmd = addenv(`$(Base.julia_cmd()) --startup-file=no --trace-compile=$trace -e $script`,
            "JULIA_OBJCACHE" => "1", "JULIA_CODE_CACHE" => "1", "JULIA_OBJCACHE_PATH" => dir)
        @test success(pipeline(cmd; stderr))
        statements = read(trace, String)
        @test occursin("typeof(Main.f)", statements)
        @test !occursin("CodeCache.save_session", statements)
    end
end

# Later sessions use what earlier ones inferred for the packages they load.
@testset "code cache" begin
    mktempdir() do dir
        write(joinpath(dir, "CodeCachePkg.jl"), """
            module CodeCachePkg
            struct Item; name::String; x::Float64; end
            scale(i::Item) = 2 * i.x
            function report(n)
                items = [Item(string('a' + k % 5), k / 3) for k in 1:n]
                groups = Dict{String,Vector{Item}}()
                for i in items
                    push!(get!(Vector{Item}, groups, i.name), i)
                end
                rows = [(; name, total = sum(scale, v), top = maximum(i -> i.x, v)) for (name, v) in groups]
                sort!(rows; by = r -> (-r.total, r.name))
                return join(map(r -> string(r.name, '=', round(r.total; digits = 2), '/', round(r.top; digits = 1)), rows), ' ')
            end
            end
            """)
        command(script; flags = ``, env...) =
            addenv(`$(Base.julia_cmd()) $flags --startup-file=no --code-coverage=none -e $script`,
                "JULIA_LOAD_PATH" => dir, "JULIA_DEPOT_PATH" => joinpath(dir, "depot") * (Sys.iswindows() ? ";" : ":"),
                "JULIA_OBJCACHE" => "1", "JULIA_OBJCACHE_PATH" => joinpath(dir, "cache"),
                (string(k) => v for (k, v) in env)...)
        function session(code; kws...)
            cmd = command("""
                $code
                let s = something(Base.CodeCache.session[], (loaded = (), inferred = (), link_records = ()))
                    println(stderr, "stats ", length(s.loaded), " ", count(x -> x isa Core.CodeInstance, s.inferred), " ", length(s.link_records))
                end
                """; kws...)
            out, err = IOBuffer(), IOBuffer()
            ok = success(pipeline(ignorestatus(cmd); stdout = out, stderr = err))
            err = String(take!(err))
            stats = match(r"^stats (\d+) (\d+) (\d+)$"m, err)
            ok && stats !== nothing || @info "code cache session failed" err
            @test ok
            @test !occursin("Internal error", err)
            stats === nothing && return String(take!(out)), 0, 0, 0
            return String(take!(out)), parse(Int, stats[1]), parse(Int, stats[2]), parse(Int, stats[3])
        end
        use = "using CodeCachePkg; print(CodeCachePkg.report(50))"
        if session("print(Base.CodeCache.enabled())")[1] == "false"
            @test_skip false # the native code cache is disabled here
            return
        end
        rm(joinpath(dir, "cache"); force = true, recursive = true) # what that session saved
        expected, _, _ = session(use; JULIA_CODE_CACHE = "0")

        out, nloaded, ninferred, ncompiled = session(use)
        @test out == expected
        @test nloaded == 0
        out, nloaded, ninferred2, ncompiled2 = session(use)
        @test out == expected
        @test nloaded > 0
        @test ninferred2 < ninferred / 2
        # some of the code is linked from the objects the first session compiled
        @test ncompiled2 < ncompiled

        # equal constants of functions compiled together become one object in a later session
        write(joinpath(dir, "CodeCacheConstants.jl"), """
            module CodeCacheConstants
            using CodeCachePkg
            name(::Val{x}) where {x} = x
            # inference makes a tuple for each of these, and each method keeps its own
            first_pair(i) = (name(Val(:one)), :two)[i]
            second_pair(i) = (name(Val(:one)), :two)[i]
            run(i) = string(length(CodeCachePkg.report(50)) > 0, @noinline(first_pair(i)), @noinline(second_pair(i)))
            end
            """)
        constants_cache = joinpath(dir, "cache-constants")
        for _ in 1:3
            out, _ = session("using CodeCacheConstants; print(CodeCacheConstants.run(1))"; JULIA_OBJCACHE_PATH = constants_cache)
            @test out == "trueoneone"
        end

        # a session that saves while it runs, and is then killed
        idle_cache = joinpath(dir, "cache-idle")
        out, nloaded, _ = session("""
            s = Base.CodeCache.session[]
            using CodeCachePkg
            CodeCachePkg.report(50)
            Base.CodeCache.save_so_far(s, 0.0)
            first = [i.id for i in s.saved]
            GC.gc()
            using CodeCacheConstants
            print(CodeCacheConstants.run(1), " ")
            Base.CodeCache.save_so_far(s, 0.0)
            GC.gc()
            print(CodeCachePkg.report(50) == CodeCachePkg.report(50), " ")
            # code of `Main` isn't saved, so this save has the same images again
            in_main(x) = x + 1
            in_main(1)
            Base.CodeCache.save_so_far(s, 0.0)
            stored =[i.id for i in Base.CodeCache.read_index()]
            # the second save replaces images of the first, and none of the code is lost
            code(ids) = Set(k for id in ids for k in Base.CodeCache.read_sigs(id).code)
            print(length(s.saved) > length(first) > 0, " ", !issubset(first, stored), " ",
                issubset(code(i.id for i in s.saved), code(stored)))
            atexit(() -> (flush(stdout); flush(stderr); ccall(:_exit, Cvoid, (Cint,), 0)))
            """; JULIA_OBJCACHE_PATH = idle_cache)
        @test out == "trueoneone true true true true"
        @test nloaded == 0
        out, nloaded, ninferred3, _ = session(use; JULIA_OBJCACHE_PATH = idle_cache)
        @test out == expected
        @test nloaded > 0
        @test ninferred3 < ninferred / 2

        # an address that a generated function finds in one session is not used in the next
        write(joinpath(dir, "CodeCacheAddress.jl"), """
            module CodeCacheAddress
            using CodeCachePkg
            const slot = Ref{Ptr{Int}}(C_NULL)
            __init__() = (slot[] = Libc.malloc(sizeof(Int)); unsafe_store!(slot[], getpid()))
            @generated inlined(x) = :(x + unsafe_load(\$(slot[])))
            @generated from_int(x) = :(x + unsafe_load(Ptr{Int}(\$(UInt(slot[])))))
            @generated in_tuple(x) = :(x + unsafe_load(\$((slot[], 1))[1]))
            @generated constant() = slot[]
            @generated called(x) = :(@noinline; x + unsafe_load(\$(slot[])))
            run(x) = (CodeCachePkg.report(50); (inlined(x), from_int(x), in_tuple(x), unsafe_load(constant()) + x, called(x)))
            end
            """)
        address_cache = joinpath(dir, "cache-address")
        address = "using CodeCacheAddress; print(all(==(getpid()), CodeCacheAddress.run(0)))"
        @test session(address; JULIA_OBJCACHE_PATH = address_cache)[1] == "true"
        out, nloaded, _ = session(address; JULIA_OBJCACHE_PATH = address_cache)
        @test out == "true"
        @test nloaded > 0

        # `@timed` compiles all it might call first, also what an earlier session didn't need
        write(joinpath(dir, "CodeCacheRare.jl"), """
            module CodeCacheRare
            using CodeCachePkg
            @noinline rare(x) = string(x, base = 7) * CodeCachePkg.report(3)
            @noinline run(x) = x > 0 ? CodeCachePkg.report(50) : rare(x)
            end
            """)
        rare_cache = joinpath(dir, "cache-rare")
        session("using CodeCacheRare; CodeCacheRare.run(1)"; JULIA_OBJCACHE_PATH = rare_cache)
        out, nloaded, _ = session("""
            using CodeCacheRare
            print((@timed CodeCacheRare.run(-1)).compile_time)"""; JULIA_OBJCACHE_PATH = rare_cache)
        @test out == "0.0"
        @test nloaded > 0

        # what is linked only along with other code still gets all it calls compiled before
        # its allocations are counted
        write(joinpath(dir, "CodeCacheBranch.jl"), """
            module CodeCacheBranch
            using CodeCachePkg
            @noinline rare(args) = length(CodeCachePkg.report(3)) + args.lo + args.hi
            @noinline other(x) = length(CodeCachePkg.report(50)) + x
            @noinline run(x) = (n = other(x); x > 0 ? n : rare((; lo = x, hi = x)))
            end
            """)
        branch_cache = joinpath(dir, "cache-branch")
        session("using CodeCacheBranch: run; run(1); run(-1000)"; JULIA_OBJCACHE_PATH = branch_cache)
        for first in ("other(1)", "rare((; lo = -1000, hi = -1000))")
            out, nloaded, _ = session("""
                using CodeCacheBranch: run, other, rare
                $first
                measure(x) = (n = @allocations run(x); n - @allocations run(x))
                print(measure(-1000))"""; JULIA_OBJCACHE_PATH = branch_cache)
            @test out == "0"
            @test nloaded > 0
        end

        # loading saved code is not compiling it
        timed() = session("""
            using CodeCachePkg
            t = @timed invokelatest(CodeCachePkg.report, 50) # compiled while timed
            print(t.compile_time, " ", t.recompile_time)"""; JULIA_OBJCACHE_PATH = joinpath(dir, "cache-timed"))
        out, _, ncold = timed()
        @test parse(Float64, split(out)[1]) > 0
        timed()
        out, _, nwarm = timed()
        @test nwarm < ncold / 10
        @test parse(Float64, split(out)[2]) == 0
        # loading a package and its saved code is loading time
        loads = session("""
            t = @timed @eval using CodeCachePkg
            print(0 < t.load_time <= t.time, " ", t.compile_time + t.load_time <= t.time)""";
            JULIA_OBJCACHE_PATH = joinpath(dir, "cache-timed"))[1]
        @test loads == "true true"
        # but not running package code again to check saved code
        write(joinpath(dir, "CodeCacheSlow.jl"), """
            module CodeCacheSlow
            using CodeCachePkg
            @generated function slow(x)
                start = time_ns()
                while time_ns() - start < 500_000_000 end
                return :(x + 1)
            end
            run() = (CodeCachePkg.report(50); slow(1))
            end
            """)
        for _ in 1:3
            slow = session("""
                using CodeCacheSlow
                t = @timed invokelatest(CodeCacheSlow.run)
                print(t.time > 0.5, " ", t.load_time < 0.4)""";
                JULIA_OBJCACHE_PATH = joinpath(dir, "cache-timed"))[1]
            @test slow == "true true"
        end

        # sessions that save the same code at the same time
        together = joinpath(dir, "cache-together")
        @sync for _ in 1:3
            @async session(use; JULIA_OBJCACHE_PATH = together)
        end
        # one that started before another saved, and saves more
        more = joinpath(dir, "cache-more")
        started, saved = joinpath(dir, "started"), joinpath(dir, "saved")
        waiting = @async session("""
            using CodeCachePkg
            CodeCachePkg.report(50)
            touch($(repr(started)))
            while !isfile($(repr(saved)))
                sleep(0.05)
            end
            CodeCachePkg.report(Int8(50))
            """; JULIA_OBJCACHE_PATH = more)
        while !isfile(started) && !istaskdone(waiting)
            sleep(0.05)
        end
        session(use; JULIA_OBJCACHE_PATH = more)
        touch(saved)
        wait(waiting)
        no_copies = """
            C = Base.CodeCache
            index = C.read_index()
            sigs(s) = Set(C.read_sigs(s.id).code)
            print(!isempty(index) && !any(a -> any(b -> a !== b && a.requires == b.requires && issubset(sigs(a), sigs(b)), index), index))
            """
        @test session(no_copies; JULIA_OBJCACHE_PATH = together)[1] == "true"
        @test session(no_copies; JULIA_OBJCACHE_PATH = more)[1] == "true"

        # a worker saves what it inferred, and a later one loads it
        worker() = split(session("""
            using Distributed
            w = only(addprocs(1; exeflags = `--startup-file=no --code-coverage=none`))
            out = Distributed.remotecall_eval(Main, w, quote
                using CodeCachePkg
                out = CodeCachePkg.report(50)
                s = Base.CodeCache.session[]
                string(out, "|", length(s.loaded), "|", length(s.inferred))
            end)
            rmprocs(w)
            print(out)
            """; JULIA_OBJCACHE_PATH = joinpath(dir, "cache-worker"),
            JULIA_LOAD_PATH = join((dir, "@stdlib"), Sys.iswindows() ? ";" : ":"))[1], '|')
        out, nloaded, ninferred = worker()
        @test out == expected
        out, nloaded2, ninferred2 = worker()
        @test out == expected
        @test parse(Int, nloaded2) > parse(Int, nloaded)
        @test parse(Int, ninferred2) < parse(Int, ninferred) / 2

        # code with a huge type isn't saved, as looking through the type is slow
        uses = zeros(UInt8, ccall(:jl_live_image_nimages, Csize_t, ()))
        @test Base.CodeCache.can_save(NTuple{100,UInt8}, uses)
        @test !Base.CodeCache.can_save(NTuple{1000000,UInt8}, uses)

        # methods that replace what the saved code used
        pirate = "Base.maximum(f, v::Vector{<:Any}) = 0.5; $use"
        out, _, _ = session(pirate)
        @test out == session(pirate; JULIA_CODE_CACHE = "0")[1] != expected
        redefine = "using CodeCachePkg; CodeCachePkg.scale(i::CodeCachePkg.Item) = 1.0; print(CodeCachePkg.report(50))"
        out, _, _ = session(redefine)
        @test out == session(redefine; JULIA_CODE_CACHE = "0")[1] != expected
        @test session(use)[1] == expected

        # a method the saving session deleted is still there in later ones
        write(joinpath(dir, "CodeCacheDelete.jl"), """
            module CodeCacheDelete
            using CodeCachePkg
            @noinline which(::Any) = "any"
            @noinline which(::Int) = "int"
            run() = (CodeCachePkg.report(50); which(1))
            end
            """)
        delete_cache = joinpath(dir, "cache-delete")
        deleted = """
            using CodeCacheDelete
            Base.delete_method(which(CodeCacheDelete.which, (Int,)))
            print(CodeCacheDelete.run())
            """
        @test session(deleted; JULIA_OBJCACHE_PATH = delete_cache)[1] == "any"
        out, nloaded, _ = session("using CodeCacheDelete; print(CodeCacheDelete.run())"; JULIA_OBJCACHE_PATH = delete_cache)
        @test out == "int"
        @test nloaded > 0

        # neither is a constant it changed, nor what it could not infer because of methods that
        # it or another package added, even if a package that the code does need loads after that
        write(joinpath(dir, "CodeCacheState.jl"), """
            module CodeCacheState
            using CodeCachePkg
            const K = 1
            @noinline constant() = K
            kind(::Int) = 1
            kind(::Float64) = 2
            @noinline kinds(v) = [kind(x) for x in v]
            run(f = identity) = (CodeCachePkg.report(50); f(1); string(constant(), " ", eltype(kinds(Any[]))))
            end
            """)
        write(joinpath(dir, "CodeCacheMethods.jl"), """
            module CodeCacheMethods
            using CodeCacheState
            for T in (String, Symbol, Char)
                @eval CodeCacheState.kind(::\$T) = 3
            end
            end
            """)
        write(joinpath(dir, "CodeCacheAfter.jl"), """
            module CodeCacheAfter
            using CodeCacheState
            @noinline after(x) = CodeCacheState.constant() + length(CodeCacheState.kinds(Any[x]))
            run() = CodeCacheState.run(after)
            end
            """)
        for (i, change, result) in ((1, "@eval CodeCacheState const K = 9", "9 $Int"),
                                    (2, "for T in (String, Symbol, Char); @eval CodeCacheState.kind(::\$T) = 3; end", "1 Any"),
                                    (3, "using CodeCacheMethods", "1 Any"))
            state_cache = joinpath(dir, "cache-state$i")
            changed_run = "using CodeCacheState; $change; using CodeCacheAfter; print(CodeCacheAfter.run())"
            for _ in 1:2
                @test session(changed_run; JULIA_OBJCACHE_PATH = state_cache)[1] == result
            end
            if i == 3 # but what another package changed is saved for sessions that load that too
                out, _ = session("""$changed_run
                    print(any(x -> x isa Core.CodeInstance && occursin("kinds", string(x.def)), Base.CodeCache.session[].inferred))
                    """; JULIA_OBJCACHE_PATH = state_cache)
                @test out == result * "false"
            end
            out, nloaded, _ = session("using CodeCacheAfter; print(CodeCacheAfter.run())"; JULIA_OBJCACHE_PATH = state_cache)
            @test out == "1 $Int"
            @test nloaded > 0
        end

        # nothing is saved after changing a compiler setting of a package, but `Main` can have its own
        for (i, change, result) in ((1, "@eval CodeCacheState Base.Experimental.@max_methods 1", "1 Any"),
                                    (2, "@eval CodeCacheState Base.Experimental.@max_methods 1 function kind end", "1 Any"),
                                    (3, "@eval CodeCacheState Base.Experimental.@compiler_options infer=false", "1 Any"),
                                    (4, "Base.Experimental.@max_methods 1", "1 $Int"))
            settings_cache = joinpath(dir, "cache-settings$i")
            @test session("using CodeCacheState; $change; print(CodeCacheState.run())"; JULIA_OBJCACHE_PATH = settings_cache)[1] == result
            out, nloaded, _ = session("using CodeCacheState; print(CodeCacheState.run())"; JULIA_OBJCACHE_PATH = settings_cache)
            @test out == "1 $Int"
            @test (nloaded > 0) == (i == 4)
        end

        # code that inference ran in the session that saved, such as a generator, is run again.
        # What it gave there is only used if it gives the same.
        write(joinpath(dir, "CodeCacheRuns.jl"), """
            module CodeCacheRuns
            using CodeCachePkg
            const R = Ref(1)
            @generated generated(x) = :(x + \$(R[]))
            Base.@assume_effects :foldable asserted(x) = x + R[]
            @noinline callgenerated(x) = generated(x) + 10
            @noinline callasserted() = asserted(1) + 10
            asserted_call(x) = x + R[]
            @noinline callasserted_call() = Base.@assume_effects(:foldable, asserted_call(1)) + 10
            run() = (CodeCachePkg.report(50); string(callgenerated(1), " ", callasserted(), " ", callasserted_call()))
            end
            """)
        for (i, setup) in ((1, "CodeCacheRuns.R[] = 9"), (2, ""))
            runs_cache = joinpath(dir, "cache-runs$i")
            runs(setup) = session("using CodeCacheRuns; $setup; print(CodeCacheRuns.run())"; JULIA_OBJCACHE_PATH = runs_cache)
            out, _, nfirst = runs(setup)
            @test out == (i == 1 ? "20 20 20" : "12 12 12")
            _, nloaded, ninferred = runs(setup)
            @test nloaded > 0
            @test ninferred < nfirst ÷ 3
            # another result: infer it again, and then save that instead
            for _ in 1:3
                @test runs("")[1] == "12 12 12"
            end
            @test runs("")[3] < nfirst ÷ 3
            @test runs("CodeCacheRuns.R[] = 9")[1] == "20 20 20"
        end

        # a generator that counts how often it runs, as in ForwardDiff
        write(joinpath(dir, "CodeCacheCounts.jl"), """
            module CodeCacheCounts
            using CodeCachePkg
            const COUNT = Ref(0)
            @generated count(::Val{i}) where {i} = COUNT[] += 1
            @noinline counts() = (count(Val(1)), count(Val(2)), count(Val(3)), count(Val(4)), count(Val(5)), count(Val(6)))
            @noinline reversed() = (count(Val(6)), count(Val(5)), count(Val(4)), count(Val(3)), count(Val(2)), count(Val(1)))
            run() = (CodeCachePkg.report(50); string(counts() == reverse(reversed()), " ", sum(counts())))
            end
            """)
        counts_cache = joinpath(dir, "cache-counts")
        counts(setup) = session("using CodeCacheCounts; $setup; print(CodeCacheCounts.run())"; JULIA_OBJCACHE_PATH = counts_cache)
        out, _, nfirst = counts("")
        @test out == "true 21"
        for _ in 1:3
            out, _, ninferred = counts("")
            @test out == "true 21"
            @test ninferred < nfirst ÷ 3
        end
        # other counts don't keep the rest from being used
        out, _, ninferred = counts("CodeCacheCounts.COUNT[] = 100")
        @test startswith(out, "true ") && out != "true 21"
        @test ninferred < nfirst ÷ 3

        # after a package changes, the code saved for its old version is not used
        pkgfile = joinpath(dir, "CodeCachePkg.jl")
        write(pkgfile, replace(read(pkgfile, String), "2 * i.x" => "2.5 * i.x"))
        changed = session(use; JULIA_CODE_CACHE = "0")[1]
        @test changed != expected
        @test session(use)[1] == changed
        uses_new = """
            $use
            used = Set(Base.module_build_id(m) for m in Base.CodeCache.session[].loaded)
            id = Base.module_build_id(CodeCachePkg)
            print(" ", any(s -> s.id in used && id in s.requires, Base.CodeCache.read_index()))
            """
        @test session(uses_new)[1] == changed * " true"
        expected = changed

        # a module a session defines, and its methods, stay in that session
        @test session("module Defined; Base.convert(::Type{Int}, x::String) = 7; end; $use")[1] == expected
        @test session("print(applicable(convert, Int, \"\"), isdefined(Main, :Defined))")[1] == "falsefalse"

        # code needed before the last package loads isn't saved with what loads after it
        write(joinpath(dir, "CodeCacheEarly.jl"), """
            module CodeCacheEarly
            struct Tag; x::Int; end
            next(x::Int) = Tag(x + 1)
            end
            """)
        write(joinpath(dir, "CodeCacheLate.jl"), """
            module CodeCacheLate
            using CodeCacheEarly, CodeCachePkg
            run(n) = (CodeCacheEarly.Tag(n), CodeCachePkg.report(n))
            end
            """)
        early = """
            using CodeCacheEarly
            CodeCacheEarly.next(1)
            using CodeCacheLate
            CodeCacheLate.run(50)
            print(any(ci -> ci isa Core.CodeInstance && ci.def.def.name === :next, Base.CodeCache.session[].inferred))
            """
        early_cache = joinpath(dir, "cache-early")
        inferred_again = [session(early; JULIA_OBJCACHE_PATH = early_cache)[1] for _ in 1:3]
        @test inferred_again[1] == "true"
        @test inferred_again[3] == "false"

        # damaged entries are ignored
        put = """
            put(key, val) = @ccall gc_safe=true jl_objcache_kv_put_sync(Base.CodeCache.NAMESPACE::Cstring,
                key::Ptr{UInt8}, length(key)::Csize_t, val::Ptr{UInt8}, length(val)::Csize_t, 0::Cint,
                C_NULL::Ptr{UInt8}, 0::Csize_t)::Cint
            """
        damaged_cache = joinpath(dir, "cache-damaged")
        headers = """
            for s in Base.CodeCache.read_index()
                println(bytes2hex(Base.CodeCache.kvget(Base.CodeCache.bytes(UInt128[s.id]))[1:300]))
            end
            """
        _, _, ninferred, _ = session(use; JULIA_OBJCACHE_PATH = damaged_cache)
        # this session saves nothing of its own
        out, _ = session(headers; JULIA_OBJCACHE_PATH = damaged_cache, JULIA_CODE_CACHE = "0")
        data = read(joinpath(damaged_cache, "data.mdb"))
        damaged = reduce(vcat, [findall(hex2bytes(header), data) for header in split(out)])
        @test length(damaged) >= length(split(out)) > 0
        for r in damaged
            data[last(r)] ⊻= 0x04
        end
        write(joinpath(damaged_cache, "data.mdb"), data)
        out, nloaded, _ = session(use; JULIA_OBJCACHE_PATH = damaged_cache)
        @test out == expected
        @test nloaded == 0
        # what that session saved in their place is used, though it has the same signatures
        out, nloaded, ninferred3, _ = session(use; JULIA_OBJCACHE_PATH = damaged_cache)
        @test out == expected
        @test nloaded > 0
        @test ninferred3 < ninferred / 2

        # code this session inferred can't use a saved link record, so it doesn't load an image for one
        @test session("""
            const asked = Bool[]
            ask(@nospecialize(mi), records::Bool) = (push!(asked, records); false)
            loader = Base.Fix1(Base.invokelatest, ask) # inference calls it in an older world
            loader(nothing, true)
            ccall(:jl_set_saved_code_loader, Cvoid, (Any,), loader)
            empty!(asked)
            f(x) = x + 1
            g(x) = f(x) * 2
            g(1)
            ccall(:jl_set_saved_code_loader, Cvoid, (Any,), nothing)
            print(!isempty(asked), " ", any(asked))
            """; JULIA_OBJCACHE_PATH = joinpath(dir, "cache-asked"))[1] == "true false"

        # a session that stops keeping what it infers still saves what it kept
        stopped_cache = joinpath(dir, "cache-stopped")
        stopped = """
            using CodeCachePkg
            CodeCachePkg.report(50)
            Base.CodeCache.stop()
            inferred = Base.CodeCache.session[].inferred
            n = length(inferred)
            CodeCachePkg.report(Int8(50))
            print(n > 0 && length(inferred) == n)
            """
        @test session(stopped; JULIA_OBJCACHE_PATH = stopped_cache)[1] == "true"
        @test session(use; JULIA_OBJCACHE_PATH = stopped_cache)[2] > 0

        # a session exits even if another process is suspended while it writes to the cache
        if Sys.isunix()
            suspended_cache = joinpath(dir, "cache-suspended")
            writer = open(command("""
                $put
                val = zeros(UInt8, 20_000_000)
                put(UInt8[1], val)
                println("writing")
                while true
                    put(UInt8[1], val)
                end
                """; JULIA_OBJCACHE_PATH = suspended_cache))
            @test readline(writer) == "writing"
            sleep(1) # it now holds the write lock nearly all the time
            kill(writer, Sys.isbsd() ? 17 : 19) # SIGSTOP
            exiting = @async session(use; JULIA_OBJCACHE_PATH = suspended_cache)
            @test timedwait(() -> istaskdone(exiting), 60) === :ok
            kill(writer, Base.SIGKILL)
            @test fetch(exiting)[1] == expected
        end
    end
end

# Callees called only where they might not run are compiled when first called (see
# `stmts_likely_to_run` and `add_codeinsts_to_jit!`). These functions must not be called
# before the tests below.
@noinline deferred_neg(x) = throw(ArgumentError(string("negative: ", x)))
@noinline deferred_double(x) = 2x
@noinline deferred_step(x) = x + 1
@noinline deferred_pair(x) = (x, string(x)) # returned through return roots
@noinline deferred_errno() = throw(SystemError("close", Libc.errno()))
function deferred_caller(x::Int)
    x < 0 && deferred_neg(x)
    y = deferred_double(x)
    for i in 1:x
        y += deferred_step(i)
    end
    return y
end
deferred_branch(x::Int) = x > 0 ? deferred_double(x) : deferred_step(x)
deferred_throws(x::Int) = deferred_neg(deferred_double(x))
deferred_maybe_pair(x::Int) = x > 100 ? deferred_pair(x) : (x, "")
@noinline deferred_six(x) = ntuple(i -> (x + i) % UInt8, 6) # returned in memory
deferred_maybe_six(x::Int) = x > 0 ? deferred_six(x) : nothing
@noinline deferred_forced(r) = (r[] += 1; nothing)
deferred_maybe_forced(r::Ref{Int}) = r[] > 0 ? deferred_forced(r) : nothing
function deferred_close(fd::Cint)
    ret = ccall(:close, Cint, (Cint,), fd)
    ret == -1 && deferred_errno()
    return ret
end
# only for `likely_to_run_invokes`, which does not run them
function deferred_loop_branch(c::Bool, n::Int)
    y = 0
    while y < n
        c && (y += deferred_step(y))
        y += deferred_double(y)
    end
    return y
end
@noinline deferred_bump(r) = (r[] += 1; nothing)
function deferred_forever_branch(c::Bool, r::Ref{Int})
    while true
        c && deferred_bump(r)
    end
end
deferred_once_branch(c::Bool, r::Ref{Int}) = (c && deferred_bump(r); nothing)
function deferred_loop_in_branch(c::Bool, n::Int)
    y = 0
    if c
        for i in 1:n
            y += deferred_step(i)
        end
    end
    return y
end
function deferred_loop_break(c::Bool, n::Int)
    y = 0
    for i in 1:n
        c && break
        y += deferred_step(i)
    end
    return y
end

function is_compiled(f, argtypes)
    @nospecialize
    mi = Base.method_instance(f, argtypes)
    return isdefined(mi, :cache) && mi.cache.invoke != C_NULL
end

# whether each `:invoke` in the optimized code of `f` is likely to run, by callee name
function likely_to_run_invokes(f, argtypes)
    @nospecialize
    src = only(code_typed(f, argtypes))[1]
    likely = Base.Compiler.stmts_likely_to_run(src.code)
    calls = Dict{Symbol,Bool}()
    for (i, stmt) in enumerate(src.code)
        Meta.isexpr(stmt, :invoke) || continue
        target = stmt.args[1]
        mi = target isa CodeInstance ? target.def : target
        calls[mi.def.name] = likely[i]
    end
    return calls
end

@testset "statements likely to run" begin
    # error paths and branches that may not be taken are not; loop bodies are
    @test likely_to_run_invokes(deferred_caller, (Int,)) ==
        Dict(:deferred_neg => false, :deferred_double => true, :deferred_step => true)
    @test likely_to_run_invokes(deferred_branch, (Int,)) ==
        Dict(:deferred_double => false, :deferred_step => false)
    # code that always throws runs up to the throw
    @test likely_to_run_invokes(deferred_throws, (Int,)) ==
        Dict(:deferred_double => true, :deferred_neg => true)
    # a loop is assumed to complete an iteration, but not to take a branch in its body
    @test likely_to_run_invokes(deferred_loop_branch, (Bool, Int)) ==
        Dict(:deferred_step => false, :deferred_double => true)
    @test likely_to_run_invokes(deferred_forever_branch, (Bool, Base.RefValue{Int})) ==
        Dict(:deferred_bump => false)
    @test likely_to_run_invokes(deferred_once_branch, (Bool, Base.RefValue{Int})) ==
        Dict(:deferred_bump => false)
    @test likely_to_run_invokes(deferred_loop_in_branch, (Bool, Int)) ==
        Dict(:deferred_step => false)
    # nor to leave it early
    @test likely_to_run_invokes(deferred_loop_break, (Bool, Int)) ==
        Dict(:deferred_step => true)
end

@testset "callees that might not run are compiled when first called" begin
    @test deferred_caller(3) == 6 + 2 + 3 + 4
    @test is_compiled(deferred_double, (Int,))
    @test is_compiled(deferred_step, (Int,))
    @test !is_compiled(deferred_neg, (Int,))
    @test_throws ArgumentError("negative: -1") deferred_caller(-1)
    @test is_compiled(deferred_neg, (Int,))
    # the second call goes through the trampoline's GOT entry to the compiled code
    @test_throws ArgumentError("negative: -2") deferred_caller(-2)

    @test deferred_maybe_pair(1) == (1, "")
    @test !is_compiled(deferred_pair, (Int,))
    @test deferred_maybe_pair(101) == (101, "101")
    @test deferred_maybe_pair(102) == (102, "102")
    GC.gc()
    @test deferred_maybe_pair(103) == (103, "103")

    @test deferred_maybe_six(0) === nothing
    @test deferred_maybe_six(1) == (0x02, 0x03, 0x04, 0x05, 0x06, 0x07)
    @test deferred_maybe_six(2) == (0x03, 0x04, 0x05, 0x06, 0x07, 0x08)

    # `@allocated` compiles everything before measuring, deferred callees included
    counter = Ref(1)
    @test (@allocated deferred_maybe_forced(counter)) == 0
    @test counter[] == 2
    @test is_compiled(deferred_forced, (Base.RefValue{Int},))

    # compiling the callee must not change errno before it reads it
    if !Sys.iswindows()
        err = try
            deferred_close(Cint(-1))
        catch e
            e
        end
        @test err isa SystemError
        @test err.errnum == Libc.EBADF
    end
end

@noinline kept_inner(x) = x * 3
@noinline kept_outer(x) = kept_inner(x) + 1
kept_caller(x::Int) = x > 0 ? kept_outer(x) : 0
@noinline kept_dep() = Base.inferencebarrier(1)::Int
@noinline kept_uses_dep(x) = x + kept_dep()
kept_dep_caller(x::Int) = x > 0 ? kept_uses_dep(x) : 0
code_instance(f, argtypes) = (@nospecialize; Base.method_instance(f, argtypes).cache)

keeps_source() = ccall(:jl_saving_live_image, Cint, ()) != 0 # the code cache saves it at exit

@testset "callees that might not run keep their source until compiled" begin
    @test kept_caller(0) == 0
    # inferred along with their caller, and not compiled yet
    outer, inner = code_instance(kept_outer, (Int,)), code_instance(kept_inner, (Int,))
    @test !is_compiled(kept_outer, (Int,)) && !is_compiled(kept_inner, (Int,))
    @test outer.inferred isa String && inner.inferred isa String
    # compiled from that source rather than inferred again, which then goes
    @test kept_caller(2) == 7
    @test code_instance(kept_outer, (Int,)) === outer && code_instance(kept_inner, (Int,)) === inner
    @test keeps_source() || (outer.inferred === nothing && inner.inferred === nothing)

    # a callee invalidated before it is called no longer needs it
    @test kept_dep_caller(0) == 0
    uses = code_instance(kept_uses_dep, (Int,))
    @test uses.inferred isa String
    @eval kept_dep() = Base.inferencebarrier(2)::Int
    @test keeps_source() || uses.inferred === nothing
    @test kept_dep_caller(1) == 3
end

# Threads that race to compile the same code must all use the same copy of it, and so the
# same `llvmcall` globals. This needs several threads, and counts the warnings in stderr.
let code = raw"""
    const NT = Threads.nthreads()
    function race(fs, args...)
        ready = Threads.Atomic{Int}(0)
        results = Vector{Any}(undef, NT)
        Threads.@threads :static for i in 1:NT
            f = fs[i]
            Threads.atomic_add!(ready, 1)
            while ready[] < NT
                GC.safepoint()
            end
            results[i] = Base.invokelatest(f, args...)
        end
        return results
    end
    race(fill(identity, NT), nothing)

    counter_ir(name) = "@$name = internal global i64 0\n" *
        "define i64 @entry() {\n" *
        "%old = atomicrmw add ptr @$name, i64 1 seq_cst\n" *
        "ret i64 %old\n}"
    const load_ir = "%p = inttoptr i$(Sys.WORD_SIZE) %0 to ptr\n" *
        "%v = load i$(Sys.WORD_SIZE), ptr %p\n" *
        "ret i$(Sys.WORD_SIZE) %v"
    const value = Ref(7)
    const value_ptr = Base.unsafe_convert(Ptr{Int}, value)

    # Calling a macro compiles unspecialized code. Code generation needs the arguments of
    # `llvmcall` as literals there, as it cannot assume that globals are constant.
    const llvmcall = Core.Intrinsics.llvmcall
    function llvmcall_macro(args...)
        m = Module()
        Core.eval(m, :(macro f(); $(Expr(:call, llvmcall, args...)); end))
        return Base.invokelatest(getglobal, m, Symbol("@f"))
    end
    function has_unspecialized_code(f)
        meth = only(Base.invokelatest(methods, f))
        return isdefined(meth, :unspecialized) && meth.unspecialized.cache.invoke != C_NULL
    end
    race_macros(fs) = race(fs, LineNumberNode(1), Main)

    for trial in 1:50
        f = llvmcall_macro((counter_ir("macro_counter_$trial"), "entry"), Int64, Tuple{})
        @assert sort!(race_macros(fill(f, NT))) == 0:NT-1
        @assert has_unspecialized_code(f)

        # each caller is compiled together with its own copy of `leaf`
        m = Module()
        ir = counter_ir("leaf_counter_$trial")
        @eval m @noinline leaf() = Base.llvmcall(($ir, "entry"), Int64, Tuple{})
        callers = [@eval(m, $(Symbol(:caller, i))() = (leaf(), $i)) for i in 1:NT]
        @assert sort!(first.(race(callers))) == 0:NT-1

        # integer pointers are deprecated, which codegen warns about once per method
        fs = [llvmcall_macro(load_ir, Int, Tuple{Ptr{Int}}, value_ptr) for _ in 1:NT]
        @assert all(==(7), race_macros(fs))
        @assert all(has_unspecialized_code, fs)
    end
    """
    cmd = `$(Base.julia_cmd()) --startup-file=no --depwarn=yes -t4 -e $code`
    err = IOBuffer()
    ok = success(pipeline(cmd; stdout=devnull, stderr=err))
    log = String(take!(err))
    ok || println(stderr, log)
    @test ok
    @test count("llvmcall with integer pointers is deprecated", log) == 50 * 4
end

sleep(5)  # Avoids problems where we don't respond to Distributed.jl fast enough

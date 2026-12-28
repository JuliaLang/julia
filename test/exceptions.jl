# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test, Mmap

@testset "Basic exception stack handling" begin
    # Exiting the catch block normally pops the exception
    try
        error("A")
    catch
        @test length(current_exceptions()) == 1
    end
    @test length(current_exceptions()) == 0
    # Exiting via a finally block does not pop the exception
    try
        try
            error("A")
        finally
            @test length(current_exceptions()) == 1
        end
    catch
        @test length(current_exceptions()) == 1
    end
    # The combined try-catch-finally form obeys the same rules as above
    try
        error("A")
    catch
        @test length(current_exceptions()) == 1
    finally
        @test length(current_exceptions()) == 0
    end
    @test length(current_exceptions()) == 0
    # Errors are pushed onto the stack according to catch block nesting
    try
        error("RootCause")
    catch
        @test length(current_exceptions()) == 1
        try
            error("B")
        catch
            stack = current_exceptions()
            @test length(stack) == 2
            @test stack[1].exception.msg == "RootCause"
            @test stack[2].exception.msg == "B"
        end
        # Stack pops correctly
        stack = current_exceptions()
        @test length(stack) == 1
        @test stack[1].exception.msg == "RootCause"
    end
end

@testset "Exception stack lowering special cases" begin
    # try block in value position
    val = try
        error("A")
    catch
        @test length(current_exceptions()) == 1
        1
    end
    @test val == 1
    function test_exc_stack_tailpos()
        # try block in tail position
        try
            error("A")
        catch
            length(current_exceptions())
        end
    end
    @test test_exc_stack_tailpos() == 1
    @test length(current_exceptions()) == 0
end

@testset "Exception stacks - early exit from try or catch" begin
    # Exiting a catch block early with normal control flow — break, continue,
    # return, goto — will result in popping of the exception stack.
    function test_exc_stack_catch_return()
        try
            error("A")
        catch
            @test length(current_exceptions()) == 1
            return
        end
    end
    test_exc_stack_catch_return()

    for i=1:1
        try
            error("A")
        catch
            @test length(current_exceptions()) == 1
            break
        end
    end
    # Also test try-break-finally forms here. See #31766
    for i=1:1
        try
            error("A")
        catch
            @test length(current_exceptions()) == 1
            break
        finally
            @test length(current_exceptions()) == 0
        end
    end
    @test length(current_exceptions()) == 0

    for i=1:1
        try
            error("A")
        catch
            @test length(current_exceptions()) == 1
            continue
        end
    end
    for i=1:1
        try
            error("A")
        catch
            @test length(current_exceptions()) == 1
            continue
        finally
            @test length(current_exceptions()) == 0
        end
    end
    @test length(current_exceptions()) == 0

    try
        error("A")
    catch
        @test length(current_exceptions()) == 1
        @goto outofcatch
    end
    @label outofcatch

    # Exiting from a try block in various ways should not affect the exception
    # stack state.
    try
        error("ExceptionInOuterTry")
    catch
        @test length(current_exceptions()) == 1
        function test_exc_stack_try_return()
            try
                return
            catch
            end
        end
        test_exc_stack_try_return()
        for i=1:1
            try
                break
            catch
            end
        end
        for i=1:1
            try
                continue
            catch
            end
        end
        try
            @goto outoftry
        catch
        end
        @label outoftry
        @test length(current_exceptions()) == 1
        @test current_exceptions()[1].exception == ErrorException("ExceptionInOuterTry")
    end
end

@testset "Finally handling with exception stacks" begin
    # The lowering of finally is quite subtle when combined with break or
    # return because each finally block may be entered via multiple code paths
    # (eg, different occurrences of return), and these code paths must diverge
    # again once the finally block has completed. To complicate matters
    # further, the return code path must thread through every nested finally
    # block before actually returning, all the while preserving the information
    # about which variable to return.

    # Issue #34579
    (()-> begin
        try
            throw("err")
        catch
            # Explicit return => exception should be popped before finally block
            return
        finally
            @test length(Base.current_exceptions()) == 0
        end
    end)()
    @test length(Base.current_exceptions()) == 0

    while true
        try
            error("err1")
        catch
            try
                # Break target is outside catch block, but finally is inside =>
                # exception should not be popped inside finally block
                break
            finally
                @test length(Base.current_exceptions()) == 1
            end
        end
    end
    @test length(Base.current_exceptions()) == 0

    # Nested finally handling with `return`: each finally block should observe
    # only the active exceptions as according to its nesting depth.
    (() -> begin
        try
            try
                error("err1")
            catch
                try
                    try
                        error("err2")
                    catch
                        # This return needs to thread control flow through
                        # multiple finally blocks in the linearized IR.
                        return
                    end
                finally
                    # At this point err2 is dealt with
                    @test length(Base.current_exceptions()) == 1
                    @test Base.current_exceptions()[1].exception == ErrorException("err1")
                end
            end
        finally
            # At this point err1 is dealt with
            @test length(Base.current_exceptions()) == 0
        end
    end)()
    @test length(Base.current_exceptions()) == 0

    (()-> begin
        while true
            try
                error("foo")
            finally
                break
            end
        end
        @test length(Base.current_exceptions()) == 0
    end)()
    @test length(Base.current_exceptions()) == 0
end

@testset "Deep exception stacks" begin
    # Generate deep exception stack with recursive handlers.
    #
    # (Note that if you let this overflow the program stack (not the exception
    # stack) julia will crash. See #28577.)
    function test_exc_stack_deep(n)
        n != 1 || error("RootCause")
        try
            test_exc_stack_deep(n-1)
        catch
            error("n==$n")
        end
    end
    @test try
        test_exc_stack_deep(100)
    catch
        @test current_exceptions()[1].exception == ErrorException("RootCause")
        length(current_exceptions())
    end == 100
    @test length(current_exceptions()) == 0
end

@testset "Exception stacks and Tasks" begin
    # Task switching should not affect exception state. See #12485.
    try
        error("A")
    catch
        t = @task try
            error("B")
        catch exc
            exc
        end
        yield(t)
        @test t.state === :done
        @test t.result == ErrorException("B")
        # Task exception state is preserved around task switches
        @test length(current_exceptions()) == 1
        @test current_exceptions()[1].exception == ErrorException("A")
    end
    @test length(current_exceptions()) == 0
    # test rethrow() rethrows correct state
    bt = []
    try
        try
            error("A")
        catch
            bt = catch_backtrace()
            t = @task try
                error("B")
            catch exc
                exc
            end
            yield(t)
            @test t.state === :done
            @test t.result == ErrorException("B")
            @test bt == catch_backtrace()
            rethrow()
        end
    catch exc
        @test exc == ErrorException("A")
        @test bt == catch_backtrace()
    end
    @test length(current_exceptions()) == 0
    # test rethrow with argument
    bt = []
    try
        try
            error("A")
        catch
            t = @task try
                error("B")
            catch exc
                exc
            end
            yield(t)
            @test t.state === :done
            @test t.result == ErrorException("B")
            bt = catch_backtrace()
            rethrow(ErrorException("C"))
        end
    catch exc
        @test exc == ErrorException("C")
        @test bt == catch_backtrace()
    end
    @test length(current_exceptions()) == 0
    # Exception stacks on other tasks
    t = @task try
        error("A")
    catch
        error("B")
    end
    yield(t)
    @test t.state === :failed
    @test t.result == ErrorException("B")
    @test current_exceptions(t, backtrace=false) == [
        (exception=ErrorException("A"),backtrace=nothing),
        (exception=ErrorException("B"),backtrace=nothing)
    ]
    # Exception stacks for tasks which never get the chance to start
    t = @task nothing
    @test (try
        @async Base.throwto(t, ErrorException("expected"))
        wait(t)
    catch e
        e
    end).task.exception == ErrorException("expected")
    @test length(current_exceptions(t)) == 1
    @test length(current_exceptions(t)[1].backtrace) > 0 # backtrace is nonempty
    # Exception stacks should not be accessed on concurrently running tasks
    t = @task ()->nothing
    @test_throws ErrorException("Inspecting the exception stack of a task which might "*
                                "be running concurrently isn't allowed.") current_exceptions(t)
end

@testset "rethrow" begin
    @test try
        rethrow()
    catch exc
        exc
    end == ErrorException("rethrow() not allowed outside a catch block")
    @test try
        rethrow(ErrorException("A"))
    catch exc
        exc
    end == ErrorException("rethrow(exc) not allowed outside a catch block")
end

# issue #36527
function f36527()
    caught = false
    🏡 = Core.eval(Main, :(module asdf36527 end))
    try
        Core.eval(🏡, :(include_string($🏡, "@assert z36527 == 10")))
    catch ex
        GC.gc()
        catch_backtrace()
        caught = true
    end
    return caught
end

@test f36527()

# accessing an undefined var in tail position in a catch block
function undef_var_in_catch()
    try
        error("first error")
    catch
        __probably_n0t_defined__
    end
end
@test length(try
    undef_var_in_catch()
    []
catch
    current_exceptions()
end) == 2

# Callee-saved FP registers (d8-d15 on aarch64) must be restored when a fault is
# turned into an exception by simulating a longjmp out of the signal handler
# (or, on macOS, the Mach exception handler). `catch_fault` uses no floating
# point, so its frame does not save or restore those registers: the values
# `fp_live_across_call` keeps in them across the call survive only if the
# simulated longjmp restores them.
@noinline function clobber_fp_then_fault(fault, w::Vector{Float64})
    y1 = w[1]; y2 = w[2]; y3 = w[3]; y4 = w[4]
    y5 = w[5]; y6 = w[6]; y7 = w[7]; y8 = w[8]
    Libc.getpid() # keep y1..y8 live across a call, in callee-saved registers
    fault(y1)
    return y1 + y2 + y3 + y4 + y5 + y6 + y7 + y8
end
@noinline function catch_fault(fault, w::Vector{Float64})
    try
        clobber_fp_then_fault(fault, w)
    catch e
        e isa Union{ReadOnlyMemoryError, DivideError} || rethrow()
    end
    return nothing
end
@noinline function fp_live_across_call(fault, v::Vector{Float64}, w::Vector{Float64})
    x1 = v[1]; x2 = v[2]; x3 = v[3]; x4 = v[4]
    x5 = v[5]; x6 = v[6]; x7 = v[7]; x8 = v[8]
    catch_fault(fault, w)
    return (x1, x2, x3, x4, x5, x6, x7, x8)
end
@testset "FP registers restored after a fault in a `try`" begin
    v = [1.5, -2.25, 3.125, 4.0e10, -5.0e-10, 6.75, pi, -8.5]
    # hardware fault (a Mach exception on macOS)
    mktemp() do path, io
        write(io, zeros(Float64, 1))
        close(io)
        a = open(io -> Mmap.mmap(io, Vector{Float64}, 1), path, "r")
        @test fp_live_across_call(y -> (a[1] = y), v, -100 .* v) == Tuple(v)
        finalize(a)
    end
    # POSIX signal, raised directly
    if !Sys.iswindows()
        @test fp_live_across_call(_ -> ccall(:raise, Cint, (Cint,), 8 #= SIGFPE =#), v, -100 .* v) == Tuple(v)
    end
end

@testset "fault while handling a fault in `jl_`" begin
    mktemp() do path, io
        # as the stream, this memory causes a fault on every write (all bits set, or it could be a libuv stream)
        write(io, fill(0xff, 4096))
        close(io)
        stream = open(Mmap.mmap, path)
        @test_throws ReadOnlyMemoryError @ccall jl_safe_static_show(stream::Ptr{Cvoid}, nothing::Any)::Csize_t
        @test_throws ErrorException error()
        finalize(stream)
    end
end

# Stores to read-only memory that are caught in the function that does the store
function catch_readonly_setindex!(a)
    try
        a[1] = 1
    catch e
        return (typeof(e), e isa ReadOnlyMemoryError)
    end
end
function catch_readonly_store!(p, domain_error)
    x = 1
    try
        domain_error && throw(DomainError(x))
        x = "a"
        unsafe_store!(p, 1)
    catch e
        return (typeof(e), x)
    end
end
function finally_readonly_store!(p, r)
    try
        unsafe_store!(p, 1)
    finally
        r[] = true
    end
end
# (see stdlib/Mmap/test/runtests.jl for the platforms)
if !(Sys.ARCH === :powerpc64le || Sys.ARCH === :ppc64le) && !(Sys.isfreebsd() && Sys.ARCH === :aarch64)
    @testset "ReadOnlyMemoryError in a `try`" begin
        mktemp() do path, io
            write(io, zeros(Int, 1))
            close(io)
            a = open(io -> Mmap.mmap(io, Vector{Int}, 1), path, "r")
            GC.@preserve a begin
                p = pointer(a)
                @test catch_readonly_setindex!(a) == (ReadOnlyMemoryError, true)
                @test catch_readonly_store!(p, true) == (DomainError, 1)
                @test catch_readonly_store!(p, false) == (ReadOnlyMemoryError, "a")
                r = Ref(false)
                @test_throws ReadOnlyMemoryError finally_readonly_store!(p, r)
                @test r[]
            end
            finalize(a.ref.mem) # unmap the file, so that it can be removed on Windows
        end
    end
end

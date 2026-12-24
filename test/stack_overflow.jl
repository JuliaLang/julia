# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test

# helper function for returning stderr and stdout
# from running a command (ignoring failure status)
function readchomperrors(exename::Cmd)
    out = Base.PipeEndpoint()
    err = Base.PipeEndpoint()
    p = run(exename, devnull, out, err, wait=false)
    o = @async(readchomp(out))
    e = @async(readchomp(err))
    return (success(p), fetch(o), fetch(e))
end

let exename = Base.julia_cmd()
    @show readchomperrors(`$exename -e "f() = f(); f()"`)
    @show readchomperrors(`$exename -e "f() = f(); fetch(@async f())"`)
end

# Issue #49507: stackoverflow in type inference caused by close(::Channel, ::Exception)
@testset "close(::Channel, ::StackOverflowError)" begin
    ch = let result = Channel()
        foo() = try
            foo()
        catch e;
            close(result, e)
        end

        foo()  # This shouldn't fail with an internal stackoverflow error in inference.

        result
    end

    @test (try take!(ch) catch e; e; end) isa StackOverflowError
end

# For some of these `n`, a handler of `recurse` is so close to the end of the stack that popping it
# overflows the stack again. The Windows code has no fix for this.
if !Sys.iswindows()
    code = """
        overflow() = overflow()
        recurse() = try
            Base.inferencebarrier(recurse)()
        catch
        end
        shifted(n) = n == 0 ? recurse() : (shifted(n - 1); nothing)
        # The first caught overflow allocates `ct->excstack`. Do that far from the end of the stack:
        # if the GC uses `malloc` (not mimalloc), another overflow inside of it leaves its lock held.
        try overflow() catch end
        foreach(shifted, 0:47)
        """
    @test success(pipeline(`$(Base.julia_cmd()) -e $code`; stderr=devnull))
end

# Only on Linux, since the stack overflows again while a handler saves the backtrace: Windows can't
# always restore the guard page so close to the end of the stack, and on other systems, this may
# happen inside of `malloc` while it holds a lock, for which the next handler then waits forever.
if Sys.islinux()
    @testset "types after a stack overflow in the instantiation of one" begin
        f(n, types) = (push!(types, Val{n}); f(n + 1, types))
        @test_throws StackOverflowError f(1, [])
        @test Core.apply_type(Val, -1) === Val{-1}
    end

    @testset "definitions that hardly fit on the stack" begin
        nest(T, n) = (for _ in 1:n; T = Val{T}; end; T)
        m = Module()
        # the stack overflows in a field type; in the comparison with the old definition;
        # in the field types of `S{Int}`
        for def in [(S, n) -> :(struct $S; a::$nest($S, $n); end),
                    (S, n) -> :(struct $S; a::Int; end; struct $S; a::$nest($S, $n); end),
                    (S, n) -> Expr(:toplevel, :(struct $S{T}; a::Ptr{$S{Int}}; b::$nest(Array{T,$n}, $n); end), :(fieldtype($S{Int}, 2) === Union{} && error()))]
            fits(n) = fetch(schedule(Task(() -> try Core.eval(m, def(gensym(), n)); true catch; false end, 2^18)))
            @test fits(1)
            lo, hi = 1, 2^13
            while hi - lo > 1
                mid = (lo + hi) ÷ 2
                fits(mid) ? (lo = mid) : (hi = mid)
            end
            foreach(fits, hi-20:hi+20)
        end
    end
end

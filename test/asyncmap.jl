# This file is a part of Julia. License is MIT: https://julialang.org/license

using Random

# Test asyncmap
@test allunique(asyncmap(x->(sleep(1.0);objectid(current_task())), 1:10))

# num tasks
@test length(unique(asyncmap(x->(yield();objectid(current_task())), 1:20; ntasks=5))) == 5

# default num tasks
@test length(unique(asyncmap(x->(yield();objectid(current_task())), 1:200))) == 100

# ntasks as a function
let nt=0
    global nt_func
    nt_func() = (v=div(nt, 25); nt+=1; v)  # increment number of tasks by 1 for every 25th call.
                                           # nt_func() will be called initially once and then for every
                                           # iteration
end
@test length(unique(asyncmap(x->(yield();objectid(current_task())), 1:200; ntasks=nt_func))) == 7

# batch mode tests
let ctr=0
    global next_ctr
    next_ctr() = (ctr+=1; ctr)
end
resp = asyncmap(x->(v=next_ctr(); map(_->v, x)), 1:22; ntasks=5, batch_size=5)
@test length(resp) == 22
@test length(unique(resp)) == 5

input = rand(1:1000, 100)
@test asyncmap(x->map(args->identity(args...), x), input; ntasks=5, batch_size=5) == input

# check whether shape is retained
a=rand(2,2)
b=asyncmap(identity, a)
@test a == b
@test size(a) == size(b)

# check with an iterator that does not implement size()
c=Channel(32); foreach(i->put!(c,i), 1:10); close(c)
b=asyncmap(identity, c)
@test Int[1:10...] == b
@test size(b) == (10,)

# check with an iterator that only implements length()
len_only_iterable = (1,2,3,4,5)
@test Base.IteratorSize(len_only_iterable) == Base.HasLength()
@test asyncmap(identity, len_only_iterable) == map(identity, len_only_iterable)

# Error conditions
@test_throws ArgumentError asyncmap(identity, 1:10; batch_size=0)
@test_throws ArgumentError asyncmap(identity, 1:10; batch_size="10")
@test_throws ArgumentError asyncmap(identity, 1:10; ntasks="10")
@test_throws ArgumentError asyncmap(identity, 1:10; ntasks=() -> -1)

# Check that we throw a `CapturedException` holding the stacktrace if `f` throws
f42105(i) = i == 5 ? error("captured") :  i
let
    e = try
        asyncmap(f42105, 1:5)
    catch e
        e
    end
    @test e isa CapturedException
    @test e.ex == ErrorException("captured")
    @test e.processed_bt[2][1].func === :f42105
end

# propagate errors from tasks
let buffer = Vector{Any}(undef, 100)
    e = try
        asyncmap!(x -> x == 1 ? error("ouch") : (sleep(0.1); x), buffer, 1:100; ntasks=2)
    catch e
        e
    end
    @test e isa CapturedException
    @test e.ex == ErrorException("ouch")
end

# issue #61440
let buffer = Vector{Any}(undef, 5)
    asyncmap!(batch -> map(x -> x[1]^2, batch), buffer, 1:5; batch_size=2)
    @test buffer == [1, 4, 9, 16, 25]
end
@test asyncmap(batch -> map(x -> x[1]^2, batch), 1:5; batch_size=2) == [1, 4, 9, 16, 25]

# issue #61441
let buffer = Vector{Any}(undef, 5), N = Ref(0)
    asyncmap!(x -> (sleep(0.01); x^2), buffer, 1:5;
              ntasks = () -> (N[] += 1; N[] == 1 ? 1 : 2))
    @test buffer == [1, 4, 9, 16, 25]
end

# issue #60304
struct SnapshotVector{T} <: AbstractVector{T}
    data::Vector{T}
end
Base.size(a::SnapshotVector) = size(a.data)
Base.getindex(a::SnapshotVector, i::Int) = a.data[i]
Base.setindex!(a::SnapshotVector, v, i::Int) = (a.data[i] = deepcopy(v))
Base.similar(::SnapshotVector, ::Type{S}, dims::Dims{1}) where {S} = SnapshotVector(Vector{S}(undef, dims...))
let a = SnapshotVector([1, 2, 3])
    @test asyncmap(x -> (sleep(0.01); x^2), a) == [1, 4, 9]
end

include("generic_map_tests.jl")
generic_map_tests(asyncmap, asyncmap!)

# asyncmap with various types. Test for equivalence with map
run_map_equivalence_tests(asyncmap)
using Base.Unicode: uppercase
@test asyncmap(uppercase, "Hello World!") == map(uppercase, "Hello World!")

# worker failure drains remaining workers before throwing
let r = zeros(Int, 2), started = Base.Event(), gate = Base.Event()
    @test_throws CapturedException asyncmap!(r, 1:2; ntasks=2) do i
        if i == 1
            wait(started)
            @async (yield(); yield(); notify(gate))
            error("boom")
        end
        notify(started); wait(gate); i
    end
    @test r == [0, 2]
end

# producer failure (throwing iterator) closes channel and drains live workers
let done = Ref(false), started = Base.Event(), gate = Base.Event()
    unblock = @async (wait(started); yield(); yield(); notify(gate))
    @test_throws ErrorException("iter") asyncmap((i == 2 ? error("iter") : i for i in 1:3); ntasks=2) do i
        notify(started); wait(gate); done[] = true; i
    end
    wait(unblock)
    @test done[]
end

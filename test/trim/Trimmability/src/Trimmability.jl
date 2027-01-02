# Test that various constructs support trimming
module Trimmability

using Sockets
using Dates: Date, DateTime, @dateformat_str

include("linalg.jl")

world::String = "world!"
const str = OncePerProcess{String}() do
    return "Hello, " * world
end

abstract type Shape end
struct Square <: Shape
    side::Float64
end
struct Circle <: Shape
    radius::Float64
end
area(s::Square) = s.side^2
area(c::Circle) = pi*c.radius^2

sum_areas(v::Vector{Shape}) = sum(area, v)

mutable struct Foo; x::Int; end

# To check that objects embedded in emitted code are retained (kept[] == 0): we did not lose any roots
const kept = Base.RefValue{Int}(0)
# To check that some objects died (dropped[] > 0): GC + finalizers fired
const dropped = Base.RefValue{Int}(0)
note_kept(x::Foo) = (kept[] += 1; nothing)
note_dropped(x::Foo) = (dropped[] += 1; nothing)

const storage = Foo[]
function add_one(x::Cint)::Cint
    entry = Foo(x)
    finalizer(note_kept, entry)
    push!(storage, entry)
    return x + 1
end

let captured = Foo[]
    global @noinline function add_one_captured(x::Cint)::Cint
        entry = Foo(x)
        finalizer(note_kept, entry)
        push!(captured, entry)
        return x + 1
    end
end

const box = Base.RefValue{Any}(nothing)
@noinline function drop_one(x::Cint)
    entry = Foo(x)
    finalizer(note_dropped, entry)
    box[] = entry
    box[] = nothing
    return nothing
end

const fin_total = Base.RefValue{Int}(0)
const fin_log = Int[]

# Test various forms of fully de-virtualized / partially de-virtualized
# and inlineable / non-inlineable finalizers
fin_inline_local(x::Base.RefValue{Int}) = (fin_total[] += x[]; nothing)
fin_inline_escaping(x::Base.RefValue{Int}) = (fin_total[] += x[]; nothing)
@noinline fin_call_local(x::Base.RefValue{Int}) = (fin_total[] += x[]; nothing)
@noinline fin_call_escaping(x::Base.RefValue{Int}) = (fin_total[] += x[]; nothing)
fin_throws_escaping(x::Base.RefValue{Int}) = (push!(fin_log, x[]); nothing)
# only compiled for its declared (abstract) signature, which the finalizer has to use
@noinline fin_nospecialize(@nospecialize(x::Base.RefValue)) = (fin_total[] += x[]::Int; nothing)

@noinline function local_finalizers()
    a = Base.RefValue{Int}(1)
    finalizer(fin_inline_local, a)
    b = Base.RefValue{Int}(2)
    finalizer(fin_call_local, b)
    return nothing
end

const escapee = Base.RefValue{Any}(nothing)
@noinline function escaping_finalizers()
    r = Base.RefValue{Int}(8)
    finalizer(fin_inline_escaping, r)
    escapee[] = r
    finalize(r)
    s = Base.RefValue{Int}(16)
    finalizer(fin_call_escaping, s)
    escapee[] = s
    finalize(s)
    t = Base.RefValue{Int}(32)
    finalizer(fin_throws_escaping, t)
    escapee[] = t
    finalize(t)
    u = Base.RefValue{Int}(64)
    finalizer(fin_nospecialize, u)
    escapee[] = u
    finalize(u)
    escapee[] = nothing
    return nothing
end

@noinline function finalizer_check()
    local_finalizers()
    escaping_finalizers()
    total = 0
    for x in fin_log
        total += x
    end
    return (fin_total[], total)
end

# Test that `dlopen(...)` for user-provided library types in `ccall` / `cglobal` works
struct CustomLib end
const custom_lib = CustomLib()
function Base.Libc.Libdl.dlopen(::CustomLib)
    print(Core.stdout, "custom_library_ccall: ")
    return ccall(:jl_load_dynamic_library, Ptr{Cvoid}, (Ptr{UInt8}, UInt32, Cint),
                 "libjulia", Base.Libc.Libdl.RTLD_LAZY, Cint(0))
end
function user_library_ccall()
    println(Core.stdout, ccall((:jl_ver_major, custom_lib), Cint, ()))
end

# Test that a `LazyLibrary` runs its `LazyLibraryCallback` once, on first use in a `ccall`.
# `libjulia` is already loaded, so this picks up the existing handle.
const on_load_count = Base.RefValue{Int}(0)
struct CountOnLoad <: Base.Libc.Libdl.LazyLibraryCallback end
(::CountOnLoad)() = (on_load_count[] += 1; nothing)
const counted_lib = Base.Libc.Libdl.LazyLibrary("libjulia"; on_load_callback = CountOnLoad())
function lazy_library_ccall()
    major = ccall((:jl_ver_major, counted_lib), Cint, ())
    ccall((:jl_ver_major, counted_lib), Cint, ())
    println(Core.stdout, "lazy_library_ccall: ", major, " ", on_load_count[])
end

function _test_cat()
    # hcat
    _cat1a = hcat(randn(3), rand(3), randn(3))
    _cat1b = [randn(3) rand(3) randn(3)]
    _cat1c = hcat(randn(3,3), rand(3,3), randn(3,3))
    _cat1d = [randn(3,3) rand(3,3) randn(3,3)]
    _cat1e = hcat(randn(3,3,3), rand(3,3,3), randn(3,3,3))
    _cat1f = [randn(3,3,3) rand(3,3,3) randn(3,3,3)]

    # v_cat
    _cat2a = vcat(randn(3), rand(3), randn(3))
    _cat2b = [randn(3); rand(3); randn(3)]
    _cat2c = vcat(randn(3,3), rand(3,3), randn(3,3))
    _cat2d = [randn(3,3); rand(3,3); randn(3,3)]
    _cat2e = vcat(randn(3,3,3), rand(3,3,3), randn(3,3,3))
    _cat2f = [randn(3,3,3); rand(3,3,3); randn(3,3,3)]

    # hvcat
    _cat3a = hvcat((2,2), rand(3,2), randn(3,4), rand(1,2), randn(1,4))
    _cat3b = [rand(3,2) randn(3,4); rand(1,2) randn(1,4)]
    _cat3c = hvcat((2, 2), rand(5,2,3), rand(5,4,3), rand(1,2,3), rand(1,4,3))
    _cat3d = [rand(5,2,3) rand(5,4,3); rand(1,2,3) rand(1,4,3)]

    # cat
    _cat4a = cat(randn(3), randn(3); dims = 1)
    _cat4b = cat(randn(3,3,3), randn(3,3,3); dims = 2)
    _cat4c = cat(randn(3), randn(3,3); dims = 2)
    _cat4d = cat(randn(3), randn(3), rand(3), rand(3), randn(3), randn(3); dims = (1,))
    _cat4e = cat(randn(3,3), randn(3,3), rand(3,3), rand(3,3), randn(3,3), randn(3,3); dims = (1,2))
    _cat4f = cat(randn(3,3,3), randn(3,3); dims=(1,3))

    # hvncat
    _cat5a = hvncat(2, randn(3), randn(3), randn(3))
    _cat5b = [randn(3) ;; randn(3) ;; randn(3)]
    _cat5c = hvncat(2, randn(3,3), randn(3,3), randn(3,3))
    _cat5d = [randn(3,3) ;; randn(3,3) ;; randn(3,3)]
    _cat5e = hvncat((1, 2, 2), false, randn(2,3), randn(2,3), randn(2,3), randn(2,3))
    _cat5f = [randn(2,3) ;; randn(2,3) ;;; randn(2,3) ;; randn(2,3)]

    # stack
    _cat6a = stack([randn(3), randn(3), randn(3)])
    _cat6b = stack([randn(3), randn(3), randn(3)]; dims=1)
    _cat6c = stack([randn(2,3), randn(2,3)]; dims=3)
    _cat6d = stack(x -> x .^ 2, [randn(3), randn(3)])

    # repeat
    _cat7a = repeat(randn(3), 2)
    _cat7b = repeat(randn(2,3), 2, 3)
    _cat7c = repeat(randn(2,3); inner=(2,1), outer=(1,3))
    _cat7d = repeat(randn(3,3,3), 1, 2, 1)

    # aggregate to prevent deletion
    _cat1 = _cat1a[1] + _cat1b[1] + _cat1c[1] + _cat1d[1] + _cat1e[1] + _cat1f[1]
    _cat2 = _cat2a[1] + _cat2b[1] + _cat2c[1] + _cat2d[1] + _cat2e[1] + _cat2f[1]
    _cat3 = _cat3a[1] + _cat3b[1] + _cat3c[1] + _cat3d[1]
    _cat4 = _cat4a[1] + _cat4b[1] + _cat4c[1] + _cat4d[1] + _cat4e[1] + _cat4f[1]
    _cat5 = _cat5a[1] + _cat5b[1] + _cat5c[1] + _cat5d[1] + _cat5e[1] + _cat5f[1]
    _cat6 = _cat6a[1] + _cat6b[1] + _cat6c[1] + _cat6d[1]
    _cat7 = _cat7a[1] + _cat7b[1] + _cat7c[1] + _cat7d[1]

    return _cat1 + _cat2 + _cat3 + _cat4 + _cat5 + _cat6 + _cat7
end


# String interpolation whose arguments span more distinct types than inference
# keeps in a merged union: each `print` must still resolve statically.
@noinline interpolate_many(r, x, s, c) = "got $(r) vs $(first(r)) with $(x) and $(s) and $(c)"

# Parsing with a `DateFormat`, whose error path prints the directive that failed:
# that `print` must resolve statically too.
function _test_dates()
    day = Date("2026-03-08")
    time = DateTime("2026-03-08 16:00:00.5", dateformat"yyyy-mm-dd HH:MM:SS.s")
    println(Core.stdout, "dates: ", day, " ", time)
end

@noinline function sum_eachindex5(a, b, c, d, e)
    s = 0.0
    for i in eachindex(a, b, c, d, e)
        s += a[i] + b[i] + c[i] + d[i] + e[i]
    end
    return s
end
@noinline function sum_eachindex3(a, b, c)
    s = 0.0
    for i in eachindex(a, b, c)
        s += a[i] + b[i] + c[i]
    end
    return s
end

# `BigInt` uses GMP
function _test_gmp()
    x = parse(BigInt, "123456789012345678901234567890")
    y = div(big(3)^100 + 1, big(7))
    product = x * y
    divisor = gcd(x, big(10)^20)
    power = powermod(x, 65537, big(1000003))
    hex = string(x; base = 16)
    println(Core.stdout, "gmp: ", product, " ", divisor, " ", power, " ", hex)
end

# `BigFloat` uses MPFR
function _test_mpfr()
    root = sqrt(big(2.0))
    e = exp(big(1.0))
    third = round(BigInt, big(10.0)^20 / 3)
    println(Core.stdout, "mpfr: ", Float64(root), " ", Float64(e), " ", third)
end

# `Regex` uses PCRE2
function _test_regex()
    m = match(r"(?<num>\d+)-(?<tag>\w+)", "version 12-beta")
    words = String[]
    for w in eachmatch(r"[a-z]+", "one two3three")
        push!(words, w.match)
    end
    replaced = replace("a1b22c333", r"\d+" => "#")
    found = occursin(r"^v\d", "v1.2")
    print(Core.stdout, "regex: ", m[:num], " ", m[:tag], " ")
    println(Core.stdout, join(words, ","), " ", replaced, " ", found)
end

function _test_threads()
    v = zeros(Int, 64)
    Threads.@threads for i in eachindex(v)
        v[i] = 2i
    end
    w = zeros(Int, 8)
    Threads.@threads :static for i in eachindex(w)
        w[i] = i^2
    end
    println(Core.stdout, "threads: ", sum(v), " ", sum(w))
end

# Test that the functions passed to `disable_sigint` and `reenable_sigint` are specialized on
@noinline function _test_sigint(x::Int)
    y = disable_sigint() do
        reenable_sigint(() -> x + 1)
    end
    println(Core.stdout, "sigint: ", y)
end

# Test array printing (one per call, since `print` with many argument types does not trim)
function _test_print_arrays()
    A = [1 2; 3 4]
    v = [1, 2, 3]
    println(Core.stdout, "print matrix: ", A)
    println(Core.stdout, "print matrix: ", [1.5 2.5])
    println(Core.stdout, "print matrix: ", ["a" "b"])
    println(Core.stdout, "print matrix: ", Float32[1 2])
    println(Core.stdout, "print matrix: ", view(A, 1:2, 2:2))
    println(Core.stdout, "print matrix: ", transpose(A))
    println(Core.stdout, "print matrix: ", zeros(Int, 0, 2))
    println(Core.stdout, "print vector: ", v)
    println(Core.stdout, "print vector: ", ["a", "b"])
    println(Core.stdout, "print vector: ", Float32[1, 2])
    println(Core.stdout, "print vector: ", view(v, 1:2))
    println(Core.stdout, "print nested: ", [[1, 2], [3]])
    println(Core.stdout, "print nested: ", [[1 2], [3 4]])
    println(Core.stdout, "interpolate arrays: $(A) $(v)")
end

# Test `text/plain` display of arrays
function _test_display_arrays()
    mime = MIME"text/plain"()
    show(Core.stdout, mime, [1, 20, 3])
    println(Core.stdout)
    show(Core.stdout, mime, [1.5 2.25; 10.0 3.0])
    println(Core.stdout)
    show(Core.stdout, mime, ["a" "b"])
    println(Core.stdout)
    io = IOContext(Core.stdout, :limit => true, :displaysize => (9, 24))
    show(io, mime, [i * j for i in 1:20, j in 1:20])
    println(Core.stdout)
end

# Test `summary`, which is often used in error messages
function _test_summary()
    v = [1, 2, 3]
    println(Core.stdout, "summary: ", summary(v), ", ", summary([1 2; 3 4]))
    println(Core.stdout, "summary wrappers: ", summary(view(v, 1:2)), ", ", summary(reshape(view(v, 1:2), 1, 2)))
end

function @main(args::Vector{String})::Cint
    println(Core.stdout, str())
    println(Core.stdout, PROGRAM_FILE)
    foreach(x->println(Core.stdout, x), args)

    # test map/mapreduce; should work but relies on inlining and other optimizations
    # test that you can dispatch to some number of concrete cases
    println(Core.stdout, sum_areas(Shape[Circle(1), Square(2)]))

    arr = rand(10)
    sorted_arr = sort(arr)
    tot = sum(sorted_arr)
    tot = prod(sorted_arr)
    a = any(x -> x > 0, sorted_arr)
    b = all(x -> x >= 0, sorted_arr)
    c = map(x -> x^2, sorted_arr)
    d = mapreduce(x -> x^2, +, sorted_arr)
    # e = reduce(xor, rand(Int, 10))

    println(Core.stdout, _test_cat())
    println(Core.stdout, "Version: ", v"1.1")
    println(Core.stdout, "# preferences: ", length(Base.get_preferences()))

    for i = 1:10
        # https://github.com/JuliaLang/julia/issues/60846
        add_one(Cint(i))
        add_one_captured(Cint(i))
        drop_one(Cint(i))
        GC.gc()
    end
    GC.gc(true)

    let (counted, logged) = finalizer_check()
        println(Core.stdout, "finalizers: ", counted, " ", logged)
    end

    println(Core.stdout, "collected: ", kept[], " kept, ", dropped[], " dropped")

    println(Core.stdout, interpolate_many(1:3, 2.5, :sym, 'c'))
    let x = [1.0, 2.0]
        println(Core.stdout, "eachindex: ", sum_eachindex5(x, x, x, x, x), " ", sum_eachindex3(x, x, x))
    end
    _test_linalg()
    _test_threads()

    try
        sock = connect("localhost", 4900)
        if isopen(sock)
            write(sock, "Hello")
            flush(sock)
            close(sock)
        end
    catch
    end

    user_library_ccall() # prints as a side effect
    lazy_library_ccall()
    println(Core.stdout, "symbols: ", repr(:sym), " ", repr(Symbol("a b")), " ", repr(:(::)))
    _test_dates()
    _test_gmp()
    _test_mpfr()
    _test_regex()
    _test_sigint(length(args))
    _test_print_arrays()
    _test_display_arrays()
    _test_summary()

    Base.donotdelete(reshape([1,2,3],:,1,1))

    return 0
end

end

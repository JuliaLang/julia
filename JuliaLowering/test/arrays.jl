using Test, JuliaLowering

test_mod = Module()

# Test that two array element types are equal and that they are also equal
# elementwise
function ≅(a, b)
    eltype(a) == eltype(b) && a == b
end

# vect
@test JuliaLowering.include_string(test_mod, """
[1,2,3]
""") ≅ [1,2,3]

# hcat
@test JuliaLowering.include_string(test_mod, """
[1 2 3]
""") ≅ [1 2 3]

# typed_hcat
@test JuliaLowering.include_string(test_mod, """
Int[1.0 2.0 3.0]
""") ≅ [1 2 3]

# splat with vect/hcat/typed_hcat
@test JuliaLowering.include_string(test_mod, """
let xs = [1,2,3]
    [0, xs...]
end
""") ≅ [0,1,2,3]
@test JuliaLowering.include_string(test_mod, """
let xs = [1,2,3]
    [0 xs...]
end
""") ≅ [0 1 2 3]
@test JuliaLowering.include_string(test_mod, """
let xs = [1,2,3]
    Int[0 xs...]
end
""") ≅ Int[0 1 2 3]

# vcat
@test JuliaLowering.include_string(test_mod, """
[1;2;3]
""") ≅ [1; 2; 3]

@test JuliaLowering.include_string(test_mod, """
let
    xs = (1,2)
    [xs...; xs...]
end
""") ≅ [1,2,1,2]

# hvcat
@test JuliaLowering.include_string(test_mod, """
[1 2 3; 4 5 6]
""") ≅ [1 2 3;
        4 5 6]

# hvcat_rows
@test JuliaLowering.include_string(test_mod, """
let
    xs = (1,2)
    [xs... 3; 4 xs...]
end
""") ≅ [1 2 3;
        4 1 2]

# a splat outside the rows is a row of its own
@test JuliaLowering.include_string(test_mod, """
let
    xs = (1,2)
    [xs...; 3 4]
end
""") ≅ [1 2;
        3 4]

# typed_vcat
@test JuliaLowering.include_string(test_mod, """
Int[1.0; 2.0; 3.0]
""") ≅ [1; 2; 3]

# typed_hvcat
@test JuliaLowering.include_string(test_mod, """
Int[1.0 2.0 3.0; 4.0 5.0 6.0]
""") ≅ [1 2 3;
        4 5 6]

# typed_hvcat_rows
@test JuliaLowering.include_string(test_mod, """
let
    xs = (1.0,2.0)
    Int[xs... 3; 4 xs...]
end
""") ≅ [1 2 3;
        4 1 2]

# ncat with a single dimension
@test JuliaLowering.include_string(test_mod, """
[1 ;;; 2 ;;; 3]
""") ≅ [1 ;;; 2 ;;; 3]

@test JuliaLowering.include_string(test_mod, """
Int[1.0 ;;; 2.0 ;;; 3.0]
""") ≅ [1 ;;; 2 ;;; 3]

# Lowering of ref to setindex
@test JuliaLowering.include_string(test_mod, """
let
    as = [0,0,0,0]
    as[begin] = 1
    as[2] = 2
    as[end] = 4
    as
end
""") == [1, 2, 0, 4]

@test JuliaLowering.include_string(test_mod, """
let
    as = zeros(Int, 2,3)
    as[begin, end] = 1
    as[end, begin] = 2
    js = (2,)
    as[js..., end] = 3
    as
end
""") == [0 0 1;
         2 0 3]

# getindex
@test JuliaLowering.include_string(test_mod, """
let
    x = [1 2;
         3 4]
    (x[end,begin], x[begin,end])
end
""") == (3, 2)

# getindex with splats
@test JuliaLowering.include_string(test_mod, """
let
    x = [1 2;
         3 4
         ;;;
         5 6;
         7 8]
    inds = (2,1)
    ind1 = (1,)
    (x[inds..., begin], x[inds..., end], x[1, inds...],
     x[ind1..., ind1..., end])
end
""") == (3, 7, 2, 5)

# begin/end in closures within the index (JuliaLang/julia#48718)
@test JuliaLowering.include_string(test_mod, """
[1,2,3,4][(() -> end)()]
""") === 4
@test JuliaLowering.include_string(test_mod, """
let x = [4,3,2,1]
    (x[[end-i for i in 0:1]], x[map(i -> begin+i, 0:1)], x[(f() = end; f())],
     x[(() -> [7,8][(() -> end)()] + end - 8)()])
end
""") == ([1,2], [4,3], 1, 1)
@test JuliaLowering.include_string(test_mod, """
let x = reshape(1:8, 2, 2, 2), inds = (1,2)
    (x[(() -> end)(), (() -> begin)(), 2], x[inds..., (() -> end)()],
     x[identity((1,))..., (() -> (begin, end))()...])
end
""") == (6, 7, 5)
@test JuliaLowering.include_string(test_mod, """
let x = [1,2,3,4]
    x[(() -> end)()] = 10
    x[(() -> begin)()] += 10
    x[[end-i for i in 1:2]] .= 20
    x[map(i -> end-i, 1:1)] .+= 1
    x
end
""") == [11, 20, 21, 10]
# Each evaluation has its own array, which is captured without a box
JuliaLowering.include_string(test_mod, """
function f_end_closures(xs)
    fs = []
    for x in xs
        x[(push!(fs, () -> end); begin)]
    end
    fs
end
""")
let fs = test_mod.f_end_closures([[1], [1,2], [1,2,3]])
    @test [f() for f in fs] == [1, 2, 3]
    @test all(f -> only(fieldtypes(typeof(f))) === Vector{Int}, fs)
end

# begin/end not replaced in some cases
JuliaLowering.include_string(test_mod, "f(args...;kws...) = 2")
@test JuliaLowering.include_string(test_mod, """
    [7,8,9][f(;var"end"=123, var"begin"=456)]
""") === 8
@test JuliaLowering.include_string(test_mod, """
    [7,8,9][f(quote var"end" end)]
""") === 8
@test JuliaLowering.include_string(test_mod, """
let var"end" = [1,2,3], y = [7,8,9]
    y[var"end"[var"end"]]
end
""") === 9

@testset "array is evaluated before splatted indices" for (mod, run) in
        [(Module(), fl_eval), (Module(), JuliaLowering.include_string)]
    run(mod, """
    order = ""
    val(name, x) = (global order *= name; x)
    a() = val("a", zeros(Int, 2, 2))
    i() = val("i", (1,))
    j(x) = val("j", x)
    x() = val("x", 0)
    """)
    order(ex) = run(mod, "order = \"\"; $ex; order")

    @test order("a()[i()..., j(1)]") == "aij"
    @test order("a()[j(1), i()...]") == "aji"
    @test order("a()[i()..., j(end)]") == "aij"
    @test order("a()[i()..., j(1)] = x()") == "aijx"
    @test order("a()[i()..., j(end)] = x()") == "aijx"
    @test order("a()[i()..., j(begin)] = x()") == "aijx"
    @test order("a()[i()..., j(1)] += x()") == "aijx"
    @test order("a()[i()..., j(1:2)] .= x()") == "aijx"
    @test order("a()[i()..., j(1:2)] .+= x()") == "aijx"
    # not a splat, but the array must be evaluated only once for `begin`
    @test order("a()[j(begin)] = x()") == "axj"
end

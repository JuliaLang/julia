########################################
# Return from inside try/catch
try
    f
    return x
catch
    g
    return y
end
#---------------------
1   (enter label₆)
2   TestMod.f
3   TestMod.x
4   (leave %₁)
5   (return %₃)
6   TestMod.g
7   TestMod.y
8   (pop_exception %₁)
9   (return %₇)

########################################
# Return from inside try/catch with simple return vals
try
    f
    return 10
catch
    g
    return 20
end
#---------------------
1   (enter label₅)
2   TestMod.f
3   (leave %₁)
4   (return 10)
5   TestMod.g
6   (pop_exception %₁)
7   (return 20)

########################################
# Return from multiple try + try/catch
try
    try
        return 10
    catch
        return 20
    end
catch
end
#---------------------
1   (enter label₁₄)
2   (enter label₇)
3   (leave %₂ %₁)
4   (return 10)
5   (leave %₂)
6   (goto label₁₁)
7   (leave %₁)
8   (pop_exception %₂)
9   (return 20)
10  (pop_exception %₂)
11  slot₁/
12  (leave %₁)
13  (return %₁₁)
14  (pop_exception %₁)
15  (return core.nothing)

########################################
# Return from multiple catch + try/catch
try
catch
    try
        return 10
    catch
        return 20
    end
end
#---------------------
1   (enter label₄)
2   (leave %₁)
3   (return core.nothing)
4   (enter label₈)
5   (leave %₄)
6   (pop_exception %₁)
7   (return 10)
8   (pop_exception %₁)
9   (return 20)

########################################
# try/catch/else, tail position
try
    a
catch
    b
else
    c
end
#---------------------
1   (enter label₆)
2   TestMod.a
3   (leave %₁)
4   TestMod.c
5   (return %₄)
6   TestMod.b
7   (pop_exception %₁)
8   (return %₆)

########################################
# try/catch/else, value position
let
    z = try
        a
    catch
        b
    else
        c
    end
end
#---------------------
1   (enter label₇)
2   TestMod.a
3   (leave %₁)
4   TestMod.c
5   (= slot₂/ %₄)
6   (goto label₁₀)
7   TestMod.b
8   (= slot₂/ %₇)
9   (pop_exception %₁)
10  slot₂/
11  (= slot₁/z %₁₀)
12  (return %₁₀)

########################################
# try/catch/else, not value/tail
begin
    try
        a
    catch
        b
    else
        c
    end
    z
end
#---------------------
1   (enter label₆)
2   TestMod.a
3   (leave %₁)
4   TestMod.c
5   (goto label₈)
6   TestMod.b
7   (pop_exception %₁)
8   TestMod.z
9   (return %₈)

########################################
# basic try/finally, tail position
try
    a
finally
    b
end
#---------------------
1   (enter label₈)
2   (= slot₁/ -1)
3   TestMod.a
4   (= slot₂/ %₃)
5   (= slot₁/ 1)
6   (leave %₁)
7   (goto label₁₂)
8   TestMod.b
9   (call top.rethrow)
10  (pop_exception %₁)
11  (return core.nothing)
12  TestMod.b
13  slot₂/
14  (return %₁₃)

########################################
# empty finally
try
    a
finally
end
#---------------------
1   (enter label₅)
2   TestMod.a
3   (leave %₁)
4   (return %₂)
5   (call top.rethrow)
6   (pop_exception %₁)
7   (return %₅)

########################################
# trivial finally
try
    a
finally
    1
end
#---------------------
1   (enter label₅)
2   TestMod.a
3   (leave %₁)
4   (return %₂)
5   (call top.rethrow)
6   (pop_exception %₁)
7   (return %₅)

########################################
# basic try/finally, value position
let
    z = try
        a
    finally
        b
    end
end
#---------------------
1   (enter label₇)
2   (= slot₃/ -1)
3   TestMod.a
4   (= slot₂/ %₃)
5   (leave %₁)
6   (goto label₁₁)
7   TestMod.b
8   (call top.rethrow)
9   (pop_exception %₁)
10  (return core.nothing)
11  TestMod.b
12  slot₂/
13  (= slot₁/z %₁₂)
14  (return %₁₂)

########################################
# basic try/finally, not value/tail
begin
    try
        a
    finally
        b
    end
    z
end
#---------------------
1   (enter label₆)
2   (= slot₁/ -1)
3   TestMod.a
4   (leave %₁)
5   (goto label₁₀)
6   TestMod.b
7   (call top.rethrow)
8   (pop_exception %₁)
9   (return core.nothing)
10  TestMod.b
11  TestMod.z
12  (return %₁₁)

########################################
# try/finally + break
while true
    try
        a
        break
    finally
        b
    end
end
#---------------------
1   (gotoifnot true label₂₀)
2   (enter label₁₁)
3   (= slot₂/ -1)
4   TestMod.a
5   (= slot₁/ core.nothing)
6   (= slot₂/ 1)
7   (leave %₂)
8   (goto label₁₅)
9   (leave %₂)
10  (goto label₁₅)
11  TestMod.b
12  (call top.rethrow)
13  (pop_exception %₂)
14  (return core.nothing)
15  TestMod.b
16  (call core.=== slot₂/ 1)
17  (gotoifnot %₁₆ label₁₉)
18  (goto label₂₁)
19  (goto label₁)
20  (= slot₁/ core.nothing)
21  slot₁/
22  (return %₂₁)

########################################
# try/catch/finally
try
    a
catch
    b
finally
    c
end
#---------------------
1   (enter label₁₆)
2   (= slot₁/ -1)
3   (enter label₈)
4   TestMod.a
5   (= slot₂/ %₄)
6   (leave %₃)
7   (goto label₁₁)
8   TestMod.b
9   (= slot₂/ %₈)
10  (pop_exception %₃)
11  slot₂/
12  (= slot₃/ %₁₁)
13  (= slot₁/ 1)
14  (leave %₁)
15  (goto label₂₀)
16  TestMod.c
17  (call top.rethrow)
18  (pop_exception %₁)
19  (return core.nothing)
20  TestMod.c
21  slot₃/
22  (return %₂₁)

########################################
# Nested finally blocks
try
    try
        if x
            return a
        end
        b
    finally
        c
    end
finally
    d
end
#---------------------
1   (enter label₃₅)
2   (= slot₁/ -1)
3   (enter label₁₆)
4   (= slot₃/ -1)
5   TestMod.x
6   (gotoifnot %₅ label₁₂)
7   TestMod.a
8   (= slot₄/ %₇)
9   (= slot₃/ 1)
10  (leave %₃)
11  (goto label₂₂)
12  TestMod.b
13  (= slot₂/ %₁₂)
14  (leave %₃)
15  (goto label₂₂)
16  TestMod.c
17  (call top.rethrow)
18  (= slot₁/ 1)
19  (pop_exception %₃)
20  (leave %₁)
21  (goto label₃₉)
22  TestMod.c
23  (call core.=== slot₃/ 1)
24  (gotoifnot %₂₃ label₃₀)
25  slot₄/
26  (= slot₅/ %₂₅)
27  (= slot₁/ 2)
28  (leave %₁)
29  (goto label₃₉)
30  slot₂/
31  (= slot₆/ %₃₀)
32  (= slot₁/ 3)
33  (leave %₁)
34  (goto label₃₉)
35  TestMod.d
36  (call top.rethrow)
37  (pop_exception %₁)
38  (return core.nothing)
39  TestMod.d
40  (call core.=== slot₁/ 3)
41  (gotoifnot %₄₀ label₄₄)
42  slot₆/
43  (return %₄₂)
44  (call core.=== slot₁/ 2)
45  (gotoifnot %₄₄ label₄₈)
46  slot₅/
47  (return %₄₆)
48  (return core.nothing)

########################################
# Access to the exception object
try
    a
catch exc
    b
end
#---------------------
1   (enter label₅)
2   TestMod.a
3   (leave %₁)
4   (return %₂)
5   (the_exception)
6   (= slot₁/exc %₅)
7   TestMod.b
8   (pop_exception %₁)
9   (return %₇)

########################################
# Error: unmatched goto from try
begin
    try
        @goto lab
    finally
    end
    @label lab
end
#---------------------
syntax: `goto` out of a `try` block is not permitted with `finally`
@ :3
begin
    try
        @goto lab
#             └─┘
    finally
    end

########################################
# Error: unmatched goto from catch
begin
    try
    catch
        @goto lab
    finally
    end
    @label lab
end
#---------------------
syntax: `goto` out of a `catch` block is not permitted with `finally`
@ :4
    try
    catch
        @goto lab
#             └─┘
    finally
    end

########################################
# Error: unmatched goto from else
begin
    try
    catch
    else
        @goto lab
    finally
    end
    @label lab
end
#---------------------
syntax: `goto` out of an `else` block is not permitted with `finally`
@ :5
    catch
    else
        @goto lab
#             └─┘
    finally
    end

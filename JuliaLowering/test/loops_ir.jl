########################################
# Basic while loop
while f(a)
    body1
    body2
end
#---------------------
1   TestMod.f
2   TestMod.a
3   (call %₁ %₂)
4   (gotoifnot %₃ label₈)
5   TestMod.body1
6   TestMod.body2
7   (goto label₁)
8   (= slot₁/ core.nothing)
9   slot₁/
10  (return %₉)

########################################
# While loop with short circuit condition
while a && b
    body
end
#---------------------
1   TestMod.a
2   (gotoifnot %₁ label₇)
3   TestMod.b
4   (gotoifnot %₃ label₇)
5   TestMod.body
6   (goto label₁)
7   (= slot₁/ core.nothing)
8   slot₁/
9   (return %₈)

########################################
# While loop with break and continue
while cond
    body1
    break
    body2
    continue
    body3
end
#---------------------
1   TestMod.cond
2   (gotoifnot %₁ label₁₀)
3   TestMod.body1
4   (= slot₁/ core.nothing)
5   (goto label₁₁)
6   TestMod.body2
7   (goto label₉)
8   TestMod.body3
9   (goto label₁)
10  (= slot₁/ core.nothing)
11  slot₁/
12  (return %₁₁)

########################################
# Basic for loop
for x in xs
    body
end
#---------------------
1   TestMod.xs
2   (= slot₁/ (call top.iterate %₁))
3   slot₁/
4   (call core.=== %₃ core.nothing)
5   (call top.not_int %₄)
6   (gotoifnot %₅ label₁₉)
7   slot₁/
8   (= slot₂/x (call core.getfield %₇ 1))
9   (call core.getfield %₇ 2)
10  TestMod.body
11  (= slot₁/ (call top.iterate %₁ %₉))
12  slot₁/
13  (call core.=== %₁₂ core.nothing)
14  (call top.not_int %₁₃)
15  (gotoifnot %₁₄ label₁₇)
16  (goto label₇)
17  (= slot₄/ core.nothing)
18  (goto label₂₀)
19  (= slot₄/ core.nothing)
20  slot₄/
21  (= slot₃/ %₂₀)
22  slot₃/
23  (return %₂₂)

########################################
# Syntax sugar for nested for loop
for x in xs, y in ys
    x = 10 # Copy of x; does not overwrite x iteration var
end
#---------------------
1   TestMod.xs
2   (= slot₁/ (call top.iterate %₁))
3   slot₁/
4   (call core.=== %₃ core.nothing)
5   (call top.not_int %₄)
6   (gotoifnot %₅ label₃₆)
7   slot₁/
8   (= slot₂/x (call core.getfield %₇ 1))
9   (call core.getfield %₇ 2)
10  TestMod.ys
11  (= slot₃/ (call top.iterate %₁₀))
12  slot₃/
13  (call core.=== %₁₂ core.nothing)
14  (call top.not_int %₁₃)
15  (gotoifnot %₁₄ label₂₈)
16  slot₂/x
17  (= slot₄/x %₁₆)
18  slot₃/
19  (= slot₅/y (call core.getfield %₁₈ 1))
20  (call core.getfield %₁₈ 2)
21  (= slot₄/x 10)
22  (= slot₃/ (call top.iterate %₁₀ %₂₀))
23  slot₃/
24  (call core.=== %₂₃ core.nothing)
25  (call top.not_int %₂₄)
26  (gotoifnot %₂₅ label₂₈)
27  (goto label₁₆)
28  (= slot₁/ (call top.iterate %₁ %₉))
29  slot₁/
30  (call core.=== %₂₉ core.nothing)
31  (call top.not_int %₃₀)
32  (gotoifnot %₃₁ label₃₄)
33  (goto label₇)
34  (= slot₇/ core.nothing)
35  (goto label₃₇)
36  (= slot₇/ core.nothing)
37  slot₇/
38  (= slot₆/ %₃₇)
39  slot₆/
40  (return %₃₉)

########################################
# Error: break outside for/while
break
#---------------------
syntax: unlabeled `break` outside of a `while` or `for` loop
@ :1
break
└───┘

########################################
# Error: continue outside for/while
continue
#---------------------
syntax: `continue` outside of a `while` or `for` loop
@ :1
continue
└──────┘

########################################
# Error: `outer` without outer local variable
let
    for outer i = 1:2
        nothing
    end
    i
end
#---------------------
syntax: `outer` annotations must match with a local variable in an outer scope but no such variable was found
@ :2
let
    for outer i = 1:2
#             ⊔
        nothing
    end

########################################
# Error: `outer` with a global declared outside of any local scope
begin
    global i
    for outer i = 1:2
        nothing
    end
end
#---------------------
syntax: `outer` annotations must match with a local variable in an outer scope but no such variable was found
@ :3
begin
    global i
    for outer i = 1:2
#             ⊔
        nothing
    end

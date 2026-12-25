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
9   (isdefined slot₁/)
10  (gotoifnot %₉ label₁₂)
11  (goto label₁₃)
12  (= slot₁/ core.nothing)
13  slot₁/
14  (return %₁₃)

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
8   (isdefined slot₁/)
9   (gotoifnot %₈ label₁₁)
10  (goto label₁₂)
11  (= slot₁/ core.nothing)
12  slot₁/
13  (return %₁₂)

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
2   (gotoifnot %₁ label₉)
3   TestMod.body1
4   (goto label₁₀)
5   TestMod.body2
6   (goto label₈)
7   TestMod.body3
8   (goto label₁)
9   (= slot₁/ core.nothing)
10  (isdefined slot₁/)
11  (gotoifnot %₁₀ label₁₃)
12  (goto label₁₄)
13  (= slot₁/ core.nothing)
14  slot₁/
15  (return %₁₄)

########################################
# While loop with a token
Base.@decreasing n while n > 0
    body
end
#---------------------
1   (fueltoken)
2   (= slot₃/ %₁)
3   TestMod.>
4   TestMod.n
5   (call %₃ %₄ 0)
6   (gotoifnot %₅ label₁₆)
7   TestMod.n
8   (= slot₁/ %₇)
9   TestMod.body
10  (call core.=== slot₁/ core.nothing)
11  (call top.not_int %₁₀)
12  (gotoifnot %₁₁ label₃)
13  slot₁/
14  (= slot₃/ (call core.refuel slot₃/ %₁₃))
15  (gotoifnot slot₃/ label₃)
16  (= slot₂/ core.nothing)
17  (isdefined slot₂/)
18  (gotoifnot %₁₇ label₂₀)
19  (goto label₂₁)
20  (= slot₂/ core.nothing)
21  slot₂/
22  (return %₂₁)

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
22  (isdefined slot₃/)
23  (gotoifnot %₂₂ label₂₅)
24  (goto label₂₆)
25  (= slot₃/ core.nothing)
26  slot₃/
27  (return %₂₆)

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
39  (isdefined slot₆/)
40  (gotoifnot %₃₉ label₄₂)
41  (goto label₄₃)
42  (= slot₆/ core.nothing)
43  slot₆/
44  (return %₄₃)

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
# Error: goto into a loop with a state
begin
    @goto inside
    Base.@decreasing n while n > 0
        @label inside
        n -= 1
    end
end
#---------------------
syntax: cannot goto label `inside` inside `@decreasing` loop
@ :2
begin
    @goto inside
#         └────┘
    Base.@decreasing n while n > 0
        @label inside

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
6   (gotoifnot %₅ label₂₇)
7   (fueltoken)
8   (= slot₆/ %₇)
9   slot₁/
10  (= slot₃/x (call core.getfield %₉ 1))
11  (call core.getfield %₉ 2)
12  TestMod.body
13  (= slot₂/ (call top.measure %₁ %₁₁))
14  (= slot₁/ (call top.iterate %₁ %₁₁))
15  slot₁/
16  (call core.=== %₁₅ core.nothing)
17  (call top.not_int %₁₆)
18  (gotoifnot %₁₇ label₂₅)
19  (call core.=== slot₂/ core.nothing)
20  (call top.not_int %₁₉)
21  (gotoifnot %₂₀ label₉)
22  slot₂/
23  (= slot₆/ (call core.refuel slot₆/ %₂₂))
24  (gotoifnot slot₆/ label₉)
25  (= slot₅/ core.nothing)
26  (goto label₂₈)
27  (= slot₅/ core.nothing)
28  slot₅/
29  (= slot₄/ %₂₈)
30  (isdefined slot₄/)
31  (gotoifnot %₃₀ label₃₃)
32  (goto label₃₄)
33  (= slot₄/ core.nothing)
34  slot₄/
35  (return %₃₄)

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
6   (gotoifnot %₅ label₅₂)
7   (fueltoken)
8   (= slot₁₀/ %₇)
9   slot₁/
10  (= slot₃/x (call core.getfield %₉ 1))
11  (call core.getfield %₉ 2)
12  TestMod.ys
13  (= slot₄/ (call top.iterate %₁₂))
14  slot₄/
15  (call core.=== %₁₄ core.nothing)
16  (call top.not_int %₁₅)
17  (gotoifnot %₁₆ label₃₈)
18  (fueltoken)
19  (= slot₁₁/ %₁₈)
20  slot₃/x
21  (= slot₆/x %₂₀)
22  slot₄/
23  (= slot₇/y (call core.getfield %₂₂ 1))
24  (call core.getfield %₂₂ 2)
25  (= slot₆/x 10)
26  (= slot₅/ (call top.measure %₁₂ %₂₄))
27  (= slot₄/ (call top.iterate %₁₂ %₂₄))
28  slot₄/
29  (call core.=== %₂₈ core.nothing)
30  (call top.not_int %₂₉)
31  (gotoifnot %₃₀ label₃₈)
32  (call core.=== slot₅/ core.nothing)
33  (call top.not_int %₃₂)
34  (gotoifnot %₃₃ label₂₀)
35  slot₅/
36  (= slot₁₁/ (call core.refuel slot₁₁/ %₃₅))
37  (gotoifnot slot₁₁/ label₂₀)
38  (= slot₂/ (call top.measure %₁ %₁₁))
39  (= slot₁/ (call top.iterate %₁ %₁₁))
40  slot₁/
41  (call core.=== %₄₀ core.nothing)
42  (call top.not_int %₄₁)
43  (gotoifnot %₄₂ label₅₀)
44  (call core.=== slot₂/ core.nothing)
45  (call top.not_int %₄₄)
46  (gotoifnot %₄₅ label₉)
47  slot₂/
48  (= slot₁₀/ (call core.refuel slot₁₀/ %₄₇))
49  (gotoifnot slot₁₀/ label₉)
50  (= slot₉/ core.nothing)
51  (goto label₅₃)
52  (= slot₉/ core.nothing)
53  slot₉/
54  (= slot₈/ %₅₃)
55  (isdefined slot₈/)
56  (gotoifnot %₅₅ label₅₈)
57  (goto label₅₉)
58  (= slot₈/ core.nothing)
59  slot₈/
60  (return %₅₉)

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

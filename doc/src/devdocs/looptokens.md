# Loops that end

Inference concludes `:terminates` for a loop if each jump back is on a *token* that was made in
front of the loop. It does not have to believe anything about the loop for that. Whether the loop
really makes progress is checked at run time.

## The rule

A token is an object of the type [`Core.FuelToken`](@ref). It has the last *state* of a loop, some units
of *fuel*, and an *origin*: the call that made it, and the number of the statement in the lowered code
of that. None of this can be read or changed but by these three:

 1. `%t = Expr(:fueltoken)` makes a token, without a state and without fuel. This is an expression, and
    not a call, since it names the call that it is in.
 2. [`Core.refuel(tok, state)`](@ref Core.refuel), a builtin function, compares the state with the last one,
    by an order that has no infinite descending chain (`src/wellfounded.c`), and throws a
    `Core.FuelError` if it is not smaller. The first state is free. It returns a *new* token with
    this state, the same origin, all fuel that the old one had, and one unit more. The old one is
    *dead*: refueling it again throws, and it has no fuel. If `refuel` throws, nothing has changed.
 3. `GotoIfNot(tok, h)`, a jump back, always jumps, and uses up a unit of fuel. It throws if there is none,
    or unless the token was made by *this call*, at a statement *in front of* `h`.

A jump back on a condition that is a token leaves `:terminates` alone, however the token came there:
it can have been in a field, or a callee can have refueled it. This is enough for any control flow, and
it does not matter what the code catches. The comment at `jl_f_refuel` in `src/builtins.c` says why.
An inner loop needs a token of its own, made in each round of the outer loop, since its states
start high again.

This rests on two things. *No token is copied*, since a copy has the same origin: `Core.FuelToken` has no
visible fields, `new` and what else makes objects refuse it (`hiddenfields` of its `TypeName`), and so do
`deepcopy`, serialization, and package images. And *no call is taken for another one*: it gets its number
from a counter of 64 bits when it makes its first token (`jl_fuel_frame`).

In a jump forwards, such as that of `if`, a token is no condition, but a `TypeError` like other values
that are no `Bool`. So nothing changes for code that has no tokens.

`:terminates` then means what it always does: a call that is not used may be removed, and one with constant
arguments may be evaluated at compile time. So the compiler may run such a loop, however long it takes; a
limit on that is left for later.

## `for` and `while`

`for x in itr; body; end` is lowered to

```
    next = iterate(itr)
    goto exit if next === nothing
    %t = fueltoken
    tok = %t
 head:
    (x, %st) = next
    body
    left = measure(itr, %st)          # before the step: a stateful iterator changes in it
    next = iterate(itr, %st)
    goto exit if next === nothing
    goto head if left === nothing     # a plain jump, about which nothing is known
    %m = left
    tok = Core.refuel(tok, %m)
    goto head if not tok
 exit:
```

[`Base.measure`](@ref) is `nothing` for an iterator that has no method for it. That is known from the
types in ordinary code, so inference removes one of the two jumps, and without a measure nothing is
left of the token. A method that gives a wrong measure makes the loop throw; it cannot make inference
wrong.

In Base an iterator has a measure if it always ends, and if the compiler shows for ordinary loops
over it that the check never throws (see below), so that nothing is left of it:

| iterator | measure |
|:---------|:--------|
| `a:b` of machine integers, `eachindex(v)`, `axes(A, d)`, `keys(v)`, `LinearIndices` | the distance to the end |
| `0.0:0.1:1.0`, `LinRange` | the number of steps that are left |
| tuples, named tuples, `Pair`, `SimpleVector`, `Memory`, `codeunits(s)`, views of consecutive elements | the number of elements that are left |
| `CartesianIndices` | the list of the distances, the last dimension first |
| `Iterators.take` | the number of elements that are left to be taken, whatever it takes from |
| `enumerate`, `pairs`, generators, `Iterators.takewhile`, `drop`, `rest`, `accumulate` | that of what they iterate over |
| `Iterators.filter`, `dropwhile`, generators with a condition | the same, if it is a number |
| `zip` | that of the first part that has one |
| `Iterators.product`, generators such as `(x for i in a, j in b)` | the list of the measures of the parts, the slowest first |
| `Iterators.flatten`, generators with two `for` | the same, if all inner iterators have one type and both measures are numbers |

These have none:

- `Vector`, `BitVector`, `Dict`, `Set`, since the body of the loop may add to them. `eachindex(v)` has one.
- `1:2:n` and `n:-1:1`. The compiler would have to know that a `StepRange` that comes from elsewhere ends at
  an element that its step hits, but nothing in the type says so.
- Strings, since the next index comes from a function that is not inlined.
- Generators with three `for`, a `filter` with a condition on `CartesianIndices`, and the like. An iterator with a
  loop of its own steps another one, and the compiler cannot show yet that a list gets smaller there.
- `AbstractArray` and views of it, since an array that is defined elsewhere may have states of its own.

[`Base.@decreasing`](@ref) does the same for a `while` loop. Its state is computed behind the condition,
at the start of each round, and compared at the end. `@goto` can leave such a loop, but not enter it.

## In the compiler

The token of an ordinary loop is held by one variable, and nothing is ever done with that but the
statements above. So there is no way to an old token, and nobody can see that it dies. Inference looks for
these tokens in the lowered code (`private_loop_tokens` in `Compiler/src/ssair/looptokens.jl`), and for
them `refuel` has no effect but that it may throw. When inference is done, the variable gets the
last state instead of the token (`convert_loop_tokens!`): the first assignment becomes `tok = nothing`,
the jump a plain one, and `refuel`

```
    tok = Core.check_descent(%m, tok)
```

a builtin that returns its first argument, or throws if that is not smaller than the second one (which
is `nothing` at first). The fuel does not appear, since each jump has a `refuel` in front of it in the
same block. So inlining and the other passes do not have to know about tokens.

All other tokens stay objects: one that is returned, stored, or given to a callee, a copy of which is held
by another variable, or that is refueled and used up in different blocks. Lowering does not write
this, and it is slow (an allocation for each `refuel`), but it follows the rule. For these `refuel` changes
memory that others can see. The optimizer moves statements and inlines functions, so the number of the
call becomes a variable of the function, and `Expr(:fueltoken)` and the jump become calls of the
runtime with this and the numbers of the lowered statements. An inlined callee brings its variable along.
(In inferred code that is not optimized, the flag `IR_FLAG_USEFUEL` marks the jumps that can be on a token.)

### When the check goes away

A `check_descent` that may throw would cost every loop its `:nothrow`, and it stops the loop from being
vectorized. `descent_elim_pass!` (`Compiler/src/ssair/descent.jl`) runs at the end of the optimizer
and deletes each check that never throws. It writes the state of a round in terms of the variables
of the round before, collects the branches that were passed in both rounds, and asks whether these
leave a way for the new state not to be smaller. This is about numbers modulo `2^n`, so wrap-around is
part of the question: for `while i <= n; i += 1; end` the answer is no, since for `n == typemax(Int)` that
loop does go on forever, and the check finds it. (Write `while i < n`, or let `i` be of a wider type than `n`.)

Inference has recorded what the function throws apart from its checks. If none is left, that becomes
its exception type, and `:nothrow` is as it would be without tokens. But a check inside of a `try`
makes its handler reachable for inference, and that is not taken back. So a loop in a
`try ... finally` whose body cannot throw loses the effects that the `rethrow` does not have.

If the check of an ordinary loop stays, then its `measure` or its state may be written in such a way
that the compiler has to know something that is only in the head of the programmer. What helps:
let the condition of the loop be about the same variable as the state, count down instead of up,
and do not compute the next state in a function that is not inlined.

The interpreter, and code that is compiled without inference, run the lowered code as it is, with an
object for each round of a loop.

## For tools that read lowered code

- A tool that puts a call of its own in the place of each call has to leave `Core.refuel` as it is. Otherwise the
  token of each loop is given to somebody else, and stays an object. This is right, but slow.
- One that writes other code for a function has to keep three things: `Expr(:fueltoken)` is a
  statement of its own, the jump on a token goes back, and it stands behind the statement that made it. If it cannot, it
  can leave out the tokens and `refuel`, and make the jump a plain one.
- An interpreter can make a token as this one does, by `ccall(:jl_new_fueltoken, Any, (UInt64, UInt), frame, pc)`, with a
  number `frame` that `ccall(:jl_fuel_frame, UInt64, (UInt64,), 0)` gives to each call. For the condition of a jump back to
  `h` it asks `ccall(:jl_usefuel, Bool, (Any, UInt64, UInt), cond, frame, h)`: whether to go on without a jump.

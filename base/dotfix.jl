# This file is a part of Julia. License is MIT: https://julialang.org/license

# Method call syntax for functions that take a function as their first argument:
# `xs.map(f)` calls `map(f, xs)`, where `xs.f(args...)` otherwise calls `f(xs, args...)`.
# Each of these is a method for calling the `DotFix` that `xs.map` resolves to.

# Where the receiver goes among the arguments of such a function, for the tools that show the
# call (REPL completion, `@which`). Functions that are not listed take it first.
const _dotfix_positions = IdDict{Any,Int}()
_dotfix_position(@nospecialize(f)) = get(_dotfix_positions, f, 1)

# f(fn, xs; kw...)
for f in (:filter, :filter!, :any, :all, :count, :sum, :prod, :maximum, :minimum, :extrema,
          :reduce, :foldl, :foldr, :findfirst, :findlast, :findall, :argmax, :argmin,
          :findmax, :findmin, :accumulate, :unique, :allunique, :allequal, :mapslices)
    @eval (b::DotFix{typeof($f)})(fn::F; kw...) where {F} =
        (@inline; $f(fn, getfield(b, :x); kw...))
    @eval _dotfix_positions[$f] = 2
end

# f(fn, xs, more...; kw...)
for f in (:map, :map!, :foreach)
    @eval (b::DotFix{typeof($f)})(fn::F, more::Vararg{Any,N}; kw...) where {F,N} =
        (@inline; $f(fn, getfield(b, :x), more...; kw...))
    @eval _dotfix_positions[$f] = 2
end

# f(pred, xs, i)
for f in (:findnext, :findprev)
    @eval (b::DotFix{typeof($f)})(pred::F, i) where {F} = (@inline; $f(pred, getfield(b, :x), i))
    @eval _dotfix_positions[$f] = 2
end

# f(fn, op, xs, more...; kw...)
for f in (:mapreduce, :mapfoldl, :mapfoldr)
    @eval (b::DotFix{typeof($f)})(fn::F, op::O, more::Vararg{Any,N}; kw...) where {F,O,N} =
        (@inline; $f(fn, op, getfield(b, :x), more...; kw...))
    @eval _dotfix_positions[$f] = 3
end

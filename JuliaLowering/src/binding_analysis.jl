#-------------------------------------------------------------------------------
# Flow analysis of local variables, to avoid boxing them when captured
#
# In general, a captured variable is shared between its lambda and the closures
# through a `Core.Box`.  The closures can hold its value instead when
#
#   1. no closure assigns the variable,
#   2. it is always assigned where a closure capturing it is created, and
#   3. it is never assigned after a closure capturing it was created.
#
# This is about one instance of the variable.  Whenever execution enters the
# scope of a local, e.g. in each iteration of a loop, there is a new instance,
# which is of no concern to the closures that captured an earlier one.
#
# (1) is found by looking at the assignments in inner lambdas.  For (2) and (3),
# each lambda body is flattened into a list of `FlowOp`s: what happens to the
# variables, in evaluation order, and the jumps in between.  This models the code
# that `linearize_ir` will produce, and has every path which that can take, except
# that closure conversion moves some code to top level, such as the signatures of
# local methods.  A forward dataflow analysis then finds whether any path leads to
#
#   - a use or capture of a variable which might not be assigned, or
#   - an assignment to a variable which might have been captured.

# `kind` is one of
#   :local, :assign, :use, :capture   happens to variable `arg`
#   :label                            label `arg` is here
#   :goto, :branch                    always, or possibly, go to label `arg`
# where label 0 stands for leaving the lambda.
struct FlowOp
    kind::Symbol
    arg::Int
end

struct FinallyBlock
    label::Int
    # Where to continue after the block, see `flow_exit!`
    exits::Vector{Tuple{Int,Int}}
end

mutable struct FlowState
    const ctx::VariableAnalysisContext
    const lambda_bindings::LambdaBindings
    # Variables which are assigned by a lambda other than their own, and others which
    # are in no lambda's `vars`
    const assigned_by_closure::Set{IdTag}
    # The variables of this lambda which are of interest, and their numbers
    const vars::Vector{IdTag}
    const var_numbers::Dict{IdTag,Int}
    # Index in `ops` of the last assignment to each variable and the last label
    const last_assign::Vector{Int}
    last_label::Int
    const ops::Vector{FlowOp}
    n_labels::Int
    # Label where exceptions continue
    handler::Int
    const finally_blocks::Vector{FinallyBlock}
    # Label of each enclosing :symbolicblock, and the number of `finally_blocks`
    # which enclose that
    const break_targets::Dict{NameKey,Tuple{Int,Int}}
    const goto_targets::Dict{NameKey,Int}
    # The :function_decl creating each closure, and the :method_defs after which
    # it is assigned to the name of the function
    const closure_decls::Dict{ClosureKey,SyntaxTree}
    const closure_defs::Dict{ClosureKey,SyntaxTree}
    # In the second copy of a `finally` block, whose lambdas are analyzed already
    in_copy::Bool
end

function FlowState(ctx, lambda_bindings, assigned_by_closure)
    vars = Vector{IdTag}()
    for (id, is_capt) in lambda_bindings.locals_capt
        b = get_binding(ctx, id)
        if !is_capt && b.is_assigned &&
                (b.kind === :local && (b.is_captured || b.is_assigned_once) ||
                 b.kind === :argument && b.is_captured)
            push!(vars, id)
        end
    end
    var_numbers = Dict{IdTag,Int}(id => i for (i, id) in enumerate(vars))
    FlowState(ctx, lambda_bindings, assigned_by_closure, vars, var_numbers,
              zeros(Int, length(vars)), 0, FlowOp[], 0, 0, FinallyBlock[],
              Dict{NameKey,Tuple{Int,Int}}(), Dict{NameKey,Int}(),
              Dict{ClosureKey,SyntaxTree}(), Dict{ClosureKey,SyntaxTree}(), false)
end

function new_flow_label!(s::FlowState)
    s.n_labels += 1
end

function flow_op!(s::FlowState, kind::Symbol, arg::Int)
    push!(s.ops, FlowOp(kind, arg))
    if kind === :label
        s.last_label = length(s.ops)
    end
    # An exception can occur anywhere, but it is enough to go to the handler
    # wherever more variables might have become unassigned or captured
    if s.handler != 0 && kind in (:local, :capture, :label)
        push!(s.ops, FlowOp(:branch, s.handler))
    end
    nothing
end

function flow_var!(s::FlowState, kind::Symbol, id::IdTag)
    i = get(s.var_numbers, id, 0)
    i == 0 && return
    if kind === :use && s.last_assign[i] > s.last_label
        # Obviously assigned.  A variable with only such uses, and no capture, can be
        # left out of the dataflow problem, see `analyze_def_and_use!`.
        return
    end
    flow_op!(s, kind, i)
    if kind === :local
        s.last_assign[i] = 0
    elseif kind === :assign
        s.last_assign[i] = length(s.ops)
    end
    nothing
end

function flow_assign!(s::FlowState, b::BindingInfo)
    (b.kind === :local || b.kind === :argument) && !b.is_ssa || return
    flow_declared_type!(s, b)
    if haskey(s.var_numbers, b.id)
        flow_var!(s, :assign, b.id)
    else
        push!(s.assigned_by_closure, b.id)
    end
    nothing
end

function flow_capture!(s::FlowState, lbs::LambdaBindings)
    for (id, is_capt) in lbs.locals_capt
        is_capt && flow_var!(s, :capture, id)
    end
end

# Closure conversion evaluates the declared type of a local in every assignment,
# and when reading from a box
function flow_declared_type!(s::FlowState, b::BindingInfo)
    in_analysis = s.ctx.types_in_analysis
    if !isnothing(b.type) && !(b.id in in_analysis)
        push!(in_analysis, b.id)
        flow!(s, binding_type_ex(s.ctx, b))
        delete!(in_analysis, b.id)
    end
end

# Go to a label enclosed by the outermost `depth` of the current
# `finally_blocks`, which needs to run the others first
function flow_exit!(s::FlowState, kind::Symbol, label::Int, depth::Int)
    if length(s.finally_blocks) > depth
        f = last(s.finally_blocks)
        push!(f.exits, (label, depth))
        label = f.label
    end
    flow_op!(s, kind, label)
end

function flow_try!(s::FlowState, ex, handler::Int)
    outer_handler = s.handler
    s.handler = handler
    flow_op!(s, :branch, handler)
    flow!(s, ex)
    s.handler = outer_handler
    flow_op!(s, :branch, outer_handler)
end

# Evaluate a condition and go to one of the labels, like `compile_conditional`
function flow_condition!(s::FlowState, ex, true_label::Int, false_label::Int)
    k = head(ex)
    n = numchildren(ex)
    if k === :block && n >= 1
        foreach(e->flow!(s, e), ex[1:n-1])
        flow_condition!(s, ex[n], true_label, false_label)
    elseif (k === :&& || k === :||) && n >= 1
        for e in ex[1:n-1]
            next = new_flow_label!(s)
            k === :&& ? flow_condition!(s, e, next, false_label) :
                flow_condition!(s, e, true_label, next)
            flow_op!(s, :label, next)
        end
        flow_condition!(s, ex[n], true_label, false_label)
    else
        flow!(s, ex)
        flow_op!(s, :branch, true_label)
        flow_op!(s, :goto, false_label)
    end
end

# Append what happens when evaluating `ex` to `s.ops`
function flow!(s::FlowState, ex)
    ctx = s.ctx
    k = head(ex)
    if k === :bindingid
        b = get_binding(ctx, ex)
        b.is_captured && b.kind !== :global && flow_declared_type!(s, b)
        flow_var!(s, :use, b.id)
    elseif k === :isdefined
        # Unlike a read, this doesn't evaluate the declared type
        head(ex[1]) === :bindingid && flow_var!(s, :use, syntax_id(ex[1]))
    elseif k === :symboliclabel
        flow_op!(s, :label, get!(()->new_flow_label!(s), s.goto_targets, NameKey(ex)))
    elseif k === :symbolicgoto
        flow_op!(s, :goto, get!(()->new_flow_label!(s), s.goto_targets, NameKey(ex)))
    elseif !needs_resolution(ex)
        # No local variables here
    elseif k === :local
        flow_var!(s, :local, syntax_id(ex[1]))
    elseif k === :decl
        # For locals, see `flow_declared_type!`
        get_binding(ctx, ex[1]).kind === :global && flow!(s, ex[2])
    elseif k === :(=)
        flow!(s, ex[2])
        head(ex[1]) === :bindingid && flow_assign!(s, get_binding(ctx, ex[1]))
    elseif k === :lambda || k === :toplevel_lambda || k === :generated_lambda
        s.in_copy || analyze_def_and_use!(ctx, ex, s.assigned_by_closure)
        flow_capture!(s, lambda_bindings(ex[1]))
    elseif k === :function_decl
        # The first of these creates the closure, for all methods of the function
        ck = ClosureKey(syntax_id(ex[1]), s.lambda_bindings.scope_id)
        if haskey(ctx.closure_bindings, ck) && !is_redundant_function_decl(ctx, ck, ex) &&
                get!(s.closure_decls, ck, ex) === ex
            foreach(lbs->flow_capture!(s, lbs), ctx.closure_bindings[ck].lambdas)
        end
    elseif k === :method_defs || k === :no_method_defs
        foreach(e->flow!(s, e), ex[2:end])
        if head(ex[1]) === :bindingid
            ck = ClosureKey(syntax_id(ex[1]), s.lambda_bindings.scope_id)
            # `closure_decls` has no entry yet after a redundant `function f end`
            if haskey(s.closure_decls, ck) && get!(s.closure_defs, ck, ex) === ex
                flow_assign!(s, get_binding(ctx, ex[1]))
            end
        end
    elseif k === :method || k === :function_type
        # The name of a local function is not a use of the variable here
        is_local = head(ex[1]) === :bindingid && get_binding(ctx, ex[1]).kind === :local
        foreach(e->flow!(s, e), is_local ? ex[2:end] : children(ex))
    elseif (k === :&& || k === :||) && numchildren(ex) >= 1
        n = numchildren(ex)
        done = new_flow_label!(s)
        for e in ex[1:n-1]
            next = new_flow_label!(s)
            k === :&& ? flow_condition!(s, e, next, done) :
                flow_condition!(s, e, done, next)
            flow_op!(s, :label, next)
        end
        flow!(s, ex[n])
        flow_op!(s, :label, done)
    elseif k === :if || k === :elseif
        then, else_, done = new_flow_label!(s), new_flow_label!(s), new_flow_label!(s)
        flow_condition!(s, ex[1], then, else_)
        flow_op!(s, :label, then)
        flow!(s, ex[2])
        flow_op!(s, :goto, done)
        flow_op!(s, :label, else_)
        numchildren(ex) > 2 && flow!(s, ex[3])
        flow_op!(s, :label, done)
    elseif k === :_while
        top, body, done = new_flow_label!(s), new_flow_label!(s), new_flow_label!(s)
        flow_op!(s, :label, top)
        if !(head(ex[1]) === :value && ex[1].value === true)
            flow_condition!(s, ex[1], body, done)
        end
        flow_op!(s, :label, body)
        flow!(s, ex[2])
        flow_op!(s, :goto, top)
        flow_op!(s, :label, done)
    elseif k === :_do_while
        top, done = new_flow_label!(s), new_flow_label!(s)
        flow_op!(s, :label, top)
        flow!(s, ex[1])
        flow_condition!(s, ex[2], top, done)
        flow_op!(s, :label, done)
    elseif k === :symbolicblock
        name = NameKey(ex[1])
        outer_target = get(s.break_targets, name, nothing)
        done = new_flow_label!(s)
        s.break_targets[name] = (done, length(s.finally_blocks))
        flow!(s, ex[2])
        flow_op!(s, :label, done)
        if isnothing(outer_target)
            delete!(s.break_targets, name)
        else
            s.break_targets[name] = outer_target
        end
    elseif k === :break
        numchildren(ex) > 1 && flow!(s, ex[2])
        # If there is no target, `linearize_ir` will throw an error
        target = get(s.break_targets, NameKey(ex[1]), nothing)
        isnothing(target) || flow_exit!(s, :goto, target[1], target[2])
    elseif k === :return
        flow!(s, ex[1])
        flow_exit!(s, :goto, 0, 0)
    elseif k === :trycatchelse
        # `catch` before `else`, as in closure conversion, which creates a closure at
        # the first :function_decl that it gets to
        catch_, else_, done = new_flow_label!(s), new_flow_label!(s), new_flow_label!(s)
        flow_try!(s, ex[1], catch_)
        flow_op!(s, :goto, else_)
        flow_op!(s, :label, catch_)
        flow!(s, ex[2])
        flow_op!(s, :goto, done)
        flow_op!(s, :label, else_)
        numchildren(ex) > 2 && flow!(s, ex[3])
        flow_op!(s, :label, done)
    elseif k === :tryfinally
        finally_, done = new_flow_label!(s), new_flow_label!(s)
        numchildren(ex) > 2 && flow!(s, ex[3]) # dynamic scope
        push!(s.finally_blocks, FinallyBlock(finally_, Tuple{Int,Int}[]))
        flow_try!(s, ex[1], finally_)
        f = pop!(s.finally_blocks)
        # One copy of the block for the normal end of the `try`, where more is
        # known to be assigned, and one for all other ways to leave it
        flow!(s, ex[2])
        flow_op!(s, :goto, done)
        flow_op!(s, :label, finally_)
        outer_in_copy = s.in_copy
        s.in_copy = true
        flow!(s, ex[2])
        s.in_copy = outer_in_copy
        for (label, depth) in f.exits
            flow_exit!(s, :branch, label, depth)
        end
        flow_op!(s, :goto, s.handler)
        flow_op!(s, :label, done)
    else
        foreach(e->flow!(s, e), children(ex))
    end
    nothing
end

# Solve the dataflow problem for the variables from `i0` to `i0+63`.  Sets of
# them are represented by the bits of an integer.
function solve_flow(ops::Vector{FlowOp}, n_labels::Int, i0::Int, args::UInt64)
    undef_use = undef_capture = assigned_after_capture = UInt64(0)
    # Variables which might be unassigned, or captured, at each label
    undef_at = zeros(UInt64, n_labels)
    captured_at = zeros(UInt64, n_labels)
    is_reached = falses(n_labels)
    is_passed = falses(n_labels)
    # Go through all of `ops` until jumping backwards adds nothing
    again = true
    while again
        again = false
        fill!(is_passed, false)
        live = true
        undef, captured = ~args, UInt64(0)
        for op in ops
            k, i = op.kind, op.arg
            if k === :label
                if live
                    undef_at[i] |= undef
                    captured_at[i] |= captured
                    is_reached[i] = true
                end
                is_passed[i] = true
                live = is_reached[i]
                undef, captured = undef_at[i], captured_at[i]
            elseif !live
                continue
            elseif k === :goto || k === :branch
                live = k === :branch
                i == 0 && continue
                again |= is_passed[i] && (!is_reached[i] || undef & ~undef_at[i] != 0 ||
                                          captured & ~captured_at[i] != 0)
                undef_at[i] |= undef
                captured_at[i] |= captured
                is_reached[i] = true
            else
                var = i0 <= i < i0 + 64 ? UInt64(1) << (i - i0) : UInt64(0)
                if k === :local
                    undef |= var
                    captured &= ~var
                elseif k === :assign
                    undef &= ~var
                    assigned_after_capture |= captured & var
                elseif k === :use
                    undef_use |= undef & var
                else # :capture
                    undef_capture |= undef & var
                    captured |= var
                end
            end
        end
    end
    return undef_use, undef_capture, assigned_after_capture
end

"""
    analyze_def_and_use!(ctx, ex)

Find variables which are always assigned before they are used, and mark them as
`is_always_defined`; and variables which closures can capture by value, and mark
them as `unboxed`.  This is called on the outermost lambda, and includes the
lambdas within it.
"""
function analyze_def_and_use!(ctx::VariableAnalysisContext, ex,
                              assigned_by_closure::Set{IdTag}=Set{IdTag}())
    for (id, is_capt) in lambda_bindings(ex[1]).locals_capt
        # `@goto` can skip the assignment at the start of the scope
        b = get_binding(ctx, id)
        !is_capt && b.is_decl_skippable && (b.is_always_defined = false)
    end
    s = FlowState(ctx, lambda_bindings(ex[1]), assigned_by_closure)
    flow!(s, ex[4])

    # Renumber, leaving out the variables with nothing left to find out
    vars = Vector{IdTag}()
    numbers = zeros(Int, length(s.vars))
    for op in s.ops
        if (op.kind === :use || op.kind === :capture) && numbers[op.arg] == 0
            push!(vars, s.vars[op.arg])
            numbers[op.arg] = length(vars)
        end
    end
    for (i, id) in enumerate(s.vars)
        if numbers[i] == 0 && !(id in assigned_by_closure)
            get_binding(ctx, id).is_always_defined = true
        end
    end
    isempty(vars) && return
    ops = Vector{FlowOp}()
    for op in s.ops
        if op.kind in (:label, :goto, :branch)
            push!(ops, op)
        elseif numbers[op.arg] != 0
            push!(ops, FlowOp(op.kind, numbers[op.arg]))
        end
    end

    for i0 in 1:64:length(vars)
        chunk = vars[i0:min(i0 + 63, length(vars))]
        args = UInt64(0)
        for (j, id) in enumerate(chunk)
            if get_binding(ctx, id).kind === :argument
                args |= UInt64(1) << (j - 1)
            end
        end
        undef_use, undef_capture, assigned_after_capture =
            solve_flow(ops, s.n_labels, i0, args)
        for (j, id) in enumerate(chunk)
            id in assigned_by_closure && continue
            b = get_binding(ctx, id)
            var = UInt64(1) << (j - 1)
            if b.is_captured && (undef_capture | assigned_after_capture) & var == 0
                b.unboxed = true
            end
            # `@goto` can skip the start of a scope, where boxes are created
            if (undef_use | undef_capture) & var == 0 &&
                    (!is_boxed(b) || isempty(s.goto_targets))
                b.is_always_defined = true
            end
        end
    end
    nothing
end

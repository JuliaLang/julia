struct ClosureInfo
    closure_key::ClosureKey
    # Global name of the type of the closure
    type_name::SyntaxTree
    # Names of fields for use with getfield, in order
    field_names::Vector{SyntaxTree}
    # Map from the original BindingId of closed-over vars to the index of the
    # associated field in the closure type.
    field_inds::Dict{IdTag,Int}
    capt_sp::Vector{SyntaxTree}
    # True for the keyword body function of a global function.  Its methods are
    # defined where those of the global function are, and not lifted out of a loop.
    is_global_kw_body::Bool
end

mutable struct ClosureConversionCtx <: AbstractLoweringContext
    const bindings::Bindings
    const mod::Module
    const closure_bindings::Dict{ClosureKey,ClosureBindings}
    const capture_rewriting::Union{Nothing,ClosureInfo,
                                   Vector{SyntaxTree}}
    const top_bindings::LambdaBindings
    const lambda_bindings::LambdaBindings
    const sp_typevars::Dict{IdTag, IdTag}
    # True if we're in a section of code which preserves top-level sequencing
    # such that closure types can be emitted inline with other code.
    const toplevel::Bool
    # toplevel, or contained by method_defs and no lambda within it
    const lifted::Bool
    # True if this expression should not have toplevel effects, namely, it
    # should not declare the globals it references.  This allows generated
    # functions to refer to globals that have already been declared, without
    # triggering the "function body AST not pure" error.
    const toplevel_pure::Bool
    const toplevel_stmts::Vector{SyntaxTree}
    const closure_infos::Dict{ClosureKey,ClosureInfo}
    # Populated with function_decl, then unpopulated with the first
    # corresponding method_defs
    const closure_structs::Dict{ClosureKey,SyntaxTree}
    # True if this expression will be evaluated in `toplevel_stmts` and not in its
    # place.  Reset to false for the body of a method, which isn't evaluated there.
    const moved::Bool
    # The `(method f)` forms of global functions `f` that the current top-level loop
    # has declared so far.  An entry is removed when it is used to declare `f` in
    # front of the loop (see `:bindingid` in `_convert_closures`).
    const loop_functions::Dict{IdTag,SyntaxTree}
    # Locals whose `:local` statement, at the start of their scope, has been seen
    const declared_locals::Set{IdTag}
    # Those that `convert_local_function_decl` declared, until the `:local` statement
    # of their own scope is converted
    const early_locals::Set{IdTag}
    # Variables whose declared type we're currently converting
    const types_in_conversion::Set{IdTag}
end

function current_lambda_bindings(ctx::ClosureConversionCtx)
    ctx.lifted ? ctx.top_bindings : ctx.lambda_bindings
end

# Access captured variable from inside a closure
function captured_var_access(ctx, ex)
    cap_rewrite = ctx.capture_rewriting
    if cap_rewrite isa ClosureInfo
        field_sym = cap_rewrite.field_names[cap_rewrite.field_inds[syntax_id(ex)]]
        @ast ctx ex [:call
            "getfield"::core
            binding_ex(ctx, current_lambda_bindings(ctx).self)
            field_sym
        ]
    else
        interpolations = cap_rewrite
        @jl_assert !isnothing(cap_rewrite) ex
        if isempty(interpolations) || !is_same_identifier_like(interpolations[end], ex)
            push!(interpolations, ex)
        end
        @ast ctx ex [:captured_local length(interpolations)::value]
    end
end

# Convert the declared type of the local variable `b`, or return `nothing` if it
# has none.
#
# The type may mention `b` itself, as in `x::typeof(x) = x`, or a variable whose
# declared type does.  Within its own type, `b` is treated as undeclared, since
# reading or assigning it would otherwise convert the same type again, forever.
function convert_declared_type(ctx, b)
    if isnothing(b.type) || b.id in ctx.types_in_conversion
        return nothing
    end
    push!(ctx.types_in_conversion, b.id)
    type = _convert_closures(ctx, binding_type_ex(ctx, b))
    delete!(ctx.types_in_conversion, b.id)
    return type
end

function get_box_contents(ctx::ClosureConversionCtx, var, box_ex)
    b = get_binding(ctx, var)
    box = ssavar(ctx, box_ex)
    undef_var = new_local_binding(ctx, var, b.name)
    box_access =
        @ast ctx var [:call "getfield"::core box "contents"::symbol]
    type = convert_declared_type(ctx, b)
    if !isnothing(type)
        type = renumber_assigned_ssavalues(ctx, type)
        box_access = if isnothing(b.passed_type)
            @ast ctx var [:call "typeassert"::core box_access type]
        else
            # Use a slot so that inference learns the type from the `isa`
            tmp = new_local_binding(ctx, var, "tmp", is_always_defined=true)
            @ast ctx var [:block
                [:(=) tmp box_access]
                [:if [:call "isa"::core tmp _convert_closures(ctx, b.passed_type)]
                    tmp
                    [:call "typeassert"::core tmp type]]
            ]
        end
    end
    @ast ctx var [:block
        [:(=) box box_ex]
        # Lower in an UndefVar check to a similarly named variable
        # (ref #20016) so that closure lowering Box introduction
        # doesn't impact the error message and the compiler is expected
        # to fold away the extraneous null check
        #
        # TODO: Ideally the runtime would rely on provenance info for
        # this error and we can remove the isdefined check.
        [:if [:call "isdefined"::core box "contents"::symbol]
            (::tombstone)
            [:block [:newvar undef_var] undef_var]]
        box_access
    ]
end

# Convert `ex` to `type` by calling `convert(type, ex)` when necessary.
#
# Used for converting the right hand side of an assignment to a typed local or
# global and for converting the return value of a function call to the declared
# return type.
function convert_for_type_decl(ctx, srcref, ex, type, do_typeassert)
    # Use a slot to permit union-splitting this in inference
    tmp = new_local_binding(ctx, srcref, "tmp", is_always_defined=true)

    @ast ctx srcref [:block
        type_tmp := renumber_assigned_ssavalues(ctx, type)
        [:(=) tmp ex]
        [:if
            [:call "isa"::core tmp type_tmp]
            (::nothing)
            [:(=)
                tmp
                if do_typeassert
                    [:call
                        "typeassert"::core
                        [:call "convert"::top type_tmp tmp]
                        type_tmp
                    ]
                else
                    [:call "convert"::top type_tmp tmp]
                end
            ]
        ]
        tmp
    ]
end

# TODO: Avoid producing redundant calls to declare_global
function make_globaldecl(ctx, src_ex, mod, name, strong=false, type=nothing)
    decl = @ast ctx src_ex [:block
        [:call
            "declare_global"::core
            mod::value name::symbol strong::value
            type
        ]
        (::latestworld)
        (::nothing)
    ]
    ctx.toplevel_pure && return newleaf(decl, :tombstone)
    if !ctx.toplevel
        push!(ctx.toplevel_stmts, decl)
        newleaf(decl, :tombstone)
    else
        return decl
    end
end

function convert_global_assignment(ctx, ex, var, rhs0)
    binfo = get_binding(ctx, var)
    @jl_assert binfo.kind == :global ex var
    stmts = SyntaxList()
    decl = make_globaldecl(ctx, ex, binfo.mod, binfo.name, true)
    if head(decl) !== :tombstone
        push!(stmts, decl)
    end
    rhs1 = if is_simple_atom(ctx, rhs0)
        rhs0
    else
        tmp = ssavar(ctx, rhs0)
        push!(stmts, @ast ctx rhs0 [:(=) tmp rhs0])
        tmp
    end
    rhs = if binfo.is_const && isnothing(binfo.type)
        # const global assignments without a type declaration don't need us to
        # deal with the binding type at all.
        rhs1
    else
        type_var = ssavar(ctx, ex, "binding_type")
        push!(stmts, @ast ctx ex [:(=)
            type_var
            [:call
                "get_binding_type"::core
                binfo.mod::value
                binfo.name::symbol
            ]
        ])
        do_typeassert = false # Global assignment type checking is done by the runtime
        convert_for_type_decl(ctx, ex, rhs1, type_var, do_typeassert)
    end
    push!(stmts, @ast ctx ex [:(=) var rhs])
    @ast ctx ex [:block
        stmts...
        rhs1
    ]
end

# Convert assignment to a closed variable to a `setfield!` call and generate
# `convert` calls for variables with declared types.
#
# When doing this, the original value needs to be preserved, to ensure the
# expression `a=b` always returns exactly `b`.
function convert_assignment(ctx, ex)
    var = ex[1]
    rhs0 = _convert_closures(ctx, ex[2])
    if head(var) == :placeholder
        return @ast ctx ex [:(=) var rhs0]
    end
    @jl_assert head(var) == :bindingid ex
    binfo = get_binding(ctx, var)
    if binfo.kind == :global
        convert_global_assignment(ctx, ex, var, rhs0)
    else
        @jl_assert binfo.kind in (:local, :argument, :typevar) ex
        boxed = is_boxed(binfo)
        type = convert_declared_type(ctx, binfo)
        if isnothing(type) && !boxed
            @ast ctx ex [:(=) var rhs0]
        else
            # Typed local
            tmp_rhs0 = ssavar(ctx, rhs0)
            rhs = isnothing(type) ? tmp_rhs0 :
                convert_for_type_decl(ctx, ex, tmp_rhs0, type, true)
            assignment = if boxed
                @ast ctx ex [:call
                    "setfield!"::core
                    is_self_captured(ctx, var) ? captured_var_access(ctx, var) : var
                    "contents"::symbol
                    rhs
                ]
            else
                @ast ctx ex [:(=) var rhs]
            end
            @ast ctx ex [:block
                [:(=) tmp_rhs0 rhs0]
                assignment
                tmp_rhs0
            ]
        end
    end
end

# The signature of an inner function is evaluated in the top-level thunk, so it can't
# use the variables of the functions around it.  Throw if `b`, which is needed in the
# thunk, isn't one of the thunk's own variables `top`.
function check_signature_variable(top::LambdaBindings, srcref, b::BindingInfo)
    if b.kind in (:local, :argument) && !b.is_ssa && b.lambda_id != top.scope_id
        throw(LoweringError(srcref, "$(_var_str(b.kind)) `$(b.name)` cannot be used in \
                                     the signature of an inner function"))
    end
end

# Compute fields for a closure type, one field for each captured variable.
function closure_type_fields(ctx, srcref, closure_binds, is_opaque)
    capt_locals = Set{IdTag}()
    capt_sp = Set{IdTag}()
    add_capt(id) = push!(
        get_binding(ctx, id).kind !== :static_parameter || is_opaque ?
            capt_locals : capt_sp, id)
    for lambda_bindings in closure_binds.lambdas
        for (id, is_capt) in lambda_bindings.locals_capt
            is_capt && add_capt(id)
        end
    end
    foreach(add_capt, closure_binds.capt_sp)

    field_syms = SyntaxList()
    if is_opaque
        field_orig_bindings = sort!(collect(capt_locals))
        # For opaque closures we don't try to generate sensible names for the
        # fields as there's no closure type to generate.
        for i in eachindex(field_orig_bindings)
            push!(field_syms, @ast ctx srcref i::value)
        end
    else
        field_names = Dict{String,IdTag}()
        for id in sort!(collect(capt_locals))
            binfo = get_binding(ctx, id)
            # We name each field of the closure after the variable which was closed
            # over, for clarity. Adding a suffix can be necessary when collisions
            # occur due to macro expansion and generated bindings
            name0 = binfo.name
            name = name0
            i = 1
            while haskey(field_names, name)
                name = "$name0#$i"
                i += 1
            end
            field_names[name] = id
        end
        field_orig_bindings = Vector{IdTag}()
        for (name,id) in sort!(collect(field_names))
            push!(field_syms, @ast ctx srcref name::symbol)
            push!(field_orig_bindings, id)
        end
    end
    field_inds = Dict{IdTag,Int}()
    field_is_box = Vector{Bool}()
    for (i,id) in enumerate(field_orig_bindings)
        ctx.lifted &&
            check_signature_variable(ctx.top_bindings, srcref, get_binding(ctx, id))
        push!(field_is_box, is_boxed(ctx, id))
        field_inds[id] = i
    end
    capt_sp2 = SyntaxList()
    for sp in sort!(collect(capt_sp))
        push!(capt_sp2, binding_ex(ctx, sp))
    end

    return field_syms, field_orig_bindings, field_inds, field_is_box, capt_sp2
end

# No box needed for:
# - non-captured vars
# - static params (can't be reassigned)
# - any local our optimizations have determined to be unboxed
function is_boxed(binfo::BindingInfo)
    binfo.kind === :static_parameter && return false
    binfo.kind === :typevar && return false
    binfo.unboxed && return false
    binfo.kind === :argument && !binfo.is_assigned && return false
    return binfo.is_captured
end

function is_boxed(ctx, x)
    is_boxed(get_binding(ctx, x))
end

# An argument keeps the value which was passed until it's first assigned, also if
# the function body declares its type, as in `x::T = x`.  So reading its box gives
# a value of either the type of the passed value or the declared type.  The latter
# may not be known yet before the assignment, so `get_box_contents` checks for the
# former first.  It's in a variable that is captured by every lambda which captures
# the argument, and which doesn't specialize closures on it for a `@nospecialize`d
# argument.
function add_passed_types!(ctx::VariableAnalysisContext)
    for i in 1:length(ctx.bindings.info)
        b = get_binding(ctx, i)
        b.kind === :argument && !isnothing(b.type) && is_boxed(b) || continue
        type_b = _new_binding(ctx.bindings, binding_ex(ctx, b), "typeof($(b.name))",
                              :local; lambda_id=b.lambda_id, is_internal=true,
                              unboxed=true, is_read=true, is_assigned=true,
                              is_assigned_once=true, is_captured=true,
                              is_always_defined=true,
                              is_nospecialize=b.is_nospecialize)
        b.passed_type = binding_ex(ctx, type_b)
        for s in ctx.scopes
            locals_capt = s.locals_capt
            if !isnothing(locals_capt) && haskey(locals_capt, b.id)
                locals_capt[type_b.id] = locals_capt[b.id]
            end
        end
    end
end

# Is a field in the closure argument `self`.  Exception: non-OC sparams are type
# params to the `self` type, and are rewritten later in linearization.
function is_self_captured(ctx, x)
    b = get_binding(ctx, x)
    out = get(current_lambda_bindings(ctx).locals_capt, b.id, false)
    if out && (b.kind === :static_parameter || b.kind === :typevar)
        ctx.capture_rewriting isa ClosureInfo &&
            haskey(ctx.capture_rewriting.field_inds, b.id)
    else
        out
    end
end

# The operands of `static_eval` and `foreignsymbol` are evaluated outside of the
# method that contains them, without its local variables.  Return a binding in
# `ex` that has no value there, or `nothing`.
function static_eval_disallowed_binding(ctx, ex)
    if head(ex) === :bindingid
        b = get_binding(ctx, ex)
        allowed = if b.kind === :global
            true
        elseif ctx.lifted
            # Not in a method body.  A static parameter is a typevar here.
            false
        elseif is_self_captured(ctx, ex)
            # `replace_captured_locals` puts the value of a capture into a global
            # method, which is of no use if it is a box.  In a closure, the
            # capture is a field.
            !(ctx.capture_rewriting isa ClosureInfo) && !is_boxed(b)
        else
            b.kind === :static_parameter
        end
        return allowed ? nothing : ex
    elseif !is_leaf(ex) && !is_quoted(ex)
        for e in children(ex)
            r = static_eval_disallowed_binding(ctx, e)
            isnothing(r) || return r
        end
    end
    return nothing
end

# Should comply with whatever `jl_demangle_typename` expects
function closure_type_name(ctx, ck)
    stack = ctx.closure_bindings[ck].name_stack
    counter() = module_unique_name(ctx.mod, first(stack))
    self = last(stack)
    # This should probably be a stack of identifiers instead of strings so
    # is_internal works.  Hygiene likely doesn't matter here.
    base = self == "#anon#" || self == "#->#" ? "#" * counter() :
        startswith(self, '#') ? self : "#" * self
    name_str = string(base, "#", counter())
end

function convert_local_function_decl(ctx, ex)
    ck = closure_key(ctx, ex[1])
    if haskey(ctx.closure_infos, ck) || is_redundant_function_decl(ctx, ck, ex)
        return @ast ctx ex (::tombstone)
    end

    closure_binds = ctx.closure_bindings[ck]
    field_syms, field_orig_bindings, field_inds, field_is_box, capt_sp =
        closure_type_fields(ctx, ex, closure_binds, false)
    name_str = closure_type_name(ctx, ck)
    global_clstruct = new_global_binding(ctx, ex, name_str, ctx.mod)
    sp_syms = mapsyntax(sp->newleaf(sp, :symbol,
                                    get_binding(ctx, syntax_id(sp)).name),
                        capt_sp)
    for sp in capt_sp
        # The typevar of a static parameter of a global method in a loop is created
        # in the loop, but this closure's type and methods are defined in front of
        # it (`toplevel_stmts`).  The `:method` case in `_convert_closures` has
        # removed that typevar from `sp_typevars`, so create another one here.  The
        # bounds can use variables of the loop, so leave them out; a method of the
        # closure can then be less specific than outside of a loop.
        get!(ctx.sp_typevars, syntax_id(sp)) do
            tv = ssavar(ctx, sp)
            push!(ctx.toplevel_stmts, @ast ctx sp [:(=) tv [:call
                "TypeVar"::core get_binding(ctx, sp).name::symbol]])
            syntax_id(tv)
        end
    end
    field_is_nospec = Bool[
        !boxed && !is_self_captured(ctx, binding_ex(ctx, id)) &&
            is_nospecialize_arg(current_lambda_bindings(ctx), get_binding(ctx, id))
        for (id, boxed) in zip(field_orig_bindings, field_is_box)]
    nospec_arg = !any(field_is_nospec) ? nothing :
        @ast ctx ex [:call "svec"::core [f::value for f in field_is_nospec]...]
    define_clstruct = type_ex = @ast ctx ex [:call
        "eval_closure_type"::core
        ctx.mod::value
        name_str::symbol
        [:call "svec"::core sp_syms...]
        [:call "svec"::core field_syms...]
        [:call "svec"::core [f::value for f in field_is_box]...]
        nospec_arg
    ]
    if !ctx.toplevel
        push!(ctx.toplevel_stmts, define_clstruct)
        push!(ctx.toplevel_stmts, @ast ctx ex (::latestworld_if_toplevel))
        define_clstruct = nothing
    end
    is_global_kw_body = numchildren(ex) == 2 && ex[2].value::Bool
    ctx.closure_infos[ck] =
        ClosureInfo(ck, global_clstruct, field_syms, field_inds, capt_sp,
                    is_global_kw_body)
    type_params = mapsyntax(capt_sp) do sp
        is_self_captured(ctx, sp) ? captured_var_access(ctx, sp) : sp
    end
    # A captured variable may come from the signature of a method which is evaluated
    # after this: at top level any method of the function, in a loop there one that
    # follows the loop.  But the closure needs the variable's box now, so declare the
    # variable here, or in `toplevel_stmts` if the methods go there as well, e.g. in
    # front of the loop.  If a function around this captures the variable, it already
    # has the box.
    early_decls = SyntaxList()
    for id in field_orig_bindings
        if get_binding(ctx, id).is_signature_local && !(id in ctx.declared_locals) &&
                !is_self_captured(ctx, binding_ex(ctx, id))
            decl = @ast ctx ex [:local binding_ex(ctx, id)]
            push!(ctx.toplevel ? early_decls : ctx.toplevel_stmts,
                  _convert_closures(ctx, decl))
            push!(ctx.early_locals, id)
        end
    end
    init_closure_args = SyntaxList()
    for (id, boxed, nospec) in zip(field_orig_bindings, field_is_box, field_is_nospec)
        field_val = binding_ex(ctx, id)
        if is_self_captured(ctx, field_val)
            # Access from outer closure if necessary but do not
            # unbox to feed into the inner nested closure.
            field_val = captured_var_access(ctx, field_val)
        elseif get_binding(ctx, id).kind === :local && !(id in ctx.declared_locals)
            # The variable's scope comes later, e.g. one with another method that
            # captures it.  So the variable is not always defined, even if it is
            # within that scope.  The error should point to this closure, not there.
            get_binding(ctx, id).is_always_defined = false
            field_val = newleaf(ex, :bindingid, id)
        end
        push!(init_closure_args, field_val)
        if !boxed && !nospec
            push!(type_params, @ast ctx ex [:call
                  "_typeof_captured_variable"::core
                  field_val])
        end
    end
    ctx.closure_structs[ck] = clstruct = ssavar(ctx, ex[1])
    @ast ctx ex [:block
        early_decls...
        define_clstruct
        (::latestworld_if_toplevel)
        closure_type := if isempty(type_params)
            global_clstruct
        else
            [:call "apply_type"::core global_clstruct type_params...]
        end
        [:(=) clstruct [:new closure_type init_closure_args...]]
        (::tombstone)
    ]
end

# We want to change the order of children as little as necessary to get all
# top-level-only forms out to top level (extra movement is hard to reason about,
# as there is currently a somewhat brittle ordering of forms enforced by
# desugaring).  For top-level `st`, this means setting up a new `toplevel_stmts`
# catcher for all children of `st` to add to.  Otherwise, expressions use their
# parent's catcher.  An exception to "as little as necessary" is made for loops
# for performance reasons: the types and methods of closures are lifted out of a
# top-level loop.  Methods of global functions stay in the loop, together with those
# of their keyword body functions, whose signatures contain the same types.
function map_cl_convert(ctx::ClosureConversionCtx, ex)
    if !ctx.toplevel
        mapchildren(e->_convert_closures(ctx, e), ex)
    elseif head(ex) === :_while || head(ex) === :_do_while
        # Code that is moved (a signature) can use functions of the loop around it
        loop_functions = ctx.moved ? ctx.loop_functions : Dict{IdTag,SyntaxTree}()
        loop_ctx = ClosureConversionCtx(
            ctx.bindings, ctx.mod,
            ctx.closure_bindings, ctx.capture_rewriting, ctx.top_bindings,
            ctx.lambda_bindings, ctx.sp_typevars, false, ctx.lifted,
            ctx.toplevel_pure, ctx.toplevel_stmts, ctx.closure_infos,
            ctx.closure_structs, ctx.moved, loop_functions,
            ctx.declared_locals, ctx.early_locals, ctx.types_in_conversion)
        mapchildren(e->_convert_closures(loop_ctx, e), ex)
    else
        toplevel_stmts = SyntaxList()
        ctx2 = ClosureConversionCtx(
            ctx.bindings, ctx.mod,
            ctx.closure_bindings, ctx.capture_rewriting, ctx.top_bindings,
            ctx.lambda_bindings, ctx.sp_typevars, true, ctx.lifted,
            ctx.toplevel_pure, toplevel_stmts, ctx.closure_infos,
            ctx.closure_structs, ctx.moved, ctx.loop_functions,
            ctx.declared_locals, ctx.early_locals, ctx.types_in_conversion)
        res = mapchildren(e->_convert_closures(ctx2, e), ex)
        if isempty(toplevel_stmts)
            res
        else
            @ast ctx ex [:block [:lifted toplevel_stmts...] res]
        end
    end
end

function _convert_closures(ctx::ClosureConversionCtx, ex)
    k = head(ex)
    if k == :bindingid
        b = get_binding(ctx, ex)
        if ctx.lifted && haskey(ctx.sp_typevars, b.id)
            binding_ex(ctx, ctx.sp_typevars[b.id])
        else
            if ctx.moved && b.kind === :global
                # If this is a function that the loop declares, `ex` is evaluated before
                # that declaration, so declare it in front of the loop, too.  It then
                # exists even if the loop has no iterations, so this isn't done for the
                # other functions of the loop.
                decl = pop!(ctx.loop_functions, b.id, nothing)
                isnothing(decl) || push!(ctx.toplevel_stmts, decl)
            end
            access = is_self_captured(ctx, ex) ? captured_var_access(ctx, ex) : ex
            is_boxed(ctx, ex) ? get_box_contents(ctx, ex, access) : access
        end
    elseif is_leaf(ex) || k == :inert || k == :syntaxinert
        ex
    elseif k == :(=)
        convert_assignment(ctx, ex)
    elseif k == :static_eval || k == :foreignsymbol
        badvar = static_eval_disallowed_binding(ctx, ex[1])
        if !isnothing(badvar)
            default = k == :foreignsymbol ?
                "function name and library expression" : "syntax"
            name_hint = getmeta(ex, :name_hint, default)::String
            throw(LoweringError(badvar, "$(name_hint) cannot reference local variable"))
        end
        map_cl_convert(ctx, ex)
    elseif k == :isdefined
        if head(ex[1]) === :static_parameter
            ex
        elseif (b = get_binding(ctx, ex[1]); b.kind === :global)
            @ast ctx ex [:call "isdefinedglobal"::core b.mod::value b.name::symbol]
        elseif !b.is_captured
            ex
        elseif is_boxed(b)
            access = is_self_captured(ctx, ex[1]) ? captured_var_access(ctx, ex[1]) : ex[1]
            @ast ctx ex [:call "isdefined"::core access "contents"::symbol]
        elseif b.is_always_defined || is_self_captured(ctx, ex[1])
            @ast ctx ex true::value
        else
            ex
        end
    elseif k == :decl
        @jl_assert head(ex[1]) == :bindingid ex
        binfo = get_binding(ctx, ex[1])
        if binfo.kind == :global
            # flisp has this, but our :assert handling is in a previous pass
            # [:assert "toplevel_only"::symbol [:syntaxinert ex]]
            # `make_globaldecl` moves this if it isn't at top level
            ctx2 = ClosureConversionCtx(
                ctx.bindings, ctx.mod,
                ctx.closure_bindings, ctx.capture_rewriting, ctx.top_bindings,
                ctx.lambda_bindings, ctx.sp_typevars, ctx.toplevel, ctx.lifted,
                ctx.toplevel_pure, ctx.toplevel_stmts, ctx.closure_infos,
                ctx.closure_structs, ctx.moved || !ctx.toplevel, ctx.loop_functions,
                ctx.declared_locals, ctx.early_locals, ctx.types_in_conversion)
            make_globaldecl(ctx, ex, binfo.mod, binfo.name, true, _convert_closures(ctx2, ex[2]))
        else
            newleaf(ex, :tombstone)
        end
    elseif k == :global
        # Leftover `global` forms become weak globals.
        mod, name = if head(ex[1]) == :bindingid
            binfo = get_binding(ctx, ex[1])
            @jl_assert binfo.kind == :global ex
            binfo.mod, binfo.name
        else
            # See note about using eval on Expr(:global/:const, GlobalRef(...))
            @jl_assert ex[1].value isa GlobalRef ex[1]
            ex[1].value.mod, String(ex[1].value.name)
        end
        @ast ctx ex [:unused_only make_globaldecl(ctx, ex, mod, name, false)]
    elseif k == :local && syntax_id(ex[1]) in ctx.early_locals
        # Done already by `convert_local_function_decl`
        delete!(ctx.early_locals, syntax_id(ex[1]))
        newleaf(ex, :tombstone)
    elseif k == :local
        var = ex[1]
        binfo = get_binding(ctx, var)
        push!(ctx.declared_locals, binfo.id)
        if is_boxed(binfo)
            @ast ctx ex [:(=) var [:call "Box"::core]]
        elseif !binfo.is_always_defined
            @ast ctx ex [:newvar var]
        else
            newleaf(ex, :tombstone)
        end
    elseif k == :lambda || k == :toplevel_lambda || k == :generated_lambda
        @jl_assert false (ex, "lambda should be at top level or in `method`")
    elseif k == :function_decl
        func_name = ex[1]
        @jl_assert head(func_name) == :bindingid ex
        if haskey(ctx.closure_bindings, closure_key(ctx, func_name))
            convert_local_function_decl(ctx, ex)
        else
            decl = @ast ctx ex [:method func_name]
            # If this top-level expression also defines `func_name` as a constant, that
            # can be a type `A`.  A function `A` that is declared in front of the loop
            # would then give the moved methods the signature `typeof(A)` of that
            # function, and calls of the type's constructor would fail.
            if !ctx.toplevel && !get_binding(ctx, func_name).is_const
                ctx.loop_functions[syntax_id(func_name)] = decl
            end
            @ast ctx ex [:block decl (::tombstone)]
        end
    elseif k == :method
        @jl_assert ctx.lifted ex
        # The method sp svec needs every sp the body and sig capture
        cr = ctx.capture_rewriting
        sp_ids = IdTag[syntax_id(c) for c in children(ex[3][3])]
        if cr isa ClosureInfo
            append!(sp_ids, syntax_id(sp) for sp in cr.capt_sp)
        end
        sort!(sp_ids)
        sps = SyntaxList()
        for id in sp_ids
            push!(sps, binding_ex(ctx, id))
        end
        tvs = mapsyntax(c->binding_ex(ctx, ctx.sp_typevars[syntax_id(c)]), sps)

        # rm method table argument if it's a closure id, since it's unnecessary
        # and requires the `(= id (new ...))` call to be lifted above the
        # method.  flisp might be messing up overlays when it does this, since
        # it removes all locals, not just closure ids.
        mtable = head(ex[1]) === :bindingid &&
            haskey(ctx.closure_bindings, closure_key(ctx, ex[1])) ?
            @ast(ctx, ex[1], (::nothing)) : _convert_closures(ctx, ex[1])
        sig = _convert_closures(ctx, ex[2])
        if !ctx.toplevel && (isnothing(cr) || cr.is_global_kw_body)
            # A method that stays in a loop does so with its typevars, but the
            # methods of the closures in its body are lifted out of the loop
            # (see `map_cl_convert`), so they can't use these typevars.
            foreach(sp->delete!(ctx.sp_typevars, syntax_id(sp)), sps)
        end
        @ast ctx ex [:method
            mtable
            [:call "svec"::core
                sig
                [:call "svec"::core tvs...]
                (::sourcelocation)]
            closure_convert_lambda(ctx, ex[3], sps)
        ]
    elseif k == :function_type
        func_name = ex[1]
        if head(func_name) == :bindingid && get_binding(ctx, func_name).kind === :local
            ck = closure_key(ctx, ex[1])
            @jl_assert(haskey(ctx.closure_infos, ck),
                       (ex, "function_type of local without known closure type"))
            ci = ctx.closure_infos[ck]
            if isempty(ci.capt_sp) || ci !== ctx.capture_rewriting
                ci.type_name
            else
                # flisp: fix-function-arg-type
                tvs = mapsyntax(
                    sp->binding_ex(ctx, ctx.sp_typevars[syntax_id(sp)]),
                    ci.capt_sp)
                @ast ctx ex [:call "apply_type"::core ci.type_name tvs...]
            end
        else
            @ast ctx ex [:call TypeEqOf::core _convert_closures(ctx, func_name)]
        end
    elseif k == :method_defs
        name = ex[1]
        is_closure = head(name) == :bindingid && get_binding(ctx, name).kind === :local
        cap_rewrite = is_closure ? ctx.closure_infos[closure_key(ctx, name)] : nothing
        # The methods of a local function are moved to top level, but not those of the
        # keyword body function of a global function, which stay with its methods.
        is_lifted = is_closure && !cap_rewrite.is_global_kw_body
        # The signature of a lifted method is evaluated at top level (see below), so a
        # method defined in it can stay in place, after the variables that it uses.
        ctx2 = ClosureConversionCtx(
            ctx.bindings, ctx.mod,
            ctx.closure_bindings, cap_rewrite,
            ctx.top_bindings, ctx.lambda_bindings, ctx.sp_typevars,
            ctx.toplevel || is_lifted, true, ctx.toplevel_pure, ctx.toplevel_stmts,
            ctx.closure_infos, ctx.closure_structs,
            ctx.moved || is_lifted && !ctx.toplevel, ctx.loop_functions,
            ctx.declared_locals, ctx.early_locals, ctx.types_in_conversion)
        tvs = map_cl_convert(ctx2, ex[2])
        assign_fname = !is_closure ? nothing : let ck = closure_key(ctx, name)
            cl_ssa = get(ctx.closure_structs, ck, nothing)
            if cl_ssa === nothing
                nothing
            else
                delete!(ctx.closure_structs, ck)
                convert_assignment(ctx, @ast ctx ex [:(=) name cl_ssa])
            end
        end
        if is_lifted && !ctx.toplevel
            push!(ctx2.toplevel_stmts, tvs)
            push!(ctx2.toplevel_stmts, map_cl_convert(ctx2, ex[3]))
            @ast ctx ex [:block assign_fname (::tombstone)]
        else
            @ast ctx ex [:block tvs map_cl_convert(ctx2, ex[3]) assign_fname]
        end
    elseif k == :no_method_defs
        name = ex[1]
        if head(name) == :bindingid && get_binding(ctx, name).kind === :local
            ck = closure_key(ctx, name)
            cl_ssa = get(ctx.closure_structs, ck, nothing)
            if cl_ssa === nothing
                # `f` may not be defined yet
                @ast ctx ex [:removable (::nothing)]
            else
                delete!(ctx.closure_structs, ck)
                convert_assignment(ctx, @ast ctx ex [:(=) name cl_ssa])
            end
        else
            @ast ctx ex [:removable name]
        end
    elseif k == :_opaque_closure
        ck = closure_key(ctx, ex[1])
        closure_binds = ctx.closure_bindings[ck]
        field_syms, field_orig_bindings, field_inds, _field_is_box, capt_sp =
            closure_type_fields(ctx, ex, closure_binds, true)

        capture_rewrites = ClosureInfo(
            ck, ex #=unused=#, field_syms, field_inds, capt_sp, false)
        # Collect the top-level code from the lambda here.  `map_cl_convert` does it for
        # other expressions, but isn't called for an opaque closure.
        toplevel_stmts = ctx.toplevel ? SyntaxList() : ctx.toplevel_stmts
        ctx2 = ClosureConversionCtx(
            ctx.bindings, ctx.mod,
            ctx.closure_bindings, capture_rewrites, ctx.top_bindings,
            ctx.lambda_bindings, ctx.sp_typevars, false, false,
            ctx.toplevel_pure, toplevel_stmts, ctx.closure_infos,
            ctx.closure_structs, false, ctx.loop_functions,
            ctx.declared_locals, ctx.early_locals, ctx.types_in_conversion)
        argt = _convert_closures(ctx, ex[2])
        rt_lb = _convert_closures(ctx, ex[3])
        rt_ub = _convert_closures(ctx, ex[4])

        init_closure_args = SyntaxList()
        for id in field_orig_bindings
            init_arg = binding_ex(ctx, id)
            if is_self_captured(ctx, init_arg)
                init_arg = captured_var_access(ctx, init_arg)
            end
            push!(init_closure_args, init_arg)
        end
        oc = @ast ctx ex [:new_opaque_closure
            argt # arg type tuple
            rt_lb # return_lower_bound
            rt_ub # return_upper_bound
            ex[5] # allow_partial
            [:opaque_closure_method
                (::nothing)
                ex[6] # nargs
                ex[7] # is_va
                ex[8] # functionloc
                closure_convert_lambda(ctx2, ex[9], SyntaxList())
            ]
            init_closure_args...
        ]
        ctx.toplevel ? @ast(ctx, ex, [:block [:lifted toplevel_stmts...] oc]) : oc
    else
        map_cl_convert(ctx, ex)
    end
end

function closure_convert_lambda(ctx, ex, sps)
    k = head(ex)
    @jl_assert k === :lambda || k === :toplevel_lambda || k === :generated_lambda ex
    lbs = lambda_bindings(ex[1])
    interpolations = nothing
    if isnothing(ctx.capture_rewriting)
        # Global method which may capture locals
        interpolations = SyntaxList()
        cap_rewrite = interpolations
    else
        cap_rewrite = ctx.capture_rewriting
    end
    ctx2 = ClosureConversionCtx(
        ctx.bindings, ctx.mod,
        ctx.closure_bindings, cap_rewrite, ctx.top_bindings,
        lbs, ctx.sp_typevars,
        k === :toplevel_lambda, k === :toplevel_lambda,
        ctx.toplevel_pure && k == :generated_lambda,
        ctx.toplevel_stmts, ctx.closure_infos, ctx.closure_structs,
        false, ctx.loop_functions, ctx.declared_locals, ctx.early_locals,
        ctx.types_in_conversion)
    lambda_children = SyntaxList()
    push!(lambda_children, ex[1])
    push!(lambda_children, ex[2])
    push!(lambda_children, @ast ctx ex[3] [:block sps...])

    # Add box initializations for arguments which are captured by an inner lambda
    body_stmts = SyntaxList()
    for arg in children(ex[2])
        head(arg) != :placeholder || continue
        if is_boxed(ctx, arg)
            passed_type = get_binding(ctx, arg).passed_type
            if !isnothing(passed_type)
                # Defined from here on, and `@nospecialize` without arguments covers it too
                type_b = get_binding(ctx, passed_type)
                push!(ctx.declared_locals, type_b.id)
                type_b.is_nospecialize = is_nospecialize_arg(lbs, get_binding(ctx, arg))
                push!(body_stmts, @ast ctx arg [:(=)
                    passed_type
                    [:call "typeof"::core arg]
                ])
            end
            push!(body_stmts, @ast ctx arg [:(=)
                arg
                [:call "Box"::core arg]
            ])
        end
    end
    # Convert body.
    input_body_stmts = head(ex[4]) != :block ? ex[4:4] : ex[4][1:end]
    for e in input_body_stmts
        push!(body_stmts, _convert_closures(ctx2, e))
    end
    push!(lambda_children, @ast ctx2 ex[4] [:block body_stmts...])

    lam = @mknode(ex; children=lambda_children)
    if !isnothing(interpolations) && !isempty(interpolations)
        @ast ctx ex [:call
            "replace_captured_locals"::core
            lam
            [:call
                "svec"::core
                interpolations...
            ]
        ]
    else
        lam
    end
end


"""
For each local function decl with closure key `ck`, we:
1. Declare the closure type, populating `closure_infos[ck]`
2. Define all methods
3. Instantiate the closure with `new`, storing it in `closure_structs[ck]`, and
   assigning this to the function name

Also in this pass:
* Deal with typed variables (:decl) and their assignments
* Deal with const and non-const global assignments
* Lower variables captured by closures into boxes, etc, as necessary

Invariants:
* This pass must not introduce new :identifier - only :bindingid
* Any new binding IDs must be added to the enclosing lambda locals
"""
@fzone "JL: closures" function convert_closures(
    ctx::VariableAnalysisContext, ex::SyntaxTree
)
    # TODO: ctx.mod is used instead of syntax_module(ex) beyond this point,
    # which is dubious
    add_passed_types!(ctx)
    lbs = lambda_bindings(ex[1])
    ctx_out = ClosureConversionCtx(ctx.bindings, ctx.layer.mod,
                                   ctx.closure_bindings, nothing,
                                   lbs, lbs, ctx.sp_typevars,
                                   false, true, true, SyntaxList(),
                                   Dict{ClosureKey,ClosureInfo}(),
                                   Dict{ClosureKey,SyntaxTree}(),
                                   false, Dict{IdTag,SyntaxTree}(),
                                   Set{IdTag}(), Set{IdTag}(), Set{IdTag}())
    ex_out = closure_convert_lambda(ctx_out, ex, children(ex[3]))
    if !isempty(ctx_out.toplevel_stmts)
        throw(LoweringError(first(ctx_out.toplevel_stmts), "top level code was found outside any top level context. `@generated` functions may not contain closures, including `do` syntax and generators/comprehension"))
    end
    ctx_out, flatten_blocks(ex_out)
end

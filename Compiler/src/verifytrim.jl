# This file is a part of Julia. License is MIT: https://julialang.org/license

import ..Compiler: NativeInterpreter, argtypes_to_type, compileable_specialization_for_call,
    threads_deferred_call_type, is_threads_call_def, foreign_library_type, _libdl_dlopen, _compileable_methods, method_table,
    partition_owner, partition_rt, globalref_leaf_partition, instanceof_tfunc

using ..Compiler:
     # operators
     !, !=, !==, %, -, +, :, <, <=, ==, =>, >, >=, ^, ∈, ∉,
     # types
     Array, Builtin, Callable, Cint, CodeInfo, CodeInstance, Csize_t, Exception,
     GenericMemory, GlobalRef, IdDict, IdSet, IntrinsicFunction, Method, MethodInstance,
     NamedTuple, Pair, PhiCNode, PhiNode, PiNode, QuoteNode, SSAValue, SimpleVector, String,
     Tuple, VarState, Vector,
     # functions
     argextype, argextype_widened, empty!, error, get, get_ci_mi, get_world_counter, getglobal, getindex, getproperty,
     hasintersect, haskey, in, isdefinedglobal, isdispatchelem, isempty, isexpr, iterate, length, map!, max,
     pop!, popfirst!, push!, pushfirst!, reinterpret, reverse!, reverse, setindex!,
     setproperty!, similar, singleton_type, sptypes_from_meth_instance, sp_type_rewrap,
     unsafe_pointer_to_objref, isconcretetype,
     # misc
     @nospecialize, @assert, C_NULL
using ..IRShow: LineInfoNode, print, show, println, append_scopes!, IOContext, IO, normalize_method_name, is_expected_union
using ..Base: Base, sourceinfo_slotnames, printstyled
using ..Base.StackTraces: StackFrame

## declarations ##

struct CallMissing <: Exception
    codeinst::CodeInstance
    codeinfo::CodeInfo
    sptypes::Vector{VarState}
    stmtidx::Int
    desc::String
end

struct CCallableMissing <: Exception
    rt
    sig
    desc
end

const ParentMap = IdDict{CodeInstance,Tuple{CodeInstance,Int}}
const ErrorList = Vector{Pair{Bool,Any}} # severity => exception

const runtime_functions = Symbol[
    # a denylist of any runtime functions which someone might ccall which can call jl_apply or access reflection state
    # which might not be captured by the trim output
    :jl_apply,
]

# Check if a type is "stable" - uses same classification as code_warntype
function is_type_stable(@nospecialize(typ))
    typ isa Core.Const && return true
    typ === Union{} && return false
    typ == Core.Box && return false
    typ isa Union && return is_expected_union(typ)
    return isdispatchelem(typ)
end

# Color printing for types - same colors as code_warntype:
# - red bold: unstable/abstract types
# - yellow: expected unions (small unions of concrete types)
# - light_black: stable concrete types
function print_type_colored(io::IO, @nospecialize(typ))
    color = get(io, :color, false)::Bool
    if !color
        print(io, typ)
    elseif typ === Union{}
        printstyled(io, typ; color=:red)
    elseif typ == Core.Box
        printstyled(io, typ; color=:red, bold=true)
    elseif typ isa Union && is_expected_union(typ)
        printstyled(io, typ; color=:yellow)
    elseif isdispatchelem(typ)
        printstyled(io, typ; color=:light_black)
    else
        printstyled(io, typ; color=:red, bold=true)
    end
end


# Print a value with optional stable coloring (light_black if stable)
function print_value(io::IO, @nospecialize(x), stable::Bool)
    stable ? printstyled(io, x; color=:light_black) : print(io, x)
end

# The optimizer rewrites global accesses to `Core.*_partition` builtins. Convert these back to
# the public form of the same access, so that they can be printed in terms of the source.
function unwrap_global_access(@nospecialize(stmt))
    if isexpr(stmt, :call)
        base = 1
    elseif isexpr(stmt, :invoke_modify)
        base = 2 # skip the CodeInstance
    else
        return stmt
    end
    length(stmt.args) > base || return stmt
    callee, target = stmt.args[base], stmt.args[base + 1]
    (callee isa GlobalRef && callee.mod === Core && target isa QuoteNode) || return stmt
    target = target.value
    if callee.name === :getglobal_partition
        target isa GlobalRef || return stmt
        order = stmt.args[end]
        # an ordinary read `M.x`
        order isa QuoteNode && order.value in (:unordered, :monotonic) && return target
        return Expr(:call, GlobalRef(Core, :getglobal), target.mod, QuoteNode(target.name), order)
    end
    target isa Core.BindingPartition || return stmt
    g = partition_owner(target).globalref
    if callee.name === :isdefinedglobal_partition
        return Expr(:call, GlobalRef(Core, :isdefinedglobal), g.mod, QuoteNode(g.name))
    end
    name = callee.name === :setglobal_partition ? :setglobal! :
           callee.name === :swapglobal_partition ? :swapglobal! :
           callee.name === :modifyglobal_partition ? :modifyglobal! :
           callee.name === :replaceglobal_partition ? :replaceglobal! :
           callee.name === :setglobalonce_partition ? :setglobalonce! :
           return stmt
    ex = Expr(:call, GlobalRef(Core, name), g.mod, QuoteNode(g.name))
    for i in (base + 2):length(stmt.args)
        push!(ex.args, stmt.args[i])
    end
    return ex
end

# Unwrap SSAValue and PiNode to get the underlying statement
function unwrap_stmt(codeinfo::CodeInfo, @nospecialize(stmt))
    while true
        if stmt isa SSAValue
            stmt = codeinfo.code[stmt.id]
            isexpr(stmt, :(=)) && (stmt = stmt.args[2])
        elseif stmt isa PiNode
            stmt = stmt.val
        else
            return unwrap_global_access(stmt)
        end
    end
end

# Convert Core.Argument to slot name symbol if available
function argument_name(codeinfo::CodeInfo, arg::Core.Argument)
    slotnames = codeinfo.slotnames
    if slotnames !== nothing && arg.n <= length(slotnames)
        return slotnames[arg.n]
    end
    return arg
end

const MAX_NESTING_DEPTH = 1

function is_call_expr(codeinfo::CodeInfo, @nospecialize(stmt))
    stmt = unwrap_stmt(codeinfo, stmt)
    return stmt isa Expr && stmt.head ∈ (:call, :invoke, :invoke_modify, :foreigncall, :foreignglobal, :new)
end

# The callee and arguments of a call-like statement, without the target of an `:invoke`
function call_args(stmt::Expr)
    startidx = stmt.head === :invoke || stmt.head === :invoke_modify ? 2 : 1
    return Any[stmt.args[i] for i in startidx:length(stmt.args)]
end

# The function that `stmt` calls, if it is a `:call` or `:invoke` of a known function
function called_function(codeinfo::CodeInfo, sptypes::Vector{VarState}, @nospecialize(stmt))
    (isexpr(stmt, :call) || isexpr(stmt, :invoke)) || return nothing
    args = call_args(stmt)
    isempty(args) && return nothing
    return singleton_type(argextype(args[1], codeinfo, sptypes))
end

is_self(codeinfo::CodeInfo, @nospecialize(stmt)) =
    stmt isa Core.Argument && argument_name(codeinfo, stmt) === Symbol("#self#")

# Match an access `x.name` and return `(x, name)`
function field_access(codeinfo::CodeInfo, sptypes::Vector{VarState}, @nospecialize(stmt))
    called_function(codeinfo, sptypes, stmt) === Core.getfield || return nothing
    args = call_args(stmt)
    length(args) >= 3 || return nothing
    name = argextype(args[3], codeinfo, sptypes)
    (name isa Core.Const && name.val isa Symbol) || return nothing
    if length(args) > 3
        # an explicit atomic ordering would be lost
        argextype_widened(args[4], codeinfo, sptypes) === Bool || return nothing
    end
    return (args[2], name.val)
end

# The names of a `NamedTuple` type, if they are known
function namedtuple_names(@nospecialize(typ))
    typ <: NamedTuple || return nothing
    typ = Base.unwrap_unionall(typ)
    typ isa DataType || return nothing
    names = typ.parameters[1]
    return names isa Tuple ? names : nothing
end

# An argument to print as `prefix * value::type * suffix`
struct PrintedArg
    prefix::String
    value::Any
    suffix::String
    PrintedArg(prefix::String, @nospecialize(value), suffix::String) = new(prefix, value, suffix)
end
PrintedArg(@nospecialize(value)) = PrintedArg("", value, "")

keyword_arg(name::Symbol, @nospecialize(value)) =
    PrintedArg(Base.string(Base.sprint(Base.show_sym, name), " = "), value, "")

# The entries of a `NamedTuple` as keyword arguments, or `nothing` if they are not known
function namedtuple_args(codeinfo::CodeInfo, sptypes::Vector{VarState}, @nospecialize(nt))
    typ = argextype(nt, codeinfo, sptypes)
    if typ isa Core.Const && typ.val isa NamedTuple
        return PrintedArg[keyword_arg(name, QuoteNode(val)) for (name, val) in Base.pairs(typ.val)]
    end
    stmt = unwrap_stmt(codeinfo, nt)
    return isexpr(stmt, :new) ? namedtuple_new_args(codeinfo, sptypes, stmt) : nothing
end

function namedtuple_new_args(codeinfo::CodeInfo, sptypes::Vector{VarState}, stmt::Expr)
    names = namedtuple_names(instanceof_tfunc(argextype(stmt.args[1], codeinfo, sptypes))[1])
    (names !== nothing && length(stmt.args) == length(names) + 1) || return nothing
    return PrintedArg[keyword_arg(names[i], stmt.args[i + 1]) for i in 1:length(names)]
end

# Print named functions, types and modules as themselves (`+`), and any other global as the
# binding that is accessed (`Main.x`)
function print_global(io::IO, partition::Core.BindingPartition, stable::Bool)
    typ = partition_rt(partition)
    if typ isa Core.Const
        val = typ.val
        if val isa Type || val isa Module ||
                (val isa Function && !Base.startswith(Base.string(Base.nameof(val)), '#'))
            return print_value(io, Base.repr(val), stable)
        end
    end
    return print_value(io, partition_owner(partition).globalref, stable)
end

function print_value(io::IO, codeinfo::CodeInfo, @nospecialize(stmt), stable::Bool)
    stmt = unwrap_stmt(codeinfo, stmt)
    if stmt isa GlobalRef
        print_global(io, globalref_leaf_partition(stmt, codeinfo), stable)
    elseif stmt isa Core.BindingPartition
        print_global(io, stmt, stable)
    elseif stmt isa Core.Argument
        print_value(io, argument_name(codeinfo, stmt), stable)
    elseif stmt isa QuoteNode
        print_value(io, Base.repr(stmt.value), stable)  # Show :symbol with colon
    elseif isexpr(stmt, :copyast)
        print_value(io, codeinfo, stmt.args[1], stable)
    elseif isexpr(stmt, :the_exception)
        print_value(io, "(caught exception)", stable)
    elseif isexpr(stmt, :new_opaque_closure)
        print_value(io, "@opaque(…)", stable)
    elseif stmt isa Expr || stmt isa PhiNode || stmt isa PhiCNode
        print_value(io, "(unknown intermediate)", stable) # has no equivalent in the source
    else
        print_value(io, Base.repr(stmt), stable)
    end
end

# Print value with type annotation: value::type
function print_typed(io::IO, codeinfo::CodeInfo, sptypes::Vector{VarState}, @nospecialize(stmt), stable::Bool;
                     depth::Int=0, indent::Int=0)
    typ = argextype_widened(stmt, codeinfo, sptypes)
    arg_stable = is_type_stable(typ)
    # Fold deeply nested stable calls
    if arg_stable && depth >= MAX_NESTING_DEPTH && is_call_expr(codeinfo, stmt) &&
            field_access(codeinfo, sptypes, unwrap_stmt(codeinfo, stmt)) === nothing
        printstyled(io, "(…)"; color=:light_black)
    else
        print_stmt_colored(io, codeinfo, sptypes, stmt; depth=depth, stable=arg_stable, indent=indent)
    end
    printstyled(io, "::"; color=:light_black)
    print_type_colored(io, typ)
end

function should_elide_type(@nospecialize(stmt), @nospecialize(typ))
    (stmt isa GlobalRef || stmt isa Core.BindingPartition) && isdispatchelem(typ) && return true
    stmt isa Callable && return true
    return false
end

# Print the object that is accessed by `x.name` or `x[i]`. The type is only omitted for named
# arguments, since the stacktrace already includes it.
function print_accessed(io::IO, codeinfo::CodeInfo, sptypes::Vector{VarState}, @nospecialize(obj);
                        depth::Int, indent::Int)
    stmt = unwrap_stmt(codeinfo, obj)
    if stmt isa Core.Argument && !is_self(codeinfo, stmt)
        print_value(io, codeinfo, stmt, false)
    else
        print(io, "(")
        print_typed(io, codeinfo, sptypes, obj, false; depth=depth+1, indent)
        print(io, ")")
    end
end

function print_index(io::IO, codeinfo::CodeInfo, @nospecialize(index))
    index = unwrap_stmt(codeinfo, index)
    print(io, "[")
    if index isa Core.Argument || index isa Int
        print_value(io, codeinfo, index, true)
    else
        print(io, "…")
    end
    print(io, "]")
end

# Print the array element that `Core.memoryrefget(ref, ...)` loads as `x[i]`
function print_memoryref_load(io::IO, codeinfo::CodeInfo, sptypes::Vector{VarState}, @nospecialize(ref);
                              depth::Int, indent::Int)
    index = nothing
    stmt = unwrap_stmt(codeinfo, ref)
    if called_function(codeinfo, sptypes, stmt) === Core.memoryrefnew
        args = call_args(stmt)
        if length(args) >= 3
            index = args[3]
            stmt = unwrap_stmt(codeinfo, args[2])
        end
    end
    access = field_access(codeinfo, sptypes, stmt)
    if access !== nothing && access[2] === :ref && argextype_widened(access[1], codeinfo, sptypes) <: Array
        print_accessed(io, codeinfo, sptypes, access[1]; depth, indent)
    else
        print(io, "(unknown intermediate)")
    end
    print_index(io, codeinfo, index)
end

# Print `args`, of which those from `kwstart` onwards are keyword arguments
function print_args(io::IO, codeinfo::CodeInfo, sptypes::Vector{VarState}, args::Vector{PrintedArg},
                    kwstart::Int, stable::Bool; depth::Int, indent::Int)
    use_multiline = false
    if !stable
        for arg in args
            is_type_stable(argextype_widened(arg.value, codeinfo, sptypes)) || (use_multiline = true)
        end
    end
    for i in 1:length(args)
        arg = args[i]
        i == kwstart ? print(io, ";") : i > 1 && print(io, ",")
        if use_multiline
            println(io)
            print(io, "  " ^ (indent + 1))
        elseif i > 1 || i == kwstart
            print(io, " ")
        end
        print(io, arg.prefix)
        print_typed(io, codeinfo, sptypes, arg.value, stable; depth=depth+1, indent=indent+1)
        print(io, arg.suffix)
    end
    use_multiline && (println(io); print(io, "  " ^ indent))
    print(io, ")")
end

function print_callee(io::IO, codeinfo::CodeInfo, sptypes::Vector{VarState}, @nospecialize(callee), stable::Bool;
                      depth::Int, indent::Int)
    if should_elide_type(unwrap_stmt(codeinfo, callee), argextype_widened(callee, codeinfo, sptypes))
        print_value(io, codeinfo, callee, stable)
    else
        print(io, "(")
        print_typed(io, codeinfo, sptypes, callee, stable; depth=depth+1, indent)
        print(io, ")")
    end
end

function print_foreign_target(io::IO, codeinfo::CodeInfo, sptypes::Vector{VarState}, @nospecialize(target), stable::Bool)
    if !isexpr(target, :tuple)
        print_value(io, codeinfo, target, stable) # a pointer
    elseif length(target.args) == 1
        print_value(io, codeinfo, target.args[1], stable)
    else
        print(io, "(")
        for i in 1:length(target.args)
            i > 1 && print(io, ", ")
            arg = target.args[i]
            if arg isa QuoteNode || arg isa String
                print_value(io, codeinfo, arg, stable)
            else
                print_typed(io, codeinfo, sptypes, arg, stable; depth=1)
            end
        end
        print(io, ")")
    end
end

# Print `:cfunction` as the equivalent `@cfunction`
function print_cfunction(io::IO, codeinfo::CodeInfo, sptypes::Vector{VarState}, stmt::Expr; indent::Int)
    _, f, rt, argtypes = stmt.args
    print(io, "@cfunction(")
    print_typed(io, codeinfo, sptypes, f, false; depth=1, indent)
    print(io, ", ", rt, ", (")
    for i in 1:length(argtypes)
        i > 1 && print(io, " ")
        print(io, argtypes[i], ",")
    end
    print(io, "))")
end

# Print a `:foreigncall` or `:foreignglobal` as the equivalent `ccall` or `cglobal`
function print_foreign(io::IO, codeinfo::CodeInfo, sptypes::Vector{VarState}, stmt::Expr, stable::Bool)
    is_ccall = stmt.head === :foreigncall
    print_value(io, is_ccall ? "ccall" : "cglobal", stable)
    print(io, "(")
    length(stmt.args) >= 1 && print_foreign_target(io, codeinfo, sptypes, stmt.args[1], stable)
    is_ccall && print(io, ", …")
    print(io, ")")
end

# Print the field access `obj.name`
function print_field_access(io::IO, codeinfo::CodeInfo, sptypes::Vector{VarState}, @nospecialize(obj), name::Symbol,
                            stable::Bool; depth::Int, indent::Int)
    # a field of a closure is a variable that it captures
    if !is_self(codeinfo, unwrap_stmt(codeinfo, obj))
        print_accessed(io, codeinfo, sptypes, obj; depth, indent)
        print(io, ".")
    end
    print_value(io, Base.sprint(Base.show_sym, name), stable)
end

# Print `Core.apply_type(T, params...)` as `T{params...}`
function print_apply_type(io::IO, codeinfo::CodeInfo, sptypes::Vector{VarState}, args::Vector{Any}, stable::Bool;
                          depth::Int, indent::Int)
    print_value(io, codeinfo, args[2], stable)
    print(io, "{")
    for i in 3:length(args)
        i > 3 && print(io, ", ")
        print_stmt_colored(io, codeinfo, sptypes, args[i]; depth=depth+1, stable=true, indent)
    end
    print(io, "}")
end

# Print a call of `callee`, where the arguments from `kwstart` onwards are keyword arguments
function print_call(io::IO, codeinfo::CodeInfo, sptypes::Vector{VarState}, @nospecialize(callee),
                    args::Vector{PrintedArg}, kwstart::Int, stable::Bool; depth::Int, indent::Int)
    print_callee(io, codeinfo, sptypes, callee, stable; depth, indent)
    print(io, "(")
    print_args(io, codeinfo, sptypes, args, kwstart, stable; depth, indent)
end

# Print `Core.kwcall((; k = v), f, x)` as `f(x; k = v)`
function print_kwcall(io::IO, codeinfo::CodeInfo, sptypes::Vector{VarState}, args::Vector{Any}, stable::Bool;
                      depth::Int, indent::Int)
    printed = PrintedArg[PrintedArg(args[i]) for i in 4:length(args)]
    kwargs = namedtuple_args(codeinfo, sptypes, args[2])
    if kwargs === nothing
        kwargs = PrintedArg[PrintedArg("", args[2], "...")]
    end
    kwstart = isempty(kwargs) ? 0 : length(printed) + 1
    for kwarg in kwargs
        push!(printed, kwarg)
    end
    print_call(io, codeinfo, sptypes, args[3], printed, kwstart, stable; depth, indent)
end

# Print `Core._apply_iterate(iterate, f, (x,), y)` as `f(x, y...)`
function print_splatted_call(io::IO, codeinfo::CodeInfo, sptypes::Vector{VarState}, args::Vector{Any}, stable::Bool;
                             depth::Int, indent::Int)
    printed = PrintedArg[]
    for i in 4:length(args)
        arg = unwrap_stmt(codeinfo, args[i])
        packer = called_function(codeinfo, sptypes, arg)
        if packer === Core.tuple || packer === Core.svec
            elts = call_args(arg)
            for j in 2:length(elts)
                push!(printed, PrintedArg(elts[j]))
            end
        else
            push!(printed, PrintedArg("", args[i], "..."))
        end
    end
    print_call(io, codeinfo, sptypes, args[3], printed, 0, stable; depth, indent)
end

# Print `stmt` as the source that it was most likely lowered from
function print_stmt_colored(io::IO, codeinfo::CodeInfo, sptypes::Vector{VarState}, @nospecialize(stmt);
                            depth::Int=0, stable::Bool=false, indent::Int=0)
    stmt = unwrap_stmt(codeinfo, stmt)
    if isexpr(stmt, :cfunction, 5) && stmt.args[4] isa SimpleVector
        print_cfunction(io, codeinfo, sptypes, stmt; indent)
    elseif !is_call_expr(codeinfo, stmt)
        print_value(io, codeinfo, stmt, stable)
    elseif stmt.head === :foreigncall || stmt.head === :foreignglobal
        print_foreign(io, codeinfo, sptypes, stmt, stable)
    else
        print_call_expr(io, codeinfo, sptypes, stmt, stable; depth, indent)
    end
    return nothing
end

# Print a `:call`, `:invoke`, `:invoke_modify` or `:new`
function print_call_expr(io::IO, codeinfo::CodeInfo, sptypes::Vector{VarState}, stmt::Expr, stable::Bool;
                         depth::Int, indent::Int)
    args = call_args(stmt)
    nargs = length(args)
    nargs == 0 && return print(io, "()")

    if stmt.head === :new
        entries = namedtuple_new_args(codeinfo, sptypes, stmt)
        if entries !== nothing
            print(io, "(")
            return print_args(io, codeinfo, sptypes, entries, 1, stable; depth, indent)
        end
    end

    access = field_access(codeinfo, sptypes, stmt)
    if access !== nothing
        obj, name = access
        return print_field_access(io, codeinfo, sptypes, obj, name, stable; depth, indent)
    end

    f = called_function(codeinfo, sptypes, stmt)
    if f === Core.getfield && nargs >= 3 && argextype_widened(args[2], codeinfo, sptypes) <: Tuple
        print_accessed(io, codeinfo, sptypes, args[2]; depth, indent)
        print_index(io, codeinfo, args[3])
    elseif f === Core.memoryrefget && nargs >= 2
        print_memoryref_load(io, codeinfo, sptypes, args[2]; depth, indent)
    elseif f === Core.apply_type && nargs >= 2
        print_apply_type(io, codeinfo, sptypes, args, stable; depth, indent)
    elseif f === Core.kwcall && nargs >= 3
        print_kwcall(io, codeinfo, sptypes, args, stable; depth, indent)
    elseif f === Core._apply_iterate && nargs >= 3 &&
            singleton_type(argextype(args[2], codeinfo, sptypes)) === Base.iterate
        print_splatted_call(io, codeinfo, sptypes, args, stable; depth, indent)
    else
        printed = PrintedArg[PrintedArg(args[i]) for i in 2:nargs if !isexpr(args[i], :boundscheck)]
        print_call(io, codeinfo, sptypes, args[1], printed, 0, stable; depth, indent)
    end
    return nothing
end

function verify_print_stmt(io::IO, codeinfo::CodeInfo, sptypes::Vector{VarState}, stmtidx::Int)
    codeinfo.slotnames !== nothing && (io = IOContext(io, :SOURCE_SLOTNAMES => sourceinfo_slotnames(codeinfo)))
    stmt = unwrap_stmt(codeinfo, codeinfo.code[stmtidx])
    typ = argextype_widened(SSAValue(stmtidx), codeinfo, sptypes)
    print_stmt_colored(io, codeinfo, sptypes, stmt)
    print(io, "::")
    print_type_colored(io, typ)
end

function verify_print_error(io::IO, desc::CallMissing, parents::ParentMap, warn::Bool)
    (; codeinst, codeinfo, sptypes, stmtidx, desc) = desc
    frames = verify_create_stackframes(codeinst, stmtidx, parents)
    color = warn ? Base.warn_color() : Base.error_color()
    printstyled(io, desc; color=color, bold=true)
    print(io, " from statement ")
    verify_print_stmt(io, codeinfo, sptypes, stmtidx)
    print(io, "\n")
    Base.show_backtrace(io, frames)
    print(io, "\n\n")
    nothing
end

function verify_print_error(io::IO, desc::CCallableMissing, ::ParentMap, warn::Bool)
    color = warn ? Base.warn_color() : Base.error_color()
    printstyled(io, desc.desc; color=color, bold=true)
    print(io, " for ")
    print_type_colored(io, desc.sig)
    print(io, " => ")
    print_type_colored(io, desc.rt)
    print(io, "\n\n")
    nothing
end

function verify_create_stackframes(codeinst::CodeInstance, stmtidx::Int, parents::ParentMap)
    scopes = LineInfoNode[]
    frames = StackFrame[]
    parent = (codeinst, stmtidx)
    visited = IdSet{Tuple{CodeInstance,Int}}()
    while parent !== nothing
        codeinst, stmtidx = parent
        di = codeinst.debuginfo
        append_scopes!(scopes, stmtidx, di, :var"unknown scope")
        for i in reverse(1:length(scopes))
            lno = scopes[i]
            inlined = i != 1
            def = lno.method
            def isa Union{Method,Core.CodeInstance,MethodInstance} || (def = nothing)
            sf = StackFrame(normalize_method_name(lno.method), lno.file, lno.line, def, false, inlined, 0)
            push!(frames, sf)
        end
        empty!(scopes)

        new_parent = get(parents, codeinst, nothing)
        if new_parent === nothing || haskey(visited, new_parent)
            break
        end
        push!(visited, new_parent)
        parent = new_parent
    end
    return frames
end

## code for analysis ##

function may_dispatch(@nospecialize ftyp)
    if ftyp <: IntrinsicFunction
        return true
    elseif ftyp <: Builtin
        # other builtins (including the IntrinsicFunctions) are good
        return Core._apply isa ftyp ||
               Core._apply_iterate isa ftyp ||
               Core._call_in_world_total isa ftyp ||
               Core.invoke isa ftyp ||
               Core.invoke_in_world isa ftyp ||
               Core.invokelatest isa ftyp ||
               Core.finalizer isa ftyp ||
               Core.modifyfield! isa ftyp ||
               Core.modifyglobal! isa ftyp ||
               Core.modifyglobal_partition isa ftyp ||
               Core.memoryrefmodify! isa ftyp
    else
        return true
    end
end

# `--trim` compiles every on-load callback method, so the dynamic call is covered as long as
# each method it may dispatch to has a single compileable specialization (and so was compiled).
# Returns the methods that are not covered, or `nothing` if they cannot be enumerated.
function _uncompiled_methods(interp::NativeInterpreter, @nospecialize(ftyp), caches::IdDict{MethodInstance,CodeInstance})
    matches = _compileable_methods(method_table(interp), ftyp)
    matches === nothing && return nothing
    uncovered = Method[]
    for match in matches
        mi = match.second
        if mi === nothing || !(get(caches, mi, nothing) isa CodeInstance)
            push!(uncovered, match.first)
        end
    end
    return uncovered
end

function verify_codeinstance!(interp::NativeInterpreter, codeinst::CodeInstance, codeinfo::CodeInfo, inspected::IdSet{CodeInstance}, caches::IdDict{MethodInstance,CodeInstance}, parents::ParentMap, errors::ErrorList)
    mi = get_ci_mi(codeinst)
    # The dynamic call of a `@threads` loop body is checked where the loop starts instead.
    is_threads_call_def(mi.def) && return
    sptypes = sptypes_from_meth_instance(mi)
    src = codeinfo.code
    for i = 1:length(src)
        stmt = src[i]
        isexpr(stmt, :(=)) && (stmt = stmt.args[2])
        error = ""
        warn = false
        if isexpr(stmt, :invoke) || isexpr(stmt, :invoke_modify)
            error = "unresolved invoke"
            edge = stmt.args[1]
            atype = isexpr(stmt, :invoke) ? threads_deferred_call_type(stmt, codeinfo, sptypes) : nothing
            if atype !== nothing
                mi = compileable_specialization_for_call(interp, atype)
                ci = mi === nothing ? nothing : get(caches, mi, nothing)
                if !(ci isa CodeInstance)
                    push!(errors, false => CallMissing(codeinst, codeinfo, sptypes, i, "unresolved `Threads.@threads` loop body"))
                end
            end
            if edge isa CodeInstance
                haskey(parents, edge) || (parents[edge] = (codeinst, i))
                edge in inspected && continue
                edge_mi = get_ci_mi(edge)
                if edge_mi === edge.def
                    ci = get(caches, edge_mi, nothing)
                    ci isa CodeInstance && continue # assume that only this_world matters for trim
                end
            elseif edge isa MethodInstance
                ci = get(caches, edge, nothing)
                ci isa CodeInstance && continue
            end
            # TODO: check for calls to Base.atexit?
        elseif isexpr(stmt, :call)
            farg = stmt.args[1]
            ftyp = argextype_widened(farg, codeinfo, sptypes)
            if ftyp <: IntrinsicFunction
                #TODO: detect if f !== Core.Intrinsics.atomic_pointermodify (see statement_cost), otherwise error
                continue
            elseif ftyp <: Builtin
                if !may_dispatch(ftyp)
                    continue
                end
                if !isconcretetype(ftyp)
                    error = "unresolved call to (unknown) builtin"
                elseif Core._apply_iterate isa ftyp
                    if length(stmt.args) >= 3
                        # args[1] is _apply_iterate object
                        # args[2] is invoke object
                        farg = stmt.args[3]
                        ftyp = argextype_widened(farg, codeinfo, sptypes)
                        if may_dispatch(ftyp)
                            error = "unresolved call to function"
                        else
                            for i in 4:length(stmt.args)
                                atyp = argextype_widened(stmt.args[i], codeinfo, sptypes)
                                if !(atyp <: Union{SimpleVector, GenericMemory, Array, Tuple, NamedTuple})
                                    error = "unresolved argument to call"
                                    break
                                end
                            end
                        end
                    end
                elseif Core.finalizer isa ftyp
                    if 3 <= length(stmt.args) <= 5
                        finalizer = argextype(stmt.args[2], codeinfo, sptypes)
                        obj = argextype(stmt.args[3], codeinfo, sptypes)
                        atype = argtypes_to_type(Any[finalizer, obj])

                        mi = compileable_specialization_for_call(interp, atype)
                        if mi !== nothing
                            ci = get(caches, mi, nothing)
                            ci isa CodeInstance && continue
                        end
                    end
                    error = "unresolved finalizer registered"
                elseif Core._apply isa ftyp
                    error = "trim verification not yet implemented for builtin `Core._apply`"
                elseif Core._call_in_world_total isa ftyp
                    error = "trim verification not yet implemented for builtin `Core._call_in_world_total`"
                elseif Core.invoke isa ftyp
                    error = "trim verification not yet implemented for builtin `Core.invoke`"
                elseif Core.invoke_in_world isa ftyp
                    error = "trim verification not yet implemented for builtin `Core.invoke_in_world`"
                elseif Core.invokelatest isa ftyp
                    error = "trim verification not yet implemented for builtin `Core.invokelatest`"
                elseif Core.modifyfield! isa ftyp
                    error = "trim verification not yet implemented for builtin `Core.modifyfield!`"
                elseif Core.modifyglobal! isa ftyp
                    error = "trim verification not yet implemented for builtin `Core.modifyglobal!`"
                elseif Core.modifyglobal_partition isa ftyp
                    error = "trim verification not yet implemented for builtin `Core.modifyglobal!`"
                elseif Core.memoryrefmodify! isa ftyp
                    error = "trim verification not yet implemented for builtin `Core.memoryrefmodify!`"
                else @assert false "unexpected builtin" end
            elseif length(stmt.args) == 1 && ftyp <: Core.LazyLibraryCallback
                # dynamic calls to `(::Core.LazyLibraryCallback)(...)` are eagerly enqueued
                # by precompile.jl so it's worth checking if we happen to have all relevant
                # CIs for this abstract call
                uncompiled = _uncompiled_methods(interp, ftyp, caches)
                uncompiled !== nothing && isempty(uncompiled) && continue
                error = "unresolved LazyLibrary on-load callback"
                if uncompiled !== nothing
                    shown = Base.join(Base.map(m -> Base.sprint(Base.show, m), uncompiled), ", ")
                    error = Base.string(error, " (no compiled specialization of ", shown, ")")
                end
            else
                error = "unresolved call"
            end
            extyp = argextype(SSAValue(i), codeinfo, sptypes)
            if extyp === Union{}
                warn = true # downgrade must-throw calls to be only a warning
            end
        elseif isexpr(stmt, :cfunction)
            length(stmt.args) != 5 && continue # required by IR legality
            f, at = stmt.args[2], stmt.args[4]

            at isa SimpleVector || continue  # required by IR legality
            ft = argextype(f, codeinfo, sptypes)
            argtypes = Any[ft]
            for i = 1:length(at)
                push!(argtypes, sp_type_rewrap(at[i], get_ci_mi(codeinst), #= isreturn =# false))
            end
            atype = argtypes_to_type(argtypes)

            mi = compileable_specialization_for_call(interp, atype)
            if mi !== nothing
                # n.b.: Codegen may choose unpredictably to emit this `@cfunction` as a dynamic invoke or a full
                # dynamic call, but in either case it guarantees that the required adapter(s) are emitted. All
                # that we are required to verify here is that the callee CodeInstance is covered.
                ci = get(caches, mi, nothing)
                ci isa CodeInstance && continue
            end

            error = "unresolved cfunction"
        elseif isexpr(stmt, :foreigncall) || isexpr(stmt, :foreignglobal)
            spec = stmt.args[1]
            if isexpr(stmt, :foreigncall) && isexpr(spec, :tuple, 1)
                foreigncall = spec.args[1]
                if foreigncall isa String
                    foreigncall = QuoteNode(Symbol(foreigncall))
                end
                if foreigncall isa QuoteNode
                    if foreigncall.value in runtime_functions
                        error = "disallowed ccall into a runtime function"
                    end
                else
                    error = "disallowed ccall with non-constant name and no library"
                end
            end
            if isempty(error)
                # the runtime `dlopen(lib)` on first use is dispatched in this caller's world
                library_type = foreign_library_type(spec, codeinfo)
                library_type === nothing && continue # no runtime `dlopen()` invocation
                dlopen_fn = _libdl_dlopen()
                if dlopen_fn !== nothing
                    atype = Tuple{typeof(dlopen_fn), library_type}
                    mi = compileable_specialization_for_call(interp, atype)
                    if mi !== nothing
                        ci = get(caches, mi, nothing)
                        ci isa CodeInstance && continue
                    end
                end
                error = "unresolved dlopen for ccall / cglobal"
            end
        elseif isexpr(stmt, :new_opaque_closure)
            error = "unresolved opaque closure"
            # TODO: check that this opaque closure has a valid signature for possible codegen and code defined for it
            warn = true
        end
        if !isempty(error)
            push!(errors, warn => CallMissing(codeinst, codeinfo, sptypes, i, error))
        end
    end
end

## entry-point ##

function get_verify_typeinf_trim(codeinfos::Vector{Any})
    this_world = get_world_counter()
    interp = NativeInterpreter(this_world)
    inspected = IdSet{CodeInstance}()
    caches = IdDict{MethodInstance,CodeInstance}()
    errors = ErrorList()
    parents = ParentMap()
    for i = 1:length(codeinfos)
        item = codeinfos[i]
        if item isa CodeInstance
            push!(inspected, item)
            # Trim inference caches its results under the `:trim` symbol as the owner (see
            # `typeinf_ext_toplevel`), so the `CodeInstance`s handed to us here carry that
            # owner rather than `nothing`.
            if item.owner === :trim && item.min_world <= this_world <= item.max_world
                mi = get_ci_mi(item)
                if mi === item.def
                    caches[mi] = item
                end
            end
        end
    end
    for i = 1:length(codeinfos)
        item = codeinfos[i]
        if item isa CodeInstance
            src = codeinfos[i + 1]::CodeInfo
            verify_codeinstance!(interp, item, src, inspected, caches, parents, errors)
        elseif item isa SimpleVector
            rt = item[1]::Type
            sig = item[2]::Type
            mi = ccall(:jl_get_specialization1, Any, (Any, Csize_t), sig, this_world)
            asrt = Any
            valid = if mi !== nothing
                mi = mi::MethodInstance
                ci = get(caches, mi, nothing)
                if ci isa CodeInstance
                    # TODO: should we find a way to indicate to the user that this gets called via ccallable?
                    # parent[ci] = something
                    asrt = ci.rettype
                    true
                else
                    false
                end
            else
                false
            end
            if !valid
                warn = false
                push!(errors, warn => CCallableMissing(rt, sig, "unresolved ccallable"))
            elseif !(asrt <: rt)
                warn = hasintersect(asrt, rt)
                push!(errors, warn => CCallableMissing(asrt, sig, "ccallable declared return type does not match inference"))
            end
        end
    end
    return (errors, parents)
end

# It is unclear if this file belongs in Compiler itself, or should instead be a codegen
# driver / verifier implemented by juliac-buildscript.jl for the purpose of extensibility.
# For now, it is part of Base.Compiler, but executed with invokelatest so that packages
# could provide hooks to change, customize, or tweak its behavior and heuristics.
function verify_typeinf_trim(io::IO, codeinfos::Vector{Any}, onlywarn::Bool)
    errors, parents = get_verify_typeinf_trim(codeinfos)

    # count up how many messages we printed, of each severity
    counts = [0, 0] # errors, warnings
    io = IOContext{IO}(io)
    # print all errors afterwards, when the parents map is fully constructed
    for desc in errors
        warn, desc = desc
        severity = warn ? 2 : 1
        no = (counts[severity] += 1)
        printstyled(io, "Error #", no, ": "; color=Base.error_color(), bold=true)     # TODO: should we coalesce any of these stacktraces to minimize spew?
        verify_print_error(io, desc, parents, warn)
    end

    ## TODO: compute and display the minimum and/or full call graph instead of merely the first parent stacktrace?
    #for i = 1:length(codeinfos)
    #    item = codeinfos[i]
    #    if item isa CodeInstance
    #        println(item, "::", item.rettype)
    #    end
    #end

    let severity = 0
        if counts[1] > 0 || counts[2] > 0
            print(io, "Trim verify finished with ")
            if counts[1] > 0
                printstyled(io, counts[1], counts[1] == 1 ? " error" : " errors"; color=Base.error_color(), bold=true)
            else
                print(io, counts[1], counts[1] == 1 ? " error" : " errors")
            end
            print(io, ", ")
            if counts[2] > 0
                printstyled(io, counts[2], counts[2] == 1 ? " warning" : " warnings"; color=Base.warn_color(), bold=true)
            else
                print(io, counts[2], counts[2] == 1 ? " warning" : " warnings")
            end
            print(io, ".\n")
            severity = 2
        end
        if counts[1] > 0
            severity = 1
        end
        # messages classified as errors are fatal, warnings are not
        0 < severity <= 1 && !onlywarn && throw(Core.TrimFailure())
    end
    nothing
end

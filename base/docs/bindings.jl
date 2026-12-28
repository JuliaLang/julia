# This file is a part of Julia. License is MIT: https://julialang.org/license

struct Binding
    mod::Module
    var::Symbol

    function Binding(m::Module, v::Symbol)
        # Normalise the binding module for module symbols so that:
        #   Binding(Base, :Base) === Binding(Main, :Base)
        m = nameof(m) === v ? parentmodule(m) : m
        # Follow imports to the binding that has the docs. This can change the name as well as
        # the module, if the name was imported as `using A: x as y` on the way.
        gr = Base.ultimate_binding(Base.get_world_counter(), GlobalRef(m, v)).globalref
        new(gr.mod, gr.name)
    end
end

bindingexpr(x) = Expr(:call, isexpr(x, :.) ? propertybinding : Binding, splitexpr(x)...)

# The binding of `x.v`. Packages can add methods to `Binding` for an `x` that isn't a module.
function propertybinding(@nospecialize(x), @nospecialize(v))
    if v isa Symbol && !applicable(Binding, x, v)
        error("Could not find something to document: `$v` is a property of an object of type ",
              "`$(typeof(x))`, not a name in a module.")
    end
    return Binding(x, v)
end

defined(b::Binding) = invokelatest(isdefinedglobal, b.mod, b.var)
resolve(b::Binding) = invokelatest(getglobal, b.mod, b.var)

function splitexpr(x::Expr)
    isexpr(x, :.) ? (x.args[1], x.args[2]) : error("Could not find something to document in `$x`.")
end
splitexpr(s::Symbol) = :($Base.@__MODULE__), quot(s) # this somewhat complex form allows deferring resolving the Module for module docstring until after the module is created
splitexpr(r::GlobalRef) = r.mod, quot(r.name)
splitexpr(other)     = error("Could not find something to document in `$other`.")

function Base.show(io::IO, b::Binding)
    if b.mod === Base.active_module()
        print(io, b.var)
    else
        print(io, b.mod, '.')
        if Base.isoperator(b.var)
            # ensures symbols are quoted right, so e.g.  :(==), :(:), :+ or :-
            show(io, b.var)
        else
            # print ordinary identifiers without any quoting
            print(io, b.var)
        end
    end
end

aliasof(b::Binding)     = defined(b) ? (a = aliasof(resolve(b), b); defined(a) ? a : b) : b
aliasof(d::DataType, b) = Binding(parentmodule(d), nameof(d))
aliasof(λ::Function, b) = Binding(parentmodule(λ), nameof(λ))
aliasof(m::Module,   b) = Binding(m, nameof(m))
aliasof(other,       b) = b
function aliasof(u::UnionAll, b)
    # Only for a parametric type itself, not for an alias of an instance, such as `Vector`
    d = Base.unwrap_unionall(u)
    return d isa DataType && d.name.wrapper === u ? aliasof(d, b) : b
end

module TypeField

struct MyId
    input::String
end

@noinline Base.parse(::Type{T}, input::AbstractString) where {T<:MyId} = T(input)

struct Parser{T}
    identifier::Type{T}
end

@noinline function (p::Parser{T})(input::String) where T
    id = parse(p.identifier, input)
    return id
end

function @main(args::Vector{String})::Cint
    id = Parser(MyId)(args[1])
    return id.input == args[1] ? 0 : 1
end

end

if @ccall(jl_timing_enabled()::Cint) != 0
    function getzonedexpr(name::Union{Symbol, String}, ex::Expr, func::Symbol, file::Symbol, line::Integer, color::Integer)
        event = RefValue{Ptr{Cvoid}}(C_NULL)
        name = QuoteNode(Symbol(name))
        func = QuoteNode(func)
        file = QuoteNode(file)

        # XXX: This buffer must be large enough to store any jl_timing_block_t (runtime-checked)
        # Inlined Sys.isapple but bootstrapping
        kernel = @ccall jl_get_UNAME()::Symbol
        buffer = if kernel === :Apple || kernel === :Darwin
            # Oslog needs a little extra space to store any buffered data
            (0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0)
        else
            (0, 0, 0, 0, 0, 0, 0)
        end
        buffer_size = Core.sizeof(buffer)
        return quote
            if $event[] === C_NULL
                $event[] = @ccall _jl_timing_event_create(
                    :CORE_COMPILER::Ptr{UInt8}, $name::Ptr{UInt8}, $func::Ptr{UInt8},
                    $file::Ptr{UInt8}, $line::Cint, $color::Cint)::Ptr{Cvoid}
            end
            timing_block = RefValue($buffer)
            block_ptr = pointer_from_objref(timing_block)
            $(Expr(:gc_preserve, quote
                @ccall _jl_timing_block_init(block_ptr::Ptr{Cvoid}, $buffer_size::Csize_t, $event[]::Ptr{Cvoid})::Cvoid
                @ccall _jl_timing_block_start(block_ptr::Ptr{Cvoid})::Cvoid
                $(Expr(:tryfinally,
                    :($(Expr(:escape, ex))),
                    quote
                        @ccall _jl_timing_block_end(block_ptr::Ptr{Cvoid})::Cvoid
                    end
                ))
            end, :timing_block))
        end
    end
    macro zone(name, ex::Expr)
        return getzonedexpr(name, ex, :unknown_julia_function, __source__.file, __source__.line, 0)
    end
else
    macro zone(_, ex::Expr)
        return esc(ex)
    end
end

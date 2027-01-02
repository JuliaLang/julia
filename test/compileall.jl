# This test builds a full system image, so it can take a little while.
# We make it a separate test target here, so that it can run in parallel
# with the rest of the tests.

include("tempdepot.jl")

function compileall_test_success(cmd)
    mktemp() do _, output
        ok = success(pipeline(cmd; stdout=output, stderr=output))
        if !ok
            seekstart(output)
            write(stderr, read(output))
        end
        return ok
    end
end

function precompile_test_harness(@nospecialize(f))
    load_path = mkdepottempdir()
    try
        pushfirst!(LOAD_PATH, load_path)
        pushfirst!(DEPOT_PATH, load_path)
        f(load_path)
    finally
        try
            rm(load_path, force=true, recursive=true)
        catch err
            @show err
        end
        filter!((≠)(load_path), LOAD_PATH)
        filter!((≠)(load_path), DEPOT_PATH)
    end
    return nothing
end

precompile_test_harness() do dir
    Foo_file = joinpath(dir, "OncePerFoo.jl")
    image_file = joinpath(dir, "img.jl")
    write(Foo_file,
    """module OncePerFoo

    const f = OncePerThread{Nothing}() do
        println(Core.stdout, "Running thread init...")
    end

    f() # Executed during pre-compilation

    end # module OncePerFoo
    """)

    # CodeInstances of a foreign interpreter, for a method in the global method table and
    # one in an external method table
    newinterp_path = abspath(joinpath(@__DIR__, "../Compiler/test/newinterp.jl"))
    write(joinpath(dir, "ForeignCIs.jl"),
    """module ForeignCIs

    import Base.Compiler: Compiler
    include($(repr(newinterp_path)))
    @newinterp ImageInterpreter

    Base.Experimental.@MethodTable MT
    f(x::Int) = x + 1
    Base.Experimental.@overlay MT f(x::Int) = x + 2

    instances() = (Base.method_instance(f, (Int,)),
                   Base.specialize_method(only(Base.MethodList(MT)), Tuple{typeof(f),Int}, Core.svec()))

    function is_cached(mi, owner)
        world = Base.get_world_counter()
        ci = ccall(:jl_rettype_inferred, Any, (Any, Any, UInt, UInt), owner, mi, world, world)
        return ci !== nothing
    end
    owner() = Compiler.cache_owner(ImageInterpreter())

    if Base.generating_output()
        for mi in instances()
            Compiler.typeinf_ext_toplevel(ImageInterpreter(), mi, Compiler.SOURCE_MODE_NOT_REQUIRED)
        end
        precompile(f, (Int,))
    end

    end # module ForeignCIs
    """)

    write(image_file,
    """
    Base.init_depot_path()
    Base.init_load_path()
    using OncePerFoo
    using ForeignCIs

    function main()
        OncePerFoo.f()
        return 0
    end

    OncePerFoo.f() # fire init during compilation time

    """)
    redirect_stdout(devnull) do
        Base.compilecache(Base.PkgId("OncePerFoo"))
        Base.compilecache(Base.PkgId("ForeignCIs"))
    end
    new_env = Dict(["JULIA_DEPOT_PATH" => join(DEPOT_PATH, Sys.iswindows() ? ';' : ':'),
               "JULIA_LOAD_PATH" => join(LOAD_PATH, Sys.iswindows() ? ';' : ':')])
    @test compileall_test_success(addenv(
        `$(Base.julia_cmd()) --compile=all -t1,0 --strip-ir --output-o $(dir)/sys.o.a $(image_file)`,
        new_env,
    )) skip=(Sys.WORD_SIZE == 32)
    if isfile(joinpath(dir, "sys.o.a"))
        Base.Linking.link_image(joinpath(dir, "sys.o.a"), joinpath(dir, "sys.so"))
        str = readchomp(`$(Base.julia_cmd()) -t1,0 -J  $(dir)/sys.so -e 'Base.scrub_repl_backtrace(nothing); println("loaded"); main()'`)
        @test split(str, '\n') == ["loaded", "Running thread init..."]

        # the image keeps them, next to the native code of the same method
        str = readchomp(`$(Base.julia_cmd()) -t1,0 -J  $(dir)/sys.so -e '
            mis = ForeignCIs.instances()
            print((map(mi -> ForeignCIs.is_cached(mi, ForeignCIs.owner()), mis)...,
                   ForeignCIs.is_cached(mis[1], nothing)))'`)
        @test str == "(true, true, true)"
    end
end

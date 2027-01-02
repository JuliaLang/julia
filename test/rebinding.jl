# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test

module Rebinding
    using Test
    make_foo() = Foo(1)

    @test Base.binding_kind(@__MODULE__, :Foo) == Base.PARTITION_KIND_GUARD
    struct Foo
        x::Int
    end
    const defined_world_age = Base.tls_world_age()
    x = Foo(1)

    @test Base.binding_kind(@__MODULE__, :Foo) == Base.PARTITION_KIND_CONST
    @test !contains(repr(x), "@world")
    Base.delete_binding(@__MODULE__, :Foo)

    @test Base.binding_kind(@__MODULE__, :Foo) == Base.PARTITION_KIND_GUARD
    @test contains(repr(x), "@world")

    # Test that it still works if Foo is redefined to a non-type
    const Foo = 1

    @test Base.binding_kind(@__MODULE__, :Foo) == Base.PARTITION_KIND_CONST
    @test contains(repr(x), "@world")
    Base.delete_binding(@__MODULE__, :Foo)

    struct Foo
        x::Int
    end
    @test Foo != typeof(x)

    # This tests that the compiler uses the correct world, but does not test
    # invalidation.
    @test typeof(Base.invoke_in_world(defined_world_age, make_foo)) == typeof(x)
    @test typeof(make_foo()) == Foo

    # Tests for @world syntax
    @test Base.@world(Foo, defined_world_age) == typeof(x)
    nameof(@__MODULE__) === :Rebinding && @test Base.@world(Rebinding.Foo, defined_world_age) == typeof(x)
    @test Base.@world((@__MODULE__).Foo, defined_world_age) == typeof(x)

    # Test invalidation (const -> undefined)
    const delete_me = 1
    f_return_delete_me() = delete_me
    @test f_return_delete_me() == 1
    Base.delete_binding(@__MODULE__, :delete_me)
    @test_throws UndefVarError f_return_delete_me()

    # + foreign module
    module NotTheDefinitionModule
        const delete_me_other = 2
    end
    @eval f_return_delete_me_foreign_module() = $(GlobalRef(NotTheDefinitionModule, :delete_me_other))
    @test f_return_delete_me_foreign_module() == 2
    Base.delete_binding(NotTheDefinitionModule, :delete_me_other)
    @test_throws UndefVarError f_return_delete_me_foreign_module()

    ## + via indirect access
    const delete_me = 3
    f_return_delete_me_indirect() = getglobal(@__MODULE__, :delete_me)
    @test f_return_delete_me_indirect() == 3
    Base.delete_binding(@__MODULE__, :delete_me)
    @test_throws UndefVarError f_return_delete_me_indirect()

    # + via generated function
    const delete_me = 4
    @generated f_generated_return_delete_me() = return :(delete_me)
    @test f_generated_return_delete_me() == 4
    Base.delete_binding(@__MODULE__, :delete_me)
    @test_throws UndefVarError f_generated_return_delete_me()

    module DeleteMeModule
        export delete_me_implicit
        const delete_me_explicit = 5
        const delete_me_implicit = 6
    end

    # + via import
    using .DeleteMeModule: delete_me_explicit
    f_return_delete_me_explicit() = delete_me_explicit
    @test f_return_delete_me_explicit() == 5
    Base.delete_binding(DeleteMeModule, :delete_me_explicit)
    @test_throws UndefVarError f_return_delete_me_explicit()

    # + via using
    using .DeleteMeModule
    f_return_delete_me_implicit() = delete_me_implicit
    @test f_return_delete_me_implicit() == 6
    Base.delete_binding(DeleteMeModule, :delete_me_implicit)
    @test_throws UndefVarError f_return_delete_me_implicit()
end

# Functions that are no longer bound to their name are shown with `@world`, as types are (#58669)
module RebindingFunctionShow
    using Test

    f(x::Int) = x
    function redefined end
    function deleted end
    macro m end
    module Operator; function == end; end
    make_captured(x) = (captured() = x; captured)
    const captured = make_captured(1)

    const old_f = f
    const old_equal = Operator.:(==)
    const old_functions = Any[f, redefined, deleted, var"@m", old_equal]
    const old_captured = captured

    show_here(x) = sprint(show, x; context=:module=>@__MODULE__)
    show_here(m::MIME, x) = sprint(show, m, x; context=:module=>@__MODULE__)
    for x in old_functions
        @test !contains(show_here(x), "@world")
        @test !contains(show_here(typeof(x)), "@world")
    end

    const f = 1
    Base.delete_binding(@__MODULE__, :redefined)
    function redefined end
    Base.delete_binding(@__MODULE__, :deleted)
    const var"@m" = 2
    const captured = 3
    Core.eval(Operator, :(const == = 4))

    for x in old_functions
        @test Core.eval(@__MODULE__, Meta.parse(show_here(x))) === x
        @test Core.eval(@__MODULE__, Meta.parse(show_here(typeof(x)))) === typeof(x)
    end
    @test occursin(r"^@world\(f, \d+:\d+\)$", show_here(old_f))
    @test occursin(r"^typeof\(@world\(f, \d+:\d+\)\)$", show_here(typeof(old_f)))
    @test sprint(show, old_f; context=:compact=>true) == string(old_f) == "f"
    @test occursin(r"^@world\(.*\.Operator\.:\(==\), \d+:\d+\)$", show_here(old_equal))

    text = MIME"text/plain"()
    @test occursin(r"^@world\(f, \d+:\d+\) \(generic function with 1 method\)$", show_here(text, old_f))
    @test occursin(r"^@world\(var\"@m\", \d+:\d+\) \(macro with 0 methods\)$", show_here(text, old_functions[4]))
    @test occursin(r"\] @world\(\S*f, \d+:\d+\)\(x::Int", show_here(text, methods(old_f)))
    @test occursin(r"^MethodError: no method matching @world\(f, \d+:\d+\)\(::String\)\n",
                   sprint(showerror, MethodError(old_f, ("",)); context=:module=>@__MODULE__))

    # The new function has the name now
    @test show_here(redefined) == "redefined"
    @test show_here(typeof(redefined)) == "typeof(redefined)"

    # Other closures of the same type were never bound to the name
    for x in (old_captured, make_captured(2))
        @test !contains(show_here(x), "@world")
        @test !contains(show_here(text, x), "@world")
    end

    # The instance has the name now, and it is not shown with the worlds of the type
    struct Instance end
    const Instance = Instance()
    @test show_here(typeof(Instance)) == "typeof(Instance)"

    # An old function can get its name back
    const f = old_f
    @test show_here(f) == "f"
    @test show_here(typeof(f)) == "typeof(f)"
end

# After deleting its own definition, a module gets the name from the modules it is `using` again
module RebindingDeleteImplicit
    using Test

    module Source; export x, y; const x = 1; const y = 2; end
    module Other; const x = 3; end
    module Reexporter; Base.Experimental.@reexport using ..Source; end
    module Before; using ..Reexporter; get() = x; has() = @isdefined(x); end
    module After; using ..Reexporter; get() = x; has() = @isdefined(x); end
    module Importer; using ..Source; using ..Other: x; get() = x; end

    @test Before.get() == 1
    Core.eval(Reexporter, :(const x = 4))
    get_reexporter() = Reexporter.x
    @test get_reexporter() == 4
    @test_throws UndefVarError Before.get() # `x` itself is not exported
    Base.delete_binding(Reexporter, :x)
    @test get_reexporter() == 1
    for M in (Before, After) # whether or not the name was looked up before
        @test M.get() == getglobal(M, :x) == 1
        @test M.has()
    end

    # Deleting an explicit import
    @test Importer.get() == 3
    Base.delete_binding(Importer, :x)
    @test Importer.get() == 1

    # A deprecation of the deleted definition does not apply to the imported name
    Core.eval(Reexporter, :(const x = 6))
    Base.deprecate(Reexporter, :x)
    @test Base.isdeprecated(Reexporter, :x)
    Base.delete_binding(Reexporter, :x)
    @test !Base.isdeprecated(Reexporter, :x)

    # The deleted definition is not found again through modules that are `using` each other
    module Circular1; export x; const x = 1; module Circular2; using ..Circular1; export x; end; using .Circular2; end
    module Circular3; export x; import ..Other: x; module Circular4; using ..Circular3; export x; end; using .Circular4; end
    @test (Circular1.Circular2.x, Circular3.Circular4.x) == (1, 3)
    Base.delete_binding(Circular1, :x)
    Base.delete_binding(Circular3, :x)
    for M in (Circular1, Circular1.Circular2, Circular3, Circular3.Circular4)
        @test !isdefinedglobal(M, :x)
    end

    # There is nothing to delete if the module does not define the name itself
    world = Base.get_world_counter()
    @test Importer.y == 2
    Base.delete_binding(Importer, :y)
    @test Importer.y == 2
    @test Base.get_world_counter() == world

    # The name can be defined again
    Core.eval(Importer, :(const x = 5))
    @test Importer.get() == 5
end

# Retracting an `export` with `set_binding_visibility!` makes a name stop
# resolving through `using`, and re-exporting restores it.
module RebindingVisibility
    using Test

    module SrcMod
        export visg
        visg() = 42
        public visp
        visp() = 7
    end
    using .SrcMod

    @test Base.isexported(SrcMod, :visg)
    f_use_visg() = visg()
    @test f_use_visg() == 42

    # Retract the export: `visg` is still defined in SrcMod but no longer reachable here.
    Base.set_binding_visibility!(SrcMod, :visg, :none)
    @test !Base.isexported(SrcMod, :visg)
    @test !Base.ispublic(SrcMod, :visg)
    @test :visg ∉ names(SrcMod)
    @test_throws UndefVarError f_use_visg()
    @test SrcMod.visg() == 42

    # Re-export and confirm implicit resolution is restored.
    Base.set_binding_visibility!(SrcMod, :visg, :export)
    @test Base.isexported(SrcMod, :visg)
    @test :visg ∈ names(SrcMod)
    @test f_use_visg() == 42

    # The public flag is independent of export and not world-versioned.
    @test Base.ispublic(SrcMod, :visp) && !Base.isexported(SrcMod, :visp)
    Base.set_binding_visibility!(SrcMod, :visp, :none)
    @test !Base.ispublic(SrcMod, :visp)
    Base.set_binding_visibility!(SrcMod, :visp, :public)
    @test Base.ispublic(SrcMod, :visp)

    @test_throws ArgumentError Base.set_binding_visibility!(SrcMod, :visg, :bogus)
end

# The flag-only repartitionings replace in the next world, not the tls world.
module RebindingStaleWorldFlags
    using Test
    module M; export f, g; f() = 1; g() = 2; end
    w = Base.get_world_counter()
    Base.delete_binding(M, :f)                                          # newer partition
    Base.invoke_in_world(w, Base.set_binding_visibility!, M, :f, :none)
    @test !Base.isexported(M, :f)
    @test !Base.isdefinedglobal(M, :f)                                  # still deleted
    Base.delete_binding(M, :g)
    Base.invoke_in_world(w, Base.deprecate, M, :g)
    @test Base.isdeprecated(M, :g)
    @test !Base.isdefinedglobal(M, :g)
    Base.invoke_in_world(w, Base.deprecate, M, :g, 0)
    @test !Base.isdeprecated(M, :g)
    @test !Base.isdefinedglobal(M, :g)
end

module RebindingPrecompile
    using Test
    include("precompile_utils.jl")

    precompile_test_harness("rebinding precompile") do load_path
        # Test that the system doesn't accidentally forget to revalidate a method without backedges
        write(joinpath(load_path, "LotsOfBindingsToDelete.jl"),
              """
              module LotsOfBindingsToDelete
                const delete_me_1 = 1
                const delete_me_2 = 2
                const delete_me_3 = 3
                const delete_me_4 = 4
                export delete_me_5
                const delete_me_5 = 5
                const delete_me_6 = 6
              end
              """)
        Base.compilecache(Base.PkgId("LotsOfBindingsToDelete"))
        write(joinpath(load_path, "UseTheBindings.jl"),
              """
              module UseTheBindings
                using LotsOfBindingsToDelete
                @eval f_use_bindings1() = \$(GlobalRef(LotsOfBindingsToDelete, :delete_me_1))
                @eval f_use_bindings2() = \$(GlobalRef(LotsOfBindingsToDelete, :delete_me_2))
                f_use_bindings3() = LotsOfBindingsToDelete.delete_me_3
                f_use_bindings4() = LotsOfBindingsToDelete.delete_me_4
                f_use_bindings5() = delete_me_5
                import LotsOfBindingsToDelete: delete_me_6
                f_use_bindings6() = delete_me_6
                # Code Instances for each of these
                @assert (f_use_bindings1(), f_use_bindings2(), f_use_bindings3(),
                         f_use_bindings4(), f_use_bindings5(), f_use_bindings6()) ==
                    (1, 2, 3, 4, 5, 6)
              end
              """)
        Base.compilecache(Base.PkgId("UseTheBindings"))
        @eval using LotsOfBindingsToDelete
        invokelatest() do
            # Delete some bindings before loading the dependent package
            Base.delete_binding(LotsOfBindingsToDelete, :delete_me_1)
            Base.delete_binding(LotsOfBindingsToDelete, :delete_me_3)
        end
        # Load the dependent package
        @eval using UseTheBindings
        invokelatest() do
            @test_throws UndefVarError UseTheBindings.f_use_bindings1()
            @test UseTheBindings.f_use_bindings2() == 2
            @test_throws UndefVarError UseTheBindings.f_use_bindings3()
            @test UseTheBindings.f_use_bindings4() == 4
            @test UseTheBindings.f_use_bindings5() == 5
            @test UseTheBindings.f_use_bindings6() == 6
            # Delete remaining bindings
            Base.delete_binding(LotsOfBindingsToDelete, :delete_me_2)
            Base.delete_binding(LotsOfBindingsToDelete, :delete_me_4)
            Base.delete_binding(LotsOfBindingsToDelete, :delete_me_5)
            Base.delete_binding(LotsOfBindingsToDelete, :delete_me_6)
            invokelatest() do
                @test_throws UndefVarError UseTheBindings.f_use_bindings2()
                @test_throws UndefVarError UseTheBindings.f_use_bindings4()
                @test_throws UndefVarError UseTheBindings.f_use_bindings5()
                @test_throws UndefVarError UseTheBindings.f_use_bindings6()
            end
        end
    end

    precompile_test_harness("export change") do load_path
        write(joinpath(load_path, "Export1.jl"),
              """
              module Export1
                export import_me1
                const import_me1 = 11
                export import_me2
                const import_me2 = 12
              end
              """)
        write(joinpath(load_path, "Export2.jl"),
              """
              module Export2
              end
              """)
        write(joinpath(load_path, "ImportTest.jl"),
              """
              module ImportTest
                using Export1, Export2
                f_use_binding1() = import_me1
                f_use_binding2() = import_me2
                @assert f_use_binding1() == 11
                @assert f_use_binding2() == 12

            end
              """)
        @eval using Export1
        @eval using Export2
        # Change the import resolution for ImportTest
        invokelatest() do
            Core.eval(Export2, :(export import_me1))
            Core.eval(Export2, :(const import_me1 = 21))
        end
        @eval using ImportTest
        invokelatest() do
            @test_throws UndefVarError ImportTest.f_use_binding1()
            @test ImportTest.f_use_binding2() == 12
        end
        invokelatest() do
            Core.eval(Export2, :(export import_me2))
            Core.eval(Export2, :(const import_me2 = 22))
        end
        invokelatest() do
            @test_throws UndefVarError ImportTest.f_use_binding2()
        end
    end

    precompile_test_harness("export retraction") do load_path
        write(joinpath(load_path, "RetractExport.jl"),
              """
              module RetractExport
                export retract_me
                const retract_me = 11
              end
              """)
        Base.compilecache(Base.PkgId("RetractExport"))
        write(joinpath(load_path, "UseRetractExport.jl"),
              """
              module UseRetractExport
                using RetractExport
                f_use_retract() = retract_me
                @assert f_use_retract() == 11
              end
              """)
        Base.compilecache(Base.PkgId("UseRetractExport"))
        @eval using RetractExport
        # Retract the export before loading the dependent package
        invokelatest() do
            Base.set_binding_visibility!(RetractExport, :retract_me, :none)
        end
        @eval using UseRetractExport
        invokelatest() do
            @test_throws UndefVarError UseRetractExport.f_use_retract()
        end
        # Re-export and confirm resolution is restored
        invokelatest() do
            Base.set_binding_visibility!(RetractExport, :retract_me, :export)
        end
        invokelatest() do
            @test UseRetractExport.f_use_retract() == 11
        end
    end

    finish_precompile_test!()
end

module Regression
    using Test

    # Issue #57377
    module GeoParams57377
        module B
            using ...GeoParams57377
            export S
            struct S end
            module C
                using ..GeoParams57377
                h() = S()
                x -> nothing
            end
        end

        using .B
        export S
    end
    @test GeoParams57377.B.C.h() == GeoParams57377.B.C.S()
end

# Test that the validation bypass fast path is not defeated by loading InteractiveUtils
@test parse(UInt, readchomp(`$(Base.julia_cmd()) -e 'using InteractiveUtils; show(unsafe_load(cglobal(:jl_first_image_replacement_world, UInt)))'`)) == typemax(UInt)

# Test that imported module binding backedges are still added in a new module that has the fast path active
let test_code =
    """
    using Test
    @assert unsafe_load(cglobal(:jl_first_image_replacement_world, UInt)) == typemax(UInt)
    include("precompile_utils.jl")

    precompile_test_harness("rebinding precompile") do load_path
        write(joinpath(load_path, "LotsOfBindingsToDelete2.jl"),
              "module LotsOfBindingsToDelete2
                 const delete_me_6 = 6
               end")
        Base.compilecache(Base.PkgId("LotsOfBindingsToDelete2"))
        write(joinpath(load_path, "UseTheBindings2.jl"),
              "module UseTheBindings2
                 import LotsOfBindingsToDelete2: delete_me_6
                 f_use_bindings6() = delete_me_6
                 # Code Instances for each of these
                 @assert (f_use_bindings6(),) == (6,)
               end")
        Base.compilecache(Base.PkgId("UseTheBindings2"))
        @eval using LotsOfBindingsToDelete2
        @eval using UseTheBindings2
        invokelatest() do
            @test UseTheBindings2.f_use_bindings6() == 6
            Base.delete_binding(LotsOfBindingsToDelete2, :delete_me_6)
            invokelatest() do
                @test_throws UndefVarError UseTheBindings2.f_use_bindings6()
            end
        end
    end

    finish_precompile_test!()
    """
    @test success(pipeline(`$(Base.julia_cmd()) -e $test_code`; stderr))
end

# Replacing an image binding installs deferred backedges and requires full validation
# only for dependent images.
let test_code =
    """
    using Test, Serialization
    include("precompile_utils.jl")

    precompile_test_harness("deferred binding backedges") do load_path
        write(joinpath(load_path, "DeferredBackedgesA.jl"),
              "module DeferredBackedgesA
                 const read_me = 1
               end")
        Base.compilecache(Base.PkgId("DeferredBackedgesA"))
        for name in ("DeferredBackedgesB", "DeferredBackedgesD")
            write(joinpath(load_path, name * ".jl"),
                  "module \$name
                     import DeferredBackedgesA
                     @eval f() = \\\$(GlobalRef(DeferredBackedgesA, :read_me))
                     @eval g() = \\\$(GlobalRef(DeferredBackedgesA, :created))
                     @eval names_main() = \\\$(GlobalRef(Main, :deferred_backedges_main))
                     precompile(g, ())
                   end")
            Base.compilecache(Base.PkgId(name))
        end
        write(joinpath(load_path, "DeferredBackedgesC.jl"),
              "module DeferredBackedgesC
                 @eval f() = \\\$(GlobalRef(Base, :sin))
               end")
        Base.compilecache(Base.PkgId("DeferredBackedgesC"))
        @eval using DeferredBackedgesA, DeferredBackedgesB, DeferredBackedgesC
        invokelatest() do
            RU = Base.Compiler.ReinferUtils
            nbackedges(m, name) = ccall(:jl_binding_backedges_length, Csize_t, (Any,),
                                        convert(Core.Binding, GlobalRef(m, name)))
            unreplaced(m) = RU.image_deps_unreplaced(RU.external_blob_index(m))
            @test nbackedges(DeferredBackedgesA, :read_me) == 0
            # Methods that reference `Main` are scanned at load time.
            @test nbackedges(Main, :deferred_backedges_main) == 1
            @eval @eval DeferredBackedgesA const created = 1
            @test nbackedges(DeferredBackedgesA, :read_me) == 1
            @test !unreplaced(DeferredBackedgesB) && unreplaced(DeferredBackedgesC)
            # `created` did not exist when DeferredBackedgesD was built
            @eval using DeferredBackedgesD
            @test nbackedges(DeferredBackedgesA, :read_me) == 2
            @test (@eval DeferredBackedgesD.g()) == 1
        end
    end

    # A binding of `Main` can change before the package that names it is loaded, which does
    # not count as a replacement of an image binding (#66075)
    precompile_test_harness("binding of Main defined before loading") do load_path
        write(joinpath(load_path, "NamesMain.jl"),
              "module NamesMain
                 @eval f() = \\\$(GlobalRef(Main, :names_main_value))
                 precompile(f, ())
               end")
        Base.compilecache(Base.PkgId("NamesMain"))
        Core.eval(Main, :(const names_main_value = 1))
        @eval using NamesMain
        invokelatest() do
            RU = Base.Compiler.ReinferUtils
            @test RU.image_deps_unreplaced(RU.external_blob_index(NamesMain))
            @test NamesMain.f() === 1
            Core.eval(Main, :(const names_main_value = 2))
            @test invokelatest(NamesMain.f) === 2
        end
    end

    # The methods of a deserialized function belong to `Main` and not to a module of the image
    precompile_test_harness("binding of Main used by a deserialized function") do load_path
        file = joinpath(load_path, "function.jls")
        @invokelatest serialize(file, Core.eval(Main, :(() -> cospi(0.0))))
        write(joinpath(load_path, "DeserializedNamesMain.jl"),
              "module DeserializedNamesMain
                 using Serialization
                 const f = deserialize(\$(repr(file)))
                 callf() = f()
                 precompile(callf, ())
               end")
        Base.compilecache(Base.PkgId("DeserializedNamesMain"))
        @eval using DeserializedNamesMain
        invokelatest() do
            @test DeserializedNamesMain.f() === DeserializedNamesMain.callf() === 1.0
            Core.eval(Main, :(cospi(x) = :from_main))
            @test invokelatest(DeserializedNamesMain.f) === :from_main
            @test invokelatest(DeserializedNamesMain.callf) === :from_main
        end
    end

    finish_precompile_test!()
    """
    @test success(pipeline(`$(Base.julia_cmd()) -e $test_code`; stderr))
end

# Adding a `using` to an image module can make a name resolve that nothing has looked up
# yet: a deferred scan creates no binding, so there is no partition to replace. It must
# still count as a replacement in that image, so that an image loaded afterwards that
# reads the name is fully validated instead of having its scan deferred. The exporter is
# imported beforehand so that the runtime change only adds a `using`.
let test_code =
    """
    using Test
    include("precompile_utils.jl")

    precompile_test_harness("deferred binding backedges after using") do load_path
        write(joinpath(load_path, "DeferredUsingExporter.jl"),
              "module DeferredUsingExporter
                 export later_value
                 const later_value = 7
               end")
        write(joinpath(load_path, "DeferredUsingOwner.jl"),
              "module DeferredUsingOwner
                 import DeferredUsingExporter
               end")
        Base.compilecache(Base.PkgId("DeferredUsingOwner"))
        for name in ("DeferredUsingBefore", "DeferredUsingAfter")
            write(joinpath(load_path, name * ".jl"),
                  "module \$name
                     import DeferredUsingOwner
                     @eval read_value() = \\\$(GlobalRef(DeferredUsingOwner, :later_value))
                   end")
            Base.compilecache(Base.PkgId(name))
        end
        write(joinpath(load_path, "DeferredUsingUnrelated.jl"),
              "module DeferredUsingUnrelated
                 f() = sin(1.0)
               end")
        Base.compilecache(Base.PkgId("DeferredUsingUnrelated"))
        owner = Base.require(Main, :DeferredUsingOwner)
        before = Base.require(Main, :DeferredUsingBefore)
        unrelated = Base.require(Main, :DeferredUsingUnrelated)
        invokelatest() do
            RU = Base.Compiler.ReinferUtils
            unreplaced(m) = RU.image_deps_unreplaced(RU.external_blob_index(m))
            read_ci(m) = check_presence(Base.method_instance(m.read_value, ()), nothing)
            @test unreplaced(owner)
            @test unreplaced(before)
            @test unreplaced(unrelated)
            @test ccall(:jl_get_module_binding_or_nothing, Any, (Any, Any),
                        owner, :later_value) === nothing
            Core.eval(owner, :(using .DeferredUsingExporter))
            @test !unreplaced(owner)
            @test !unreplaced(before)
            @test unreplaced(unrelated)
            @test invokelatest(before.read_value) == 7
            after = Base.require(Main, :DeferredUsingAfter)
            @test !unreplaced(after)
            @test invokelatest(after.read_value) == 7
            # Both reads are compiled now, with the constant the name resolves to.
            # Replacing it installs the scan still pending for `before` and must
            # invalidate the code of both readers. Had the scan of `after` been deferred
            # as well, installing it here would fail its consistency check.
            before_ci, after_ci = read_ci(before), read_ci(after)
            @test before_ci isa Core.CodeInstance
            @test after_ci isa Core.CodeInstance
            world = Base.get_world_counter()
            Core.eval(owner.DeferredUsingExporter, :(const later_value = 8))
            @test before_ci.max_world <= world
            @test after_ci.max_world <= world
            @test invokelatest(before.read_value) == 8
            @test invokelatest(after.read_value) == 8
        end
    end

    finish_precompile_test!()
    """
    @test success(pipeline(`$(Base.julia_cmd()) -e $test_code`; stderr))
end

# Code cached in one image for the methods of another must be invalidated, before its
# first call, when a dependency binding or a directly referenced `Main` binding changes.
# The scans belong to the image that defines the methods: its load defers the one of
# `read_source` and performs the one of `read_main`. `read_own` only names a binding of
# its own image, so its scan is left to the image that has code for it (#65828). Change
# `Main` first so that a dependency replacement cannot install a missing `Main` edge for us.
let test_code =
    """
    using Test
    include("precompile_utils.jl")

    precompile_test_harness("deferred binding backedges for code in a later image") do load_path
        write(joinpath(load_path, "DeferredBackedgesSource.jl"),
              "module DeferredBackedgesSource
                 const value = 1
                 read_own() = value
               end")
        Base.compilecache(Base.PkgId("DeferredBackedgesSource"))
        write(joinpath(load_path, "DeferredBackedgesEarlier.jl"),
              "module DeferredBackedgesEarlier
                 import DeferredBackedgesSource
                 @eval read_source() = \\\$(GlobalRef(DeferredBackedgesSource, :value))
                 @eval read_main() = \\\$(GlobalRef(Main, :deferred_backedges_main_value))
               end")
        Base.compilecache(Base.PkgId("DeferredBackedgesEarlier"))
        write(joinpath(load_path, "DeferredBackedgesLater.jl"),
              "module DeferredBackedgesLater
                 import DeferredBackedgesSource, DeferredBackedgesEarlier
                 precompile(DeferredBackedgesSource.read_own, ())
                 precompile(DeferredBackedgesEarlier.read_source, ())
                 precompile(DeferredBackedgesEarlier.read_main, ())
               end")
        Base.compilecache(Base.PkgId("DeferredBackedgesLater"))
        @eval using DeferredBackedgesSource, DeferredBackedgesEarlier, DeferredBackedgesLater
        invokelatest() do
            RU = Base.Compiler.ReinferUtils
            @test RU.image_deps_unreplaced(RU.external_blob_index(DeferredBackedgesLater))
            own_ci = check_presence(Base.method_instance(DeferredBackedgesSource.read_own, ()), nothing)
            source_ci = check_presence(Base.method_instance(DeferredBackedgesEarlier.read_source, ()), nothing)
            main_ci = check_presence(Base.method_instance(DeferredBackedgesEarlier.read_main, ()), nothing)
            for (ci, definer) in ((own_ci, DeferredBackedgesSource),
                                  (source_ci, DeferredBackedgesEarlier),
                                  (main_ci, DeferredBackedgesEarlier))
                @test ci isa Core.CodeInstance
                @test RU.external_blob_index(ci) == RU.external_blob_index(DeferredBackedgesLater)
                @test RU.external_blob_index(Base.get_ci_mi(ci).def) == RU.external_blob_index(definer)
            end
            @test !Base.has_image_globalref(Base.get_ci_mi(own_ci).def)
            @test !isdefined(Main, :deferred_backedges_main_value)
            main_world = Base.get_world_counter()
            Core.eval(Main, :(const deferred_backedges_main_value = 7))
            @test main_ci.max_world <= main_world
            @test own_ci.max_world == source_ci.max_world == typemax(UInt)
            source_world = Base.get_world_counter()
            Core.eval(DeferredBackedgesSource, :(const value = 2))
            @test own_ci.max_world <= source_world
            @test source_ci.max_world <= source_world
            @test invokelatest(DeferredBackedgesSource.read_own) === 2
            @test invokelatest(DeferredBackedgesEarlier.read_source) === 2
            @test invokelatest(DeferredBackedgesEarlier.read_main) === 7
        end
    end

    finish_precompile_test!()
    """
    @test success(pipeline(`$(Base.julia_cmd()) -e $test_code`; stderr))
end

# A package image can hold code for a sysimage method that nothing has scanned yet. That
# scan is deferred along with those of the package's own methods (the `earlier` loop of
# `defer_image_scans!`), and a replacement in the sysimage installs it.
let test_code =
    """
    using Test
    include("precompile_utils.jl")

    precompile_test_harness("deferred binding backedges for sysimage methods") do load_path
        # Which methods the sysimage build leaves unscanned varies, so take every method
        # of Base with one argument of any type that still is.
        unscanned = Method[]
        Base.visit(Core.methodtable) do m
            if m.module === Base && m.did_scan_source == 0x00 && isdefined(m, :source) &&
                    m.source isa String && Base.has_image_globalref(m) &&
                    Base.isidentifier(m.name) && isdefinedglobal(Base, m.name) &&
                    !Base.isdeprecated(Base, m.name) &&
                    m.sig === Tuple{typeof(getglobal(Base, m.name)), Any}
                push!(unscanned, m)
            end
        end
        @test !isempty(unscanned)
        write(joinpath(load_path, "DeferredSysimageMethods.jl"),
              "module DeferredSysimageMethods
                 struct Argument end
                 for f in Any[" * join(("Base." * String(m.name) for m in unscanned), ", ") * "]
                     precompile(f, (Argument,))
                 end
               end")
        Base.compilecache(Base.PkgId("DeferredSysimageMethods"))
        @eval using DeferredSysimageMethods
        invokelatest() do
            RU = Base.Compiler.ReinferUtils
            image = RU.external_blob_index(DeferredSysimageMethods)
            # The image whose pending scans hold `m`.
            function pending_image(m)
                pending = @atomic RU.PENDING_IMAGE_SCANS.head
                while pending !== nothing
                    m in pending.methods && return pending.image
                    pending = pending.next
                end
                return nothing
            end
            # The image defines none of these methods, so only its code for them can
            # have deferred their scans.
            deferred = filter(m -> pending_image(m) == image, unscanned)
            @test !isempty(deferred)
            # A new global in a module of the sysimage is a replacement in an image
            # that every other one depends on.
            Core.eval(Base, :(const deferred_sysimage_scan_trigger = nothing))
            @test all(m -> pending_image(m) === nothing, deferred)
        end
    end

    finish_precompile_test!()
    """
    @test success(pipeline(`$(Base.julia_cmd()) -e $test_code`; stderr))
end

# Test the binding-partition machinery across the precompile boundary: cached code
# whose resolved global reads froze a binding partition must revalidate at load across
# a flag-only (`export`) partition flip, and must be invalidated when its binding is
# redirected to a different but identically-typed global partition.
let test_code =
    """
    using Test
    include("precompile_utils.jl")

    precompile_test_harness("rebinding partition precompile") do load_path
        write(joinpath(load_path, "RedirectTargets3.jl"),
              "module RedirectTargets3
                 module M1
                   export x
                   global x::Int = 1
                 end
                 module M2
                   global x::Int = 2
                 end
                 global g::Int = 0
               end")
        Base.compilecache(Base.PkgId("RedirectTargets3"))
        write(joinpath(load_path, "RedirectUser3.jl"),
              "module RedirectUser3
                 using RedirectTargets3
                 using RedirectTargets3.M1
                 getx() = x
                 getg() = RedirectTargets3.g
                 precompile(getx, ())
                 precompile(getg, ())
               end")
        Base.compilecache(Base.PkgId("RedirectUser3"))
        @eval using RedirectTargets3
        # A flag-only (`export`) partition flip on `g` before the dependent image loads:
        # revalidation must span it, keeping the cached `getg` valid from before the flip.
        exported_min = invokelatest() do
            Core.eval(RedirectTargets3, :(export g))
            b = convert(Core.Binding, GlobalRef(RedirectTargets3, :g))
            Base.lookup_binding_partition(Base.get_world_counter(), b).min_world
        end
        @eval using RedirectUser3
        invokelatest() do
            @test RedirectUser3.getg() === 0
            ci = Base.method_instance(RedirectUser3.getg, ()).cache
            @test ci.min_world < exported_min
            # Redirect the implicit `using` resolution (leaf M1.x) to the identically
            # typed M2.x: the image-loaded `getx` froze M1.x's partition and must invalidate.
            @test RedirectUser3.getx() === 1
            Core.eval(RedirectUser3, :(import RedirectTargets3.M2: x))
            invokelatest() do
                @test RedirectUser3.getx() === 2
            end
        end
    end

    finish_precompile_test!()
    """
    @test success(pipeline(`$(Base.julia_cmd()) -e $test_code`; stderr))
end

# Image Globalref smoke test
module ImageGlobalRefFlag
    using Test
    @eval fimage() = $(GlobalRef(Base, :sin))
    fnoimage() = x
    @test Base.has_image_globalref(first(methods(fimage)))
    @test !Base.has_image_globalref(first(methods(fnoimage)))
end

# Test that inference can merge ranges for partitions as long as what's being imported doesn't change
module RangeMerge
    using Test
    using InteractiveUtils

    function get_llvm(@nospecialize(f), @nospecialize(t), raw=true, dump_module=false, optimize=true)
        params = Base.CodegenParams(safepoint_on_entry=false, gcstack_arg = false, debug_info_level=Cint(2))
        d = InteractiveUtils._dump_function(InteractiveUtils.ArgInfo(f, t), false, false, raw, dump_module, :att, optimize, :none, false, "", params)
        sprint(print, d)
    end

    global x = 1
    const after_def_world = Base.get_world_counter()
    export x
    f() = x
    @test f() == 1
    @test only(methods(f)).specializations.cache.min_world <= after_def_world

    @test !contains(get_llvm(f, Tuple{}), "jl_get_binding_value")
end

# Test that we invalidate for undefined -> defined transitions (#54733)
module UndefinedTransitions
    using Test
    function foo54733()
        for i = 1:1_000_000_000
            bar54733(i)
        end
        return 1
    end
    @test_throws UndefVarError foo54733()
    let ci = first(methods(foo54733)).specializations.cache
        @test !Base.Compiler.is_nothrow(Base.Compiler.decode_effects(ci.ipo_purity_bits))
    end
    bar54733(x) = 3x
    @test foo54733() === 1
    let ci = first(methods(foo54733)).specializations.cache
        @test Base.Compiler.is_nothrow(Base.Compiler.decode_effects(ci.ipo_purity_bits))
    end
end

# Identical implicit partitions should be merged (#57923)
for binding in (convert(Core.Binding, GlobalRef(Base, :Math)),)
    # Test that these both only have two partitions
    @test isdefined(binding, :partitions)
    @test binding.partitions.next isa Core.BindingPartition
    @test !(binding.partitions.next.next isa Core.BindingPartition)
    # The last partition's `next` is a backreference to the owning binding
    @test binding.partitions.next.next === binding
end

# Test various scenarios for implicit partition merging
module MergeStress
    for i = 1:5
        @eval module $(Symbol("M$i"))
            export x, y
            const x = 1
            const y = 2
        end
    end
    const before = Base.get_world_counter()
    using .M1
    const afterM1 = Base.get_world_counter()
    using .M2
    const afterM2 = Base.get_world_counter()
    using .M3
    const afterM3 = Base.get_world_counter()
    using .M4
    const afterM4 = Base.get_world_counter()
    using .M5
    const afterM5 = Base.get_world_counter()
end

function count_partitions(b::Core.Binding)
    n = 0
    isdefined(b, :partitions) || return n
    bpart = b.partitions
    while true
        n += 1
        next = bpart.next
        next isa Core.BindingPartition || break
        bpart = next
    end
    return n
end
using Base: invoke_in_world

const xbinding = convert(Core.Binding, GlobalRef(MergeStress, :x))
function access_and_count(point)
    invoke_in_world(getglobal(MergeStress, point), getglobal, MergeStress, :x)
    count_partitions(xbinding)
end

@test count_partitions(xbinding) == 0
@test access_and_count(:afterM1) == 1
# M2 is the first change to the `usings` table after M1. The partitions
# can and should be merged
@test access_and_count(:afterM2) == 1

# There is a gap between M2 and M5 - the partitions should not be merged
@test access_and_count(:afterM5) == 2

# M4 and M5 are adjacent, these partitions should also be merged (in the opposite direction)
@test access_and_count(:afterM4) == 2

# M3 connects all, so we should have a single partition
@test access_and_count(:afterM3) == 1

# Test that delete_binding in an outdated world age works
module BindingTestModule; end
function create_and_delete_binding()
    Core.eval(BindingTestModule, :(const x = 1))
    Base.delete_binding(BindingTestModule, :x)
end
create_and_delete_binding()
@test Base.binding_kind(BindingTestModule, :x) == Base.PARTITION_KIND_GUARD

# Test that we properly invalidate bindings if the value changes, not just the
# export status (#59272)
module Invalidate59272
    using Test
    module Foo
        export Bar
        struct Bar
        # x
        end
    end
    using .Foo
    @test isa(Bar(), Foo.Bar)
    Core.eval(Foo, :(struct Bar; x; end))
    @test Bar(1) == Foo.Bar(1)
end

# A primordial constant is immutable except for flag-only changes.
let w1const = convert(Core.Binding, GlobalRef(Core, :donotdelete))
    @assert Base.binding_kind(Base.lookup_binding_partition(UInt(1), w1const)) == Base.PARTITION_KIND_CONST
    @test_throws "builtin constant" Core.eval(Core, :(const donotdelete = 42))
    @test_throws "builtin constant" Base.delete_binding(Core, :donotdelete)
    @test @invokelatest(Core.donotdelete) isa Core.Builtin # binding intact
    @test_throws "builtin constant" Core.eval(Core.Intrinsics, :(const add_int = 42))
    @test @invokelatest(Core.Intrinsics.add_int) isa Core.IntrinsicFunction # binding intact
end

# Test that two const-prop'd pseudo `CodeInstance`s for the same `MethodInstance`
# carrying *different* binding edges are both kept on the caller's edge list, so
# that redefining either binding properly invalidates the caller (#61745).
module Invalidate61745
    using Test
    module N
        const foo = "foo_unchanged"
        const bar = "bar_unchanged"
    end
    helper(s::Symbol) = getglobal(N, s)::String
    caller_both() = helper(:foo) * helper(:bar)
    @test caller_both() == "foo_unchangedbar_unchanged"
    Core.eval(N, :(const foo = "foo_changed!"))
    @test caller_both() == "foo_changed!bar_unchanged"
    Core.eval(N, :(const bar = "bar_changed!"))
    @test caller_both() == "foo_changed!bar_changed!"
end

# Test that a global access which only becomes a `getglobal(::Module, ::Symbol)`
# after inlining is still invalidated on redefinition (#61745).
module Invalidate61745_indirect
    using Test
    module M
        const foo = "unchanged"
    end
    indirect_access(modref::Module) = Base.getproperty(modref, :foo)::String
    caller() = indirect_access(M)
    @test caller() == "unchanged"
    Core.eval(M, :(const foo = "changed!"))
    @test caller() == "changed!"
end

# Test that redirecting a binding to a different typed-global partition with an
# identical declared type still invalidates code that froze the old partition.
module RedirectTypedGlobal
    using Test
    module M1
        export x
        global x::Int = 1
    end
    module M2
        global x::Int = 2
    end
    using .M1
    getx() = x
    @test getx() === 1
    # override the implicit `using` resolution (leaf M1.x) with an explicit
    # import whose leaf (M2.x) is a different binding of the same type
    import .M2: x
    invokelatest() do
        @test getx() === 2
    end
end

# A name is no longer ambiguous if one of its sources becomes undefined instead of ambiguous
module RebindingAmbiguousSource
    using Test

    module A; export x; const x = 1; end
    module B; export x; const x = 2; end
    module Undefined end
    module Ambiguous; export x; using ..A, ..B; get() = x; end
    module Importer; import ..Ambiguous: x; export x; end
    module User; using ..Ambiguous, ..B; end
    module ImporterUser; using ..Importer, ..B; end

    @test !isdefined(User, :x)
    @test !isdefined(ImporterUser, :x)
    @test_throws UndefVarError Ambiguous.get()
    const get_ci = only(methods(Ambiguous.get)).specializations.cache
    @test get_ci.max_world == typemax(UInt)
    @test_warn "undeclared at import time" Core.eval(Ambiguous, :(import ..Undefined: x))
    @test User.x == 2
    @test ImporterUser.x == 2
    # Accessing `x` still throws the same error, so code that does that stays valid
    @test get_ci.max_world == typemax(UInt)
    @test_throws UndefVarError Ambiguous.get()
end

# An import is replaced by a constant with the same value. That only matters to code which asks
# whether the global is defined here.
module RebindingImportedConst
    using Test
    module Import; export x; const x = 5; end
    using .Import
    getx() = x
    isdefined_here() = isdefinedglobal(@__MODULE__, :x, false)
    @test getx() == 5
    @test !isdefined_here()
    const getx_ci = only(methods(getx)).specializations.cache
    const x = 5
    @test isdefined_here()
    @test getx_ci.max_world == typemax(UInt)
end

# Test @reexport
module ReexportTests
    using Test
    using Base.Experimental: @reexport

    # Test dynamic export additions through reexport
    module Source1
        export s1
        s1() = "s1"
    end
    module Reexporter1
        import ..@reexport
        @reexport using ..Source1
    end
    module User1
        using ..Reexporter1
    end
    @test (:s1,) ⊆ names(Reexporter1)
    @test User1.s1() == "s1"
    Core.eval(Source1, :(s2() = "s2"; export s2))
    @test (:s1, :s2) ⊆ names(Reexporter1)
    @test User1.s2() == "s2"

    # Test reexport syntax, multiple modules
    module Source2
        export s3
        s3() = "s3"
    end
    module Reexporter2
        import ..@reexport
        @reexport using ..Source2, ..Source1
    end
    module User2
        using ..Reexporter2
    end
    @test (:s1, :s3) ⊆ names(Reexporter2)
    @test User2.s1() == "s1"
    @test User2.s3() == "s3"

    # Test same name from different modules - one with reexport, one without
    module Source3
        export same_name
        const same_name = 42
    end
    module Source4
        export same_name
        const same_name = 42
    end
    module Reexporter3
        import ..@reexport
        using ..Source4  # without reexport
        @reexport using ..Source3
    end
    module User3
        using ..Reexporter3
    end
    @test User3.same_name == 42
end

# Test some edge cases of the `*global_partition` builtins:
# notably that calling them with non-leaf partitions re-runs the import walk in the runtime world.
module PartitionImportTarget
    export ix
    global ix::Int = 11
    global iundef::Int
end
module PartitionImportUser
    using ..PartitionImportTarget           # implicit import of `ix`
    import ..PartitionImportTarget: iundef  # explicit import
end
currentpart(m::Module, s::Symbol) =
    Base.lookup_binding_partition(Base.get_world_counter(), convert(Core.Binding, GlobalRef(m, s)))
let grimplicit = GlobalRef(PartitionImportUser, :ix),
    grexplicit = GlobalRef(PartitionImportUser, :iundef),
    grleaf = GlobalRef(PartitionImportTarget, :ix),
    pimplicit = currentpart(PartitionImportUser, :ix),
    pexplicit = currentpart(PartitionImportUser, :iundef),
    pleaf = currentpart(PartitionImportTarget, :ix)
    @test Base.binding_kind(pimplicit) == Base.PARTITION_KIND_IMPLICIT_GLOBAL
    @test Base.is_some_explicit_imported(Base.binding_kind(pexplicit))
    @test Base.binding_kind(pleaf) == Base.PARTITION_KIND_GLOBAL

    @test Core.getglobal_partition(grimplicit, pimplicit, :acquire) === 11
    @test Core.getglobal_partition(grleaf, pleaf, :acquire) === 11
    @test Core.isdefinedglobal_partition(pimplicit, :acquire)
    @test !Core.isdefinedglobal_partition(pexplicit, :acquire)
    # An undefined import names the binding that was asked for, not the one it resolved to.
    err = try; Core.getglobal_partition(grexplicit, pexplicit, :acquire); catch e; e; end
    @test err isa UndefVarError && err.var === :iundef && err.scope === PartitionImportUser

    # Stores never follow the import.
    @test_throws "cannot assign a value to imported variable" Core.setglobal_partition(pimplicit, 22)
    @test_throws "cannot assign a value to imported variable" Core.swapglobal_partition(pimplicit, 22)
    @test_throws "cannot assign a value to imported variable" Core.setglobalonce_partition(pimplicit, 22)
    @test_throws "cannot assign a value to imported variable" Core.replaceglobal_partition(pimplicit, 11, 22)
    @test_throws "cannot assign a value to imported variable" Core.modifyglobal_partition(pimplicit, +, 22)
    @test PartitionImportTarget.ix === 11

    # A read through the import observes the target's current value.
    @test Core.setglobal_partition(pleaf, 12) === 12
    @test Core.getglobal_partition(grimplicit, pimplicit, :acquire) === 12
    @test Core.modifyglobal_partition(pleaf, +, 1) === (12 => 13)
    @test Core.modifyglobal_partition(pleaf, -, 2) === (13 => 11)
    @test Core.setglobal_partition(pleaf, 11) === 11
end
# The same accesses with the partition as an inference constant. The leaf folds to its
# declared type; the import does not, because inference has no edge to cover the
# world-dependent walk (and `isdefinedglobal_partition` has no tfunc at all).
let grimplicit = GlobalRef(PartitionImportUser, :ix),
    grleaf = GlobalRef(PartitionImportTarget, :ix),
    pimplicit = currentpart(PartitionImportUser, :ix),
    pleaf = currentpart(PartitionImportTarget, :ix),
    fimp = @eval(() -> Core.getglobal_partition($(QuoteNode(grimplicit)), $(QuoteNode(pimplicit)), :acquire)),
    fleaf = @eval(() -> Core.getglobal_partition($(QuoteNode(grleaf)), $(QuoteNode(pleaf)), :acquire)),
    dimp = @eval(() -> Core.isdefinedglobal_partition($(QuoteNode(pimplicit)), :acquire))
    @test Base.infer_return_type(fimp, ()) === Any
    @test Base.infer_return_type(fleaf, ()) === Int
    @test fimp() === 11
    @test fleaf() === 11
    @test dimp()
    # and the read still tracks the target it imports
    @test Core.setglobal_partition(pleaf, 13) === 13
    @test fimp() === 13
    @test Core.setglobal_partition(pleaf, 11) === 11
end

# Whatever the partition's kind, a compiled access answers from the partition it was handed,
# exactly as the builtin does -- codegen inlines the kinds that are a property of the
# partition object and leaves the other two (an import, which must be followed at the calling
# world, and a backdated constant, whose read has a side effect) on the runtime path.
module PartitionKinds
    module Inner; export ix; global ix::Int = 11; end
    using .Inner            # implicit import
    global decl             # weakly declared, no value
    global typed::Int = 5
    const c = 7
end
let kinds = (currentpart(PartitionKinds, :ix), currentpart(PartitionKinds, :decl),
             currentpart(PartitionKinds, :typed), currentpart(PartitionKinds, :c),
             currentpart(PartitionKinds, :undeclared_name))
    @test map(Base.binding_kind, kinds) == (Base.PARTITION_KIND_IMPLICIT_GLOBAL,
        Base.PARTITION_KIND_DECLARED, Base.PARTITION_KIND_GLOBAL, Base.PARTITION_KIND_CONST,
        Base.PARTITION_KIND_GUARD)
    attempt(f) = try f() catch e; (typeof(e), e isa UndefVarError ? e.var : nothing) end
    for p in kinds
        gr = Base.partition_owner(p).globalref
        read = @eval(() -> Core.getglobal_partition($(QuoteNode(gr)), $(QuoteNode(p)), :acquire))
        defined = @eval(() -> Core.isdefinedglobal_partition($(QuoteNode(p)), :acquire))
        @test attempt(read) == attempt(() -> Core.getglobal_partition(gr, p, :acquire))
        @test defined() === Core.isdefinedglobal_partition(p, :acquire)
    end
end
# A store writes to the partition it names, so that partition's kind decides whether it is
# refused and with which error. Declaring the binding later does not change the partition the
# store named, so the store keeps failing the same way.
module StaleStoreTarget end
let pguard = currentpart(StaleStoreTarget, :x),
    refused = "Global StaleStoreTarget.x does not exist and cannot be assigned."
    @test Base.binding_kind(pguard) == Base.PARTITION_KIND_GUARD
    store = @eval(() -> Core.setglobal_partition($(QuoteNode(pguard)), 99))
    @test_throws refused store()
    # the binding becomes writable, but only in a newer partition
    Core.eval(StaleStoreTarget, :(global x::Int = 5))
    @test Base.binding_kind(currentpart(StaleStoreTarget, :x)) == Base.PARTITION_KIND_GLOBAL
    @test_throws refused Core.setglobal_partition(pguard, 99)
    @test_throws refused invokelatest(store)
    @test invokelatest(getglobal, StaleStoreTarget, :x) === 5
end

# A module binding is always accessed atomically, and the compiled query reports the failure
# under the same name the runtime builtin does.
let p = currentpart(PartitionImportTarget, :ix),
    msg = "isdefined: module binding cannot be accessed non-atomically"
    @test_throws ConcurrencyViolationError(msg) Core.isdefinedglobal_partition(p, :not_atomic)
    @test_throws ConcurrencyViolationError(msg) @eval(() -> Core.isdefinedglobal_partition($(QuoteNode(p)), :not_atomic))()
end

# A deprecated declared global and a deprecated guard have the same read result (an
# untyped runtime read with `effect_free` false), but a store to the former is `nothrow`
# while a store to the latter throws. Deleting the binding must still invalidate code that
# stores to it: `binding_access_key` carries the binding identity for `DECLARED`.
module DeprecatedDeclaredDelete
    global depdecl
    Base.deprecate(@__MODULE__, :depdecl, 1)
    # n.b. `global depdecl = v` in a method would upgrade the declaration to a typed
    # global, which already carries its identity in the key.
    store_depdecl(v) = (setglobal!(@__MODULE__, :depdecl, v); nothing)
end
let m = DeprecatedDeclaredDelete
    @test Base.binding_kind(m, :depdecl) == Base.PARTITION_KIND_DECLARED
    @test Base.infer_effects(m.store_depdecl, (Int,)).nothrow
    @test precompile(m.store_depdecl, (Int,))
    ci = only(Base.specializations(only(methods(m.store_depdecl)))).cache
    @test ci.max_world == typemax(UInt)
    Base.delete_binding(m, :depdecl)
    @test Base.binding_kind(Base.lookup_binding_partition(Base.get_world_counter(), GlobalRef(m, :depdecl))) ==
        Base.PARTITION_KIND_GUARD
    @test ci.max_world != typemax(UInt)
    @test !Base.invokelatest(Base.infer_effects, m.store_depdecl, (Int,)).nothrow
end

# A backdated constant acts like an untyped global: inference types it as `Any`, and the
# optimizer must leave it as a runtime read rather than freezing its partition.
module BackdatedNotFrozen
    read_backdated() = backdated_const
    const before = Base.tls_world_age()
    const backdated_const = 1
end
let m = BackdatedNotFrozen
    @test Base.binding_kind(Base.lookup_binding_partition(m.before, GlobalRef(m, :backdated_const))) ==
        Base.PARTITION_KIND_BACKDATED_CONST
    @test Base.binding_kind(m, :backdated_const) == Base.PARTITION_KIND_CONST
    src, rt = only(code_typed(m.read_backdated, (); world=m.before))
    @test rt === Any
    @test !any(x -> x isa Core.BindingPartition, src.code)
    @test any(x -> x === GlobalRef(m, :backdated_const), src.code)
    # and in the current world it is an ordinary constant
    src, rt = only(code_typed(m.read_backdated, ()))
    @test rt === Int
end

# The inline store to a typed global never freezes the value slot's definedness at compile
# time: `setglobalonce!` compiled while the global is assigned still attempts its store, and
# the RMW kinds still null-check what they load.
module StoreNoFrozenDefinedness
    using Test
    using InteractiveUtils
    global g::Int
    g = 1
    fonce() = setglobalonce!(@__MODULE__, :g, 2)
    fswap() = swapglobal!(@__MODULE__, :g, 2)
    @test fonce() === false
    @test fswap() === 1
    @test occursin("cmpxchg", sprint(code_llvm, fonce, ()))
    @test occursin("jl_undefined_var_error", sprint(code_llvm, fswap, ()))
end

# A store to a typed global that codegen validates inline raises the same `TypeError` as
# one the runtime validates: the global form, naming the binding in `context`.
module CompiledStoreTypeError
    using Test
    module T; global ix::Int = 11; end
    rt = (m, s, v) -> setglobal!(m, s, v)
    compiled = () -> setglobal!(T, :ix, "x")
    swapped = () -> swapglobal!(T, :ix, "x")
    modified = () -> modifyglobal!(T, :ix, (_, x) -> x, "x")
    err(f, args...) = try; f(args...); catch e; e; end
    for e in (err(rt, T, :ix, "x"), err(compiled), err(swapped), err(modified))
        @test e isa TypeError
        @test e.context == GlobalRef(T, :ix)
        @test e.expected === Int && e.got == "x"
    end
    @test T.ix === 11
end

# `export x, y` is the same as `export x; export y`, even if it changes one import twice
module ExportSeveralNames
    using Test
    for exports in ((:(export x, y),), (:(export x), :(export y)), (:(export y, x),))
        m = Module()
        for def in (:(module M; const x = 1; const y = 2; end), :(module Z; using ..M; end),
                    :(module N; import ..Z: x as y; export y; end), :(module U; using ..N, ..M; gety() = y; end))
            Core.eval(m, def)
        end
        M, U = invokelatest(getglobal, m, :M), invokelatest(getglobal, m, :U)
        gety = invokelatest(getglobal, U, :gety)
        @test_throws UndefVarError invokelatest(gety)
        for def in exports
            Core.eval(M, def)
        end
        # It is 1 through `N` and 2 through `M`
        @test_throws UndefVarError invokelatest(gety)
        @test_throws UndefVarError invokelatest(getglobal, U, :y)
    end
end

# Assigning a declared global for the first time invalidates code that uses it through a cycle of `using`
module InvalidateCyclicImports
    using Test
    module S; export x; global x; end
    module A; export x; end
    module B; using ..S, ..A; export x; getx() = x; end
    Core.eval(A, :(using ..B; getx() = x))
    getters = (A.getx, B.getx)
    for getx in getters
        @test_throws UndefVarError invokelatest(getx)
    end
    Core.eval(S, :(x = 1))
    for getx in getters
        @test invokelatest(getx) == 1
    end
end

# Imports that were replaced do not get in the way of invalidating the new ones
module InvalidateReplacedImports
    using Test
    module S; export x, y; const x = 1; y = 1; end
    module J; import ..S: x; end
    module E; import ..J: x; import ..S: y; end
    Base.delete_binding(E, :x)
    Base.delete_binding(E, :y)
    @eval E (using ..S; getx() = x)
    @test E.getx() == 1
    @test E.y == 1
    @eval S const x = 2
    @test E.getx() == 2
    Base.delete_binding(S, :y)
    @test !isdefined(E, :y)
end

# An explicit import from a binding that is itself imported from the destination leaves nothing
# that either could refer to, so both are undefined until one of the imports changes
module ImportCycle
    Core.set_edition(@__MODULE__, (1, 14)) # also applies to the modules in here
    using Test
    using Base: binding_kind, PARTITION_KIND_EXPLICIT as EXPLICIT, PARTITION_KIND_IMPORTED as IMPORTED,
        PARTITION_KIND_CYCLIC_EXPLICIT as CYCLIC_EXPLICIT, PARTITION_KIND_CYCLIC_IMPORTED as CYCLIC_IMPORTED
    module Source; export a; const a = 1; end
    module Undeclared
        module Inner; import ..Undeclared: x; end
        import .Inner: x
    end
    module Longer
        module Inner1; import ..Longer: x; end
        module Inner2; using ..Inner1: x as y; end
        using .Inner2: y as x
    end
    # The latest import determines the source, also if that creates a cycle
    module FromUsing; using ..Source: a; module Inner; import ..FromUsing: a; end; end
    module FromImport; import ..Source: a; module Inner; import ..FromImport: a; end; end
    module FromImplicit; using ..Source; module Inner; import ..FromImplicit: a; end; end
    module Outside; import ..FromUsing: a; end # not part of the cycle
    getters = (() -> FromUsing.a, () -> FromUsing.Inner.a, () -> Outside.a, () -> FromImport.a,
               () -> FromImport.Inner.a, () -> FromImplicit.a, () -> FromImplicit.Inner.a)
    values() = map(g -> try g() catch err; err isa UndefVarError ? nothing : rethrow() end, getters)
    @test values() === (1, 1, 1, 1, 1, 1, 1)
    @test_warn "forms a cycle" Core.eval(FromUsing, :(using .Inner: a))
    @test_warn "forms a cycle" Core.eval(FromImport, :(using .Inner: a))
    @test_warn "forms a cycle" Core.eval(FromImplicit, :(import .Inner: a))
    @test values() === (nothing, nothing, nothing, nothing, nothing, nothing, nothing)
    kinds() = map(m -> binding_kind(m, :a), (FromUsing, FromImport, FromImplicit))
    @test kinds() == (CYCLIC_EXPLICIT, CYCLIC_IMPORTED, CYCLIC_IMPORTED)
    @test binding_kind(Undeclared, :x) == CYCLIC_IMPORTED
    @test binding_kind(Longer, :x) == CYCLIC_EXPLICIT
    @test !isdefinedglobal(Undeclared, :x) && !isdefinedglobal(Undeclared.Inner, :x)
    @test_throws UndefVarError(:x, Undeclared) Undeclared.x
    @test_throws UndefVarError(:y, Longer.Inner2) Longer.Inner2.y

    # It is still an explicit import
    @test_throws "already declared as an import" Core.eval(Undeclared, :(const x = 1))
    @test_throws "cannot assign a value to imported variable" Core.eval(Undeclared, :(x = 1))
    @test_throws "invalid method definition" Core.eval(Undeclared, :(x() = 1))
    @test :x in names(Undeclared; imported=true) && !(:x in names(Undeclared))
    @test :x in names(Longer; usings=true)
    @test Core.get_binding_type(Undeclared, :x) === Any
    @test occursin("explicit `import` from $(Undeclared.Inner).x, which forms a cycle",
                   sprint(show, Base.lookup_binding_partition(Base.get_world_counter(), GlobalRef(Undeclared, :x))))
    @test occursin("imported from `$(Undeclared.Inner).x`, which is itself imported from here",
                   sprint(Base.UndefVarError_hint, try Undeclared.x catch err; err end))

    # Repeating the import changes nothing
    world = Base.get_world_counter()
    @test_warn "forms a cycle" Core.eval(FromUsing, :(using .Inner: a))
    @test Base.get_world_counter() == world
    # `Outside` might get a value from `FromUsing` later, so this import conflicts
    @test_warn "ignoring conflicting import" Core.eval(Outside, :(import ..Source: a))

    # Any of the imports in a cycle can be replaced, after which the others apply
    Base.delete_binding(FromUsing.Inner, :a)
    @test kinds()[1] == EXPLICIT
    @test values()[1:3] === (nothing, nothing, nothing)
    Core.eval(FromUsing.Inner, :(const a = 2))
    Core.eval(FromImport.Inner, :(import ...Source: a))
    Core.eval(FromImplicit, :(using ..Source: a))
    @test values() === (2, 2, 2, 1, 1, 1, 1)
    @test kinds() == (EXPLICIT, IMPORTED, IMPORTED)
    Base.delete_binding(Longer.Inner1, :x)
    Core.eval(Longer.Inner1, :(const x = 3))
    @test Longer.x === Longer.Inner2.y === Longer.Inner1.x === 3
    @test binding_kind(Longer, :x) == EXPLICIT
    # ... and it can become a cycle again, in another place
    Base.delete_binding(Longer.Inner1, :x)
    @test_warn "forms a cycle" Core.eval(Longer.Inner1, :(import ..Longer: x))
    @test binding_kind(Longer.Inner1, :x) == CYCLIC_IMPORTED && binding_kind(Longer, :x) == EXPLICIT
    @test !isdefinedglobal(Longer, :x)

    # A binding that is imported from the same source twice, with another import in between
    module Twice
        module Inner; import ..Twice: a; end
        module Other; import ..Inner: a; end
    end
    Core.eval(Twice, :(import .Inner: a))
    Core.eval(Twice.Other, :(import ..Inner: a))
    Core.eval(Twice, :(import ..Source: a))
    Core.eval(Twice, :(import .Inner: a))
    @test binding_kind(Twice, :a) == CYCLIC_IMPORTED
    Core.eval(Twice.Inner, :(import ...Source: a))
    @test Twice.a === Twice.Inner.a === Twice.Other.a === 1
    @test binding_kind(Twice, :a) == IMPORTED

    # `using` a module that exports such a binding does not provide it, until it has a value
    module Exporter; export a; module Inner; import ..Exporter: a; end; import .Inner: a; end
    module User; using ..Exporter, ..Source; end
    @test User.a === 1
    Base.delete_binding(Exporter.Inner, :a)
    Core.eval(Exporter.Inner, :(const a = 4))
    @test Exporter.a === 4
    @test_throws UndefVarError User.a # ambiguous

    # Importing a binding that the destination defines itself does not involve a cycle
    module Owner; const a = 1; module Inner; import ..Owner: a; end; import .Inner: a; end
    @test Owner.a === Owner.Inner.a === 1
    @test binding_kind(Owner, :a) == Base.PARTITION_KIND_CONST
end

# In edition 1.13, a binding that already has a source keeps it if it is imported back from somewhere
# that got it from here, such as a submodule that adds methods to it
module ImportBack
    Core.set_edition(@__MODULE__, (1, 13)) # also applies to the modules in here
    using Test
    using Base: binding_kind, PARTITION_KIND_EXPLICIT as EXPLICIT, PARTITION_KIND_IMPORTED as IMPORTED
    module Source; f() = 1; end
    module ImportImport; import ..Source: f; module Inner; import ..ImportImport: f; f(::Int) = 2; end; end
    module ImportUsing; import ..Source: f; module Inner; import ..ImportUsing: f; end; end
    module UsingUsing; using ..Source: f; module Inner; import ..UsingUsing: f; end; end
    module UsingImport; using ..Source: f; module Inner; import ..UsingImport: f; end; end
    module Longer # with another name in between
        import ..Source: f
        module Inner1; import ..Longer: f; end
        module Inner2; using ..Inner1: f as g; end
    end
    ms = (ImportImport, ImportUsing, UsingUsing, UsingImport, Longer)
    source(m) = Base.partition_restriction(Base.lookup_binding_partition(Base.get_world_counter(), GlobalRef(m, :f)))
    world = Base.get_world_counter()
    @test_nowarn Core.eval(ImportImport, :(import .Inner: f))
    @test_nowarn Core.eval(ImportUsing, :(using .Inner: f))
    @test_nowarn Core.eval(UsingUsing, :(using .Inner: f))
    @test_nowarn Core.eval(Longer, :(import .Inner2: g as f))
    @test Base.get_world_counter() == world # nothing changed
    @test_nowarn Core.eval(UsingImport, :(import .Inner: f))
    @test map(m -> binding_kind(m, :f), ms) == (IMPORTED, IMPORTED, EXPLICIT, IMPORTED, IMPORTED)
    @test all(m -> source(m) === convert(Core.Binding, GlobalRef(Source, :f)), ms)

    # The function is the same everywhere, and `import` allows adding methods to it
    Core.eval(ImportImport, :(f(::String) = 3))
    Core.eval(UsingImport, :(f(::Symbol) = 4))
    @test_throws "must be explicitly imported" Core.eval(UsingUsing, :(f(::Char) = 5))
    getters = (() -> ImportImport.f, () -> ImportUsing.f, () -> UsingUsing.f, () -> UsingImport.f, () -> Longer.f,
               () -> ImportImport.Inner.f, () -> Longer.Inner2.g)
    @test all(g -> g() === Source.f, getters)
    @test (Source.f(), Source.f(1), Source.f(""), Source.f(:a)) == (1, 2, 3, 4)

    # They still follow the source, but not what they were imported back from
    Base.delete_binding(ImportImport.Inner, :f)
    Core.eval(ImportImport.Inner, :(const f = 5))
    @test ImportImport.f === getters[1]() === Source.f
    @test ImportImport.Inner.f === getters[6]() === 5
    Core.eval(Source, :(const f = 6))
    @test map(g -> g(), getters) === (6, 6, 6, 6, 6, 5, 6)

    # This also applies if the source is not declared yet
    module Undeclared; import ..Source: x; module Inner; import ..Undeclared: x; end; import .Inner: x; end
    @test binding_kind(Undeclared, :x) == IMPORTED
    Core.eval(Source, :(const x = 7))
    @test Undeclared.x === Undeclared.Inner.x === 7

    # Newer editions do not make this exception
    module NewEdition; import ..Source: f; module Inner; import ..NewEdition: f; end; end
    Core.set_edition(NewEdition, (1, 14))
    @test NewEdition.f === 6
    @test_warn "forms a cycle" Core.eval(NewEdition, :(import .Inner: f))
    @test !isdefined(NewEdition, :f)
end

# If the binding that is imported comes from the destination through `using`, both are undefined
# as well, but like with any other circular `using`, there is no warning
module ImplicitImportCycle
    using Test
    using Base: binding_kind, PARTITION_KIND_IMPORTED as IMPORTED
    module Source; export a; const a = 1; end
    module Direct; module Inner; using ...Source; export a; end; using .Inner; end
    module ImportFirst; module Inner; using ...Source; export a; import ..ImportFirst: a; end; using .Inner; end
    module Indirect
        module Inner1; using ...Source; export a; end
        module Inner2; using ..Inner1; export a; end
        module Inner3; using ..Inner2: a; end
        using .Inner2
    end
    module Grounded; module Inner; using ...Source; export a; end; using .Inner, ..Source; end
    module User; using ..Direct.Inner; end
    getters = (() -> Direct.a, () -> Direct.Inner.a, () -> User.a, () -> ImportFirst.a, () -> ImportFirst.Inner.a,
               () -> Indirect.a, () -> Indirect.Inner1.a, () -> Indirect.Inner2.a, () -> Indirect.Inner3.a,
               () -> Grounded.a, () -> Grounded.Inner.a)
    values() = map(g -> try g() catch err; err isa UndefVarError ? nothing : rethrow() end, getters)
    @test values() === (1, 1, 1, nothing, nothing, 1, 1, 1, 1, 1, 1)
    @test_nowarn Core.eval(Direct.Inner, :(import ..Direct: a))
    @test_nowarn Core.eval(Indirect.Inner1, :(import ..Indirect: a))
    @test_nowarn Core.eval(Grounded.Inner, :(import ..Grounded: a))
    @test values() === (nothing, nothing, nothing, nothing, nothing, nothing, nothing, nothing, nothing, 1, 1)
    @test binding_kind(Direct.Inner, :a) == IMPORTED
    @test !isdefinedglobal(Direct, :a) && !isdefinedglobal(Direct.Inner, :a)

    # They get a value as soon as there is one, and follow it
    Core.eval(Direct, :(using ..Source))
    Core.eval(ImportFirst, :(const a = 2))
    Core.eval(Indirect.Inner2, :(using ...Source))
    @test values() === (1, 1, 1, 2, 2, 1, 1, 1, 1, 1, 1)
    Core.eval(Source, :(const a = 3))
    @test values() === (3, 3, 3, 2, 2, 3, 3, 3, 3, 3, 3)
    Base.delete_binding(Source, :a)
    @test values() === (nothing, nothing, nothing, 2, 2, nothing, nothing, nothing, nothing, nothing, nothing)
end

# Importing a binding again, from somewhere else that has the same one, changes the source
module ReimportSource
    using Test
    const PARTITION_KIND_EXPLICIT = Base.PARTITION_KIND_EXPLICIT
    const PARTITION_KIND_IMPORTED = Base.PARTITION_KIND_IMPORTED
    module Source; const a = 1; end
    module Reexporter; import ..Source: a; end
    module UsingImport; using ..Source: a; import ..Reexporter: a; end
    module ImportImport; import ..Source: a; import ..Reexporter: a; end
    module UsingUsing; using ..Source: a; using ..Reexporter: a; end
    module ImportUsing; import ..Source: a; using ..Reexporter: a; end
    fs = (() -> UsingImport.a, () -> ImportImport.a, () -> UsingUsing.a, () -> ImportUsing.a)
    ms = (UsingImport, ImportImport, UsingUsing, ImportUsing)
    @test map(f -> f(), fs) === (1, 1, 1, 1)
    @test map(m -> Base.binding_kind(m, :a), ms) ==
        (PARTITION_KIND_IMPORTED, PARTITION_KIND_IMPORTED, PARTITION_KIND_EXPLICIT, PARTITION_KIND_IMPORTED)
    # Changes of the new source must reach compiled code, those of the old one must not
    Base.delete_binding(Reexporter, :a)
    Core.eval(Reexporter, :(const a = 2))
    @test map(f -> f(), fs) === map(m -> m.a, ms) === (2, 2, 2, 2)
    Base.delete_binding(Source, :a)
    Core.eval(Source, :(const a = 3))
    @test map(f -> f(), fs) === map(m -> m.a, ms) === (2, 2, 2, 2)
    # Repeating the same import changes nothing
    world = Base.get_world_counter()
    Core.eval(ImportImport, :(import ..Reexporter: a))
    @test Base.get_world_counter() == world
end

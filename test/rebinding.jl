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
    using Test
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
# `read_source` and performs the one of `read_main`. Change `Main` first so that a
# dependency replacement cannot install a missing `Main` edge for us.
let test_code =
    """
    using Test
    include("precompile_utils.jl")

    precompile_test_harness("deferred binding backedges for code in a later image") do load_path
        write(joinpath(load_path, "DeferredBackedgesSource.jl"),
              "module DeferredBackedgesSource
                 const value = 1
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
                 import DeferredBackedgesEarlier
                 precompile(DeferredBackedgesEarlier.read_source, ())
                 precompile(DeferredBackedgesEarlier.read_main, ())
               end")
        Base.compilecache(Base.PkgId("DeferredBackedgesLater"))
        @eval using DeferredBackedgesSource, DeferredBackedgesEarlier, DeferredBackedgesLater
        invokelatest() do
            RU = Base.Compiler.ReinferUtils
            @test RU.image_deps_unreplaced(RU.external_blob_index(DeferredBackedgesLater))
            source_ci = check_presence(Base.method_instance(DeferredBackedgesEarlier.read_source, ()), nothing)
            main_ci = check_presence(Base.method_instance(DeferredBackedgesEarlier.read_main, ()), nothing)
            @test source_ci isa Core.CodeInstance
            @test main_ci isa Core.CodeInstance
            for ci in (source_ci, main_ci)
                @test RU.external_blob_index(ci) == RU.external_blob_index(DeferredBackedgesLater)
                @test RU.external_blob_index(Base.get_ci_mi(ci).def) == RU.external_blob_index(DeferredBackedgesEarlier)
            end
            @test !isdefined(Main, :deferred_backedges_main_value)
            main_world = Base.get_world_counter()
            Core.eval(Main, :(const deferred_backedges_main_value = 7))
            @test main_ci.max_world <= main_world
            @test source_ci.max_world == typemax(UInt)
            source_world = Base.get_world_counter()
            Core.eval(DeferredBackedgesSource, :(const value = 2))
            @test source_ci.max_world <= source_world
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

    # What a module reexports does not depend on whether another module has used it before
    module Source5
        export s5
        const s5 = 5
    end
    module Reexporter5
        import ..@reexport
        @reexport using ..Source5
    end
    @test Base.isexported(Reexporter5, :s5)
    @test !Base.isexported(Reexporter5, :not_s5)
    module User5A
        using ..Reexporter5
    end
    module User5B
        using ..Reexporter5
    end
    @test User5A.s5 == 5
    @test User5B.s5 == 5
    @test Base.isexported(Reexporter5, :s5)
    @test :s5 in names(Reexporter5)

    # Nor does it depend on lookups in older worlds
    module OldUser5 end
    let world = Base.get_world_counter()
        Core.eval(OldUser5, :(using ..Reexporter5))
        @test_throws UndefVarError Base.invoke_in_world(world, getglobal, OldUser5, :s5)
        @test invokelatest(getglobal, OldUser5, :s5) == 5
    end

    # A module only reexports what it gets from the other module, not its own definitions
    Core.eval(Reexporter5, :(const s5 = 6))
    @test Reexporter5.s5 == 6
    @test !Base.isexported(Reexporter5, :s5)
    @test !isdefined(User5A, :s5)
    @test !isdefined(User5B, :s5)
    Base.delete_binding(Reexporter5, :s5)
    @test Base.isexported(Reexporter5, :s5)
    @test User5A.s5 == User5B.s5 == 5

    # A name is no longer reexported if only another `using` still provides it
    module Source6
        export s5
        const s5 = 5
    end
    module Reexporter6
        import ..@reexport
        using ..Source6
        @reexport using ..Source5
    end
    module User6
        using ..Reexporter6
        get() = s5
    end
    @test User6.get() == 5
    Base.set_binding_visibility!(Source5, :s5, :none)
    @test Reexporter6.s5 == 5
    @test !Base.isexported(Reexporter6, :s5)
    @test !isdefined(User6, :s5)
    @test_throws UndefVarError User6.get()

    # Names that were looked up before `@reexport using` provides them
    module Source7
        export s7
        const s7 = 7
    end
    module Reexporter7
        import ..@reexport
        using ..Source7
    end
    module User7
        using ..Reexporter7
        get() = s7
    end
    module LateUser7
        get() = s7
    end
    @test_throws UndefVarError User7.get()
    @test_throws UndefVarError LateUser7.get()
    Core.eval(Reexporter7, :(@reexport using ..Source7))
    @test User7.get() == User7.s7 == 7
    Core.eval(LateUser7, :(using ..Reexporter7))
    @test LateUser7.get() == LateUser7.s7 == 7

    # Modules can reexport each other. The results must not depend on the order of lookups.
    function reexport_cycle(body...)
        m = Module(:ReexportCycle)
        Core.eval(m, :(using Base.Experimental: @reexport))
        for (name, def) in body
            invokelatest(isdefined, m, name) || Core.eval(m, :(module $name; using Base.Experimental: @reexport; end))
            Core.eval(invokelatest(getglobal, m, name), def)
        end
        return m
    end
    lookup(m, name) = try
        getglobal(getglobal(m, name), :x)
    catch e
        e isa UndefVarError || rethrow()
        nothing
    end

    # `x` is ambiguous in both `A` and `B`, since each also gets the one from the other
    for order in ((:A, :B), (:B, :A)), using_source in (:(@reexport using ..SourceB), :(using ..SourceB))
        m = reexport_cycle(:SourceA => :(export x; const x = 1), :SourceB => :(export x; const x = 2), :B => nothing,
            :A => :(@reexport using ..SourceA), :A => :(using ..B), :B => using_source, :B => :(@reexport using ..A))
        for name in order
            @test invokelatest(lookup, m, name) === nothing
        end
        for name in order
            @test invokelatest(Base.isexported, invokelatest(getglobal, m, name), :x)
        end
    end

    # A change reaches all members of a cycle, whichever of them were looked up before
    for names in ((:A,), (:B,), (:A, :B), (:B, :A), (:User,))
        m = reexport_cycle(:S => :(export x; const x = 1), :A => nothing, :B => :(@reexport using ..S, ..A),
            :A => :(@reexport using ..B), :User => :(using ..A))
        getters = Pair{Symbol,Any}[name => Core.eval(m, :(() -> $name.x)) for name in names]
        for (name, getter) in getters
            @test invokelatest(getter) == invokelatest(lookup, m, name) == 1
        end
        Core.eval(invokelatest(getglobal, m, :S), :(const x = 2))
        for (name, getter) in getters
            @test invokelatest(getter) == 2
        end
        for name in (:A, :B, :User)
            @test invokelatest(lookup, m, name) == 2
        end
        # Members of the cycle do not keep each other's exports alive
        Base.set_binding_visibility!(invokelatest(getglobal, m, :S), :x, :none)
        for name in (:A, :B, :User)
            @test invokelatest(lookup, m, name) === nothing
            @test !invokelatest(Base.isexported, invokelatest(getglobal, m, name), :x)
        end
    end

    # Exporting a name can change what the module itself sees
    let m = reexport_cycle(:S => :(export x; const x = 1), :T => :(export x; const x = 2), :B => nothing,
            :A => :(using ..T, ..B), :B => :(using ..S), :B => :(@reexport using ..A))
        A = invokelatest(getglobal, m, :A)
        @test invokelatest(lookup, m, :A) == 2
        @test invokelatest(lookup, m, :B) == 1
        Core.eval(A, :(export x))
        @test invokelatest(lookup, m, :A) === nothing
        @test invokelatest(lookup, m, :B) === nothing
        Base.set_binding_visibility!(A, :x, :none)
        @test invokelatest(lookup, m, :A) == 2
        @test invokelatest(lookup, m, :B) == 1
    end

    # A name is only reexported if the module gets it from there, not if other imports take precedence
    let m = reexport_cycle(:S => :(export x; const x = 1), :T => :(export x; const x = 2), :R => :(@reexport using ..S),
            :R => :(using ..T), :U => :(using ..R, ..S))
        Base.deprecate(invokelatest(getglobal, m, :S), :x, 2)
        @test invokelatest(lookup, m, :R) == 2
        @test !invokelatest(Base.isexported, invokelatest(getglobal, m, :R), :x)
        @test invokelatest(lookup, m, :U) == 1
        Base.delete_binding(invokelatest(getglobal, m, :T), :x)
        @test invokelatest(lookup, m, :R) == 1
        @test invokelatest(Base.isexported, invokelatest(getglobal, m, :R), :x)
    end

    # Removing the deprecation from an import applies to all modules that are `using` it, and to later changes
    let m = reexport_cycle(:S => :(export x; const x = 1), :T => :(export x; const x = 2), :R => :(export x; using ..S),
            :U1 => :(using ..R, ..T), :U2 => :(using ..R, ..T))
        R = invokelatest(getglobal, m, :R)
        Base.deprecate(invokelatest(getglobal, m, :S), :x, 2)
        @test invokelatest(Base.isdeprecated, R, :x)
        @test invokelatest(lookup, m, :U1) == 2
        Base.deprecate(R, :x, 0)
        @test !invokelatest(Base.isdeprecated, R, :x)
        @test invokelatest(lookup, m, :U1) === nothing
        @test invokelatest(lookup, m, :U2) === nothing
        Core.eval(invokelatest(getglobal, m, :S), :(const x = 2))
        @test !invokelatest(Base.isdeprecated, R, :x)
        @test invokelatest(lookup, m, :U1) == 2
        Base.deprecate(R, :x, 2)
        @test invokelatest(Base.isdeprecated, R, :x)
    end

    # An import can change what it imports, by way of a reexport, and thereby code that uses it
    let m = reexport_cycle(:S => :(export x; const x = 1), :A => :(@reexport using ..S), :A => :(get() = x),
            :B => :(@reexport using ..A))
        A = invokelatest(getglobal, m, :A)
        @test invokelatest(lookup, m, :B) == 1
        @test invokelatest(invokelatest(getglobal, A, :get)) == 1
        Core.eval(A, :(import ..B: x))
        @test invokelatest(lookup, m, :A) === nothing
        @test_throws UndefVarError invokelatest(invokelatest(getglobal, A, :get))
    end

    # An import that was deleted does not receive changes anymore
    let m = reexport_cycle(:S => :(export x; const x = 1), :B => :(using ..S), :A => :(using ..S), :A => :(import ..B: x))
        Base.delete_binding(invokelatest(getglobal, m, :A), :x)
        Core.eval(invokelatest(getglobal, m, :B), :(import ..A: x))
        Core.eval(invokelatest(getglobal, m, :S), :(const x = 2))
        @test invokelatest(lookup, m, :A) == 2
        @test invokelatest(lookup, m, :B) == 2
    end

    # Resolving a cycle ends if a name is ambiguous among the deprecated imports, both by itself and with another one
    let m = reexport_cycle(:S1 => :(export x; const x = 1), :S2 => :(export x; const x = 2), :Empty => nothing,
            :A => :(using ..S1), :B => :(using ..S1), :P => :(import ..A: x; export x), :Q => :(import ..B: x; export x))
        for name in (:P, :Q)
            Base.deprecate(invokelatest(getglobal, m, name), :x, 1)
        end
        A, B = invokelatest(getglobal, m, :A), invokelatest(getglobal, m, :B)
        Core.eval(A, :(@reexport using ..Empty))
        Core.eval(B, :(using ..A))
        Core.eval(A, :(using ..P, ..Q))
        @test invokelatest(lookup, m, :A) == 1
        Core.eval(A, :(using ..S2))
        @test invokelatest(lookup, m, :A) === nothing
        @test invokelatest(lookup, m, :B) == 1
    end

    # Deprecated imports only count if there are no others, which depends on the whole cycle. `B` also gets the name from
    # `A`, by way of `P`, which is not deprecated.
    for order in ((:A, :B), (:B, :A)), lookup_before in (false, true)
        m = reexport_cycle(:S1 => :(export x; const x = 1), :S2 => :(export x; const x = 2), :A => :(@reexport using ..S2),
            :P => :(import ..A: x; export x), :B => :(using ..S1), :B => :(@reexport using ..P), :A => :(using ..B))
        S1, S2, B = invokelatest(getglobal, m, :S1), invokelatest(getglobal, m, :S2), invokelatest(getglobal, m, :B)
        lookups() = [invokelatest(lookup, m, name) for name in order]
        Base.deprecate(S2, :x, 2)
        lookup_before && @test lookups() == [1, 1]
        # `A` now has only deprecated imports, which are ambiguous, and then so is what `B` gets from it
        Base.deprecate(B, :x, 2)
        @test lookups() == [nothing, nothing]
        # If `S1.x` is deprecated as well, `B` ignores it
        Base.deprecate(S1, :x, 2)
        @test lookups() == [2, 2]
        Base.deprecate(B, :x, 0)
        Base.deprecate(S1, :x, 0)
        @test lookups() == [1, 1]
    end

    # Deprecating a name does not break modules that get it from each other
    for deprecated in (false, true), other_def in (:(using ..B), :(@reexport using ..B), :(using ..Dep, ..B))
        m = reexport_cycle(:Dep => :(export x; const x = 1), :A => :(using ..Dep), :B => :(import ..A: x; export x),
            :C => other_def)
        deprecated && Base.deprecate(invokelatest(getglobal, m, :Dep), :x, 2)
        Core.eval(invokelatest(getglobal, m, :C), :(export x))
        Core.eval(invokelatest(getglobal, m, :A), :(using ..C))
        for name in (:C, :B, :A)
            @test invokelatest(lookup, m, name) == 1
        end
        Core.eval(invokelatest(getglobal, m, :Dep), :(const x = 2))
        for name in (:A, :B, :C)
            @test invokelatest(lookup, m, name) == 2
        end
    end

    # `A` and `B` only get the name from each other and from the deprecated `S1`. This has to be known before resolving
    # `C`, which then ignores the deprecated `S2`, even if there is a way back from `D` to `A`.
    for way_back in (false, true), lookup_before in (false, true)
        m = reexport_cycle(:S1 => :(export x; const x = 1), :S2 => :(export x; const x = 2), :Other => nothing)
        for name in (:S1, :S2)
            Base.deprecate(invokelatest(getglobal, m, name), :x, 2)
        end
        for (name, def) in (:A => :(using ..S1), :P => :(import ..A: x; export x), :B => :(using ..P; export x),
                            :A => :(using ..B), :C => :(using ..S2, ..P), :Q => :(import ..C: x; export x), :D => :(using ..Q))
            invokelatest(isdefined, m, name) || Core.eval(m, :(module $name end))
            Core.eval(invokelatest(getglobal, m, name), def)
        end
        lookup_before && @test invokelatest(lookup, m, :D) == 1
        if way_back
            Core.eval(invokelatest(getglobal, m, :D), :(Base.Experimental.@reexport using ..Other))
            Core.eval(invokelatest(getglobal, m, :A), :(using ..D))
        end
        for value in (1, 3)
            value == 1 || Core.eval(invokelatest(getglobal, m, :S1), :(const x = $value))
            for name in (:D, :C, :B, :A)
                @test invokelatest(lookup, m, name) == value
            end
        end
    end

    # Older worlds are not affected if a cycle is first looked up while deleting a definition
    let m = reexport_cycle(:A => :(export x; const x = 2), :B => :(@reexport using ..A), :A => :(using ..B))
        world = Base.get_world_counter()
        Base.delete_binding(invokelatest(getglobal, m, :A), :x)
        for name in (:B, :A)
            @test Base.invoke_in_world(world, lookup, m, name) == 2
            @test invokelatest(lookup, m, name) === nothing
        end
    end

    # If an import is deprecated itself, it remains so when it is resolved again
    let m = reexport_cycle(:S => :(export x; const x = 1), :T => :(export x; const x = 3), :A => :(using ..S))
        A = invokelatest(getglobal, m, :A)
        Base.deprecate(A, :x, 2)
        Core.eval(A, :(export x))
        Core.eval(m, :(module User; using ..A, ..T; end))
        @test invokelatest(Base.isdeprecated, A, :x)
        @test invokelatest(lookup, m, :User) == 3
        Core.eval(invokelatest(getglobal, m, :S), :(const x = 2))
        @test invokelatest(Base.isdeprecated, A, :x)
        @test invokelatest(lookup, m, :A) == 2
        # but a deleted definition does not pass it on
        Core.eval(A, :(const x = 4))
        @test invokelatest(Base.isdeprecated, A, :x)
        Base.delete_binding(A, :x)
        @test !invokelatest(Base.isdeprecated, A, :x)
        @test invokelatest(lookup, m, :A) == 2
        @test invokelatest(lookup, m, :User) === nothing
    end

    # A module can explicitly import a name from one that is `using` it. That is not another source for the name, so it
    # remains deprecated if the original one is.
    for order in ((:A, :B), (:B, :A)), body in ((:A => :(using ..B),), (:C => :(@reexport using ..B), :A => :(using ..C)))
        m = reexport_cycle(:S => :(export x; const x = 1), :A => :(using ..S), :B => :(import ..A: x), body...)
        Base.deprecate(invokelatest(getglobal, m, :S), :x, 2)
        B = invokelatest(getglobal, m, :B)
        getter = Core.eval(B, :(() -> x))
        @test invokelatest(getter) == 1
        Core.eval(B, :(export x))
        for name in order
            @test invokelatest(lookup, m, name) == 1
        end
        length(body) == 1 && @test invokelatest(Base.isdeprecated, invokelatest(getglobal, m, :A), :x)
        @test invokelatest(getter) == 1
        # Whether an access warns can change for the module that is exporting the name
        Base.deprecate(invokelatest(getglobal, m, :S), :x, 1)
        Base.set_binding_visibility!(B, :x, :none)
        Base.set_binding_visibility!(B, :x, :export)
        Core.eval(invokelatest(getglobal, m, :S), :(const x = 2))
        @test invokelatest(getter) == 2
    end

    # The number of paths through these modules is exponential in their number
    let n = 60, mod(i) = i > n ? :M1 : Symbol(:M, i)
        m = reexport_cycle(:S => :(export x; const x = 1), (mod(i) => nothing for i in 1:n)...,
            (mod(i) => :(@reexport using ..$(mod(i+1)), ..$(mod(i+2))) for i in 1:n-1)...,
            mod(n) => :(@reexport using ..M1, ..S))
        @test invokelatest(lookup, m, :M1) == 1
    end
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

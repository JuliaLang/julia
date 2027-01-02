# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test

# Tests for @__LINE__ inside and outside of macros
# NOTE: the __LINE__ numbers for these first couple tests are significant, so
# adding any lines here will make those tests fail
@test (@__LINE__) == 8

macro macro_caller_lineno()
    @test 11 == (@__LINE__) != __source__.line > 14
    return __source__.line
end

@test @macro_caller_lineno() == (@__LINE__) > 14

# @__LINE__ in a macro expands to the location of the macrocall in the source
# while __source__.line is the location of the macro caller
macro nested_LINE_expansion()
    return quote
        return (@emit_LINE, $(__source__.line))
    end
end
macro nested_LINE_expansion2()
    return :((@emit_LINE, $(__source__.line)))
end
macro emit_LINE()
    return quote
        (@__LINE__, $(__source__.line))
    end
end
@test (@emit_LINE) == ((@__LINE__) - 3, @__LINE__)
@test @nested_LINE_expansion() == ((@__LINE__() - 4, @__LINE__() - 12), @__LINE__())
@test @nested_LINE_expansion2() == ((@__LINE__() - 5, @__LINE__() - 9), @__LINE__())

original_depot_path = copy(Base.DEPOT_PATH)
include("tempdepot.jl")
include("precompile_utils.jl")

loaded_files = String[]
push!(Base.include_callbacks, (mod::Module, fn::String) -> push!(loaded_files, fn))
include("test_sourcepath.jl")
@test length(loaded_files) == 1 && endswith(loaded_files[1], "test_sourcepath.jl")
pop!(Base.include_callbacks)
thefname = "the fname!//\\&\1*"
include_string_test_func = include_string(@__MODULE__, "include_string_test() = @__FILE__", thefname)
@test include_string_test_func() == thefname
@test include_string(@__MODULE__, "Base.source_path()", thefname) == Base.source_path()
@test isdir(Base.source_dir())
@test basename(@__FILE__) == "loading.jl"
@test isabspath(@__FILE__)

@test isdir(@__DIR__)
@test @__DIR__() == dirname(@__FILE__)
@test !endswith(@__DIR__, Base.Filesystem.path_separator)
let exename = `$(Base.julia_cmd()) --compiled-modules=yes --startup-file=no --color=no`,
    wd = sprint(show, pwd())
    s_dir = sprint(show, realpath(tempdir()))
    @test wd != s_dir
    @test readchomp(`$exename -E "@__DIR__" -i`) == wd
    @test readchomp(`$exename -E "cd(()->eval(:(@__DIR__)), $s_dir)" -i`) == s_dir
    @test readchomp(`$exename -E "@__DIR__"`) == wd # non-interactive
    @test !endswith(wd, Base.Filesystem.path_separator)
    @test !endswith(s_dir, Base.Filesystem.path_separator)
end

@test Base.in_sysimage(Base.PkgId(Base.UUID("8f399da3-3557-5675-b5ff-fb832c97cbdb"), "Libdl"))
@test Base.in_sysimage(Base.PkgId(Base.UUID("3a7fdc7e-7467-41b4-9f64-ea033d046d5b"), "NotAPackage")) == false

## Unit tests for safe file operations ##

@test Base.isaccessiblefile("/root/path/doesn't/exist") == false
@test Base.isaccessiblepath("/root/path/doesn't/exist") == false
@test Base.isaccessibledir("/root/path/doesn't/exist") == false

# Issue #5789 and PR #13542:
mktempdir() do dir
    cd(dir) do
        let true_filename = "cAsEtEsT.jl", lowered_filename="casetest.jl"
            touch(true_filename)
            @test Base.isfile_casesensitive(true_filename)
            @test !Base.isfile_casesensitive(lowered_filename)

            # check that case-sensitivity is preserved for relative paths with ghost directories.
            # Windows resolves `..` before looking at the disk, so there the file exists; elsewhere it does not.
            ghost_path = joinpath("nonexistent", "..", true_filename)
            @test Base.isfile_casesensitive(ghost_path) == isfile(ghost_path) == Sys.iswindows()
            @test !Base.isfile_casesensitive(joinpath("nonexistent", "..", lowered_filename))

            # check that case-sensitivity is preserved for relative paths with real directories:
            mkdir("realdir")
            @test Base.isfile_casesensitive(joinpath("realdir", "..", true_filename))
            @test !Base.isfile_casesensitive(joinpath("realdir", "..", lowered_filename))

            # GetLongPathNameW does not resolve case for names outside the 8.3 format.
            for name in ("CaseTestWithALongName.jl", "Case.toml", "cAsE tEsT.jl")
                touch(name)
                @test Base.isfile_casesensitive(name)
                @test !Base.isfile_casesensitive(lowercase(name))
                @test !Base.isfile_casesensitive(uppercase(name))
            end
            # Package lookup must match the filename case.
            write("CaseTestLongModuleName.jl", "module CaseTestLongModuleName end")
            old_load_path = copy(LOAD_PATH)
            try
                push!(empty!(LOAD_PATH), pwd())
                @test Base.find_package("CaseTestLongModuleName") == abspath("CaseTestLongModuleName.jl")
                @test Base.find_package("casetestlongmodulename") === nothing
                @test Base.find_package("CASETESTLONGMODULENAME") === nothing
            finally
                copy!(LOAD_PATH, old_load_path)
            end

            # Reject directories and trailing separators.
            @test !Base.isfile_casesensitive("realdir")
            @test !Base.isfile_casesensitive(joinpath("realdir", ""))
            @test !Base.isfile_casesensitive(joinpath(true_filename, ""))

            # Reject wildcard patterns.
            @test !Base.isfile_casesensitive("cAsEtEsT.j?")
            @test !Base.isfile_casesensitive("*")

            # Follow symlinks, but check the case of the link name.
            function trysymlink(target, link)
                try
                    symlink(target, link)
                    return true
                catch err
                    # Windows may require elevated privileges to create symlinks.
                    Sys.iswindows() && err isa Base.IOError && err.code == Base.UV_EPERM || rethrow()
                    @test_skip Base.isfile_casesensitive(link)
                    return false
                end
            end
            if trysymlink(true_filename, "LinkToFile.jl")
                @test Base.isfile_casesensitive("LinkToFile.jl")
                @test !Base.isfile_casesensitive("linktofile.jl")
            end
            if trysymlink("realdir", "LinkToDir.jl")
                @test !Base.isfile_casesensitive("LinkToDir.jl")
            end
            if trysymlink("nonexistent", "DanglingLink.jl")
                @test !Base.isfile_casesensitive("DanglingLink.jl")
            end

            # check that case-sensitivity only applies to basename of a path:
            if isfile(lowered_filename) # case-insensitive filesystem
                mkdir("cAsEtEsT")
                touch(joinpath("cAsEtEsT", true_filename))
                @test Base.isfile_casesensitive(joinpath("casetest", true_filename))
                @test !Base.isfile_casesensitive(joinpath("casetest", lowered_filename))
            end
        end

        # Test Unicode normalization; pertinent for OS X
        let nfc_name = "\U00F4.jl"
            touch(nfc_name)
            @test Base.isfile_casesensitive(nfc_name)
        end
    end
end

## unit tests of project parsing ##

import Base: SHA1, PkgId, load_path, identify_package, locate_package, version_slug, dummy_uuid
import UUIDs: UUID, uuid4, uuid_version
import Random: shuffle, randstring
using Test

let shastr = "ab"^20
    hash = SHA1(shastr)
    @test hash == eval(Meta.parse(repr(hash))) # check show method
    @test string(hash) == shastr
    @test "check $hash" == "check $shastr"
end

let shastr1 = "ab"^20, shastr2 = "ac"^20
    hash1 = SHA1(shastr1)
    hash2 = SHA1(shastr2)
    @test isless(hash1, hash2)
    @test !isless(hash2, hash1)
    @test !isless(hash1, hash1)
end

# Test bad SHA1 values
@test_throws ArgumentError SHA1("this is not a valid SHA1")
@test_throws ArgumentError parse(SHA1, "either is this")
@test tryparse(SHA1, "nor this") === nothing

let uuidstr = "ab"^4 * "-" * "ab"^2 * "-" * "ab"^2 * "-" * "ab"^2 * "-" * "ab"^6
    uuid = UUID(uuidstr)
    @test uuid == eval(Meta.parse(repr(uuid))) # check show method
    @test string(uuid) == uuidstr == sprint(print, uuid)
    @test "check $uuid" == "check $uuidstr"
    @test UUID(UInt128(uuid)) == uuid
    @test UUID(uuid) === uuid
    @test UUID(convert(NTuple{2, UInt64}, uuid)) == uuid
    @test UUID(convert(NTuple{4, UInt32}, uuid)) == uuid

    uuidstr2 = "ba"^4 * "-" * "ba"^2 * "-" * "ba"^2 * "-" * "ba"^2 * "-" * "ba"^6
    uuid2 = UUID(uuidstr2)
    uuids = [uuid, uuid2]
    @test (uuids .== uuid) == [true, false]

    @test parse(UUID, uuidstr2) == uuid2
end
@test_throws ArgumentError UUID("@"^4 * "-" * "@"^2 * "-" * "@"^2 * "-" * "@"^2 * "-" * "@"^6)
@test_throws ArgumentError parse(UUID, "not a UUID")
@test tryparse(UUID, "either is this") === nothing

@testset "explicit_project_deps_get" begin
    mktempdir() do dir
        project_file = joinpath(dir, "Project.toml")
        touch(project_file) # dummy_uuid calls realpath
        # various UUIDs to work with
        proj_uuid = dummy_uuid(project_file)
        root_uuid = uuid4()
        this_uuid = uuid4()

        old_load_path = copy(LOAD_PATH)
        try
            copy!(LOAD_PATH, [project_file])
            write(project_file, """
            name = "Root"
            uuid = "$root_uuid"
            [deps]
            This = "$this_uuid"
            """)
            # look up various packages by name
            root = Base.identify_package("Root")
            this = Base.identify_package("This")
            that = Base.identify_package("That")

            @test root.uuid == root_uuid
            @test this.uuid == this_uuid
            @test that === nothing

            write(project_file, """
            name = "Root"
            This = "$this_uuid"
            [deps]
            """)
            # look up various packages by name
            root = Base.identify_package("Root")
            this = Base.identify_package("This")
            that = Base.identify_package("That")

            @test root.uuid == proj_uuid
            @test this === nothing
            @test that === nothing
        finally
            copy!(LOAD_PATH, old_load_path)
        end
    end
end

# extras
@testset "extras" begin
    mktempdir() do dir
        project_file = joinpath(dir, "Project.toml")
        touch(project_file) # dummy_uuid calls realpath
        # various UUIDs to work with
        proj_uuid = dummy_uuid(project_file)
        root_uuid = uuid4()
        this_uuid = uuid4()

        old_load_path = copy(LOAD_PATH)
        try
            copy!(LOAD_PATH, [project_file])
            write(project_file, """
            name = "Root"
            uuid = "$root_uuid"
            [extras]
            This = "$this_uuid"
            """)
            # look up various packages by name
            root = Base.identify_package("Root")
            this = Base.identify_package("This")
            that = Base.identify_package("That")

            @test root.uuid == root_uuid
            @test this === nothing
            @test that === nothing

            @test Base.get_uuid_name(project_file, this_uuid) == "This"
        finally
            copy!(LOAD_PATH, old_load_path)
        end
    end
end

# Edge cases of how environments are read.
@testset "structured environments" begin
    function with_load_path(f, paths...)
        old_load_path = copy(LOAD_PATH)
        try
            copy!(LOAD_PATH, collect(String, paths))
            f()
        finally
            copy!(LOAD_PATH, old_load_path)
        end
    end
    parent_uuid = UUID("aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaaaaaa")
    trigger_uuid = UUID("bbbbbbbb-bbbb-4bbb-8bbb-bbbbbbbbbbbb")
    dep_a = UUID("11111111-1111-4111-8111-111111111111")
    dep_b = UUID("22222222-2222-4222-8222-222222222222")

    @testset "malformed project of an unrelated implicit package" begin
        mktempdir() do dir
            mkpath(joinpath(dir, "Good", "src"))
            write(joinpath(dir, "Good", "src", "Good.jl"), "module Good\nend\n")
            mkpath(joinpath(dir, "Parent", "src"))
            write(joinpath(dir, "Parent", "src", "Parent.jl"), "module Parent\nend\n")
            mkpath(joinpath(dir, "Parent", "ext"))
            write(joinpath(dir, "Parent", "ext", "ParentExt.jl"), "module ParentExt\nend\n")
            write(joinpath(dir, "Parent", "Project.toml"), """
                name = "Parent"
                uuid = "$parent_uuid"
                [weakdeps]
                Trigger = "$trigger_uuid"
                [extensions]
                ParentExt = "Trigger"
                """)
            mkpath(joinpath(dir, "Bad", "src"))
            write(joinpath(dir, "Bad", "src", "Bad.jl"), "module Bad\nend\n")
            write(joinpath(dir, "Bad", "Project.toml"), "name = \"Bad\"\nuuid = \"not-a-uuid\"\n")
            with_load_path(dir) do
                @test Base.identify_package("Good") == PkgId("Good")
                ext = PkgId(Base.uuid5(parent_uuid, "ParentExt"), "ParentExt")
                @test Base.identify_package(ext, "Trigger") == PkgId(trigger_uuid, "Trigger")
                @test Base.locate_package(ext) == joinpath(dir, "Parent", "ext", "ParentExt.jl")
            end
        end
    end

    @testset "extension triggers are dependencies of the parent" begin
        mktempdir() do dir
            project = joinpath(dir, "Project.toml")
            write(project, """
                name = "Parent"
                uuid = "$parent_uuid"
                [extras]
                Trigger = "$trigger_uuid"
                [extensions]
                ParentExt = "Trigger"
                """)
            @test_throws "trigger \"Trigger\" of extension \"ParentExt\" is not a dependency of Parent" Base.ExplicitEnv(project)
        end
        # packages with the same name
        mktempdir() do dir
            write(joinpath(dir, "Project.toml"), """
                [deps]
                ParentA = "$parent_uuid"
                ParentB = "$trigger_uuid"
                """)
            write(joinpath(dir, "Manifest.toml"), """
                manifest_format = "2.0"

                [[deps.Dup]]
                uuid = "$dep_a"
                path = "DupA"

                [[deps.Dup]]
                uuid = "$dep_b"
                path = "DupB"

                [[deps.ParentA]]
                uuid = "$parent_uuid"
                path = "ParentA"
                weakdeps = {Dup = "$dep_a"}
                    [deps.ParentA.extensions]
                    AExt = "Dup"

                [[deps.ParentB]]
                uuid = "$trigger_uuid"
                path = "ParentB"
                weakdeps = {Dup = "$dep_b"}
                    [deps.ParentB.extensions]
                    BExt = "Dup"
                """)
            with_load_path(dir) do
                ext_a = PkgId(Base.uuid5(parent_uuid, "AExt"), "AExt")
                ext_b = PkgId(Base.uuid5(trigger_uuid, "BExt"), "BExt")
                @test Base.identify_package(ext_a, "Dup") == PkgId(dep_a, "Dup")
                @test Base.identify_package(ext_b, "Dup") == PkgId(dep_b, "Dup")
            end
        end
    end

    @testset "a package is located by name and uuid" begin
        mktempdir() do dir
            root = joinpath(dir, "Real")
            mkpath(joinpath(root, "src"))
            write(joinpath(root, "src", "Real.jl"), "module Real\nend\n")
            write(joinpath(root, "src", "Wrong.jl"), "module Wrong\nend\n")
            write(joinpath(dir, "Project.toml"), "[deps]\nReal = \"$dep_a\"\n")
            write(joinpath(dir, "Manifest.toml"), """
                manifest_format = "2.0"
                [[deps.Real]]
                uuid = "$dep_a"
                path = "Real"
                """)
            with_load_path(dir) do
                @test Base.locate_package(PkgId(dep_a, "Real")) == joinpath(root, "src", "Real.jl")
                @test Base.locate_package(PkgId(dep_a, "Wrong")) === nothing
            end
        end
    end

    @testset "a project dependency without a manifest entry is searched for in later environments" begin
        mktempdir() do dir
            env1 = joinpath(dir, "Env1")
            env2 = joinpath(dir, "Env2")
            mkpath(env1)
            mkpath(joinpath(env2, "Dep", "src"))
            write(joinpath(env2, "Dep", "src", "Dep.jl"), "module Dep\nend\n")
            write(joinpath(env1, "Project.toml"), """
                name = "Pkg"
                uuid = "$parent_uuid"
                [deps]
                Dep = "$dep_a"
                """)
            write(joinpath(env2, "Project.toml"), "[deps]\nDep = \"$dep_a\"\n")
            write(joinpath(env2, "Manifest.toml"), """
                manifest_format = "2.0"
                [[deps.Dep]]
                uuid = "$dep_a"
                path = "Dep"
                """)
            with_load_path(env1, env2) do
                dep = PkgId(dep_a, "Dep")
                @test Base.locate_package(dep) == joinpath(env2, "Dep", "src", "Dep.jl")
                @test Base.locate_package(dep, joinpath(env1, "Project.toml")) === nothing
            end
        end
    end

    @testset "an extension is not taken from a later environment than its uninstalled parent" begin
        mktempdir() do dir
            env1 = joinpath(dir, "Env1")
            env2 = joinpath(dir, "Env2")
            mkpath(env1)
            mkpath(joinpath(env2, "Parent", "ext"))
            write(joinpath(env2, "Parent", "ext", "ParentExt.jl"), "module ParentExt\nend\n")
            for (env, source) in ((env1, "git-tree-sha1 = \"$("0"^40)\""), (env2, "path = \"Parent\""))
                write(joinpath(env, "Project.toml"), "[deps]\nParent = \"$parent_uuid\"\n")
                write(joinpath(env, "Manifest.toml"), """
                    manifest_format = "2.0"
                    [[deps.Parent]]
                    uuid = "$parent_uuid"
                    $source
                    weakdeps = {Trigger = "$trigger_uuid"}
                        [deps.Parent.extensions]
                        ParentExt = "Trigger"
                    [[deps.Trigger]]
                    uuid = "$trigger_uuid"
                    path = "Trigger"
                    """)
            end
            with_load_path(env1, env2) do
                ext = PkgId(Base.uuid5(parent_uuid, "ParentExt"), "ParentExt")
                @test Base.locate_package(ext) === nothing
                with_load_path(env2) do
                    @test Base.locate_package(ext) == joinpath(env2, "Parent", "ext", "ParentExt.jl")
                end
            end
        end
    end

    @testset "the project file says what the deps of the project are" begin
        mktempdir() do dir
            project = joinpath(dir, "Project.toml")
            write(project, """
                name = "Root"
                uuid = "$parent_uuid"
                [deps]
                Dep = "$dep_a"
                Weak = "$dep_b"
                [weakdeps]
                Weak = "$dep_b"
                """)
            write(joinpath(dir, "Manifest.toml"), """
                manifest_format = "2.0"
                [[deps.Dep]]
                uuid = "$dep_a"
                path = "Dep"
                [[deps.Root]]
                uuid = "$parent_uuid"
                path = "."
                """)
            env = Base.ExplicitEnv(project)
            @test env.deps[parent_uuid] == [dep_a]
            @test env.weakdeps[parent_uuid] == [dep_b]
            root = PkgId(parent_uuid, "Root")
            with_load_path(dir) do
                @test Base.identify_package(root, "Dep") == PkgId(dep_a, "Dep")
                @test Base.identify_package("Dep") == PkgId(dep_a, "Dep")
                @test Base.identify_package("Root") == root
                # a dependency that is also a weak dependency is only loadable by an extension
                @test Base.identify_package("Weak") === nothing
                @test Base.identify_package(root, "Weak") === nothing
            end
            # also for a package of a package directory
            mkpath(joinpath(dir, "pkgs", "Root", "src"))
            write(joinpath(dir, "pkgs", "Root", "src", "Root.jl"), "module Root\nend\n")
            cp(project, joinpath(dir, "pkgs", "Root", "Project.toml"))
            with_load_path(joinpath(dir, "pkgs")) do
                @test Base.identify_package(root, "Dep") == PkgId(dep_a, "Dep")
                @test Base.identify_package(root, "Weak") === nothing
            end
        end
    end

    @testset "an extension of a package whose manifest path is its entry file" begin
        mktempdir() do dir
            mkpath(joinpath(dir, "Parent", "src"))
            write(joinpath(dir, "Parent", "src", "Parent.jl"), "module Parent\nend\n")
            mkpath(joinpath(dir, "Parent", "ext"))
            write(joinpath(dir, "Parent", "ext", "ParentExt.jl"), "module ParentExt\nend\n")
            write(joinpath(dir, "Project.toml"), "[deps]\nParent = \"$parent_uuid\"\n")
            write(joinpath(dir, "Manifest.toml"), """
                manifest_format = "2.0"
                [[deps.Parent]]
                uuid = "$parent_uuid"
                path = "Parent/src/Parent.jl"
                weakdeps = {Trigger = "$trigger_uuid"}
                    [deps.Parent.extensions]
                    ParentExt = "Trigger"
                """)
            with_load_path(dir) do
                @test Base.locate_package(PkgId(parent_uuid, "Parent")) == joinpath(dir, "Parent", "src", "Parent.jl")
                ext = PkgId(Base.uuid5(parent_uuid, "ParentExt"), "ParentExt")
                @test Base.locate_package(ext) == joinpath(dir, "Parent", "ext", "ParentExt.jl")
            end
        end
    end

    @testset "a stdlib and its extensions are loaded when the tree of the manifest is not installed" begin
        mktempdir() do dir
            statistics = UUID("10745b16-79ce-11e8-11f9-7d13ad32a3b2")
            write(joinpath(dir, "Project.toml"), "[deps]\nStatistics = \"$statistics\"\n")
            write(joinpath(dir, "Manifest.toml"), """
                manifest_format = "2.0"
                [[deps.Statistics]]
                uuid = "$statistics"
                git-tree-sha1 = "$("0"^40)"
                weakdeps = {SparseArrays = "2f01184e-e22b-5df5-ae63-d93ebab69eaf"}
                    [deps.Statistics.extensions]
                    SparseArraysExt = "SparseArrays"
                """)
            with_load_path(dir) do
                root = joinpath(Sys.STDLIB, "Statistics")
                @test Base.locate_package(PkgId(statistics, "Statistics")) == joinpath(root, "src", "Statistics.jl")
                ext = PkgId(Base.uuid5(statistics, "SparseArraysExt"), "SparseArraysExt")
                @test Base.locate_package(ext) == joinpath(root, "ext", "SparseArraysExt.jl")
            end
        end
    end

    @testset "a package without a uuid is not searched for in a manifest" begin
        mktempdir() do dir
            env1, env2 = joinpath(dir, "Env1"), joinpath(dir, "Env2")
            mkpath(env1)
            mkpath(env2)
            write(joinpath(env1, "Project.toml"), "")
            write(joinpath(env1, "Manifest.toml"), "not a manifest")
            write(joinpath(env2, "Bare.jl"), "module Bare\nend\n")
            with_load_path(env1, env2) do
                @test Base.find_package("Bare") == joinpath(env2, "Bare.jl")
            end
            # the search ends at a load path entry that is not an environment too
            none = joinpath(dir, "None")
            with_load_path(none, env2) do
                @test Base.locate_package(PkgId("Bare")) == joinpath(env2, "Bare.jl")
                @test Base.locate_package(PkgId("Bare"), none) === nothing
            end
        end
    end

    @testset "preferences of the workspace of a project that has no file yet" begin
        mktempdir() do dir
            write(joinpath(dir, "Project.toml"), "[workspace]\nprojects = [\"member\"]\n[preferences]\nx = 1\n")
            mkpath(joinpath(dir, "member"))
            with_load_path(joinpath(dir, "member", "Project.toml")) do
                @test Base.get_preferences()["x"] == 1
            end
        end
    end

    @testset "explicit environments are read again when their files change" begin
        mktempdir() do dir
            project = joinpath(dir, "Project.toml")
            write(project, "[deps]\nDep = \"$dep_a\"\n")
            with_load_path(dir) do
                @test Base.identify_package("Dep") == PkgId(dep_a, "Dep")
                @test Base.locate_package(PkgId(dep_a, "Dep")) === nothing
                mkpath(joinpath(dir, "Dep", "src"))
                write(joinpath(dir, "Dep", "src", "Dep.jl"), "module Dep\nend\n")
                write(joinpath(dir, "Manifest.toml"), """
                    manifest_format = "2.0"
                    [[deps.Dep]]
                    uuid = "$dep_a"
                    path = "Dep"
                    """)
                @test Base.locate_package(PkgId(dep_a, "Dep")) == joinpath(dir, "Dep", "src", "Dep.jl")
                # of another size, as the mtime may be the same
                write(project, "[deps]\nDep = \"$dep_b\"\n\n")
                @test Base.identify_package("Dep") == PkgId(dep_b, "Dep")
            end
        end
    end
end

## functional testing of package identification, location & loading ##

saved_load_path = copy(LOAD_PATH)
saved_depot_path = copy(DEPOT_PATH)
saved_active_project = Base.ACTIVE_PROJECT[]
watcher_counter = Ref(0)
push!(Base.active_project_callbacks, () -> watcher_counter[] += 1)
push!(Base.active_project_callbacks, () -> error("broken"))

const testdefaultdepot = mkdepottempdir()
push!(empty!(LOAD_PATH), joinpath(@__DIR__, "project"))
append!(empty!(DEPOT_PATH), [testdefaultdepot, joinpath(@__DIR__, "depot")])
@test watcher_counter[] == 0
@test_logs (:error, r"active project callback .* failed") Base.set_active_project(nothing)
@test watcher_counter[] == 1
pop!(Base.active_project_callbacks)

@test load_path() == [joinpath(@__DIR__, "project", "Project.toml")]

# locate `tail(names)` package by following the search path graph through `names` starting from `where`
function recurse_package(where::PkgId, name::String, names::String...)
    pkg = identify_package(where, name)
    pkg === nothing && return nothing
    return recurse_package(pkg, names...)
end

recurse_package(pkg::String) = identify_package(pkg)
recurse_package(where::PkgId, pkg::String) = identify_package(where, pkg)

function recurse_package(name::String, names::String...)
    pkg = identify_package(name)
    pkg === nothing && return nothing
    return recurse_package(pkg, names...)
end

@testset "project & manifest identify_package & locate_package" begin
    local path
    for (names, uuid, path) in [
        ("Foo",     "767738be-2f1f-45a9-b806-0234f3164144", "project/deps/Foo1/src/Foo.jl"       ),
        ("Bar.Foo", "6f418443-bd2e-4783-b551-cdbac608adf2", "project/deps/Foo2.jl/src/Foo.jl"    ),
        ("Bar",     "2a550a13-6bab-4a91-a4ee-dff34d6b99d0", "project/deps/Bar/src/Bar.jl"        ),
        ("Foo.Baz", "6801f525-dc68-44e8-a4e8-cabd286279e7", "depot/packages/Baz/81oLe/src/Baz.jl"),
        ("Foo.Qux", "b5ec9b9c-e354-47fd-b367-a348bdc8f909", "project/deps/Qux.jl"                ),
    ]
        n = map(String, split(names, '.'))
        pkg = recurse_package(n...)
        @test pkg == PkgId(UUID(uuid), n[end])
        @test joinpath(@__DIR__, normpath(path)) == locate_package(pkg)
        @test Base.compilecache_path(pkg, "") == Base.compilecache_path(pkg, "")
    end
    @test identify_package("Baz") === nothing
    @test identify_package("Qux") === nothing
    @testset "equivalent package names" begin
         classes = [
            ["Foo"],
            ["Bar", "Foo.Bar"],
            ["Foo.Baz", "Bar.Baz", "Foo.Bar.Baz"],
            ["Bar.Foo", "Foo.Bar.Foo", "Foo.Baz.Foo", "Bar.Baz.Foo"],
            ["Foo.Qux", "Foo.Baz.Qux", "Bar.Baz.Qux", "Foo.Bar.Foo.Qux",
             "Bar.Foo.Qux", "Foo.Baz.Foo.Qux", "Bar.Baz.Foo.Qux", "Foo.Bar.Baz.Foo.Qux"],
            ["Baz", "Qux", "Bar.Qux", "Bar.Baz.Bar", "Bar.Foo.Bar", "Bar.Foo.Baz",
             "Bar.Foo.Qux.Foo", "Bar.Foo.Qux.Bar", "Bar.Foo.Qux.Baz"],
        ]
        for i = 1:length(classes)
            A = classes[i]
            for x in A
                X = recurse_package(map(String, split(x, '.'))...)
                for y in A
                    Y = recurse_package(map(String, split(y, '.'))...)
                    @test X == Y
                end
                for j = i+1:length(classes)
                    B = classes[j]
                    for z in B
                        Z = recurse_package(map(String, split(z, '.'))...)
                        @test X != Z
                    end
                end
            end
        end
    end
end

module NotPkgModule; end

@testset "project & manifest import" begin
    @test !@isdefined Foo
    @test !@isdefined Bar
    import Foo
    @test @isdefined Foo
    @test !@isdefined Bar
    import Bar
    @test @isdefined Foo
    @test @isdefined Bar

    @testset "module graph structure" begin
        local classes = Dict(
            "Foo1" => [Foo],
            "Bar"  => [Bar, Foo.Bar],
            "Baz"  => [Foo.Baz, Bar.Baz, Foo.Bar.Baz],
            "Foo2" => [Bar.Foo, Foo.Bar.Foo, Foo.Baz.Foo, Bar.Baz.Foo],
            "Qux"  => [Foo.Qux, Foo.Baz.Qux, Bar.Baz.Qux, Foo.Bar.Foo.Qux,
                       Bar.Foo.Qux, Foo.Baz.Foo.Qux, Bar.Baz.Foo.Qux,
                       Foo.Bar.Baz.Foo.Qux],
        )
        for (i, (this, mods)) in enumerate(classes)
            for x in mods
                @test x.this == this
                for y in mods
                    @test x === y
                end
                for (j, (that, mods′)) in enumerate(classes)
                    i == j && continue
                    for z in mods′
                        @test x !== z
                    end
                end
            end
        end
    end
    @test Foo.which == "path"

    @testset "pathof" begin
        @test pathof(Foo) == normpath(abspath(@__DIR__, "project/deps/Foo1/src/Foo.jl"))
        @test pathof(NotPkgModule) === nothing
    end

    @testset "pkgdir" begin
        @test pkgdir(Foo) == normpath(abspath(@__DIR__, "project/deps/Foo1"))
        @test pkgdir(Foo.SubFoo1) == normpath(abspath(@__DIR__, "project/deps/Foo1"))
        @test pkgdir(Foo.SubFoo2) == normpath(abspath(@__DIR__, "project/deps/Foo1"))
        @test pkgdir(NotPkgModule) === nothing

        @test pkgdir(Foo, "src") == normpath(abspath(@__DIR__, "project/deps/Foo1/src"))
        @test pkgdir(Foo.SubFoo1, "src") == normpath(abspath(@__DIR__, "project/deps/Foo1/src"))
        @test pkgdir(Foo.SubFoo2, "src") == normpath(abspath(@__DIR__, "project/deps/Foo1/src"))
        @test pkgdir(NotPkgModule, "src") === nothing
    end

    @testset "pkgdir of a bare module file" begin
        mktempdir() do dir
            write(joinpath(dir, "BareModFile.jl"), "__precompile__(false); module BareModFile end")
            pushfirst!(LOAD_PATH, dir)
            try
                m = Base.require(Base.PkgId("BareModFile"))
                @test pkgdir(m) === nothing
                @test pkgversion(m) === nothing
            finally
                popfirst!(LOAD_PATH)
            end
        end
    end

    @testset "pkgversion" begin
        @test pkgversion(Foo) == v"1.2.3"
        @test pkgversion(Foo.SubFoo1) == v"1.2.3"
        @test pkgversion(Foo.SubFoo2) == v"1.2.3"
        @test pkgversion(NotPkgModule) === nothing
    end

end

## systematic generation of test environments ##

const M = 3 # number of node names
const N = 12 # different UUIDs per name
const NODES = 1:M*N
const NAMES = map(string, ('A':'Z')[1:M])
const UUIDS = [uuid4() for i = 1:M, j = 1:N]
const KIND = [(i + j) % 3 for i = 1:M, j = 1:N]
const KIND0 = filter(i -> KIND[i] == 0, NODES)
const KIND2 = filter(i -> KIND[i] == 2, NODES)

# kind 0: no project file
# kind 1: project file without name or uuid
# kind 2: project file with name and uuid

# explicit env: root can be anything, everything else kind 2
# implicit env: nodes can be anything, names must be unique

# allowed dependencies between kinds (explicit and implicit):
allowed(i::Int, j::Int) = KIND[i] ≤ KIND[j] && !(KIND[i] == KIND[j] == 1)

# node names/labels
L(i::Int) = NAMES[mod1(i, M)]

# first generate random dependency graphs

const graphs = Any[]

while length(graphs) < 100
    if (flat = rand(Bool))
        root = rand(KIND0)
        pool = root ∪ filter(i -> L(i) ≠ L(root), NODES)
        size = rand(1:N)
    else
        root = rand(NODES)
        pool = filter(i -> i ≠ root, KIND2)
        size = rand(1:length(NODES)÷2)
    end
    graph = Dict(root => Int[])
    KIND[root] ≠ 0 && push!(graph[root], root)
    for _ = 1:size
        i = rand(keys(graph))
        J = filter(pool) do j
            allowed(i, j) && all(L(j) ≠ L(k) for k in graph[i])
        end
        isempty(J) && continue
        j = rand(J)
        push!(graph[i], j)
        if j ∉ keys(graph)
            graph[j] = [j]
            flat && filter!(k -> L(k) ≠ L(j), pool)
            isempty(pool) && break
        end
    end
    roots = flat ? reduce(∪, values(graph)) : graph[root]
    for i in keys(graph)
        KIND[i] == 0 && delete!(graph, i)
    end
    t = (flat, root,
        Dict(L(i) => i for i in roots),
        Dict(i => Dict(L(j) => j for j in deps) for (i, deps) in graph))
    t in graphs || push!(graphs, t)
end

# materialize dependency graphs as explicit environments

function make_entry_point(path::String, name::String, uuid::UUID)
    mkpath(dirname(path))
    open(path, "w") do io
        print(io, """
        module $name
        name = $(repr(name))
        uuid = $(repr(string(uuid)))
        end
        """)
    end
end

function make_env(flat, root, roots, graph, paths, dummies)
    pkg(i::Int) = PkgId(KIND[i] == 2 ? UUIDS[i] : get(dummies, i, nothing), L(i))
    return (flat, pkg(root),
        Dict(n => pkg(i) for (n, i) in roots),
        Dict(pkg(i) => Dict(n => pkg(j) for (n, j) in d) for (i, d) in graph),
        Dict{PkgId,Union{Nothing,String}}(pkg(i) => path for (i, path) in paths),
    )
end

const depots = [mkdepottempdir() for _ = 1:3]
const envs = Pair{String, Any}[]

append!(empty!(DEPOT_PATH), depots)

@testset "load code uniqueness" begin
    @test allunique(UUIDS)
    @test allunique(depots)
    @test allunique(DEPOT_PATH)
end

for (flat, root, roots, graph) in graphs
    if flat
        all(KIND[i] == 2 for i in values(roots)) || continue
        all(KIND[i] == 2 for i in keys(graph)) || continue
    end
    dir = mktempdir()
    dummies = Dict{Int,UUID}()
    paths = Dict{Int,Union{Nothing,String}}()
    root_path = rand([false, true, joinpath("src", "$(randstring()).jl")])

    # generate project file
    project_file = joinpath(dir, "Project.toml")
    open(project_file, "w") do io
        name, uuid, kind = L(root), UUIDS[root], KIND[root]
        kind != 0 && println(io, "name = ", repr(name))
        kind == 2 && println(io, "uuid = ", repr(string(uuid)))
        kind == 1 && (dummies[root] = dummy_uuid(project_file))
        root_path isa String && println(io, "path = ", repr(root_path))
        println(io, "[deps]")
        for (n, i) in roots
            i == root && continue
            @assert KIND[i] == 2
            println(io, "$n = ", repr(string(UUIDS[i])))
        end
        kind == 0 && return
        # generate entry point
        if root_path == false
            kind == 2 && (paths[root] = nothing)
        else
            root_path == true && (root_path = joinpath("src", "$name.jl"))
            root_path = joinpath(dir, root_path)
            make_entry_point(root_path, name, uuid)
            paths[root] = root_path
        end
    end

    # count manifest entries
    counts = Dict(name => 0 for name in NAMES)
    for (i, _) in graph
        i == root && continue
        @assert KIND[i] == 2
        counts[L(i)] += 1
    end

    # generate manifest file
    open(joinpath(dir, "Manifest.toml"), "w") do io
        for (i, deps) in graph
            i == root && continue
            name, uuid = L(i), UUIDS[i]
            println(io, "[[$name]]")
            println(io, "uuid = ", repr(string(uuid)))
            if rand() < 2/3
                sha1 = SHA1(rand(UInt8, 20))
                println(io, "git-tree-sha1 = ", repr(string(sha1)))
                path = joinpath(
                    rand(depots), "packages",
                    name, version_slug(uuid, sha1),
                    "src", "$name.jl",
                )
                make_entry_point(path, name, uuid)
                paths[i] = path # may get overwritten below
            end
            if rand() < 1/4
                path = joinpath("deps", "$(randstring()).jl")
                println(io, "path = ", repr(path))
                path = joinpath(dir, path)
                make_entry_point(path, name, uuid)
                paths[i] = path # may overwrite path above
            end
            # neither can occur, i.e. no entry in paths
            deps = delete!(copy(deps), name)
            isempty(deps) && continue
            if all(counts[n] == 1 for n in keys(deps))
                println(io, "deps = ", repr(keys(deps)))
            else
                println(io, "  [$name.deps]")
                for (n, j) in deps
                    @assert KIND[j] == 2
                    println(io, "  $n = ", repr(string(UUIDS[j])))
                end
            end
        end
    end

    push!(envs, dir => make_env(flat, root, roots, graph, paths, dummies))
end

# materialize dependency graphs as implicit environments (if possible)

for (flat, root, roots, graph) in graphs
    flat || continue
    dir = mktempdir()
    dummies = Dict{Int,UUID}()
    paths = Dict{Int,Union{Nothing,String}}()

    for (name, i) in roots
        uuid, kind = UUIDS[i], KIND[i]
        # generate package entry point
        entry = joinpath(dir, name, "src", "$name.jl")
        make_entry_point(entry, name, uuid)
        paths[i] = entry
        kind == 0 && continue
        deps = delete!(copy(graph[i]), name)
        # generate project file
        project_file = joinpath(dir, name, "Project.toml")
        open(project_file, "w") do io
            kind != 0 && println(io, "name = ", repr(name))
            kind == 2 && println(io, "uuid = ", repr(string(uuid)))
            kind != 2 && (dummies[i] = dummy_uuid(project_file))
            isempty(deps) || println(io, "[deps]")
            for (n, j) in deps
                @assert KIND[j] == 2
                println(io, "  $n = ", repr(string(UUIDS[j])))
            end
        end
    end

    push!(envs, dir => make_env(flat, root, roots, graph, paths, dummies))
end

## use generated environments to test package loading ##

function test_find(
        roots::Dict{String,PkgId},
        graph::Dict{PkgId,Dict{String,PkgId}},
        paths::Dict{PkgId,Union{Nothing,String}},
    )
    # check direct dependencies
    for name in NAMES
        id = identify_package(name)
        @test id == get(roots, name, nothing)
        path = id === nothing ? nothing : locate_package(id)
        @test path == get(paths, id, nothing)
    end
    # check indirect dependencies
    for where in keys(graph)
        where.uuid === nothing && continue
        deps = get(graph, where, Dict(where.name => where))
        for name in NAMES
            @testset let where=where, name=name
                id = identify_package(where, name)
                @test id == get(deps, name, nothing)
                path = id === nothing ? nothing : locate_package(id)
                @test path == get(paths, id, nothing)
            end
        end
    end
end

@testset "find_package with one env in load path" begin
    for idx in eachindex(envs)
        @testset let idx=idx
            (env, (_, _, roots, graph, paths)) = envs[idx]
            push!(empty!(LOAD_PATH), env)
            test_find(roots, graph, paths)
        end
    end
end

@testset "find_package with two envs in load path" begin
    for x = false:true, env1idx in (x ? (1:length(envs)) : rand(1:length(envs), 10)),
                        env2idx in (x ? rand(1:length(envs), 10) : (1:length(envs)))
        @testset let env1idx=env1idx, env2idx=env2idx
            (env1, (_, _, roots1, graph1, paths1)) = envs[env1idx]
            (env2, (_, _, roots2, graph2, paths2)) = envs[env2idx]
            push!(empty!(LOAD_PATH), env1, env2)
            roots = merge(roots2, roots1)
            graph = merge(graph2, graph1)
            paths = merge(paths2, paths1)
            test_find(roots, graph, paths)
        end
    end
end

@testset "find_package with three envs in load path" begin
    for (env1, (_, _, roots1, graph1, paths1)) in rand(envs, 10),
        (env2, (_, _, roots2, graph2, paths2)) in rand(envs, 10),
        (env3, (_, _, roots3, graph3, paths3)) in rand(envs, 10)
        push!(empty!(LOAD_PATH), env1, env2, env3)
        roots = merge(roots3, roots2, roots1)
        graph = merge(graph3, graph2, graph1)
        paths = merge(paths3, paths2, paths1)
        test_find(roots, graph, paths)
    end
end

# normalization of paths by include (#26424)
@test begin
    exc = try; include("./notarealfile.jl"); "unexpectedly reached!"; catch exc; exc; end
    @test exc isa SystemError
    exc.prefix
end == "opening file $(repr(joinpath(@__DIR__, "notarealfile.jl")))"

@testset "include of a path that is not a regular file" begin
    mktempdir() do dir
        missing_file = joinpath(dir, "missing.jl")
        for (path, errnum) in ((missing_file, Libc.ENOENT), (dir, Libc.EISDIR))
            err = try; include(path); catch e; e; end
            @test err isa SystemError
            @test err.prefix == "opening file $(repr(path))"
            @test err.errnum == errnum
        end
    end
    if Sys.isunix()
        @test include("/dev/null") === nothing
    end
end

old_act_proj = Base.ACTIVE_PROJECT[]
pushfirst!(LOAD_PATH, "@")
try
    Base.set_active_project(joinpath(@__DIR__, "TestPkg"))
    @eval using TestPkg
finally
    Base.set_active_project(old_act_proj)
    popfirst!(LOAD_PATH)
end
@test pkgversion(TestPkg) == v"1.2.3"

@testset "--project and JULIA_PROJECT paths should be absolutified" begin
    mktempdir() do dir; cd(dir) do
        mkdir("foo")
        script = """
        using Test
        old = Base.active_project()
        cd("foo")
        @test Base.active_project() == old
        """
        cmd = `$(Base.julia_cmd()) --startup-file=no -e $(script)`
        cmd = addenv(cmd, "JULIA_PROJECT" => "foo")
        cmd = pipeline(cmd; stdout, stderr)
        @test success(cmd)
    end; end
end

# Base.active_project when version directory exist in depot, but contains no project file
mktempdir() do dir
    vdir = Base.DEFAULT_LOAD_PATH[2]
    vdir = replace(vdir, "#" => VERSION.major, count = 1)
    vdir = replace(vdir, "#" => VERSION.minor, count = 1)
    vdir = replace(vdir, "#" => VERSION.patch, count = 1)
    vdir = vdir[2:end] # remove @
    vpath = joinpath(dir, "environments", vdir)
    mkpath(vpath)
    script = "@assert startswith(Base.active_project(), $(repr(vpath)))"
    cmd = `$(Base.julia_cmd()) --startup-file=no -e $(script)`
    cmd = addenv(cmd,
        "JULIA_DEPOT_PATH" => dir,
        "JULIA_LOAD_PATH" => Sys.iswindows() ? ";" : ":")
    cmd = pipeline(cmd; stdout, stderr)
    @test success(cmd)
end

function _with_empty_load_path(f::Function)
    old_load_path = copy(Base.LOAD_PATH)
    try
        empty!(Base.LOAD_PATH)
        f()
    finally
        append!(Base.LOAD_PATH, old_load_path)
    end
end
old_act_proj = Base.ACTIVE_PROJECT[]
function _with_activate(f::Function, project_file::Union{AbstractString, Nothing})
    try
        Base.ACTIVE_PROJECT[] = project_file
        f()
    finally
        Base.ACTIVE_PROJECT[] = old_act_proj
    end
end
function _activate_and_get_active_manifest_noarg(project_file::Union{AbstractString, Nothing})
    _with_activate(project_file) do
        Base.active_manifest()
    end
end

@testset "Base.active_manifest()" begin
    test_dir = @__DIR__
    test_cases = [
        (joinpath(test_dir, "TestPkg", "Project.toml"), joinpath(test_dir, "TestPkg", "Manifest.toml")),
        (joinpath(test_dir, "project", "Project.toml"), joinpath(test_dir, "project", "Manifest.toml")),
    ]

    @testset "active_manifest() - no argument passed" begin
        for (proj, expected_man) in test_cases
            @test _activate_and_get_active_manifest_noarg(proj) == expected_man
            # Base.active_manifest() should never return a file that doesn't exist:
            @test isfile(_activate_and_get_active_manifest_noarg(proj))
        end
        mktempdir() do dir
            proj = joinpath(dir, "Project.toml")

            # If the project file doesn't exist, active_manifest() should return `nothing`:
            @test _activate_and_get_active_manifest_noarg(proj) === nothing

            # If the project file exists but the manifest file does not, active_manifest() should still return `nothing`:
            touch(proj)
            @test _activate_and_get_active_manifest_noarg(proj) === nothing

            # If the project and manifest files both exist, active_manifest() should return the path to the manifest:
            manif = joinpath(dir, "Manifest.toml")
            touch(manif)
            @test _activate_and_get_active_manifest_noarg(proj) == manif
            # Base.active_manifest() should never return a file that doesn't exist:
            @test isfile(_activate_and_get_active_manifest_noarg(proj))

            # If the manifest file exists but the project file does not, active_manifest() should return `nothing`:
            rm(proj)
            @test _activate_and_get_active_manifest_noarg(proj) == nothing
        end
    end

    @testset "active_manifest(proj::AbstractString)" begin
        Base.ACTIVE_PROJECT[] = old_act_proj
        for (proj, expected_man) in test_cases
            @test Base.active_manifest(proj) == expected_man
            # Base.active_manifest() should never return a file that doesn't exist:
            @test isfile(Base.active_manifest(proj))
        end
        mktempdir() do dir
            proj = joinpath(dir, "Project.toml")

            # If the project file doesn't exist, active_manifest(proj) should return `nothing`:
            @test Base.active_manifest(proj) === nothing

            # If the project file exists but the manifest file does not, active_manifest(proj) should still return `nothing`:
            touch(proj)
            @test Base.active_manifest(proj) === nothing

            # If the project and manifest files both exist, active_manifest(proj) should return the path to the manifest:
            manif = joinpath(dir, "Manifest.toml")
            touch(manif)
            @test Base.active_manifest(proj) == manif
            # Base.active_manifest() should never return a file that doesn't exist:
            @test isfile(Base.active_manifest(proj))

            # A `manifest` entry in the project takes priority, if that file exists:
            custom = joinpath(dir, "custom", "M.toml")
            write(proj, "manifest = \"custom/M.toml\"\n")
            @test Base.active_manifest(proj) == manif
            mkpath(dirname(custom))
            touch(custom)
            @test Base.active_manifest(proj) == custom
            rm(custom)

            # If the manifest file exists but the project file does not, active_manifest(proj) should return `nothing`:
            rm(proj)
            @test Base.active_manifest(proj) === nothing
        end
    end

    @testset "ACTIVE_PROJECT[] is `nothing` => active_manifest() is nothing" begin
        _with_activate(nothing) do; _with_empty_load_path() do
            @test Base.active_manifest() === nothing
            @test Base.active_manifest(nothing) === nothing
        end; end
    end

    @testset "Project file does not exist => active_manifest() is nothing" begin
        mktempdir() do dir
            proj = joinpath(dir, "Project.toml")
            @test Base.active_manifest(proj) === nothing
            @test _activate_and_get_active_manifest_noarg(proj) === nothing
        end
    end
end

@testset "expansion of JULIA_LOAD_PATH" begin
    s = Sys.iswindows() ? ';' : ':'
    tmp = "/this/does/not/exist"
    cases = Dict{Any,Vector{String}}(
        nothing => Base.DEFAULT_LOAD_PATH,
        "" => [],
        "$s" => Base.DEFAULT_LOAD_PATH,
        "$tmp$s" => [tmp; Base.DEFAULT_LOAD_PATH],
        "$s$tmp" => [Base.DEFAULT_LOAD_PATH; tmp],
        )
    for (env, result) in pairs(cases)
        script = "LOAD_PATH == $(repr(result)) || error()"
        cmd = `$(Base.julia_cmd()) --startup-file=no -e $script`
        cmd = addenv(cmd, "JULIA_LOAD_PATH" => env)
        cmd = pipeline(cmd; stdout, stderr)
        @test success(cmd)
    end
end

@testset "expansion of JULIA_DEPOT_PATH" begin
    s = Sys.iswindows() ? ';' : ':'
    tmp = "/this/does/not/exist"
    default = joinpath(homedir(), ".julia")
    bundled = Base.append_bundled_depot_path!(String[])
    cases = Dict{Any,Vector{String}}(
        nothing => [default; bundled],
        "" => [],
        "$s" => [default; bundled],
        "$tmp$s" => [tmp; bundled],
        "$s$tmp" => [default; bundled; tmp],
        )
    for (env, result) in pairs(cases)
        script = "DEPOT_PATH == $(repr(result)) || error(\"actual depot \" * join(DEPOT_PATH,':') * \" does not match expected depot \" * join($(repr(result)), ':'))"
        cmd = `$(Base.julia_cmd()) --startup-file=no -e $script`
        cmd = addenv(cmd, "JULIA_DEPOT_PATH" => env)
        cmd = pipeline(cmd; stdout, stderr)
        @test success(cmd)
    end
end

@testset "Issue #25719" begin
    empty!(LOAD_PATH)
    @test Base.root_module(Core, :Core) == Core
    push!(LOAD_PATH, "@stdlib")
    @test Base.root_module(Base, :Test) == Test
    @test_throws KeyError(:SomeNonExistentPackage) Base.root_module(Base, :SomeNonExistentPackage)
end

## cleanup after tests ##

for (env, _) in envs
    rm(env, force=true, recursive=true)
end

append!(empty!(LOAD_PATH), saved_load_path)
append!(empty!(DEPOT_PATH), saved_depot_path)
pop!(Base.active_project_callbacks)
Base.set_active_project(saved_active_project)
@test watcher_counter[] == 3

# pkgversion should return cached version even after source is deleted
@testset "pkgversion after source deletion" begin
    mktempdir() do tmp
        pkg_dir = joinpath(tmp, "DeletedPkg")
        src_dir = joinpath(pkg_dir, "src")
        mkpath(src_dir)
        write(joinpath(pkg_dir, "Project.toml"), """
            name = "DeletedPkg"
            uuid = "a1b2c3d4-e5f6-7890-abcd-ef1234567890"
            version = "4.5.6"
            """)
        write(joinpath(src_dir, "DeletedPkg.jl"), "module DeletedPkg end")
        old_act_proj = Base.ACTIVE_PROJECT[]
        pushfirst!(LOAD_PATH, "@")
        try
            Base.set_active_project(pkg_dir)
            @eval using DeletedPkg
            m = @__MODULE__
            @test pkgversion(@invokelatest(m.DeletedPkg)) == v"4.5.6"
            rm(pkg_dir; recursive=true)
            @test pkgversion(@invokelatest(m.DeletedPkg)) == v"4.5.6"
        finally
            Base.set_active_project(old_act_proj)
            popfirst!(LOAD_PATH)
        end
    end
end

@testset "pkgrevision" begin
    mktempdir() do tmp
        rev_uuid = Base.UUID("6a1b0a7c-3d64-4c64-9a8e-1f0bd2a5a001")
        path_uuid = Base.UUID("6a1b0a7c-3d64-4c64-9a8e-1f0bd2a5a002")
        tree_hash = Base.SHA1("0123456789abcdef0123456789abcdef01234567")
        for (name, uuid, dir) in (
                ("RevPkg", rev_uuid, joinpath(tmp, "depot", "packages", "RevPkg", Base.version_slug(rev_uuid, tree_hash))),
                ("PathPkg", path_uuid, joinpath(tmp, "env", "PathPkg")))
            mkpath(joinpath(dir, "src"))
            write(joinpath(dir, "Project.toml"), """
                name = "$name"
                uuid = "$uuid"
                version = "0.1.0"
                """)
            write(joinpath(dir, "src", "$name.jl"), "__precompile__(false); module $name end")
        end
        write(joinpath(tmp, "env", "Project.toml"), """
            [deps]
            PathPkg = "$path_uuid"
            RevPkg = "$rev_uuid"
            """)
        write(joinpath(tmp, "env", "Manifest.toml"), """
            manifest_format = "2.0"

            [[deps.PathPkg]]
            path = "PathPkg"
            uuid = "$path_uuid"
            version = "0.1.0"

            [[deps.RevPkg]]
            git-tree-sha1 = "$tree_hash"
            repo-rev = "main"
            repo-url = "https://example.com/RevPkg.jl.git"
            uuid = "$rev_uuid"
            version = "0.1.0"
            """)
        pushfirst!(LOAD_PATH, joinpath(tmp, "env"))
        pushfirst!(DEPOT_PATH, joinpath(tmp, "depot"))
        try
            revpkg = Base.require(Base.PkgId(rev_uuid, "RevPkg"))
            pathpkg = Base.require(Base.PkgId(path_uuid, "PathPkg"))
            @test pkgrevision(revpkg) == "main"
            manifest = joinpath(tmp, "env", "Manifest.toml")
            write(manifest, replace(read(manifest, String), "repo-rev = \"main\"" => "repo-rev = \"dev\""))
            @test pkgrevision(revpkg) == "main"
            Base.pkgorigins[Base.PkgId(rev_uuid, "RevPkg")].revision = "other"
            @test pkgrevision(revpkg) == "other"
            @test pkgrevision(pathpkg) === nothing
            @test pkgrevision(Base) === nothing
            @test pkgrevision(@__MODULE__) === nothing
        finally
            popfirst!(LOAD_PATH)
            popfirst!(DEPOT_PATH)
        end
    end
end

# Each package gets its own UUID and edition if another one is loaded before its module is evaluated,
# also if the module is in a file that is included into `@__MODULE__` or `Base.__toplevel__`
@testset "overlapping loads from source" begin
    mktempdir() do dir
        pkgs = [Base.PkgId(Base.UUID(rand(UInt128)), name) for name in ("OverlapA", "OverlapB")]
        for ((; uuid, name), toplevel) in zip(pkgs, ("@__MODULE__", "Base.__toplevel__"))
            src = mkpath(joinpath(dir, name, "src"))
            write(joinpath(dir, name, "Project.toml"), "name = \"$name\"\nuuid = \"$uuid\"\n")
            write(joinpath(src, "$name.jl"), "__precompile__(false); Base.include($toplevel, \"impl.jl\")")
            write(joinpath(src, "impl.jl"), "module $name end")
        end
        mods = Module[]
        reached = Channel{Nothing}(2)
        go = Dict("$name.jl" => Base.Event() for (; name) in pkgs)
        # called right before a file is evaluated
        function callback(mod, path)
            push!(mods, mod)
            event = get(go, basename(path), nothing)
            event === nothing || (put!(reached, nothing); wait(event))
        end
        pushfirst!(LOAD_PATH, dir)
        push!(Base.include_callbacks, callback)
        try
            tasks = map(pkgs) do pkg
                task = @async Base.require(pkg)
                bind(reached, task) # `take!` throws if the load fails
                take!(reached)
                task
            end
            for (pkg, task) in zip(pkgs, tasks)
                notify(go["$(pkg.name).jl"])
                m = fetch(task)
                @test (Base.PkgId(m), Core.get_edition(m)) == (pkg, Base.OLDEST_EDITION)
            end
        finally
            pop!(Base.include_callbacks)
            popfirst!(LOAD_PATH)
        end
        @test mods == fill(Base.__toplevel__, 4)
    end
end

# issue #28190
module Foo28190; import Libdl; end
import .Foo28190.Libdl; import Libdl
@test Foo28190.Libdl === Libdl

@testset "include with mapexpr" begin
    let exprs = Any[]
        @test 13 === include_string(@__MODULE__, "1+1\n3*4") do ex
            ex isa LineNumberNode || push!(exprs, ex)
            Meta.isexpr(ex, :call) ? :(1 + $ex) : ex
        end
        @test exprs == [:(1 + 1), :(3 * 4)]
    end
    # test using test_exec.jl, just because that is the shortest handy file
    for incl in (include, (mapexpr,path) -> Base.include(mapexpr, @__MODULE__, path))
        let exprs = Any[]
            incl("test_exec.jl") do ex
                ex isa LineNumberNode || push!(exprs, ex)
                Meta.isexpr(ex, :macrocall) ? :nothing : ex
            end
            @test length(exprs) == 2 && exprs[1] == :(using Test)
            @test Meta.isexpr(exprs[2], :macrocall) &&
                  exprs[2].args[[1,3]] == [Symbol("@test"), :(1 == 2)]
        end
    end
end

@testset "`::AbstractString` constraint on the path argument to `include`" begin
    for m ∈ (NotPkgModule, evalfile("testhelpers/just_module.jl"))
        @Core.latestworld
        let i = m.include
            @test !applicable(i, (nothing,))
            @test !applicable(i, (identity, nothing,))
            @test !hasmethod(i, Tuple{Nothing})
            @test !hasmethod(i, Tuple{Function,Nothing})
        end
    end
end

@testset "evalfile passes ARGS to the file" begin
    mktempdir() do dir
        file = joinpath(dir, "args.jl")
        write(file, "ARGS")
        @test evalfile(file) == String[]
        @test evalfile(file, ["a"]) == ["a"]
        args = evalfile(file, Any["a", SubString("bc", 1, 1)])
        @test args == ["a", "b"] && args isa Vector{String}
    end
end

@testset "`Base.project_names` and friends" begin
    # Some functions in Pkg assumes that these tuples have the same length
    n = length(Base.project_names)
    @test length(Base.preferences_names) == n

    # there are two manifest names per project name
    @test length(Base.manifest_names) == 2n
end

@testset "Manifest formats" begin
    deps = Dict{String,Any}(
        "Serialization" => Any[Dict{String, Any}("uuid"=>"9e88b42a-f829-5b0c-bbe9-9e923198166b")],
        "Random"        => Any[Dict{String, Any}("deps"=>["Serialization"], "uuid"=>"9a3f8284-a2c9-5f02-9a11-845980a1fd5c")],
        "Logging"       => Any[Dict{String, Any}("uuid"=>"56ddb016-857b-54e1-b83d-db4d58db5568")]
    )

    @testset "v1.0" begin
        env_dir = joinpath(@__DIR__, "manifest", "v1.0")
        manifest_file = joinpath(env_dir, "Manifest.toml")
        isfile(manifest_file) || error("Reference manifest is missing")
        raw_manifest = Base.parsed_toml(manifest_file)
        @test Base.is_v1_format_manifest(raw_manifest)
        @test Base.get_deps(raw_manifest) == deps
    end

    @testset "v2.0" begin
        env_dir = joinpath(@__DIR__, "manifest", "v2.0")
        manifest_file = joinpath(env_dir, "Manifest.toml")
        isfile(manifest_file) || error("Reference manifest is missing")
        raw_manifest = Base.parsed_toml(manifest_file)
        @test Base.is_v1_format_manifest(raw_manifest) == false
        @test Base.get_deps(raw_manifest) == deps
    end
end

# TOML reads `deps = []` as a `Vector{Any}`, which must still count as no dependencies
@testset "Manifest entry with an empty deps list" begin
    mkdepottempdir() do depot
        uuid = "e1000000-0000-0000-0000-000000000001"
        trigger_uuid = "e1000000-0000-0000-0000-000000000002"
        for (name, pkg_uuid) in (("EmptyDeps", uuid), ("EmptyDepsTrigger", trigger_uuid))
            mkpath(joinpath(depot, "dev", name, "src"))
            write(joinpath(depot, "dev", name, "Project.toml"), """
                name = "$name"
                uuid = "$pkg_uuid"
                version = "0.1.0"
                """)
            write(joinpath(depot, "dev", name, "src", "$name.jl"), "module $name end\n")
        end
        mkpath(joinpath(depot, "dev", "EmptyDeps", "ext"))
        write(joinpath(depot, "dev", "EmptyDeps", "ext", "EmptyDepsExt.jl"), "module EmptyDepsExt end\n")
        project_path = joinpath(depot, "project")
        mkpath(project_path)
        write(joinpath(project_path, "Project.toml"), """
            [deps]
            EmptyDeps = "$uuid"
            EmptyDepsTrigger = "$trigger_uuid"
            """)
        write(joinpath(project_path, "Manifest.toml"), """
            manifest_format = "2.0"

            [[deps.EmptyDeps]]
            deps = []
            path = "../dev/EmptyDeps"
            uuid = "$uuid"
            version = "0.1.0"
            weakdeps = ["EmptyDepsTrigger"]

                [deps.EmptyDeps.extensions]
                EmptyDepsExt = "EmptyDepsTrigger"

            [[deps.EmptyDepsTrigger]]
            deps = []
            path = "../dev/EmptyDepsTrigger"
            uuid = "$trigger_uuid"
            version = "0.1.0"
            weakdeps = []
            """)
        old_load_path = copy(LOAD_PATH)
        old_depot_path = copy(DEPOT_PATH)
        try
            copy!(LOAD_PATH, [project_path])
            push!(empty!(DEPOT_PATH), depot)
            pkg = Base.PkgId(Base.UUID(uuid), "EmptyDeps")
            @test Base.identify_package(pkg, "EmptyDepsTrigger") === nothing
            @test Base.identify_package(pkg, "EmptyDeps") == pkg
            EmptyDeps = Base.require(pkg)
            Base.require(Base.PkgId(Base.UUID(trigger_uuid), "EmptyDepsTrigger"))
            @test Base.get_extension(EmptyDeps, :EmptyDepsExt) isa Module
        finally
            copy!(LOAD_PATH, old_load_path)
            copy!(DEPOT_PATH, old_depot_path)
        end
    end
end

@testset "Manifest with two entries for a dependency listed by name" begin
    mktempdir() do dir
        parent_uuid = "e2000000-0000-0000-0000-000000000001"
        project = joinpath(dir, "Project.toml")
        write(project, """
            [deps]
            Parent = "$parent_uuid"
            """)
        write(joinpath(dir, "Manifest.toml"), """
            manifest_format = "2.0"

            [[deps.Parent]]
            deps = ["Dep"]
            path = "Parent"
            uuid = "$parent_uuid"

                [deps.Parent.extensions]
                ParentExt = "Dep"

            [[deps.Dep]]
            path = "Dep1"
            uuid = "e2000000-0000-0000-0000-000000000002"

            [[deps.Dep]]
            path = "Dep2"
            uuid = "e2000000-0000-0000-0000-000000000003"
            """)
        parent = Base.PkgId(Base.UUID(parent_uuid), "Parent")
        msg = "expected a single entry for \"Dep\" in $(repr(joinpath(dir, "Manifest.toml")))"
        @test_throws msg Base.ExplicitEnv(project)
        old_load_path = copy(LOAD_PATH)
        try
            copy!(LOAD_PATH, [project])
            @test_throws msg Base.identify_package(parent, "Dep")
        finally
            copy!(LOAD_PATH, old_load_path)
        end
    end
end

@testset "Manifest name preferential loading" begin
    mktempdir() do tmp
        proj = joinpath(tmp, "Project.toml")
        touch(proj)
        for man_name in (
            "Manifest.toml",
            "JuliaManifest.toml",
            "Manifest-v$(VERSION.major).$(VERSION.minor).toml",
            "JuliaManifest-v$(VERSION.major).$(VERSION.minor).toml"
            )
            touch(joinpath(tmp, man_name))
            man = basename(Base.project_file_manifest_path(proj))
            @test man == man_name
        end
    end
    mktempdir() do tmp
        # check that another version isn't preferred
        proj = joinpath(tmp, "Project.toml")
        touch(proj)
        touch(joinpath(tmp, "Manifest-v1.5.toml"))
        @test Base.project_file_manifest_path(proj) === nothing
        touch(joinpath(tmp, "Manifest.toml"))
        man = basename(Base.project_file_manifest_path(proj))
        @test man == "Manifest.toml"
    end
end

@testset "Preferences loading" begin
    mktempdir() do dir
        this_uuid = uuid4()
        that_uuid = uuid4()

        # First, create outer environment with exported preferences
        mkpath(joinpath(dir, "outer_env"))
        open(joinpath(dir, "outer_env", "Project.toml"), write=true) do io
            write(io, """
            [deps]
            This = "$(this_uuid)"
            That = "$(that_uuid)"

            [preferences.This]
            pref1 = "outer-project"
            pref2 = "outer-project"
            pref3 = "outer-project"
            pref4 = "outer-project"
            pref5 = "outer-project"
            pref6 = "outer-project"

            [preferences.That]
            pref1 = "outer-project"
            """)
        end

        # Override some of those preferences above here:
        open(joinpath(dir, "outer_env", "JuliaLocalPreferences.toml"), write=true) do io
            write(io, """
            [This]
            pref2 = "outer-jlp"
            """)
        end

        # Ensure that a `JuliaLocalPreferences.toml` disables `LocalPreferences.toml`
        # We test that both overriding `pref2` and trying to clear `pref5` are ignored
        open(joinpath(dir, "outer_env", "LocalPreferences.toml"), write=true) do io
            write(io, """
            [This]
            pref2 = "outer-lp"
            __clear__ = ["pref5"]
            """)
        end

        # Next, set up an inner environment that will override some of the preferences
        # set by the outer environment, even clearing `pref6`.
        mkpath(joinpath(dir, "inner_env"))
        open(joinpath(dir, "inner_env", "Project.toml"), write=true) do io
            write(io, """
            name = "Root"
            uuid = "$(uuid4())"

            [extras]
            This = "$(this_uuid)"

            [preferences.This]
            pref3 = "inner-project"
            pref4 = "inner-project"
            __clear__ = ["pref6"]
            """)
        end

        # And have an override here as well, this time only LocalPreferences.toml
        open(joinpath(dir, "inner_env", "LocalPreferences.toml"), write=true) do io
            write(io, """
            [This]
            pref4 = "inner-lp"
            """)
        end

        # Finally, we load preferences with a stacked environment, and ensure that
        # we get the appropriate outputs:
        old_load_path = copy(LOAD_PATH)
        try
            copy!(LOAD_PATH, [joinpath(dir, "inner_env", "Project.toml"), joinpath(dir, "outer_env", "Project.toml")])

            function test_this_prefs(this_prefs)
                @test this_prefs["pref1"] == "outer-project"
                @test this_prefs["pref2"] == "outer-jlp"
                @test this_prefs["pref3"] == "inner-project"
                @test this_prefs["pref4"] == "inner-lp"
                @test this_prefs["pref5"] == "outer-project"
                @test !haskey(this_prefs, "pref6")
            end

            # Test directly loading the UUID we're interested in
            test_this_prefs(Base.get_preferences(this_uuid))

            # Also test loading _all_ preferences
            all_prefs = Base.get_preferences()
            @test haskey(all_prefs, "This")
            @test haskey(all_prefs, "That")
            @test all_prefs["That"]["pref1"] == "outer-project"

            # Ensure that the sub-tree of `This` still satisfies our tests
            test_this_prefs(all_prefs["This"])
        finally
            copy!(LOAD_PATH, old_load_path)
        end
    end
end

@testset "Preferences blob" begin
    # Tests for get_preferences_blob() and stale_prefs() - the serialization of
    # compile-time preference observations into a TOML blob embedded in cache files.
    pkg_uuid = uuid4()
    pkg2_uuid = uuid4()
    mktempdir() do dir
        # Set up a project with preferences for two packages
        write(joinpath(dir, "Project.toml"), """
        [deps]
        PkgA = "$(pkg_uuid)"
        PkgB = "$(pkg2_uuid)"

        [preferences.PkgA]
        key1 = "val1"
        key2 = 42

        [preferences.PkgB]
        flag = true
        """)

        old_load_path = copy(LOAD_PATH)
        old_compiletime_prefs = Dict(k => copy(v) for (k, v) in Base.COMPILETIME_PREFERENCES)
        try
            copy!(LOAD_PATH, [joinpath(dir, "Project.toml")])
            empty!(Base.COMPILETIME_PREFERENCES)

            # Empty COMPILETIME_PREFERENCES → empty blob (fast-path)
            @test Base.get_preferences_blob() == ""

            # A queried+set preference appears in the main table
            Base.record_compiletime_preference(pkg_uuid, "key1")
            blob = Base.get_preferences_blob()
            @test !isempty(blob)
            parsed = Base.TOML.parse(Base.TOML.Parser{nothing}(blob))
            @test parsed[string(pkg_uuid)]["key1"] == "val1"
            @test !haskey(parsed, "unset")

            # A queried+unset preference appears in the [unset] table
            empty!(Base.COMPILETIME_PREFERENCES)
            Base.record_compiletime_preference(pkg_uuid, "missing_key")
            blob = Base.get_preferences_blob()
            parsed = Base.TOML.parse(Base.TOML.Parser{nothing}(blob))
            @test haskey(parsed, "unset")
            @test "missing_key" in parsed["unset"][string(pkg_uuid)]
            @test !haskey(get(parsed, string(pkg_uuid), Dict()), "missing_key")

            # Mix of set and unset preferences for the same UUID
            empty!(Base.COMPILETIME_PREFERENCES)
            Base.record_compiletime_preference(pkg_uuid, "key1")
            Base.record_compiletime_preference(pkg_uuid, "missing_key")
            blob = Base.get_preferences_blob()
            parsed = Base.TOML.parse(Base.TOML.Parser{nothing}(blob))
            @test parsed[string(pkg_uuid)]["key1"] == "val1"
            @test "missing_key" in parsed["unset"][string(pkg_uuid)]

            # Multiple UUIDs are tracked independently
            empty!(Base.COMPILETIME_PREFERENCES)
            Base.record_compiletime_preference(pkg_uuid, "key1")
            Base.record_compiletime_preference(pkg2_uuid, "flag")
            blob = Base.get_preferences_blob()
            parsed = Base.TOML.parse(Base.TOML.Parser{nothing}(blob))
            @test parsed[string(pkg_uuid)]["key1"] == "val1"
            @test parsed[string(pkg2_uuid)]["flag"] == true

            # stale_prefs: empty blob is never stale
            @test !Base.stale_prefs("")

            # stale_prefs: set preference unchanged → not stale
            empty!(Base.COMPILETIME_PREFERENCES)
            Base.record_compiletime_preference(pkg_uuid, "key1")
            blob = Base.get_preferences_blob()
            @test !Base.stale_prefs(blob)

            # stale_prefs: set preference value changed → stale
            mktempdir() do dir2
                write(joinpath(dir2, "Project.toml"), """
                [deps]
                PkgA = "$(pkg_uuid)"

                [preferences.PkgA]
                key1 = "different"
                """)
                copy!(LOAD_PATH, [joinpath(dir2, "Project.toml")])
                @test Base.stale_prefs(blob)
                copy!(LOAD_PATH, [joinpath(dir, "Project.toml")])
            end

            # stale_prefs: set preference becomes unset → stale
            mktempdir() do dir2
                write(joinpath(dir2, "Project.toml"), """
                [deps]
                PkgA = "$(pkg_uuid)"
                """)
                copy!(LOAD_PATH, [joinpath(dir2, "Project.toml")])
                @test Base.stale_prefs(blob)
                copy!(LOAD_PATH, [joinpath(dir, "Project.toml")])
            end

            # stale_prefs: unset preference still unset → not stale
            empty!(Base.COMPILETIME_PREFERENCES)
            Base.record_compiletime_preference(pkg_uuid, "missing_key")
            blob_unset = Base.get_preferences_blob()
            @test !Base.stale_prefs(blob_unset)

            # stale_prefs: unset preference becomes set → stale
            mktempdir() do dir2
                write(joinpath(dir2, "Project.toml"), """
                [deps]
                PkgA = "$(pkg_uuid)"

                [preferences.PkgA]
                missing_key = "now_set"
                """)
                copy!(LOAD_PATH, [joinpath(dir2, "Project.toml")])
                @test Base.stale_prefs(blob_unset)
                copy!(LOAD_PATH, [joinpath(dir, "Project.toml")])
            end

            # hash collision test:
            #   https://github.com/JuliaLang/julia/issues/59345#issue-3338450603
            #
            # `1`, `1.0`, and `true` are all `isequal` in Julia, so == / isequal / hash
            # cannot distinguish these semantically distinct values, but the preferences
            # system should distinguish them since they are clearly different objects
            mktempdir() do dir_bool
                write(joinpath(dir_bool, "Project.toml"), """
                [deps]
                PkgA = "$(pkg_uuid)"

                [preferences.PkgA]
                flag = true
                """)
                copy!(LOAD_PATH, [joinpath(dir_bool, "Project.toml")])
                empty!(Base.COMPILETIME_PREFERENCES)
                Base.record_compiletime_preference(pkg_uuid, "flag")
                blob_bool = Base.get_preferences_blob()

                mktempdir() do dir_int
                    write(joinpath(dir_int, "Project.toml"), """
                    [deps]
                    PkgA = "$(pkg_uuid)"

                    [preferences.PkgA]
                    flag = 1
                    """)
                    copy!(LOAD_PATH, [joinpath(dir_int, "Project.toml")])
                    @test Base.stale_prefs(blob_bool)
                end
                copy!(LOAD_PATH, [joinpath(dir, "Project.toml")])
            end

            # hash collision test (on ≥1.13, where hash(false, UInt(0)) == UInt(0))
            #
            # the old hash-based approach for preference invalidation would fail to detect
            # the difference between `pref = false` and "no preference".
            mktempdir() do dir2
                write(joinpath(dir2, "Project.toml"), """
                [deps]
                PkgA = "$(pkg_uuid)"

                [preferences.PkgA]
                key1 = false
                """)
                copy!(LOAD_PATH, [joinpath(dir2, "Project.toml")])
                empty!(Base.COMPILETIME_PREFERENCES)
                Base.record_compiletime_preference(pkg_uuid, "key1")
                blob_false = Base.get_preferences_blob()
                mktempdir() do dir3
                    write(joinpath(dir3, "Project.toml"), """
                    [deps]
                    PkgA = "$(pkg_uuid)"
                    """)
                    copy!(LOAD_PATH, [joinpath(dir3, "Project.toml")])
                    @test Base.stale_prefs(blob_false)
                end
                copy!(LOAD_PATH, [joinpath(dir, "Project.toml")])
            end

            # Array and Dict preferences are compared by value, whatever the table order
            function use_prefs(prefs)
                project = joinpath(mktempdir(), "Project.toml")
                write(project, """
                [deps]
                PkgA = "$(pkg_uuid)"

                [preferences.PkgA]
                $prefs
                """)
                copy!(LOAD_PATH, [project])
            end
            arr = "arr = [1, 2.0, \"x\"]"
            tbl = "tbl = {a = 1, b = [true, {c = 1.5}]}"
            use_prefs("$arr\n$tbl")
            empty!(Base.COMPILETIME_PREFERENCES)
            Base.record_compiletime_preference(pkg_uuid, "arr")
            Base.record_compiletime_preference(pkg_uuid, "tbl")
            blob = Base.get_preferences_blob()
            @test !Base.stale_prefs(blob)
            use_prefs("$tbl\n$arr")
            @test !Base.stale_prefs(blob)
            use_prefs("$arr\ntbl = {b = [true, {c = 1.5}], a = 1}")
            @test !Base.stale_prefs(blob)
            for changed in ("arr = [1, 2.0]\n$tbl",
                            "arr = [1, 2.0, \"x\", 3]\n$tbl",
                            "arr = [1, 2, \"x\"]\n$tbl",
                            "arr = {a = 1}\n$tbl",
                            "$arr\ntbl = [1]",
                            "$arr\ntbl = {a = 1}",
                            "$arr\ntbl = {a = 1, z = [true, {c = 1.5}]}",
                            "$arr\ntbl = {a = 1, b = [1, {c = 1.5}]}",
                            "$arr\ntbl = {a = 1, b = [true, {c = 2.5}]}",
                            "$arr\ntbl = {a = 1, b = [true, {c = 1.5}], d = 0}")
                use_prefs(changed)
                @test Base.stale_prefs(blob)
            end
            @test !Base.toml_egal(Dict("a" => 1), IdDict("a" => 1))

            # integers too large for Int128 parse to a new BigInt each time
            use_prefs("big = 170141183460469231731687303715884105728")
            empty!(Base.COMPILETIME_PREFERENCES)
            Base.record_compiletime_preference(pkg_uuid, "big")
            blob = Base.get_preferences_blob()
            @test !Base.stale_prefs(blob)
            use_prefs("big = 170141183460469231731687303715884105729")
            @test Base.stale_prefs(blob)
        finally
            copy!(LOAD_PATH, old_load_path)
            empty!(Base.COMPILETIME_PREFERENCES)
            merge!(Base.COMPILETIME_PREFERENCES, old_compiletime_prefs)
        end
    end

    # a package adding a broad `!=` method must not invalidate the loading code
    script = """
        log = ccall(:jl_debug_method_invalidation, Any, (Cint,), 1)
        struct NotEq end
        Base.:(!=)(::NotEq, ::Any) = true
        ccall(:jl_debug_method_invalidation, Any, (Cint,), 0)
        print(any(x -> x isa Core.MethodInstance && x.def isa Method && x.def.name === :stale_prefs, log))
        """
    @test readchomp(`$(Base.julia_cmd()) --startup-file=no -e $script`) == "false"
end

@testset "Loading with incomplete manifest/depot #45977" begin
    mktempdir() do tmp
        # Set up a stacked env.
        cp(joinpath(@__DIR__, "depot"), joinpath(tmp, "depot"))

        mkdir(joinpath(tmp, "Env1"))
        mkdir(joinpath(tmp, "Global"))

        for env in ["Env1", "Global"]
            write(joinpath(tmp, env, "Project.toml"), """
            [deps]
            Baz = "6801f525-dc68-44e8-a4e8-cabd286279e7"
            """)
        end

        write(joinpath(tmp, "Global", "Manifest.toml"), """
            [[Baz]]
            uuid = "6801f525-dc68-44e8-a4e8-cabd286279e7"
            git-tree-sha1 = "efc7e24c53d6a328011975294a2c75fed2f9800a"
            """)

        # This SHA does not exist in the depot.
        write(joinpath(tmp, "Env1", "Manifest.toml"), """
            [[Baz]]
            uuid = "6801f525-dc68-44e8-a4e8-cabd286279e7"
            git-tree-sha1 = "5f2f6e72d001b014b48b26ec462f3714c342e167"
            """)


        old_load_path = copy(LOAD_PATH)
        old_depot_path = copy(DEPOT_PATH)
        try
            empty!(LOAD_PATH)
            push!(empty!(DEPOT_PATH), joinpath(tmp, "depot"))

            push!(LOAD_PATH, joinpath(tmp, "Global"))

            pkg = Base.identify_package("Baz")
            # Package in manifest in current env not present in depot
            @test Base.locate_package(pkg) !== nothing

            @test Base.find_package("Baz") !== nothing  # coverage

            pushfirst!(LOAD_PATH, joinpath(tmp, "Env1"))

            @test Base.locate_package(pkg) === nothing

            write(joinpath(tmp, "Env1", "Manifest.toml"), """
            """)
            # Package in current env not present in manifest
            pkg, env = @lock Base.require_lock Base.identify_package_env("Baz")
            @test Base.locate_package(pkg, env) === nothing
        finally
            copy!(LOAD_PATH, old_load_path)
            copy!(DEPOT_PATH, old_depot_path)
        end
    end
end

@testset "error for a missing package names the environment to instantiate #50948" begin
    mktempdir() do dir
        uuid = "7a7dd4b2-0a4f-4d2f-9c55-0d6a7c7e5f10"
        pkg = PkgId(UUID(uuid), "NotInstalled")
        mkpath(joinpath(dir, "pkg", "src"))
        write(joinpath(dir, "pkg", "src", "NotInstalled.jl"), "module NotInstalled end")
        listed = "[deps]\nNotInstalled = \"$uuid\"\n"
        entry(source) = "manifest_format = \"2.0\"\n[[deps.NotInstalled]]\nuuid = \"$uuid\"\n$source\n"
        not_in_depot = entry("git-tree-sha1 = \"$(repeat('0', 40))\"")
        for (name, project, manifest) in (("complete", listed, entry("path = \"../pkg\"")),
                                          ("not_in_depot", listed, not_in_depot),
                                          ("not_in_manifest", listed, "manifest_format = \"2.0\"\n"),
                                          ("no_manifest", listed, nothing),
                                          ("indirect", "", not_in_depot),
                                          ("unrelated", "", "manifest_format = \"2.0\"\n"))
            env = mkdir(joinpath(dir, name))
            write(joinpath(env, "Project.toml"), project)
            manifest === nothing || write(joinpath(env, "Manifest.toml"), manifest)
        end
        old_load_path = copy(LOAD_PATH)
        function load_error(envs, args...)
            copy!(LOAD_PATH, [joinpath(dir, env) for env in envs])
            err = try
                Base.require(args...)
            catch err
                err
            end
            @test err isa ArgumentError
            @test occursin("is required but does not seem to be installed:\n", err.msg)
            return err.msg
        end
        hint(env) = " - Run `Pkg.instantiate()` in the environment $(repr(joinpath(dir, env))) to install all recorded dependencies.\n"
        try
            # the environment that lists the package, although the next one has it
            for env in ("not_in_depot", "not_in_manifest", "no_manifest")
                @test occursin(hint(env), load_error([env], Main, :NotInstalled))
                @test occursin(hint(env), load_error(["unrelated", env, "complete"], Main, :NotInstalled))
            end
            # an environment before that one can end the search too
            @test occursin(hint("indirect"), load_error(["indirect", "complete"], Main, :NotInstalled))
            @test occursin(hint("indirect"), load_error(["unrelated", "indirect", "complete"], pkg))
            # no environment records the package
            for (env, pkg) in (("unrelated", pkg), ("complete", PkgId("NotInstalled")))
                @test occursin(" - Run `Pkg.instantiate()` to install all recorded dependencies.\n", load_error([env], pkg))
            end
        finally
            copy!(LOAD_PATH, old_load_path)
        end
    end
end

# A package loading something that is not its dependency points at manifests resolved by another julia
@testset "missing dependency error lists manifests from other julia versions" begin
    mktempdir() do dir
        this_version = isempty(VERSION.prerelease) ? string(VERSION) :
            string(Base.thispatch(VERSION), "-", VERSION.prerelease[1])
        envs = Dict{String, String}()
        for (name, julia_version) in (("old", "1.0.0"), ("prerelease", string(Base.thispatch(VERSION), "-zzz")),
                                      ("current", this_version), ("unversioned", nothing))
            env = joinpath(dir, name)
            mkpath(env)
            write(joinpath(env, "Project.toml"), "[deps]\n")
            write(joinpath(env, "Manifest.toml"), julia_version === nothing ? "" : """
                julia_version = "$julia_version"
                manifest_format = "2.0"
                """)
            envs[name] = joinpath(env, "Manifest.toml")
        end
        noproject = joinpath(dir, "noproject")
        mkpath(noproject)
        old_load_path = copy(LOAD_PATH)
        try
            copy!(LOAD_PATH, [joinpath(dir, name) for name in ("old", "prerelease", "current", "unversioned", "noproject")])
            err = try
                Base.require(Test, :NotADependency)
            catch err
                err
            end
            @test err isa ArgumentError
            @test startswith(err.msg, "Cannot load (`using/import`) module NotADependency into module Test in package Test\n")
            @test occursin("resolved with a different\n  julia version", err.msg)
            @test occursin("\n    $(envs["old"]) (v1.0.0)\n", err.msg)
            @test occursin("\n    $(envs["prerelease"]) (v$(Base.thispatch(VERSION))-zzz)\n", err.msg)
            @test occursin("\n    $(envs["unversioned"]) (julia version not recorded)\n", err.msg)
            @test occursin("different DEV version", err.msg) == (this_version == "$(Base.thispatch(VERSION))-DEV")
            @test occursin("\n    $(envs["current"])\n", err.msg) == (this_version == "$(Base.thispatch(VERSION))-DEV")
            @test occursin("Try `Pkg.instantiate()`", err.msg)
        finally
            copy!(LOAD_PATH, old_load_path)
        end
    end
end

@testset "entry-point file whose name has the wrong case #29938" begin
    mktempdir() do dir
        uuid = "46c74a11-416d-571a-8466-59f4bcfc4ddb"
        pkg = PkgId(UUID(uuid), "WrongCase")
        pkgs = mkdir(joinpath(dir, "pkgs"))
        project = joinpath(pkgs, "WrongCase")
        file = joinpath(mkpath(joinpath(project, "src")), "wrongcase.jl")
        write(joinpath(project, "Project.toml"), "name = \"WrongCase\"\nuuid = \"$uuid\"\n")
        env = mkdir(joinpath(dir, "env"))
        write(joinpath(env, "Project.toml"), "[deps]\nWrongCase = \"$uuid\"\n")
        write(joinpath(env, "Manifest.toml"), """
            manifest_format = "2.0"
            [[deps.WrongCase]]
            path = "../pkgs/WrongCase"
            uuid = "$uuid"
            """)
        files = mkdir(joinpath(dir, "files"))
        message(file) = "- The file $(repr(file)) was ignored, because its name differs in case from \"WrongCase.jl\".\n"
        old_load_path = copy(LOAD_PATH)
        function load_error(path, args...)
            copy!(LOAD_PATH, [path])
            err = try
                Base.require(args...)
            catch err
                err
            end
            @test err isa ArgumentError
            return err.msg
        end
        try
            # the generic messages if there is no such file, also if a directory has the name
            mkdir(joinpath(files, "wrongcase.jl"))
            for path in (env, project)
                msg = load_error(path, Main, :WrongCase)
                @test occursin("its source file was not found", msg) && !occursin("ignored", msg)
            end
            for path in (pkgs, files)
                msg = load_error(path, Main, :WrongCase)
                @test occursin("not found in current path.\n- Run `import Pkg;", msg) && !occursin("ignored", msg)
            end
            rm(joinpath(files, "wrongcase.jl"))

            # a dependency in the manifest, the active project, a dependency in a package directory
            write(file, "module WrongCase end")
            for (path, args) in ((env, (Main, :WrongCase)), (project, (Main, :WrongCase)), (pkgs, (pkg,)))
                msg = load_error(path, args...)
                @test occursin("entry-point file was not found:\n " * message(file), msg)
                @test !occursin("Pkg.instantiate", msg)
            end
            # packages and files in a directory in the load path
            write(joinpath(files, "wrongcase.jl"), "module WrongCase end")
            for (path, file) in ((pkgs, file), (files, joinpath(files, "wrongcase.jl")))
                msg = load_error(path, Main, :WrongCase)
                @test occursin("not found in current path.\n" * message(file) * "- Otherwise, run `import Pkg;", msg)
            end
            # not the reason if the package there has another UUID or name
            renamed = mkdir(joinpath(pkgs, "Renamed"))
            write(joinpath(renamed, "Project.toml"), "name = \"Other\"\nuuid = \"$uuid\"\n")
            write(joinpath(mkdir(joinpath(renamed, "src")), "Renamed.jl"), "module Renamed end")
            msg = load_error(pkgs, Main, :Renamed)
            @test occursin("not found in current path.\n- Run `import Pkg;", msg) && !occursin("ignored", msg)
            for (path, name) in ((pkgs, "Renamed"), (pkgs, "WrongCase"), (files, "WrongCase"))
                msg = load_error(path, PkgId(UUID(UInt128(1)), name))
                @test occursin("does not seem to be installed", msg) && !occursin("ignored", msg)
            end
        finally
            copy!(LOAD_PATH, old_load_path)
        end
    end
end

@testset "Extensions" begin
    test_ext = """
    function test_ext(parent::Module, ext::Symbol)
        _ext = Base.get_extension(parent, ext)
        _ext isa Module || error("expected extension \$ext to be loaded")
        _pkgdir = pkgdir(_ext)
        _pkgdir == pkgdir(parent) !== nothing || error("unexpected extension \$ext pkgdir path: \$_pkgdir")
        _pkgversion = pkgversion(_ext)
        _pkgversion == pkgversion(parent) || error("unexpected extension \$ext version: \$_pkgversion")
    end
    """
    depot_path = mkdepottempdir()
    proj = joinpath(@__DIR__, "project", "Extensions", "HasDepWithExtensions.jl")

    begin

        function gen_extension_cmd(compile, distr=false)
            load_distr = distr ? "using Distributed; addprocs(1)" : ""
            ew = distr ? "@everywhere" : ""
            cmd = """
            $load_distr
            begin
                $ew $test_ext
                $ew push!(empty!(DEPOT_PATH), $(repr(depot_path)))
                using HasExtensions
                $ew using HasExtensions
                $ew Base.get_extension(HasExtensions, :Extension) === nothing || error("unexpectedly got an extension")
                $ew HasExtensions.ext_loaded && error("ext_loaded set")
                using HasDepWithExtensions
                $ew using HasDepWithExtensions
                $ew test_ext(HasExtensions, :Extension)
                $ew Base.get_extension(HasExtensions, :Extension).extvar == 1 || error("extvar in Extension not set")
                $ew HasExtensions.ext_loaded || error("ext_loaded not set")
                $ew HasExtensions.ext_folder_loaded && error("ext_folder_loaded set")
                $ew HasDepWithExtensions.do_something() || error("do_something errored")
                using ExtDep2
                $ew using ExtDep2
                using ExtDep3
                $ew using ExtDep3
                $ew HasExtensions.ext_dep_loaded || error("ext_dep_loaded not set")
            end
            """
            return `$(Base.julia_cmd()) $compile --startup-file=no -e $cmd`
        end

        for compile in (`--compiled-modules=no`, ``, ``) # Once when requiring precompilation, once where it is already precompiled
            cmd = gen_extension_cmd(compile)
            cmd = addenv(cmd, "JULIA_LOAD_PATH" => proj)
            cmd = pipeline(cmd; stdout, stderr)
            @test success(cmd)
        end

        sep = Sys.iswindows() ? ';' : ':'

        cmd = gen_extension_cmd(``, true)
        cmd = addenv(cmd, "JULIA_LOAD_PATH" => join([proj, "@stdlib"], sep))
        str = read(cmd, String)
        @test !occursin("Error during loading of extension", str)
        @test !occursin("ConcurrencyViolationError", str)

        # 48351
        cmd = gen_extension_cmd(``)
        cmd = addenv(cmd, "JULIA_LOAD_PATH" => join([mktempdir(), proj], sep))
        cmd = pipeline(cmd; stdout, stderr)
        @test success(cmd)

        # Only load env from where package is loaded
        envs = [joinpath(@__DIR__, "project", "Extensions", "EnvWithHasExtensionsv2"), joinpath(@__DIR__, "project", "Extensions", "EnvWithHasExtensions")]
        cmd = addenv(```$(Base.julia_cmd()) --startup-file=no -e '
        begin
            push!(empty!(DEPOT_PATH), '$(repr(depot_path))')
            using HasExtensions
            using ExtDep
            Base.get_extension(HasExtensions, :Extension) === nothing || error("unexpectedly loaded ext from other env")
            Base.get_extension(HasExtensions, :Extension2) === nothing && error("did not load ext from active env")
        end
        '
        ```, "JULIA_LOAD_PATH" => join(envs, sep))
        @test success(cmd)

        test_ext_proj = """
        begin
            $test_ext
            using HasExtensions
            using ExtDep
            test_ext(HasExtensions, :Extension)
            using ExtDep2
            test_ext(HasExtensions, :ExtensionFolder)
            using ExtDep3
            test_ext(HasExtensions, :ExtensionDep)
        end
        """
        for compile in (`--compiled-modules=no`, ``)
            cmd_proj_ext = `$(Base.julia_cmd()) $compile --startup-file=no -e $test_ext_proj`
            proj = joinpath(@__DIR__, "project", "Extensions")
            cmd_proj_ext = addenv(cmd_proj_ext, "JULIA_LOAD_PATH" => join([joinpath(proj, "HasExtensions.jl"), joinpath(proj, "EnvWithDeps")], sep))
            run(cmd_proj_ext)
        end

        # Look-ahead for `using A, B` in the REPL (#63185): the packages of the statement
        # and the extensions they make loadable (including via already loaded triggers)
        # are precompiled in one session, rather than one per package and extension.
        # The REPL only runs on a tty, so drive a child on a fake pty.
        if !Sys.iswindows()
            isdefined(Main, :FakePTYs) || @eval Main include(joinpath(@__DIR__, "testhelpers", "FakePTYs.jl"))
            proj = joinpath(@__DIR__, "project", "Extensions", "HasDepWithExtensions.jl")
            # run `lines` in a REPL child with an empty depot and return the transcript
            function repl_transcript(lines)
                output = ""
                mkdepottempdir() do depot
                    nENV = copy(ENV)
                    nENV["JULIA_LOAD_PATH"] = join([proj, "@stdlib"], sep) # the REPL must be loadable
                    nENV["JULIA_DEPOT_PATH"] = depot * sep # trailing separator appends the default depots
                    nENV["TERM"] = "dumb"
                    nENV["CI"] = "true" # plain precompile progress: one line per package, no redraws
                    Main.FakePTYs.with_fake_pty() do pts, ptm
                        # `--compiled-modules=yes` so an inherited `=no` cannot skip the look-ahead
                        p = run(detach(setenv(`$(Base.julia_cmd()) --startup-file=no --color=no --compiled-modules=yes -q`, nENV)), pts, pts, pts, wait=false)
                        Base.close_stdio(pts)
                        readuntil(ptm, "julia> ", keep=true)
                        for line in lines
                            write(ptm, line, "\n")
                            output *= readuntil(ptm, "julia> ", keep=true)
                        end
                        write(ptm, "exit()\n")
                        try
                            output *= read(ptm, String)
                        catch ex
                            # some platforms (such as linux) report EIO instead of EOF
                            (ex isa Base.IOError && ex.code == Base.UV_EIO) || rethrow()
                        end
                        wait(p)
                        @test success(p)
                    end
                end
                return output
            end
            check_exts = "println(all(e -> Base.get_extension(HasExtensions, e) isa Module, (:Extension, :ExtensionDep, :ExtensionFolder)) ? \"lookahead ok\" : \"lookahead missing ext\")"

            # a trigger is already loaded: `ExtensionFolder` needs `ExtDep2`
            output = repl_transcript((
                "Base.disable_parallel_precompile = false",
                "using ExtDep2",
                "using HasExtensions, ExtDep",
                "using ExtDep3", # ExtensionDep was precompiled above; loads now with no new session
                check_exts,
            ))
            @test occursin("lookahead ok", output)
            # one session for `using ExtDep2`, one for everything `using HasExtensions, ExtDep`
            # loads, extensions included (serially compiled extensions would show no session)
            @test count("successfully precompiled", output) == 2
            for name in ("✓ ExtDep2", "✓ HasExtensions", "✓ ExtDep", "✓ HasExtensions → Extension",
                         "✓ HasExtensions → ExtensionDep", "✓ HasExtensions → ExtensionFolder")
                @test occursin(name, output)
            end

            # the parent is already loaded: its extensions are batched with the triggers being loaded
            output = repl_transcript((
                "Base.disable_parallel_precompile = false",
                "using HasExtensions",
                "using ExtDep, ExtDep2",
                "using ExtDep3",
                check_exts,
            ))
            @test occursin("lookahead ok", output)
            @test count("successfully precompiled", output) == 2
            for name in ("✓ HasExtensions", "✓ ExtDep", "✓ ExtDep2", "✓ HasExtensions → Extension",
                         "✓ HasExtensions → ExtensionFolder")
                @test occursin(name, output)
            end
        end

        # a name shared by two uuids in the load path keeps the uuid in loading messages
        mktempdir() do dir
            write(joinpath(dir, "Project.toml"), """
            [deps]
            Foo = "11111111-1111-1111-1111-111111111111"
            """)
            write(joinpath(dir, "Manifest.toml"), """
            julia_version = "1.14.0-DEV"
            manifest_format = "2.0"

            [[deps.Foo]]
            uuid = "11111111-1111-1111-1111-111111111111"
            version = "1.0.0"
            [[deps.Foo]]
            uuid = "22222222-2222-2222-2222-222222222222"
            version = "1.0.0"
            [[deps.Bar]]
            uuid = "33333333-3333-3333-3333-333333333333"
            version = "1.0.0"
            """)
            old_load_path = copy(LOAD_PATH)
            try
                copy!(LOAD_PATH, [dir])
                foo = Base.PkgId(Base.UUID("11111111-1111-1111-1111-111111111111"), "Foo")
                @test Base.pkg_log_name(foo) == "Foo [11111111-1111-1111-1111-111111111111]"
                @test Base.pkg_log_name(Base.PkgId(Base.UUID("33333333-3333-3333-3333-333333333333"), "Bar")) == "Bar"
                @test Base.pkg_log_name(Base.PkgId(nothing, "Baz")) == "Baz"
                @test Base.pkg_log_name(Base.PkgId(Base.uuid5(foo.uuid, "FooExt"), "FooExt"), foo) ==
                    "Foo [11111111-1111-1111-1111-111111111111] → FooExt"
            finally
                copy!(LOAD_PATH, old_load_path)
            end
        end

        # Extensions in implicit environments
        old_load_path = copy(LOAD_PATH)
        try
            empty!(LOAD_PATH)
            push!(LOAD_PATH, joinpath(@__DIR__, "project", "Extensions", "ImplicitEnv"))
            pkgid_B = Base.PkgId(Base.uuid5(Base.identify_package("A").uuid, "BExt"), "BExt")
            @test Base.identify_package(pkgid_B, "B") isa Base.PkgId
        finally
            copy!(LOAD_PATH, old_load_path)
        end

        # Extension with cycles in dependencies
        code = """
        using CyclicExtensions
        Base.get_extension(CyclicExtensions, :ExtA) isa Module || error("expected extension to load")
        Base.get_extension(CyclicExtensions, :ExtB) isa Module || error("expected extension to load")
        CyclicExtensions.greet()
        """
        proj = joinpath(@__DIR__, "project", "Extensions", "CyclicExtensions")
        cmd =  `$(Base.julia_cmd()) --startup-file=no -e $code`
        cmd = addenv(cmd, "JULIA_LOAD_PATH" => proj)
        @test occursin("Hello Cycles!", String(read(cmd)))

        # Extension-to-extension dependencies

        mkdepottempdir() do depot # Parallel pre-compilation
            code = """
            Base.disable_parallel_precompile = false
            using ExtToExtDependency
            Base.get_extension(ExtToExtDependency, :ExtA) isa Module || error("expected extension to load")
            Base.get_extension(ExtToExtDependency, :ExtAB) isa Module || error("expected extension to load")
            ExtToExtDependency.greet()
            """
            proj = joinpath(@__DIR__, "project", "Extensions", "ExtToExtDependency")
            cmd =  `$(Base.julia_cmd()) --startup-file=no -e $code`
            cmd = addenv(cmd,
                "JULIA_LOAD_PATH" => proj,
                "JULIA_DEPOT_PATH" => depot * sep,
            )
            @test occursin("Hello ext-to-ext!", String(read(cmd)))
        end
        mkdepottempdir() do depot # Serial pre-compilation
            code = """
            Base.disable_parallel_precompile = true
            using ExtToExtDependency
            Base.get_extension(ExtToExtDependency, :ExtA) isa Module || error("expected extension to load")
            Base.get_extension(ExtToExtDependency, :ExtAB) isa Module || error("expected extension to load")
            ExtToExtDependency.greet()
            """
            proj = joinpath(@__DIR__, "project", "Extensions", "ExtToExtDependency")
            cmd =  `$(Base.julia_cmd()) --startup-file=no -e $code`
            cmd = addenv(cmd,
                "JULIA_LOAD_PATH" => proj,
                "JULIA_DEPOT_PATH" => depot * sep,
            )
            @test occursin("Hello ext-to-ext!", String(read(cmd)))
        end

        mkdepottempdir() do depot # Parallel pre-compilation
            code = """
            Base.disable_parallel_precompile = false
            using CrossPackageExtToExtDependency
            Base.get_extension(CrossPackageExtToExtDependency.CyclicExtensions, :ExtA) isa Module || error("expected extension to load")
            Base.get_extension(CrossPackageExtToExtDependency, :ExtAB) isa Module || error("expected extension to load")
            CrossPackageExtToExtDependency.greet()
            """
            proj = joinpath(@__DIR__, "project", "Extensions", "CrossPackageExtToExtDependency")
            cmd =  `$(Base.julia_cmd()) --startup-file=no -e $code`
            cmd = addenv(cmd,
                "JULIA_LOAD_PATH" => proj,
                "JULIA_DEPOT_PATH" => depot * sep,
            )
            @test occursin("Hello x-package ext-to-ext!", String(read(cmd)))
        end
        mkdepottempdir() do depot # Serial pre-compilation
            code = """
            Base.disable_parallel_precompile = true
            using CrossPackageExtToExtDependency
            Base.get_extension(CrossPackageExtToExtDependency.CyclicExtensions, :ExtA) isa Module || error("expected extension to load")
            Base.get_extension(CrossPackageExtToExtDependency, :ExtAB) isa Module || error("expected extension to load")
            CrossPackageExtToExtDependency.greet()
            """
            proj = joinpath(@__DIR__, "project", "Extensions", "CrossPackageExtToExtDependency")
            cmd =  `$(Base.julia_cmd()) --startup-file=no -e $code`
            cmd = addenv(cmd,
                "JULIA_LOAD_PATH" => proj,
                "JULIA_DEPOT_PATH" => depot * sep,
            )
            @test occursin("Hello x-package ext-to-ext!", String(read(cmd)))
        end

        # An extension of a dependency of a trigger, which is loaded wherever the trigger is
        mktempdir() do dir
            solvers, matrices, other = ("e4000000-0000-0000-0000-00000000000$i" for i in 1:3)
            for (path, content) in (
                    "Solvers/Project.toml" => """
                        name = "Solvers"
                        uuid = "$solvers"
                        version = "0.1.0"

                        [weakdeps]
                        Matrices = "$matrices"

                        [extensions]
                        SolversMatricesExt = "Matrices"
                        """,
                    "Solvers/src/Solvers.jl" => "module Solvers; function solve end; end",
                    "Solvers/ext/SolversMatricesExt.jl" =>
                        "module SolversMatricesExt; using Solvers, Matrices; Solvers.solve(::Matrices.M) = :solved; end",
                    "Matrices/Project.toml" => """
                        name = "Matrices"
                        uuid = "$matrices"
                        version = "0.1.0"

                        [deps]
                        Solvers = "$solvers"
                        """,
                    "Matrices/src/Matrices.jl" =>
                        "module Matrices; import Solvers; struct M end; solve() = Solvers.solve(M()); end",
                    "Other/Project.toml" => """
                        name = "Other"
                        uuid = "$other"
                        version = "0.1.0"

                        [weakdeps]
                        Matrices = "$matrices"

                        [extensions]
                        OtherMatricesExt = "Matrices"
                        """,
                    "Other/src/Other.jl" => "module Other; end",
                    "Other/ext/OtherMatricesExt.jl" =>
                        "module OtherMatricesExt; using Other, Matrices; const result = Matrices.solve(); end",
                    "Env/Project.toml" => """
                        [deps]
                        Matrices = "$matrices"
                        Other = "$other"
                        """,
                    "Env/Manifest.toml" => """
                        manifest_format = "2.0"

                        [[deps.Matrices]]
                        deps = ["Solvers"]
                        path = "../Matrices"
                        uuid = "$matrices"
                        version = "0.1.0"

                        [[deps.Other]]
                        path = "../Other"
                        uuid = "$other"
                        version = "0.1.0"
                        weakdeps = ["Matrices"]

                            [deps.Other.extensions]
                            OtherMatricesExt = "Matrices"

                        [[deps.Solvers]]
                        path = "../Solvers"
                        uuid = "$solvers"
                        version = "0.1.0"
                        weakdeps = ["Matrices"]

                            [deps.Solvers.extensions]
                            SolversMatricesExt = "Matrices"
                        """)
                file = joinpath(dir, path)
                mkpath(dirname(file))
                write(file, content)
            end
            for disable_parallel_precompile in (false, true)
                mkdepottempdir() do depot
                    code = """
                    Base.disable_parallel_precompile = $disable_parallel_precompile
                    using Other, Matrices
                    print(Base.get_extension(Other, :OtherMatricesExt).result)
                    """
                    cmd = `$(Base.julia_cmd()) --startup-file=no -e $code`
                    cmd = addenv(cmd,
                        "JULIA_LOAD_PATH" => joinpath(dir, "Env"),
                        "JULIA_DEPOT_PATH" => depot * sep,
                    )
                    @test read(cmd, String) == "solved"
                end
            end
        end

        # Extensions for "parent" dependencies
        # (i.e. an `ExtAB`  where A depends on / loads B, but B provides the extension)

        mkdepottempdir() do depot # Parallel pre-compilation
            code = """
            Base.disable_parallel_precompile = false
            using Parent
            Base.get_extension(getfield(Parent, :DepWithParentExt), :ParentExt) isa Module || error("expected extension to load")
            Parent.greet()
            """
            proj = joinpath(@__DIR__, "project", "Extensions", "Parent.jl")
            cmd =  `$(Base.julia_cmd()) --startup-file=no -e $code`
            cmd = addenv(cmd,
                "JULIA_LOAD_PATH" => proj,
                "JULIA_DEPOT_PATH" => depot * sep,
            )
            @test occursin("Hello parent!", String(read(cmd)))
        end
        mkdepottempdir() do depot # Serial pre-compilation
            code = """
            Base.disable_parallel_precompile = true
            using Parent
            Base.get_extension(getfield(Parent, :DepWithParentExt), :ParentExt) isa Module || error("expected extension to load")
            Parent.greet()
            """
            proj = joinpath(@__DIR__, "project", "Extensions", "Parent.jl")
            cmd =  `$(Base.julia_cmd()) --startup-file=no -e $code`
            cmd = addenv(cmd,
                "JULIA_LOAD_PATH" => proj,
                "JULIA_DEPOT_PATH" => depot * sep,
            )
            @test occursin("Hello parent!", String(read(cmd)))
        end
    end
end

@testset "retrying a failed extension load" begin
    mktempdir() do dir
        parent_uuid = "e3000000-0000-0000-0000-000000000001"
        dep_uuid = "e3000000-0000-0000-0000-000000000002"
        mkpath(joinpath(dir, "RetryParent", "src"))
        mkpath(joinpath(dir, "RetryParent", "ext"))
        mkpath(joinpath(dir, "RetryDep", "src"))
        write(joinpath(dir, "RetryParent", "Project.toml"), """
            name = "RetryParent"
            uuid = "$parent_uuid"
            [weakdeps]
            RetryDep = "$dep_uuid"
            [extensions]
            RetryExt = "RetryDep"
            RetryBodyExt = "RetryDep"
            """)
        write(joinpath(dir, "RetryParent", "src", "RetryParent.jl"), "module RetryParent end\n")
        extfile = joinpath(dir, "RetryParent", "ext", "RetryExt.jl")
        # fail before the module is created, so the retry reads the file again
        write(extfile, "Base.cancel!(Main.source)\nerror(\"broken extension\")\nmodule RetryExt end\n")
        bodyextfile = joinpath(dir, "RetryParent", "ext", "RetryBodyExt.jl")
        write(bodyextfile, "module RetryBodyExt\nerror(\"broken extension body\")\nend\n")
        write(joinpath(dir, "RetryDep", "Project.toml"), """
            name = "RetryDep"
            uuid = "$dep_uuid"
            """)
        write(joinpath(dir, "RetryDep", "src", "RetryDep.jl"), "module RetryDep end\n")
        write(joinpath(dir, "RetryBroken.jl"), "module RetryBroken\nerror(\"broken package\")\nend\n")
        script = """
            loads_broken() = try Base.require(Main, :RetryBroken); true; catch; false; end
            loads_broken() && error("broken package loaded")
            # a second load finds the partly defined module
            loads_broken() || error("the partly defined module was dropped")
            using RetryParent
            # RetryExt cancels this task before it fails, and the error reports still have to work
            source = Base.CancellationTokenSource()
            push!(Base.package_callbacks, _ -> (sleep(0); error("broken callback")))
            Base.ScopedValues.@with Base.CANCEL_TOKEN => Base.CancellationToken(source) Base.require(Main, :RetryDep)
            empty!(Base.package_callbacks)
            using RetryDep
            isext() = Base.get_extension(RetryParent, :RetryExt) isa Module
            isext() && error("extension loaded")
            write($(repr(bodyextfile)), "module RetryBodyExt\nfixed() = true\nend\n")
            Base.retry_load_extensions()
            isext() && error("extension loaded on retry")
            length(Base.EXT_DORMITORY_FAILED) == 1 || error("the failed extension was forgotten")
            write($(repr(extfile)), "module RetryExt end")
            Base.retry_load_extensions()
            isext() || error("extension did not load on retry")
            isempty(Base.EXT_DORMITORY_FAILED) || error("the extension is still listed as failed")
            ext = Base.get_extension(RetryParent, :RetryExt)
            bodyext = Base.get_extension(RetryParent, :RetryBodyExt)
            println(stderr, "body extension reread: ", bodyext isa Module && isdefined(bodyext, :fixed))
            ms = UInt64(1_000_000)
            Base.print_time_imports_report(ext, 2ms, 1ms, ms ÷ 200)
            Base.print_time_imports_report(RetryDep, 2ms, UInt64(0), UInt64(0))
            Base.print_time_imports_report_init(RetryDep, 1, 2ms, 1ms, ms ÷ 2)
            Base.print_time_imports_report_init(RetryDep, 2, 2ms, UInt64(0), UInt64(0))
            """
        # without caches, so that these modules load from source
        cmd = addenv(`$(Base.julia_cmd()) --compiled-modules=no --startup-file=no --color=no -e $script`,
                     "JULIA_LOAD_PATH" => dir)
        out, err = IOBuffer(), IOBuffer()
        ok = success(pipeline(cmd; stdout=out, stderr=err))
        errtext = String(take!(err))
        ok || println(errtext)
        @test ok
        @test count("Error during loading of extension RetryExt of RetryParent, use `Base.retry_load_extensions()` to retry", errtext) == 2
        @test occursin("broken extension", errtext)
        @test occursin("broken callback", errtext)
        # the retry returns the partly defined module without reading the fixed file (#25720)
        @test_broken occursin("body extension reread: true", errtext)
        lines = split(String(take!(out)), '\n'; keepempty=false)
        @test strip.(lines) == [
            "2.0 ms  RetryParent → RetryExt 50.00% compilation time (<1% recompilation)",
            "2.0 ms  RetryDep",
            "┌ 2.0 ms RetryDep.__init__() 50.00% compilation time (50% recompilation)",
            "├ 2.0 ms RetryDep.__init__()"]
    end
end

@testset "missing source file of an extension or a package (#49414)" begin
    mkdepottempdir() do dir
        env = mkpath(joinpath(dir, "env"))
        parent_uuid = "e4000000-0000-0000-0000-000000000001"
        dep_uuid = "e4000000-0000-0000-0000-000000000002"
        missing_uuid = "e4000000-0000-0000-0000-000000000003"
        for name in ("MisplacedParent", "MisplacedDep")
            mkpath(joinpath(env, name, "src"))
            write(joinpath(env, name, "src", "$name.jl"), "module $name end\n")
        end
        # extensions belong in `ext`
        write(joinpath(env, "MisplacedParent", "src", "MisplacedExt.jl"), "module MisplacedExt end\n")
        write(joinpath(env, "Project.toml"), """
            [deps]
            MisplacedParent = "$parent_uuid"
            MisplacedDep = "$dep_uuid"
            NoSource = "$missing_uuid"
            """)
        write(joinpath(env, "Manifest.toml"), """
            manifest_format = "2.0"
            [[deps.MisplacedParent]]
            path = "MisplacedParent"
            uuid = "$parent_uuid"
            weakdeps = ["MisplacedDep"]
                [deps.MisplacedParent.extensions]
                MisplacedExt = "MisplacedDep"
            [[deps.MisplacedDep]]
            path = "MisplacedDep"
            uuid = "$dep_uuid"
            [[deps.NoSource]]
            path = "NoSource"
            uuid = "$missing_uuid"
            """)
        script = """
            using MisplacedParent, MisplacedDep
            print_error(f) = try f() catch err; showerror(stderr, err) end
            print_error(() -> Base.require(Main, :NoSource))
            println(stderr, "\nprecompiling")
            print_error(() -> Base.Precompilation.precompilepkgs())
            """
        cmd = addenv(`$(Base.julia_cmd()) --startup-file=no --color=no -e $script`,
                     "JULIA_LOAD_PATH" => env, "JULIA_PROJECT" => env,
                     "JULIA_DEPOT_PATH" => joinpath(dir, "depot") * (Sys.iswindows() ? ';' : ':'))
        err = IOBuffer()
        @test success(pipeline(cmd; stderr=err))
        errtext = String(take!(err))
        ext = Base.PkgId(Base.uuid5(Base.UUID(parent_uuid), "MisplacedExt"), "MisplacedExt")
        extdir = joinpath("MisplacedParent", "ext")
        loading, precompiling = split(errtext, "\nprecompiling\n")
        for text in (loading, precompiling)
            @test occursin("Extension MisplacedExt [$(ext.uuid)] of MisplacedParent is required but its source file was not found", text)
            @test occursin(joinpath(extdir, "MisplacedExt.jl"), text)
            @test occursin(joinpath(extdir, "MisplacedExt", "MisplacedExt.jl"), text)
            @test occursin("Package NoSource [$missing_uuid] is required but its source file was not found", text)
            @test occursin(joinpath("NoSource", "src", "NoSource.jl"), text)
            @test !occursin("Pkg.instantiate()", text)
        end
    end
end

pkgimage(val) = val == 1 ? `--pkgimages=yes` : `--pkgimages=no`
opt_level(val) = `-O$val`
debug_level(val) = `-g$val`
inline(val) = val == 1 ? `--inline=yes` : `--inline=no`
check_bounds(val) = if val == 0
    `--check-bounds=auto`
elseif val == 1
    `--check-bounds=yes`
elseif val == 2
    `--check-bounds=no`
end

@testset "CacheFlags" begin
    cf = Base.CacheFlags()
    opts = Base.JLOptions()
    @test cf.use_pkgimages == opts.use_pkgimages
    @test cf.debug_level == opts.debug_level
    @test cf.check_bounds == opts.check_bounds
    @test cf.inline == opts.can_inline
    @test cf.opt_level == opts.opt_level
    @test cf.ieee_math == (opts.fast_math == 2)

    julia = joinpath(Sys.BINDIR, Base.julia_exename())
    # OOICCDDP
    for (P, D, C, I, O) in Iterators.product(0:1, 0:2, 0:2, 0:1, 0:3)
        script = """
        let
            cf = Base.CacheFlags()
            opts = Base.JLOptions()
            cf.use_pkgimages == opts.use_pkgimages == $P || error("use_pkgimages")
            cf.debug_level == opts.debug_level == $D || error("debug_level")
            cf.check_bounds == opts.check_bounds == $C || error("check_bounds")
            cf.inline == opts.can_inline == $I || error("inline")
            cf.opt_level == opts.opt_level == $O || error("opt_level")
        end
        """
        cmd = `$julia $(pkgimage(P)) $(opt_level(O)) $(debug_level(D)) $(check_bounds(C)) $(inline(I)) -e $script`
        @test success(pipeline(cmd; stdout, stderr))
    end
    for mode in ("user", "ieee")
        @test readchomp(`$julia --math-mode=$mode -e 'print(Base.CacheFlags().ieee_math)'`) == string(mode == "ieee")
    end

    cf = Base.CacheFlags(511)
    @test cf.use_pkgimages
    @test cf.debug_level == 3
    @test cf.check_bounds == 3
    @test cf.inline
    @test cf.opt_level == 3
    @test cf.ieee_math
    @test cf.coverage == 0
    @test repr(cf) == "CacheFlags(; use_pkgimages=true, debug_level=3, check_bounds=3, inline=true, opt_level=3, ieee_math=true, coverage=0)"

    # Round trip CacheFlags
    @test parse(Base.CacheFlags, repr(cf)) == cf

    user = Base.CacheFlags(cf; ieee_math=false)
    @test user == Base.CacheFlags(255)
    @test parse(Base.CacheFlags, repr(user)) == user
    @test Base.translate_cache_flags(cf, user) == ["--math-mode=ieee"]
    @test Base.translate_cache_flags(user, cf) == ["--math-mode=user"]

    # Image workers need only the counter mode, independent of report scope.
    counted = Base.CacheFlags(cf; coverage=2)
    @test repr(counted) == "CacheFlags(; use_pkgimages=true, debug_level=3, check_bounds=3, inline=true, opt_level=3, ieee_math=true, coverage=2, coverage_path=nothing)"
    @test parse(Base.CacheFlags, repr(counted)) == counted
    @test Base.translate_cache_flags(counted, cf) == ["--code-coverage=user", "--code-coverage-mode=count"]
    @test Base.translate_cache_flags(Base.CacheFlags(cf; coverage=1), cf) == ["--code-coverage=user", "--code-coverage-mode=hit"]
    @test Base.translate_cache_flags(cf, counted) == ["--code-coverage=none"]

    # LLVM options are shown only if there are any. An image without options serves all requests.
    llvm = Base.CacheFlags(cf; llvm_args="-a=\"\$b\" -c")
    @test repr(llvm) == "CacheFlags(; use_pkgimages=true, debug_level=3, check_bounds=3, inline=true, opt_level=3, ieee_math=true, coverage=0, llvm_args=\"-a=\\\"\\\$b\\\" -c\")"
    @test parse(Base.CacheFlags, repr(llvm)) == llvm != cf
    @test_throws "Malformed CacheFlags string" parse(Base.CacheFlags, "CacheFlags(; llvm_args=1)")
    @test Base.match_cache_llvm_args(llvm, llvm)
    @test Base.match_cache_llvm_args(llvm, cf)
    @test !Base.match_cache_llvm_args(cf, llvm)
    @test !Base.match_cache_llvm_args(Base.CacheFlags(cf; llvm_args="-c"), llvm)

    # Counts can serve hit requests, but not the other way around.
    for (requested, compatible) in ((1, (1, 2)), (2, (2,)))
        req = Base.CacheFlags(cf; coverage=requested)
        for actual in (0, 1, 2)
            image = Base.CacheFlags(cf; coverage=actual)
            @test Base.match_cache_coverage(req, image) == (actual in compatible)
        end
    end
end

empty!(Base.DEPOT_PATH)
append!(Base.DEPOT_PATH, original_depot_path)

module loaded_pkgid1 end
module loaded_pkgid2 end
module loaded_pkgid3 end
module loaded_pkgid4 end

@testset "loading deadlock detector" begin
    pkid1 = Base.PkgId("pkgid1")
    pkid2 = Base.PkgId("pkgid2")
    pkid3 = Base.PkgId("pkgid3")
    pkid4 = Base.PkgId("pkgid4")
    build_id = UInt128(0)
    e = Base.Event()
    @test nothing === @lock Base.require_lock Base.start_loading(pkid4, build_id, false)     # module pkgid4
    @test nothing === @lock Base.require_lock Base.start_loading(pkid1, build_id, false)     # module pkgid1
    t1 = @async begin
        @test nothing === @lock Base.require_lock Base.start_loading(pkid2, build_id, false) # @async module pkgid2; using pkgid1; end
        notify(e)
        @test loaded_pkgid1 == @lock Base.require_lock Base.start_loading(pkid1, build_id, false)
        @lock Base.require_lock Base.end_loading(pkid2, loaded_pkgid2)
    end
    wait(e)
    reset(e)
    t2 = @async begin
        @test nothing === @lock Base.require_lock Base.start_loading(pkid3, build_id, false) # @async module pkgid3; using pkgid2; end
        notify(e)
        @test loaded_pkgid2 == @lock Base.require_lock Base.start_loading(pkid2, build_id, false)
        @lock Base.require_lock Base.end_loading(pkid3, loaded_pkgid3)
    end
    wait(e)
    reset(e)
    @test_throws(ConcurrencyViolationError("deadlock detected in loading pkgid3 using pkgid2 using pkgid1 using pkgid3 (while loading pkgid4)"),
        @lock Base.require_lock Base.start_loading(pkid3, build_id, false)).value            # try using pkgid3
    @test_throws(ConcurrencyViolationError("deadlock detected in loading pkgid4 using pkgid4 (while loading pkgid1)"),
        @lock Base.require_lock Base.start_loading(pkid4, build_id, false)).value            # try using pkgid4
    @lock Base.require_lock Base.end_loading(pkid1, loaded_pkgid1)        # end
    @lock Base.require_lock Base.end_loading(pkid4, loaded_pkgid4)        # end
    wait(t2)
    wait(t1)
end

@testset "Upgradable stdlibs" begin
    @test success(`$(Base.julia_cmd()) --startup-file=no -e 'using DelimitedFiles'`)
    @test success(`$(Base.julia_cmd()) --startup-file=no -e 'using Statistics'`)
end

@testset "relocatable upgrades #51989" begin
    function loading_test_success(cmd)
        mktemp() do _, output
            ok = success(pipeline(cmd; stdout=output, stderr=output))
            if !ok
                seekstart(output)
                write(stderr, read(output))
            end
            return ok
        end
    end

    mkdepottempdir() do depot
        # realpath is needed because Pkg is used for one of the precompile paths below, and Pkg calls realpath on the
        # project path so the cache file slug will be different if the tempdir is given as a symlink
        # (which it often is on MacOS) which would break the test.

        # Create fake `Foo.jl` package with two files:
        foo_path = joinpath(depot, "dev", "Foo51989")
        mkpath(joinpath(foo_path, "src"))
        write(joinpath(foo_path, "src", "Foo51989.jl"),
            """
            module Foo51989
            include("internal.jl")
            end
            """)
        write(joinpath(foo_path, "src", "internal.jl"),
            "const a = \"asd\"")
        write(joinpath(foo_path, "Project.toml"),
            """
            name = "Foo51989"
            uuid = "00000000-0000-0000-0000-000000000001"
            version = "1.0.0"
            """)
        write(joinpath(foo_path, "Manifest.toml"),
            """
            julia_version = "1.13.0"
            manifest_format = "2.0"

            [[deps.Foo51989]]
            path = "."
            uuid = "00000000-0000-0000-0000-000000000001"
            version = "1.0.0"
            """)

        # In our depot, `precompile` this `Foo` package.
        @test loading_test_success(addenv(
            `$(Base.julia_cmd()) --project=$foo_path --startup-file=no -e 'Base.Precompilation.precompilepkgs(["Foo51989"]); exit(0)'`,
            "JULIA_DEPOT_PATH" => depot,
        ))

        # Get the size of the generated `.ji` file so that we can ensure that it gets altered
        foo_compiled_path = joinpath(depot, "compiled", "v$(VERSION.major).$(VERSION.minor)", "Foo51989")
        cache_path = joinpath(foo_compiled_path, only(filter(endswith(".ji"), readdir(foo_compiled_path))))
        cache_size = filesize(cache_path)

        # Next, remove the dependence on `internal.jl` and delete it:
        rm(joinpath(foo_path, "src", "internal.jl"))
        open(joinpath(foo_path, "src", "Foo51989.jl"); write=true) do io
            truncate(io, 0)
            println(io, """
            module Foo51989
            end
            """)
        end

        # Try to load `Foo`; this should trigger recompilation, not an error!
        @test loading_test_success(addenv(
            `$(Base.julia_cmd()) --project=$foo_path --startup-file=no -e 'using Foo51989; exit(0)'`,
            "JULIA_DEPOT_PATH" => depot,
        ))

        # Ensure that the new build took the old one's place: there is still only one `.ji`
        # file, and its size changed.
        new_cache_path = joinpath(foo_compiled_path, only(filter(endswith(".ji"), readdir(foo_compiled_path))))
        @test !isfile(cache_path)
        @test filesize(new_cache_path) != cache_size
    end
end

@testset "Fallback for stdlib deps if manifest deps aren't found" begin
    s = Sys.iswindows() ? ';' : ':'
    mktempdir() do depot
        # This manifest has a LibGit2 entry that is missing LibGit2_jll, which should be
        # handled by falling back to the stdlib Project.toml for dependency truth.
        badmanifest_test_dir = joinpath(@__DIR__, "project", "deps", "BadStdlibDeps")
        @test success(addenv(
            `$(Base.julia_cmd()) --project=$badmanifest_test_dir --startup-file=no -e 'using LibGit2'`,
            "JULIA_DEPOT_PATH" => depot * s,
        ))
    end
    mktempdir() do depot
        # This manifest has a LibGit2 entry that has a LibGit2_jll with a git-tree-sha1
        # which simulates an old manifest where LibGit2_jll was not a stdlib
        badmanifest_test_dir2 = joinpath(@__DIR__, "project", "deps", "BadStdlibDeps2")
        @test success(addenv(
            `$(Base.julia_cmd()) --project=$badmanifest_test_dir2 --startup-file=no -e 'using LibGit2'`,
            "JULIA_DEPOT_PATH" => depot * s,
        ))
    end
    mkdepottempdir() do depot
        # This manifest has a LibGit2 entry that is missing LibGit2_jll, and a LibGit2_jll entry
        # with a git-tree-sha1, emulating an old manifest resolved when LibGit2_jll was a regular
        # package. A copy of the stdlib is installed at that depot path so it is what gets loaded,
        # which invalidates the bundled LibGit2 cache. The parallel precompiler then has to know
        # that LibGit2 depends on LibGit2_jll although the manifest does not say so, otherwise
        # its strict worker for LibGit2 fails (#63099)
        badmanifest_test_dir3 = joinpath(@__DIR__, "project", "deps", "BadStdlibDeps3")
        jll_uuid = Base.UUID("e37daf67-58a4-590a-8e99-b0245dd2ffc5")
        jll_copy = joinpath(depot, "packages", "LibGit2_jll", Base.version_slug(jll_uuid, Base.SHA1("1"^40)))
        mkpath(dirname(jll_copy))
        cp(joinpath(Sys.STDLIB, "LibGit2_jll"), jll_copy)
        @test success(addenv(
            `$(Base.julia_cmd()) --project=$badmanifest_test_dir3 --startup-file=no -e 'using LibGit2'`,
            "JULIA_DEPOT_PATH" => depot * s,
        ))
    end
    mkdepottempdir() do depot
        # Same for a dependency that is missing from the manifest altogether. Without the
        # bundled stdlib caches in the depot path every stdlib in the chain has to be
        # precompiled by the parallel precompiler, so its dependency graph has to include
        # the stdlib deps the manifest does not list (#63099)
        badmanifest_test_dir = joinpath(@__DIR__, "project", "deps", "BadStdlibDeps")
        @test success(addenv(
            `$(Base.julia_cmd()) --project=$badmanifest_test_dir --startup-file=no -e 'using LibGit2'`,
            "JULIA_DEPOT_PATH" => depot,
        ))
        # and for the git-tree-sha1 entry that is not installed, so the stdlib gets loaded
        badmanifest_test_dir2 = joinpath(@__DIR__, "project", "deps", "BadStdlibDeps2")
        @test success(addenv(
            `$(Base.julia_cmd()) --project=$badmanifest_test_dir2 --startup-file=no -e 'using LibGit2'`,
            "JULIA_DEPOT_PATH" => depot,
        ))
    end
    mkdepottempdir() do depot
        # This manifest has a Statistics entry without its weakdeps and extensions, emulating
        # a manifest from a version where SparseArraysExt did not exist yet. The extension
        # has to be found from the stdlib Project.toml, both when loading and when building
        # the precompilation dependency graph
        badmanifest_test_dir4 = joinpath(@__DIR__, "project", "deps", "BadStdlibDeps4")
        @test success(addenv(
            `$(Base.julia_cmd()) --project=$badmanifest_test_dir4 --startup-file=no -e 'using Statistics, SparseArrays; exit(Base.get_extension(Statistics, :SparseArraysExt) === nothing ? 1 : 0)'`,
            "JULIA_DEPOT_PATH" => depot * s,
        ))
        @test success(addenv(
            `$(Base.julia_cmd()) --project=$badmanifest_test_dir4 --startup-file=no -e 'Base.Precompilation.precompilepkgs(; io=devnull)'`,
            "JULIA_DEPOT_PATH" => depot,
        ))
        ext_cache_dir = joinpath(depot, "compiled", "v$(VERSION.major).$(VERSION.minor)", "SparseArraysExt")
        @test isdir(ext_cache_dir) && !isempty(filter(endswith(".ji"), readdir(ext_cache_dir)))
    end
end

@testset "code coverage disabled during precompilation" begin
    mkdepottempdir() do depot
        cov_test_dir = joinpath(depot, "CovTest.jl")
        cp(joinpath(@__DIR__, "project", "deps", "CovTest.jl"), cov_test_dir)
        cov_cache_dir = joinpath(depot, "compiled", "v$(VERSION.major).$(VERSION.minor)", "CovTest")
        # Do not let an outer tracefile redirect .cov output.
        cov_exename = Base.julia_cmd()[1]
        function rm_cov_files()
            for cov_file in filter(endswith(".cov"), readdir(joinpath(cov_test_dir, "src"), join=true))
                rm(cov_file)
            end
            @test !cov_exists()
        end
        cov_files() = filter(endswith(".cov"), readdir(joinpath(cov_test_dir, "src"), join=true))
        cov_exists() = !isempty(cov_files())
        # whether any line was recorded as executed (a coverage-instrumented
        # package image lists its lines with zero counts as soon as it is loaded)
        function cov_hit()
            for cov_file in cov_files()
                hit = open(cov_file) do io
                    any(eachline(io)) do line
                        m = match(r"^\s*(\d+) ", line)
                        m !== nothing && parse(Int, m[1]) > 0
                    end
                end
                hit && return true
            end
            return false
        end

        rm_cov_files() # clear out any coverage files first
        @test !cov_exists()

        cd(cov_test_dir) do
            # In our depot, precompile CovTest.jl with coverage on
            @test success(addenv(
                `$cov_exename --startup-file=no --pkgimage=yes --code-coverage=@ --project -e 'using CovTest; exit(0)'`,
                "JULIA_DEPOT_PATH" => depot,
            ))
            @test !isempty(filter(!endswith(".ji"), readdir(cov_cache_dir))) # check that object cache file(s) exists
            @test !cov_hit()
            rm_cov_files()

            # same again but call foo(), which is in the pkgimage, and should generate coverage
            @test success(addenv(
                `$cov_exename --startup-file=no --pkgimage=yes --code-coverage=@ --project -e 'using CovTest; foo(); exit(0)'`,
                "JULIA_DEPOT_PATH" => depot,
            ))
            @test cov_hit()
            rm_cov_files()

            # same again but call bar(), which is NOT in the pkgimage, and should generate coverage
            @test success(addenv(
                `$cov_exename --startup-file=no --pkgimage=yes --code-coverage=@ --project -e 'using CovTest; bar(); exit(0)'`,
                "JULIA_DEPOT_PATH" => depot,
            ))
            @test cov_hit()
            rm_cov_files()
        end
    end
end

@testset "coverage of an inlined function with a compiled copy in a package image" begin
    mkdepottempdir() do depot
        mktempdir() do dir
            dir = realpath(dir) # the tracked path is resolved but the source paths are not
            pkgdir = joinpath(dir, "CovInline")
            mkpath(joinpath(pkgdir, "src"))
            write(joinpath(pkgdir, "Project.toml"), """
                name = "CovInline"
                uuid = "3c9f1e2a-5b7d-4e8f-a0b1-c2d3e4f5a6b7"
                version = "0.1.0"
                """)
            srcfile = joinpath(pkgdir, "src", "CovInline.jl")
            write(srcfile, """
                module CovInline
                @inline function inner(x)
                    y = x + 1
                    return y * 2
                end
                @noinline outer(x) = inner(x)
                precompile(outer, (Int,))
                precompile(inner, (Int,))
                end
                """)
            outfile = joinpath(dir, "cov.info")
            sep = Sys.iswindows() ? ';' : ':'
            cmd = `$(Base.julia_cmd()[1]) --startup-file=no --pkgimages=yes --code-coverage=$outfile --code-coverage=@$dir -e 'using CovInline; CovInline.outer(parse(Int, "1"))'`
            @test success(addenv(cmd, "JULIA_DEPOT_PATH" => depot * sep, "JULIA_LOAD_PATH" => dir * sep * "@stdlib"))
            record = only(filter(contains("SF:" * srcfile), split(read(outfile, String), "end_of_record")))
            hits = Dict(parse(Int, m[1]) => parse(Int, m[2]) for m in eachmatch(r"^DA:(\d+),(\d+)$"m, record))
            # the inlined call covers the definition line, as a call to the compiled copy would
            for ln in (2, 3, 4)
                @test get(hits, ln, 0) > 0 context=ln
            end
        end
    end
end

@testset "CacheFlags coverage path" begin
    cf = Base.CacheFlags(Base.CacheFlags(coverage=1); coverage_path="/a \"b\"")
    @test parse(Base.CacheFlags, sprint(show, cf)) == cf
    @test Core.eval(Base, Meta.parse(sprint(show, cf))) == cf
    plain = Base.CacheFlags(cf; coverage_path=nothing)
    @test plain.coverage_path === nothing
    @test parse(Base.CacheFlags, sprint(show, plain)) == plain
    @test Base.CacheFlags(cf; coverage=0).coverage_path === nothing
    @test Base.CacheFlags(cf; opt_level=0).coverage_path == cf.coverage_path
    # the path is no part of the cache's identity
    @test Base.compilecache_path(Base.PkgId("Foo"), ""; flags=cf) == Base.compilecache_path(Base.PkgId("Foo"), ""; flags=plain)
    for malformed in ("CacheFlags", "CacheFlags(1)", "Flags(; opt_level=1)", "CacheFlags(; coverage_path=1)", "CacheFlags(; opt_level)")
        @test_throws "Malformed CacheFlags string" parse(Base.CacheFlags, malformed)
    end
end

@testset "path coverage helpers" begin
    # a tracked path selects whole path components
    tracked = abspath("cov", "pkg")
    @test Base.path_is_tracked(tracked, tracked)
    @test Base.path_is_tracked(joinpath(tracked, "src", "a.jl"), tracked)
    @test Base.path_is_tracked(joinpath(tracked, "a.jl"), tracked * "/")
    @test !Base.path_is_tracked(tracked * "2", tracked)
    @test !Base.path_is_tracked(dirname(tracked), tracked)
    @test Base.path_is_tracked(tracked, "/")
    @test !Base.path_is_tracked(joinpath("rel", "a.jl"), "/")

    # plain caches can inline system image code, so tracking any of it rules them out
    sources = Base.sysimage_sources()
    basedir = abspath(Sys.BINDIR, Base.DATAROOTDIR, "julia", "base")
    untracked = mktempdir()
    @test Base.tracked_path_overlaps_sysimage(basedir)
    @test Base.tracked_path_overlaps_sysimage(joinpath(basedir, "loading.jl"))
    @test Base.tracked_path_overlaps_sysimage(dirname(basedir))
    @test Base.tracked_path_overlaps_sysimage(untracked) == (sources === nothing)
    sources === nothing || for pkg in Base._sysimage_modules
        pkg.uuid === nothing && continue
        @test Base.tracked_path_overlaps_sysimage(Base.pkgorigins[pkg].path)
    end

    requested = Base.CacheFlags(Base.CacheFlags(); coverage=1, coverage_path=untracked)
    plain = Base.CacheFlags(requested; coverage=0)
    plain_sysimage = @ccall(jl_sysimage_coverage_config()::UInt8) == 0
    @test Base.can_use_plain_coverage_cache(requested, plain) == (plain_sysimage && sources !== nothing)
    @test !Base.can_use_plain_coverage_cache(requested, requested)
    @test !Base.can_use_plain_coverage_cache(plain, plain)
    @test !Base.can_use_plain_coverage_cache(Base.CacheFlags(requested; coverage_path=basedir), plain)
    @test !Base.can_use_plain_coverage_cache(Base.CacheFlags(requested; coverage_path=nothing), plain)

    build_id = rand(UInt128)
    @test !Base.plain_coverage_cache_accepted(build_id)
    Base.accept_plain_coverage_cache(build_id)
    @test Base.plain_coverage_cache_accepted(build_id)
    @test !Base.plain_coverage_cache_accepted(build_id ⊻ 1)
    @test !Base.plain_coverage_cache_accepted(build_id ⊻ (UInt128(1) << 64))
end

@testset "show(::ImageTarget)" begin
    @test sprint(show, Base.ImageTarget("generic", Int32(0), Int32(-1), "", "", "")) == "generic; flags=0"
    @test sprint(show, Base.ImageTarget("cpu", Int32(3), Int32(0), "-a", "+b", "+c")) ==
        "cpu,-a; base=0; flags=3; features_en=(+b); features_dis=(+c)"
    current = first(Base.current_image_targets())
    @test startswith(sprint(show, current), current.name)
end

@testset "isprecompilable and inactive precompile statements" begin
    identity_any(x) = x
    only_int(x::Int) = x
    @test Base.isprecompilable(identity_any, (Int,))
    @test Base.isprecompilable(Tuple{typeof(identity_any), Int})
    @test !Base.isprecompilable(identity_any, (Any,)) # would specialize, so not compilable as written
    @test Base.isprecompilable(only_int, (Any,)) # narrows to the only method
    @test !Base.isprecompilable(only_int, (String,))
    @test !Base.isprecompilable(identity_any, (Int, Int))

    @test Base.ENABLE_PRECOMPILE_WARNINGS[] == false
    Base.ENABLE_PRECOMPILE_WARNINGS[] = true
    try
        @test !(@test_logs (:warn, "Inactive precompile statement") precompile(only_int, (String,)))
        @test (@test_logs precompile(only_int, (Int,)))
    finally
        Base.ENABLE_PRECOMPILE_WARNINGS[] = false
    end
end

@testset "registering a different module under a loaded name warns" begin
    key = Base.PkgId("ReplacedRootModule")
    m1, m2 = Module(:ReplacedRootModule), Module(:ReplacedRootModule)
    try
        Base.register_root_module(m1)
        @test_logs Base.register_root_module(m1)
        @test_logs (:warn, "Replacing module `ReplacedRootModule`") Base.register_root_module(m2)
        @test Base.root_module(key) === m2
    finally
        Base.unreference_module(key)
    end
end

# with an instrumented system image, path coverage cannot use plain caches
@testset "path coverage uses plain caches without code from the tracked path" begin
    Base.match_cache_coverage(Base.CacheFlags(coverage=0), Base.CacheFlags(coverage=1)) && return
    mkdepottempdir() do depot
        # tracked paths are compared as resolved, and macOS temp dirs sit behind a symlink
        pkgs = joinpath(realpath(depot), "pkgs")
        depdir = joinpath(pkgs, "CovDep")
        topdir = joinpath(pkgs, "CovTop")
        mkpath(joinpath(depdir, "src"))
        mkpath(joinpath(topdir, "src"))
        write(joinpath(depdir, "Project.toml"), """
            name = "CovDep"
            uuid = "7d5e6c1a-3f0b-4e8e-9d6c-1a2b3c4d5e6f"
            version = "0.1.0"

            [deps]
            Printf = "de0858da-6303-5e67-8744-51eddeeeb8d7"
            """)
        write(joinpath(depdir, "src", "CovDep.jl"), """
            module CovDep
            using Printf
            f(x) = @sprintf("%d", x)
            end
            """)
        write(joinpath(topdir, "Project.toml"), """
            name = "CovTop"
            uuid = "0b9d4d0e-6a43-4c86-9d2b-3c8e1f7a5b42"
            version = "0.1.0"

            [deps]
            CovDep = "7d5e6c1a-3f0b-4e8e-9d6c-1a2b3c4d5e6f"
            """)
        write(joinpath(topdir, "src", "CovTop.jl"), """
            module CovTop
            using CovDep
            g(x) = CovDep.f(x)
            precompile(g, (Int,))
            end
            """)
        compiled = joinpath(depot, "compiled", "v$(VERSION.major).$(VERSION.minor)")
        sep = Sys.iswindows() ? ';' : ':'
        # the trailing separator keeps the bundled stdlib caches on the depot path
        env = ("JULIA_DEPOT_PATH" => depot * sep, "JULIA_LOAD_PATH" => pkgs * sep * "@stdlib")
        exename = Base.julia_cmd()[1]
        covcmd(cov, code) = addenv(`$exename --startup-file=no --pkgimages=yes $cov -e $code`, env...)
        ncaches(pkg) = count(endswith(".ji"), readdir(joinpath(compiled, pkg)))

        @test success(covcmd(`--code-coverage=none`, "using CovTop"))
        @test ncaches("CovDep") == ncaches("CovTop") == 1
        # tracking another path keeps using the plain caches
        @test success(covcmd(`--code-coverage=@$(joinpath(depot, "elsewhere"))`, "using CovTop"))
        @test ncaches("CovDep") == ncaches("CovTop") == 1
        # a precompilation driver without coverage judges the caches for the requested
        # path, as `Pkg.test(coverage=true)` does; the manifest's editions match
        # those of the load path above, so the caches are shared
        envdir = joinpath(depot, "env")
        mkpath(envdir)
        write(joinpath(envdir, "Project.toml"), """
            [deps]
            CovTop = "0b9d4d0e-6a43-4c86-9d2b-3c8e1f7a5b42"
            """)
        write(joinpath(envdir, "Manifest.toml"), """
            manifest_format = "2.0"

            [[deps.CovDep]]
            deps = ["Printf"]
            path = $(repr(depdir))
            julia.edition = "$(join(Base.OLDEST_EDITION, '.'))"
            uuid = "7d5e6c1a-3f0b-4e8e-9d6c-1a2b3c4d5e6f"
            version = "0.1.0"

            [[deps.CovTop]]
            deps = ["CovDep"]
            path = $(repr(topdir))
            julia.edition = "$(join(Base.OLDEST_EDITION, '.'))"
            uuid = "0b9d4d0e-6a43-4c86-9d2b-3c8e1f7a5b42"
            version = "0.1.0"

            [[deps.Printf]]
            deps = ["Unicode"]
            uuid = "de0858da-6303-5e67-8744-51eddeeeb8d7"

            [[deps.Unicode]]
            uuid = "4ec0a83e-493e-50e2-b9ac-8f72acf5a8f5"
            """)
        function driver(tracked)
            code = """
                flags = Cmd(["--code-coverage=@" * $(repr(tracked))])
                probe = `\$(Base.julia_cmd()) \$flags --eval 'show(Base.CacheFlags())'`
                cacheflags = parse(Base.CacheFlags, read(probe, String))
                Base.Precompilation.precompilepkgs(["CovTop"]; configs = flags => cacheflags, io = devnull)
                """
            return addenv(`$exename --startup-file=no --pkgimages=yes --code-coverage=none --project=$envdir -e $code`,
                          "JULIA_DEPOT_PATH" => depot * sep, "JULIA_LOAD_PATH" => "@" * sep * "@stdlib")
        end
        @test success(driver(joinpath(depot, "elsewhere")))
        @test ncaches("CovDep") == ncaches("CovTop") == 1
        @test success(driver(depdir))
        @test ncaches("CovDep") == ncaches("CovTop") == 2
        @test !isdir(joinpath(compiled, "Printf"))
        # tracking a dependency instruments it and its dependents, but not the bundled Printf
        @test success(covcmd(`--code-coverage=@$depdir`, "using CovTop; CovTop.g(1)"))
        @test ncaches("CovDep") == ncaches("CovTop") == 2
        @test !isdir(joinpath(compiled, "Printf"))
        cov = filter(endswith(".cov"), readdir(joinpath(depdir, "src"), join=true))
        @test occursin(r"^\s+1 f\(x\)"m, read(only(cov), String))
        # code from the system image's sources can be part of any cache
        @test success(covcmd(`--code-coverage=@$(joinpath(Sys.BINDIR, Base.DATAROOTDIR, "julia", "base"))`, "using Printf"))
        @test isdir(joinpath(compiled, "Printf"))
    end
end

@testset "command-line flags" begin
    mkdepottempdir() do depot_path mktempdir() do dir
        # generate a Parent.jl and Child.jl package, with Parent depending on Child
        open(joinpath(dir, "Child.jl"), "w") do io
            println(io, """
                module Child
                f() = 1
                precompile(f, ())
                end""")
        end
        open(joinpath(dir, "Parent.jl"), "w") do io
            println(io, """
                module Parent
                using Child
                g() = Child.f()
                precompile(g, ())
                end""")
        end

        # helper function to load a package and return the output
        function load_package(name, args=``)
            code = "Base.disable_parallel_precompile = true; using $name"
            cmd = addenv(`$(Base.julia_cmd()) -e $code $args`,
                        "JULIA_LOAD_PATH" => dir,
                        "JULIA_DEPOT_PATH" => depot_path,
                        "JULIA_DEBUG" => "loading")

            out = Base.PipeEndpoint()
            log = @async read(out, String)
            try
                proc = run(pipeline(cmd, stdout=out, stderr=out))
                @test success(proc)
            catch
                @show fetch(log)
                rethrow()
            end
            return fetch(log)
        end

        log = load_package("Parent", `--compiled-modules=no --pkgimages=no`)
        @test !occursin(r"Generating (cache|object cache) file", log)
        @test !occursin(r"Loading (cache|object cache) file", log)


        ## tests for `--compiled-modules`, which generates cache files

        log = load_package("Child", `--compiled-modules=yes --pkgimages=no`)
        @test occursin(r"Generating cache file for Child", log)
        @test occursin(r"Loading cache file .+ for Child", log)

        # with `--compiled-modules=existing` we should only precompile Child
        log = load_package("Parent", `--compiled-modules=existing --pkgimages=no`)
        @test !occursin(r"Generating cache file for Child", log)
        @test occursin(r"Loading cache file .+ for Child", log)
        @test !occursin(r"Generating cache file for Parent", log)
        @test !occursin(r"Loading cache file .+ for Parent", log)

        # the default is `--compiled-modules=yes`, which should now precompile Parent
        log = load_package("Parent", `--pkgimages=no`)
        @test !occursin(r"Generating cache file for Child", log)
        @test occursin(r"Loading cache file .+ for Child", log)
        @test occursin(r"Generating cache file for Parent", log)
        @test occursin(r"Loading cache file .+ for Parent", log)


        ## tests for `--pkgimages`, which generates object cache files

        log = load_package("Child", `--compiled-modules=yes --pkgimages=yes`)
        @test occursin(r"Generating object cache file for Child", log)
        @test occursin(r"Loading object cache file .+ for Child", log)

        # with `--pkgimages=existing` we should only generate code for Child
        log = load_package("Parent", `--compiled-modules=yes --pkgimages=existing`)
        @test !occursin(r"Generating object cache file for Child", log)
        @test occursin(r"Loading object cache file .+ for Child", log)
        @test !occursin(r"Generating object cache file for Parent", log)
        @test !occursin(r"Loading object cache file .+ for Parent", log)

        # the default is `--pkgimages=yes`, which should now generate code for Parent
        log = load_package("Parent")
        @test !occursin(r"Generating object cache file for Child", log)
        @test occursin(r"Loading object cache file .+ for Child", log)
        @test occursin(r"Generating object cache file for Parent", log)
        @test occursin(r"Loading object cache file .+ for Parent", log)

        # a process with pkgimages on can make caches for a configuration without them
        mkdepottempdir() do depot2
            code = """
                flags = `--pkgimages=no`
                cacheflags = Base.CacheFlags(; use_pkgimages=false)
                for name in ("Child", "Parent")
                    _, ocachefile = Base.compilecache(Base.identify_package(name); flags, cacheflags)
                    ocachefile === nothing || error("unexpected object cache file for ", name)
                end
                """
            cmd = addenv(`$(Base.julia_cmd()) --startup-file=no --pkgimages=yes -e $code`,
                         "JULIA_LOAD_PATH" => dir, "JULIA_DEPOT_PATH" => depot2)
            @test success(pipeline(cmd; stdout, stderr))
        end
    end end
end

@testset "including non-existent file throws proper error #52462" begin
    mkdepottempdir() do depot
        project_path = joinpath(depot, "project")
        mkpath(project_path)

        # Create a `Foo.jl` package
        foo_path = joinpath(depot, "dev", "Foo52462")
        mkpath(joinpath(foo_path, "src"))
        open(joinpath(foo_path, "src", "Foo52462.jl"); write=true) do io
            println(io, """
            module Foo52462
            include("non-existent.jl")
            end
            """)
        end
        open(joinpath(foo_path, "Project.toml"); write=true) do io
            println(io, """
            name = "Foo52462"
            uuid = "00000000-0000-0000-0000-000000000001"
            version = "1.0.0"
            """)
        end

        file = joinpath(depot, "dev", "non-existent.jl")
        @test try
            include(file); false
        catch e
            @test e isa SystemError
            @test e.prefix == "opening file $(repr(file))"
            true
        end
        touch(file)
        @test include_dependency(file) === nothing
        chmod(file, 0x000)

        # same for include_dependency: #52063
        dir = mktempdir() do dir
            @test include_dependency(dir) === nothing
            dir
        end
        @test try
            include_dependency(dir); false
        catch e
            @test e isa SystemError
            @test e.prefix == "opening file or folder $(repr(dir))"
            true
        end
    end
end

@testset "-m" begin
    rot13proj = joinpath(@__DIR__, "project", "Rot13")
    @test readchomp(`$(Base.julia_cmd()) --startup-file=no --project=$rot13proj -m Rot13 --project nowhere ABJURER`) == "--cebwrpg abjurer NOWHERE "
    @test readchomp(`$(Base.julia_cmd()) --startup-file=no --project=$rot13proj -m Rot13.Rot26 --project nowhere ABJURER`) == "--project nowhere ABJURER "
end

@testset "workspace loading" begin
   old_load_path = copy(LOAD_PATH)
   try
       empty!(LOAD_PATH)
       push!(LOAD_PATH, joinpath(@__DIR__, "project", "SubProject"))
       @test Base.get_preferences()["value"] == 1
       @test Base.get_preferences()["x"] == 1

       empty!(LOAD_PATH)
       push!(LOAD_PATH, joinpath(@__DIR__, "project", "SubProject", "sub"))
       id = Base.identify_package("Devved")
       @test isfile(Base.locate_package(id))
       @test Base.identify_package("Devved2") === nothing
       id3 = Base.identify_package("MyPkg")
       @test isfile(Base.locate_package(id3))

       empty!(LOAD_PATH)
       push!(LOAD_PATH, joinpath(@__DIR__, "project", "SubProject", "PackageThatIsSub"))
       id_pkg = Base.identify_package("PackageThatIsSub")
       @test Base.identify_package(id_pkg, "Devved") === nothing
       id_dev2 = Base.identify_package(id_pkg, "Devved2")
       @test isfile(Base.locate_package(id_dev2))
       id_mypkg = Base.identify_package("MyPkg")
       @test isfile(Base.locate_package(id_mypkg))
       id_dev = Base.identify_package(id_mypkg, "Devved")
       @test isfile(Base.locate_package(id_dev))
       @test Base.get_preferences()["value"] == 2
       @test Base.get_preferences()["x"] == 1
       @test Base.get_preferences()["y"] == 2

       empty!(LOAD_PATH)
       push!(LOAD_PATH, joinpath(@__DIR__, "project", "SubProject", "PackageThatIsSub", "test"))
       id_pkg = Base.identify_package("PackageThatIsSub")
       @test isfile(Base.locate_package(id_pkg))
       @test Base.identify_package(id_pkg, "Devved") === nothing
       id_dev2 = Base.identify_package(id_pkg, "Devved2")
       @test isfile(Base.locate_package(id_dev2))
       id_mypkg = Base.identify_package("MyPkg")
       @test isfile(Base.locate_package(id_mypkg))
       id_dev = Base.identify_package(id_mypkg, "Devved")
       @test isfile(Base.locate_package(id_dev))
       @test Base.get_preferences()["value"] == 3
       @test Base.get_preferences()["x"] == 1
       @test Base.get_preferences()["y"] == 2
       @test Base.get_preferences()["z"] == 3

       empty!(LOAD_PATH)
       push!(LOAD_PATH, joinpath(@__DIR__, "project", "SubProject", "test"))
       id_mypkg = Base.identify_package("MyPkg")
       id_dev = Base.identify_package(id_mypkg, "Devved")
       @test isfile(Base.locate_package(id_dev))
       @test Base.identify_package("Devved2") === nothing

       # Test that workspace projects can be specified with subfolder paths
       # and that base_project searches upward through multiple directory levels
       empty!(LOAD_PATH)
       push!(LOAD_PATH, joinpath(@__DIR__, "project", "SubProject", "nested", "deep"))
       proj_file = joinpath(@__DIR__, "project", "SubProject", "nested", "deep", "Project.toml")
       base_proj = Base.base_project(proj_file)
       @test base_proj == joinpath(@__DIR__, "project", "SubProject", "Project.toml")

    finally
       copy!(LOAD_PATH, old_load_path)
    end
end

# The search for a workspace looks at directories that the user did not name (#65043)
@testset "workspace search ignores inaccessible directories" begin
    mktempdir() do dir
        locked = joinpath(dir, "locked")
        proj_file = joinpath(dir, "Active", "Project.toml")
        foreach(mkpath, (joinpath(locked, "Member"), dirname(proj_file), joinpath(dir, "Foo", "src")))
        foo_uuid = "11111111-1111-1111-1111-111111111111"
        write(joinpath(dir, "Project.toml"), """
            [workspace]
            projects = ["locked/Member", "Active"]
            """)
        write(joinpath(dir, "Manifest.toml"), """
            manifest_format = "2.0"
            [[deps.Foo]]
            path = "Foo"
            uuid = "$foo_uuid"
            version = "0.1.0"
            """)
        write(proj_file, """
            [deps]
            Foo = "$foo_uuid"
            """)
        write(joinpath(dir, "Foo", "Project.toml"), """
            name = "Foo"
            uuid = "$foo_uuid"
            version = "0.1.0"
            """)
        write(joinpath(dir, "Foo", "src", "Foo.jl"), "module Foo end")
        old_load_path = copy(LOAD_PATH)
        # Root has access anyway, and on Windows `chmod` changes ACLs, which can't always be undone.
        # The results are the same there.
        Sys.iswindows() || chmod(locked, 0o000)
        try
            # as for an ancestor of the project that must not be examined
            @test Base.env_project_file(joinpath(locked, "nonexistent")) === false
            # as a member of the workspace
            @test Base.base_project(proj_file) == joinpath(dir, "Project.toml")
            @test Base.Precompilation.collect_workspace_deps(proj_file) == Dict(Base.UUID(foo_uuid) => "Foo")
            copy!(LOAD_PATH, [dirname(proj_file)])
            @test Base.locate_package(Base.identify_package("Foo")) == joinpath(dir, "Foo", "src", "Foo.jl")
        finally
            copy!(LOAD_PATH, old_load_path)
            Sys.iswindows() || chmod(locked, 0o700)
        end
    end
end

@testset "project path handling" begin
    old_load_path = copy(LOAD_PATH)
    try
        push!(LOAD_PATH, joinpath(@__DIR__, "project", "ProjectPath"))
        id_project = Base.identify_package("ProjectPath")
        Base.locate_package(id_project)
        @test Base.locate_package(id_project) == joinpath(@__DIR__, "project", "ProjectPath", "CustomPath.jl")

        id_dep = Base.identify_package("ProjectPathDep")
        @test Base.locate_package(id_dep) == joinpath(@__DIR__, "project", "ProjectPath", "ProjectPathDep", "CustomPath.jl")
    finally
        copy!(LOAD_PATH, old_load_path)
    end
end

@testset "extension path computation name collision" begin
    old_load_path = copy(LOAD_PATH)
    try
        empty!(LOAD_PATH)
        push!(LOAD_PATH, joinpath(@__DIR__, "project", "Extensions", "ExtNameCollision_A"))
        push!(LOAD_PATH, joinpath(@__DIR__, "project", "Extensions", "ExtNameCollision_B"))
        ext_B = Base.PkgId(Base.uuid5(Base.identify_package("ExtNameCollision_B").uuid, "REPLExt"), "REPLExt")
        @test Base.locate_package(ext_B) == joinpath(@__DIR__, "project",  "Extensions", "ExtNameCollision_B", "ext", "REPLExt.jl")
    finally
        copy!(LOAD_PATH, old_load_path)
    end
end

@testset "require_stdlib loading duplication" begin
    # Run with default bounds checking so that the bundled stdlib pkgimages are usable;
    # the ones for `--check-bounds=yes` are not bundled by default.
    depot_path = mkdepottempdir()
    script = """
    using Test
    depot_path = $(repr(depot_path))
    original_depot_path = copy(DEPOT_PATH)
    push!(empty!(DEPOT_PATH), depot_path)
    Base64_key = Base.PkgId(Base.UUID("2a0f44e3-6c83-55bd-87e4-b1978d98bd5f"), "Base64")
    Base.unreference_module(Base64_key)
    cc = Base.compilecache(Base64_key)
    sourcespec = Base.locate_package_load_spec(Base64_key)
    @test Base.stale_cachefile(Base64_key, UInt128(0), sourcespec, cc[1]) !== true
    empty!(DEPOT_PATH)
    Base.require_stdlib(Base64_key)
    push!(DEPOT_PATH, depot_path)
    append!(DEPOT_PATH, original_depot_path)
    oldloaded = @lock(Base.require_lock, length(get(Base.loaded_precompiles, Base64_key, Module[])))
    Base.require(Base64_key)
    @test @lock(Base.require_lock, length(get(Base.loaded_precompiles, Base64_key, Module[]))) == oldloaded
    Base.unreference_module(Base64_key)
    empty!(DEPOT_PATH)
    push!(DEPOT_PATH, depot_path)
    Base.require(Base64_key)
    @test @lock(Base.require_lock, length(get(Base.loaded_precompiles, Base64_key, Module[]))) == oldloaded + 1
    """
    cmd = `$(Base.julia_cmd()) --check-bounds=auto --startup-file=no -e $script`
    @test success(pipeline(cmd; stdout, stderr))
end

@testset "extension triggered by a dependency loaded with require_stdlib" begin
    # The REPL loads Printf this way (through Dates) before any user code runs.
    # Loading a package that depends on Printf must still trigger extensions on Printf.
    depot_path = mkdepottempdir()
    dir = mktempdir()
    printf_uuid = "de0858da-6303-5e67-8744-51eddeeeb8d7"
    for (name, uuid, extra, src) in (
            ("A", "11111111-1111-1111-1111-111111111111",
             "[deps]\nPrintf = \"$printf_uuid\"\n",
             "module A\nusing Printf\nend\n"),
            ("B", "22222222-2222-2222-2222-222222222222",
             "[weakdeps]\nPrintf = \"$printf_uuid\"\n[extensions]\nBPrintfExt = \"Printf\"\n",
             "module B\nend\n"))
        mkpath(joinpath(dir, name, "src"))
        write(joinpath(dir, name, "Project.toml"), "name = \"$name\"\nuuid = \"$uuid\"\nversion = \"0.1.0\"\n$extra")
        write(joinpath(dir, name, "src", "$name.jl"), src)
    end
    mkpath(joinpath(dir, "B", "ext"))
    write(joinpath(dir, "B", "ext", "BPrintfExt.jl"), "module BPrintfExt\nusing B, Printf\nend\n")
    script = """
    using Test
    pushfirst!(LOAD_PATH, $(repr(dir)))
    Printf_key = Base.PkgId(Base.UUID($(repr(printf_uuid))), "Printf")
    Printf = Base.require_stdlib(Printf_key)
    @test !haskey(Base.loaded_modules, Printf_key)
    using B, A
    @test get(Base.loaded_modules, Printf_key, nothing) === Printf
    @test Base.get_extension(B, :BPrintfExt) isa Module
    """
    sep = Sys.iswindows() ? ';' : ':'
    cmd = addenv(`$(Base.julia_cmd()) --check-bounds=auto --startup-file=no -e $script`,
                 "JULIA_DEPOT_PATH" => depot_path * sep)
    # The first run loads A right after compiling it, and the second run loads it from the cache.
    for _ in 1:2
        @test success(pipeline(cmd; stdout, stderr))
    end
end

@testset "extension of a stdlib that is not in the environment" begin
    # Pkg mode loads Pkg's REPLExt in an environment that has REPL but not Pkg (#65221)
    depot_path = mkdepottempdir()
    dir = mktempdir()
    write(joinpath(dir, "Project.toml"), "[deps]\nREPL = \"3fa0cd96-eef1-5676-8a61-b3b8758bbffb\"\n")
    script = """
    using REPL
    REPL.load_pkg() isa Module || exit(1)
    """
    sep = Sys.iswindows() ? ';' : ':'
    cmd = addenv(`$(Base.julia_cmd()) --check-bounds=auto --startup-file=no -e $script`,
                 "JULIA_DEPOT_PATH" => depot_path * sep, "JULIA_LOAD_PATH" => dir)
    @test success(pipeline(cmd; stdout, stderr))
end

@testset "require_stdlib in an environment with an invalid project or manifest" begin
    # The REPL and its Pkg mode must load there too, if the bundled caches can be used
    flags = `--check-bounds=auto --code-coverage=none --pkgimages=yes`
    script = """
    REPL = Base.require_stdlib(Base.PkgId(Base.UUID("3fa0cd96-eef1-5676-8a61-b3b8758bbffb"), "REPL"))
    REPL.load_pkg() isa Module || exit(1)
    """
    conflict = "<<<<<<< HEAD\n"
    for files in (("Project.toml" => conflict,), ("Project.toml" => "[deps]\n", "Manifest.toml" => conflict))
        dir = mktempdir()
        for (name, content) in files
            write(joinpath(dir, name), content)
        end
        cmd = addenv(`$(Base.julia_cmd()) $flags --startup-file=no --project=$dir -e $script`,
                     "JULIA_LOAD_PATH" => Sys.iswindows() ? "@;@stdlib" : "@:@stdlib")
        @test success(pipeline(cmd; stdout, stderr))
    end
end

@testset "path of a stdlib that is loaded both with require_stdlib and from the environment" begin
    # `require_stdlib` loads the bundled copy of Printf, on which Dates depends
    flags = `--check-bounds=auto --code-coverage=none --pkgimages=yes`
    depot_path = mkdepottempdir()
    dir = mktempdir()
    printf_uuid = "de0858da-6303-5e67-8744-51eddeeeb8d7"
    mkpath(joinpath(dir, "Printf", "src"))
    write(joinpath(dir, "Printf", "Project.toml"), "name = \"Printf\"\nuuid = \"$printf_uuid\"\nversion = \"99.0.0\"\n")
    write(joinpath(dir, "Printf", "src", "Printf.jl"), "module Printf\nend\n")
    load_private = """
    Base.require_stdlib(Base.PkgId(Base.UUID("ade2ca70-3891-5945-98fb-dc099432e06a"), "Dates"))
    """
    check_private = """
    private = only(Base.loaded_precompiles[Base.PkgId(Base.UUID($(repr(printf_uuid))), "Printf")])
    @test pathof(private) == joinpath(Sys.STDLIB, "Printf", "src", "Printf.jl")
    """
    load_public = "using Printf"
    check_public = "@test pathof(Printf) == $(repr(joinpath(dir, "Printf", "src", "Printf.jl")))"
    sep = Sys.iswindows() ? ';' : ':'
    for steps in ((load_private, check_private, load_public, check_public),
                  (load_public, load_private, check_public))
        script = join(("using Test", "pushfirst!(LOAD_PATH, $(repr(dir)))", steps...), '\n')
        cmd = addenv(`$(Base.julia_cmd()) $flags --startup-file=no -e $script`,
                     "JULIA_DEPOT_PATH" => depot_path * sep)
        @test success(pipeline(cmd; stdout, stderr))
    end
end

@testset "dependency loaded with require_stdlib is checked against the environment" begin
    # A manifest from before JuliaSyntaxHighlighting changed its UUID (#59365).
    depot_path = mkdepottempdir()
    dir = mktempdir()
    write(joinpath(dir, "Project.toml"), """
        [deps]
        InteractiveUtils = "b77e0a4c-d291-57a0-90e8-8db25a27a240"
        """)
    write(joinpath(dir, "Manifest.toml"), """
        manifest_format = "2.0"

        [[deps.InteractiveUtils]]
        deps = ["Markdown"]
        uuid = "b77e0a4c-d291-57a0-90e8-8db25a27a240"

        [[deps.Markdown]]
        deps = ["JuliaSyntaxHighlighting", "StyledStrings"]
        uuid = "d6f4376e-aef5-505a-96c1-9c027394607a"

        [[deps.JuliaSyntaxHighlighting]]
        deps = ["StyledStrings"]
        uuid = "dc6e5ff7-fb65-4e79-a425-ec3bc9c03011"

        [[deps.StyledStrings]]
        uuid = "f489334b-da3d-4c2e-b8f0-e476e12c162b"
        """)
    # Test itself depends on Markdown, so it cannot be loaded in this environment.
    script = """
    Markdown_key = Base.PkgId(Base.UUID("d6f4376e-aef5-505a-96c1-9c027394607a"), "Markdown")
    Base.require_stdlib(Markdown_key)
    loaded = try
        @eval using InteractiveUtils
        true
    catch
        false
    end
    exit(loaded || haskey(Base.loaded_modules, Markdown_key))
    """
    sep = Sys.iswindows() ? ';' : ':'
    cmd = addenv(`$(Base.julia_cmd()) --check-bounds=auto --startup-file=no --project=$dir -e $script`,
                 "JULIA_DEPOT_PATH" => depot_path * sep, "JULIA_LOAD_PATH" => "@$(sep)@stdlib")
    @test success(pipeline(cmd; stdout, stderr=devnull))
end

# Test `import Package as M`
module M57965
    import Random as R
end
@test M57965.R === Base.require(M57965, :Random)

# #58272 - _eval_import accidentally reuses evaluated "from" path
module M58272_1
    const x = 1
    module M58272_2
        const y = 3
        const x = 2
    end
end
module M58272_to end
@eval M58272_to import ..M58272_1: M58272_2.y, x
@test @eval M58272_to x === 1

@testset "Syntax Versioning" begin
    old_load_path = copy(LOAD_PATH)
    try
        # Test implicit environments (packages loaded from directories)
        push!(LOAD_PATH, joinpath(@__DIR__, "project", "SyntaxVersioning", "implicit"))
        # Explicit julia.edition = "1.13"
        @test invokelatest(getglobal, (@eval (using Versioned1; Versioned1)), :ver) == v"1.13"
        # Explicit julia.edition = "1.14"
        @test invokelatest(getglobal, (@eval (using Versioned2; Versioned2)), :ver) == v"1.14"
        # Inherited from compat.julia = "1.13-2"
        @test invokelatest(getglobal, (@eval (using Versioned3; Versioned3)), :ver) == v"1.13"
        # No julia.edition or compat.julia, falls back to OLDEST_EDITION
        @test invokelatest(getglobal, (@eval (using Versioned4; Versioned4)), :ver) == VersionNumber(Base.OLDEST_EDITION...)
        # Inherited from compat.julia = "1.14-2"
        @test invokelatest(getglobal, (@eval (using Versioned5; Versioned5)), :ver) == v"1.14"
        # syntax.julia_version = "1.14", the old name of julia.edition
        @test invokelatest(getglobal, (@eval (using Versioned6; Versioned6)), :ver) == v"1.14"
        # julia.edition = "1.14" takes precedence over syntax.julia_version = "1.13"
        @test invokelatest(getglobal, (@eval (using Versioned7; Versioned7)), :ver) == v"1.14"
    finally
        copy!(LOAD_PATH, old_load_path)
    end
    # julia.edition must specify a normalized edition
    edition_of(keys, v) = Base.project_get_edition(foldr((k, x) -> Dict{String, Any}(k => x), keys; init = v))
    @test edition_of(("julia", "edition"), "1.14") == Base.parse_edition("1.14") == (1, 14)
    @test Base.edition_string((1, 14)) == "1.14"
    @test_throws ArgumentError Base.edition_string((1, 0))
    @test_throws ArgumentError Base.edition_string((Base.LATEST_EDITION[1], Base.LATEST_EDITION[2] + 1))
    # no project selects an edition newer than this Julia's
    next = string(Base.LATEST_EDITION[1], '.', Base.LATEST_EDITION[2] + 1)
    for v in ("1.14.0", "1.14-DEV", "1.0", "1.99", next, "abc")
        @test_throws ArgumentError edition_of(("julia", "edition"), v)
    end
    @test edition_of(("syntax", "julia_version"), "1.0") == Base.OLDEST_EDITION
    @test edition_of(("syntax", "julia_version"), next) == Base.LATEST_EDITION
    @test edition_of(("compat", "julia"), next) == Base.LATEST_EDITION

    # Test explicit environments (packages loaded from Manifest.toml)
    old_load_path = copy(LOAD_PATH)
    old_active_project = Base.ACTIVE_PROJECT[]
    explicit_env = joinpath(@__DIR__, "project", "SyntaxVersioning", "explicit")
    try
        Base.ACTIVE_PROJECT[] = joinpath(explicit_env, "Project.toml")
        empty!(LOAD_PATH)
        push!(LOAD_PATH, "@")
        # julia.edition from Manifest = "1.13"
        @test invokelatest(getglobal, (@eval (using VersionedDep1; VersionedDep1)), :ver) == v"1.13"
        # julia.edition from Manifest = "1.14"
        @test invokelatest(getglobal, (@eval (using VersionedDep2; VersionedDep2)), :ver) == v"1.14"
        # syntax.julia_version from Manifest = "1.0" should be clamped to "1.13"
        @test invokelatest(getglobal, (@eval (using VersionedDep3; VersionedDep3)), :ver) == v"1.13"
    finally
        Base.ACTIVE_PROJECT[] = old_active_project
        copy!(LOAD_PATH, old_load_path)
    end

    # Test that the selected project affects code evaluation in `Main` for both `-e` and scripts
    @test parse(VersionNumber, read(`$(Base.julia_cmd()) --project=$(joinpath(explicit_env, "VersionedDep1")) -e 'print(VersionNumber(Core.get_edition(Main)...))'`, String)) == v"1.13"
    @test parse(VersionNumber, read(`$(Base.julia_cmd()) --project=$(joinpath(explicit_env, "VersionedDep2")) -e 'print(VersionNumber(Core.get_edition(Main)...))'`, String)) == v"1.14"

    syntax_version_script = joinpath(@__DIR__, "testhelpers", "print_syntax_version.jl")
    @test parse(VersionNumber, read(`$(Base.julia_cmd()) --project=$(joinpath(explicit_env, "VersionedDep1")) $syntax_version_script`, String)) == v"1.13"
    @test parse(VersionNumber, read(`$(Base.julia_cmd()) --project=$(joinpath(explicit_env, "VersionedDep2")) $syntax_version_script`, String)) == v"1.14"

    function include_world_age()
       m = @eval(module IncludeWorldAgeTest end)
       @test_nowarn @test include_string(m, "VersionNumber(Core.get_edition(@__MODULE__)...)") == VersionNumber(Core.get_edition(@__MODULE__)...)
       @test_nowarn @test Core.include(m, joinpath(@__DIR__, "testhelpers", "return_syntax_version.jl")) == VersionNumber(Core.get_edition(@__MODULE__)...)
       Base.set_syntax_version(m, v"1.13")
       @test_nowarn @test include_string(m, "VersionNumber(Core.get_edition(@__MODULE__)...)") == v"1.13"
       @test_nowarn @test Core.include(m, joinpath(@__DIR__, "testhelpers", "return_syntax_version.jl")) == v"1.13"
    end
    include_world_age()

    # A module parsed in a v"1.13" module should also be v"1.13"
    let m = Module(:NoSlotParent)
        Base.set_syntax_version(m, v"1.13")
        include_string(m, "module NoSlot end")
        noslot = invokelatest(getglobal, m, :NoSlot)
        @test invokelatest(include_string, noslot, "VersionNumber(Core.get_edition(@__MODULE__)...)") == v"1.13"
    end
end

@testset "require_stdlib with isolated depot" begin
    # Test that require_stdlib works with JULIA_DEPOT_PATH not including bundled depot
    tmpdir = mktempdir()
    try
        script = "Base.require_stdlib(Base.PkgId(Base.UUID(\"2a0f44e3-6c83-55bd-87e4-b1978d98bd5f\"), \"Base64\")); println(\"SUCCESS\")"
        # `--check-bounds=yes` stdlib pkgimages are not bundled by default
        cmd = addenv(`$(Base.julia_cmd()) --check-bounds=auto --startup-file=no -e $script`, "JULIA_DEPOT_PATH" => tmpdir, "JULIA_DEBUG" => "loading")
        out = PipeBuffer()
        run(pipeline(cmd, stdout=out, stderr=out))
        output = read(out, String)
        # Should not precompile since it loads from bundled depot
        @test contains(output, "Loading object cache file")
        @test !contains(output, "Precompiling")
        @test contains(output, "SUCCESS")
    finally
        rm(tmpdir; recursive=true, force=true)
    end
end

# Precompilation must pick the dependency build that loading picks: the first valid
# one in depot order, even when a later depot has a newer one.
@testset "precompile uses the loader's cache order" begin
    mktempdir() do dir
        write(joinpath(dir, "Project.toml"), """
            [deps]
            Unicode = "4ec0a83e-493e-50e2-b9ac-8f72acf5a8f5"
            """)
        script = """
            id = Base.identify_package("Unicode")
            newer, _ = Base.compilecache(id)
            pushfirst!(DEPOT_PATH, mktempdir())
            preferred, _ = Base.compilecache(id)
            # backdate the first depot's build
            file = Base.Filesystem.open(preferred, Base.Filesystem.JL_O_RDWR)
            Base.Filesystem.futime(file, 1.0, 1.0)
            close(file)
            @assert Base.parse_cache_buildid(preferred) != Base.parse_cache_buildid(newer)
            selected = only(Base.Precompilation.precompilepkgs([id]))
            using Unicode
            @assert Base.parse_cache_buildid(selected)[1] == Base.module_build_id(Unicode)
            """
        cmd = `$(Base.julia_cmd()) --startup-file=no --pkgimages=no --project=$dir -e $script`
        @test success(addenv(cmd, "JULIA_DEPOT_PATH" => joinpath(dir, "depot"),
                                  "JULIA_LOAD_PATH" => Sys.iswindows() ? "@;@stdlib" : "@:@stdlib"))
    end
end

@testset "CACHE_FETCH_HOOK" begin
    mktempdir() do dir
        # a minimal package to precompile/load in child processes
        pkgdir = joinpath(dir, "CacheHookPkg")
        mkpath(joinpath(pkgdir, "src"))
        write(joinpath(pkgdir, "Project.toml"), """
            name = "CacheHookPkg"
            uuid = "b1e9525c-3f39-4e6a-b8b8-c1d9f8d1a001"
            version = "0.1.0"
            """)
        write(joinpath(pkgdir, "src", "CacheHookPkg.jl"),
              "module CacheHookPkg\nanswer() = 42\nend\n")

        depot = joinpath(dir, "depot")
        stash = joinpath(dir, "stash")
        mkpath(stash)
        listsep = Sys.iswindows() ? ";" : ":"
        childenv = ["JULIA_DEPOT_PATH" => depot * listsep,
                    "JULIA_LOAD_PATH" => pkgdir * listsep * "@stdlib"]
        runchild(script) = run(addenv(`$(Base.julia_cmd()) --startup-file=no -e $script`, childenv...))

        # generate a genuine cachefile, then stash it away (leaving the depot
        # cold). The stash/delete happens in *this* process: the child that
        # loaded the package cannot remove its own pkgimage on Windows (mapped
        # DLLs are locked while loaded)
        runchild("using CacheHookPkg")
        cachedir = joinpath(depot, "compiled", "v$(VERSION.major).$(VERSION.minor)", "CacheHookPkg")
        @test isdir(cachedir)
        for f in readdir(cachedir; join=true)
            cp(f, joinpath(stash, basename(f)))
        end
        rm(cachedir; recursive=true)
        @test !isempty(readdir(stash))

        # a hook that restores the stashed files must satisfy loading with no
        # local compile (exactly the stashed candidate files, hook hit once);
        # exercised on both the parallel-driver and the serial path
        fetch_script = serial -> """
            Base.disable_parallel_precompile = $serial
            hits = Ref(0)
            Base.CACHE_FETCH_HOOK[] = function (pkg, sourcepath)
                @assert pkg.name == "CacheHookPkg"
                @assert isfile(sourcepath)
                hits[] += 1
                cachedir = joinpath(DEPOT_PATH[1], "compiled", "v\$(VERSION.major).\$(VERSION.minor)", pkg.name)
                mkpath(cachedir)
                for f in readdir($(repr(stash)); join=true)
                    cp(f, joinpath(cachedir, basename(f)); force=true)
                end
                return true
            end
            using CacheHookPkg
            @assert CacheHookPkg.answer() == 42
            @assert hits[] == 1
            cachedir = dirname(only(Base.find_all_in_cache_path(Base.identify_package("CacheHookPkg"))))
            @assert sort(readdir(cachedir)) == sort(readdir($(repr(stash)))) # no extra (recompiled) files
            """
        @test success(runchild(fetch_script(false)))
        rm(joinpath(depot, "compiled"); recursive=true, force=true)
        @test success(runchild(fetch_script(true)))
        rm(joinpath(depot, "compiled"); recursive=true, force=true)

        # a hook serving garbage is harmless: normal compilation takes over
        @test success(runchild("""
            Base.CACHE_FETCH_HOOK[] = function (pkg, sourcepath)
                cachedir = joinpath(DEPOT_PATH[1], "compiled", "v\$(VERSION.major).\$(VERSION.minor)", pkg.name)
                mkpath(cachedir)
                write(joinpath(cachedir, pkg.name * "_garbage.ji"), "not a cachefile")
                return true
            end
            using CacheHookPkg
            @assert CacheHookPkg.answer() == 42
            """))
        rm(joinpath(depot, "compiled"); recursive=true, force=true)

        # a throwing hook is demoted to a miss
        @test success(runchild("""
            Base.CACHE_FETCH_HOOK[] = (pkg, sourcepath) -> error("boom")
            using CacheHookPkg
            @assert CacheHookPkg.answer() == 42
            """))

        # guards: reentrant invocation is refused, and the helper declines
        # while generating output; both directly observable in-process
        @test success(runchild("""
            inner = Ref{Any}(:unset)
            Base.CACHE_FETCH_HOOK[] = function (pkg, sourcepath)
                if inner[] === :unset
                    inner[] = :running
                    inner[] = Base.maybe_fetch_cache(pkg, sourcepath)
                end
                return false
            end
            @assert Base.maybe_fetch_cache(Base.PkgId("Fake"), $(repr(joinpath(pkgdir, "src", "CacheHookPkg.jl")))) === false
            @assert inner[] === false  # the nested call was refused by the guard
            """))
    end
end

@testset "import from a submodule of a package loaded from source (#64555)" begin
    mkdepottempdir() do depot
        dir = mktempdir()
        # One package per statement, so that each statement's `require` defines the
        # modules (and bindings) that the rest of that same statement imports from.
        for i in 1:5
            write(joinpath(dir, "Outer64555_$i.jl"), """
                module Outer64555_$i
                module Inside
                    export x$i
                    x$i = $i
                end
                end
                """)
        end
        code = """
            using Outer64555_1.Inside: x1
            import Outer64555_2.Inside: x2
            import Outer64555_3.Inside.x3
            using Outer64555_4.Inside
            import Outer64555_5.Inside
            print((x1, x2, x3, x4, Inside.x5))
            """
        cmd = `$(Base.julia_cmd()) --startup-file=no --compiled-modules=no --depwarn=error -e $code`
        cmd = addenv(cmd, "JULIA_LOAD_PATH" => dir, "JULIA_DEPOT_PATH" => depot)
        err = IOBuffer()
        @test readchomp(pipeline(cmd; stderr=err)) == "(1, 2, 3, 4, 5)"
        @test !occursin("WARNING", String(take!(err)))
    end
end

# `require_stdlib` loads in a fixed world, like `require`, so that a method that invalidates
# the loading code does not invalidate its callers
@testset "a package's `>` method does not invalidate a caller of `require_stdlib`" begin
    script = """
        load() = Base.require_stdlib(Base.PkgId(Base.UUID("de0858da-6303-5e67-8744-51eddeeeb8d7"), "Printf"))
        precompile(load, ())
        ci = Base.method_instance(load, ()).cache
        struct NotANumber <: Real end
        Base.:(>)(::NotANumber, ::Real) = false
        print(ci.max_world == typemax(UInt), " ", load() isa Module)
        """
    @test readchomp(`$(Base.julia_cmd()) --startup-file=no -e $script`) == "true true"
end

# What a package does to the environment while it is precompiled is seen by its queries.
@testset "environment mutation during precompilation" begin
    mktempdir() do dir
        envdir = joinpath(dir, "newenv")
        mkpath(joinpath(envdir, "src"))
        write(joinpath(envdir, "Project.toml"), """
            name = "Bar"
            uuid = "e055e4a3-e2ad-4d44-a8f8-45f6c1cfa557"
            """)
        write(joinpath(envdir, "src", "Bar.jl"), "module Bar end\n")
        # of another size than the file it replaces, as the mtime may be the same
        write(joinpath(dir, "Project2.toml"), """
            name = "Bar"
            uuid = "11185417-b280-44b3-8b93-e275eb9530a6"
            version = "0.1.0"
            """)
        pkgdir = joinpath(dir, "EnvMutator")
        mkpath(joinpath(pkgdir, "src"))
        write(joinpath(pkgdir, "Project.toml"), """
            name = "EnvMutator"
            uuid = "d95cb0d4-7bcc-4a86-a381-9832d34dbbe4"
            version = "0.1.0"

            [deps]
            Dates = "ade2ca70-3891-5945-98fb-dc099432e06a"
            """)
        write(joinpath(pkgdir, "src", "EnvMutator.jl"), """
            module EnvMutator
            Base.generating_output(true) || error("expected to run in a precompile worker")
            using Dates # load a dependency before the mutations below
            envdir = ENV["ENV_MUTATOR_ENVDIR"]
            pushfirst!(LOAD_PATH, envdir)
            joinpath(envdir, "Project.toml") in Base.load_path() || error("load_path is stale")
            pkg = Base.PkgId(Base.UUID("e055e4a3-e2ad-4d44-a8f8-45f6c1cfa557"), "Bar")
            Base.locate_package(pkg) === nothing && error("package of the added environment not found")
            cp(ENV["ENV_MUTATOR_PROJECT2"], joinpath(envdir, "Project.toml"); force=true)
            push!(LOAD_PATH, joinpath(envdir, "nonexistent"))
            pkg2 = Base.PkgId(Base.UUID("11185417-b280-44b3-8b93-e275eb9530a6"), "Bar")
            Base.locate_package(pkg2) === nothing && error("changed project file not read again")
            end
            """)
        depot = joinpath(dir, "depot")
        @test success(addenv(
            `$(Base.julia_cmd()) --startup-file=no --project=$pkgdir -e 'using EnvMutator'`,
            "JULIA_DEPOT_PATH" => depot * Base.Filesystem.pathsep(),
            "ENV_MUTATOR_ENVDIR" => envdir,
            "ENV_MUTATOR_PROJECT2" => joinpath(dir, "Project2.toml")))
    end
end

# The environment is read when a top-level `using` begins and stays the same for that load,
# with or without precompilation (#28756).
@testset "LOAD_PATH changes during a load do not affect it" begin
    mktempdir() do dir
        a, b = joinpath(dir, "a"), joinpath(dir, "b")
        mkpath(a); mkpath(b)
        write(joinpath(b, "ModB.jl"), "module ModB end\n")
        write(joinpath(a, "ModC.jl"), "module ModC end\n")
        depot = joinpath(dir, "depot")
        function run_script(compile, script)
            cmd = addenv(`$(Base.julia_cmd()) $compile --startup-file=no -e $script`,
                         "JULIA_DEPOT_PATH" => depot * Base.Filesystem.pathsep())
            out = PipeBuffer()
            proc = run(pipeline(ignorestatus(cmd), stdout=out, stderr=out))
            return success(proc), read(out, String)
        end
        for load_other in (false, true), compile in (`--compiled-modules=no`, ``)
            write(joinpath(a, "ModA.jl"), """
                module ModA
                push!(LOAD_PATH, $(repr(b)))
                $(load_other ? "using ModC" : "")
                using ModB
                end
                """)
            ok, output = run_script(compile, "push!(LOAD_PATH, $(repr(a))); using ModA")
            @test !ok
            @test contains(output, "Package ModB not found")
        end
        for compile in (`--compiled-modules=no`, ``)
            ok, output = run_script(compile, "push!(LOAD_PATH, $(repr(a)), $(repr(b))); using ModA; print(\"MODA_LOADED\")")
            @test ok
            @test contains(output, "MODA_LOADED")
        end
    end
end

@testset "changes of a cached TOML file" begin
    mktempdir() do dir
        file = joinpath(dir, "Project.toml")
        cache = Base.TOMLCache(Base.TOML.Parser{nothing}())
        parsed() = Base.parsed_toml(file, cache, ReentrantLock())
        # Give each version of the file the same `mtime`, like changes in quick succession on a
        # file system that stores full seconds. It is in the future, so that the test does not
        # depend on the speed of the machine.
        t = ceil(time()) + 1000
        function write_at_t(str)
            write(file, str)
            io = Base.Filesystem.open(file, Base.JL_O_RDWR)
            Base.Filesystem.futime(io, t, t)
            close(io)
        end
        write_at_t("a = 1")
        @test parsed() == Dict("a" => 1)
        write_at_t("a = 2")
        @test mtime(file) == t
        @test parsed() == Dict("a" => 2)
        # A file that can't be parsed throws each time
        write_at_t("a = ")
        @test_throws Base.TOML.ParserError parsed()
        @test_throws Base.TOML.ParserError parsed()
        # also within one load, which checks each file once
        Base.ScopedValues.with(Base.SESSION_ENV_STACK => Base.EnvironmentStack()) do
            @test_throws Base.TOML.ParserError parsed()
            @test_throws Base.TOML.ParserError parsed()
        end
        write_at_t("a = 3")
        @test parsed() == Dict("a" => 3)
    end
end

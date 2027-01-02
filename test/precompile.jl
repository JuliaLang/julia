# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test, Distributed, Random, Logging, Libdl, Sockets, Serialization
using REPL # testing the doc lookup function should be outside of the scope of this file, but is currently tested here

include("precompile_utils.jl")
include("tempdepot.jl")

# This file runs alongside the other tests, so keep its parallel precompilation to a few
# processes; restored at the end of the file
const original_num_precompile_tasks = get(ENV, "JULIA_NUM_PRECOMPILE_TASKS", nothing)
ENV["JULIA_NUM_PRECOMPILE_TASKS"] = "4"

Foo_module = :Foo4b3a94a1a081a8cb
foo_incl_dep = :foo4b3a94a1a081a8cb
bar_incl_dep = :bar4b3a94a1a081a8cb
Foo2_module = :F2oo4b3a94a1a081a8cb
FooBase_module = :FooBase4b3a94a1a081a8cb
@eval module ConflictingBindings
    export $Foo_module, $FooBase_module
    $Foo_module = 232
    $FooBase_module = 9134
end
using .ConflictingBindings

@testset "object_build_id" begin
    @test Base.object_build_id([1]) === nothing
    @test Base.object_build_id(Base) == Base.module_build_id(Base)
end

# method root provenance

rootid(m::Module) = Base.module_build_id(Base.parentmodule(m)) % UInt64
rootid(m::Method) = rootid(m.module)

function root_provenance(m::Method, i::Int)
    mid = rootid(m)
    isdefined(m, :root_blocks) || return mid
    idxs = view(m.root_blocks, 2:2:length(m.root_blocks))
    j = searchsortedfirst(idxs, i) - 1   # RLE roots are 0-indexed
    j == 0 && return mid
    return m.root_blocks[2*j-1]
end

struct RLEIterator{T}   # for method roots, T = UInt64 (even on 32-bit)
    items::Vector{Any}
    blocks::Vector{T}
    defaultid::T
end
function RLEIterator(roots, blocks, defaultid)
    T = promote_type(eltype(blocks), typeof(defaultid))
    return RLEIterator{T}(convert(Vector{Any}, roots), blocks, defaultid)
end
RLEIterator(m::Method) = RLEIterator(m.roots, m.root_blocks, rootid(m))
Base.iterate(iter::RLEIterator) = iterate(iter, (0, 0, iter.defaultid))
function Base.iterate(iter::RLEIterator, (i, j, cid))
    i += 1
    i > length(iter.items) && return nothing
    r = iter.items[i]
    while (j + 1 < length(iter.blocks) && i > iter.blocks[j+2])
        cid = iter.blocks[j+1]
        j += 2
    end
    return cid => r, (i, j, cid)
end

function group_roots(m::Method)
    mid = rootid(m)
    isdefined(m, :root_blocks) || return Dict(mid => m.roots)
    group_roots(RLEIterator(m.roots, m.root_blocks, mid))
end
function group_roots(iter::RLEIterator)
    rootsby = Dict{typeof(iter.defaultid),Vector{Any}}()
    for (id, r) in iter
        list = get!(valtype(rootsby), rootsby, id)
        push!(list, r)
    end
    return rootsby
end

precompile_test_harness("basic precompile functionality") do dir2
precompile_test_harness(false) do dir
    Foo_file = joinpath(dir, "$Foo_module.jl")
    Foo2_file = joinpath(dir, "$Foo2_module.jl")
    FooBase_file = joinpath(dir, "$FooBase_module.jl")
    foo_file = joinpath(dir, "$foo_incl_dep.jl")
    bar_file = joinpath(dir, "$bar_incl_dep.jl")

    write(FooBase_file,
          """
          false && __precompile__(false)
          module $FooBase_module
              import Base: hash, >
              struct fmpz end
              struct typeA end
              >(x::fmpz, y::Int) = Base.cmp(x, y) > 0
              function hash(a::typeA, h::UInt)
                  d = den(a)
                  return h
              end
              abstract type AbstractAlgebraMap{A} end
              struct GAPGroupHomomorphism{A, B} <: AbstractAlgebraMap{GAPGroupHomomorphism{B, A}} end
              # issue #62047: supertype whose parameters reach back through the subtype
              struct Wrap62047{T} end
              struct Recur62047{T} <: AbstractAlgebraMap{Wrap62047{Recur62047{T}}} end
              # two types sharing the identical supertype object
              struct ShareA62047{T} <: AbstractAlgebraMap{T} end
              struct ShareB62047{T} <: AbstractAlgebraMap{T} end

              global process_state_calls::Int = 0
              const process_state = Base.OncePerProcess{typeof(getpid())}() do
                  @assert (global process_state_calls += 1) == 1
                  return getpid()
              end
              const mypid = process_state()
              @assert process_state_calls === 1
              process_state_calls = 0
              @assert process_state() === process_state()
              @assert process_state_calls === 0

              const empty_state = Base.OncePerProcess{Nothing}() do
                  return nothing
              end
              @assert empty_state() === nothing
          end
          """)
    write(Foo2_file,
          """
          module $Foo2_module
              export override, overridenc
              override(x::Integer) = 2
              override(x::AbstractFloat) = Float64(override(1))
              overridenc(x::Integer) = rand()+1
              overridenc(x::AbstractFloat) = Float64(overridenc(1))
          end
          """)
    write(Foo_file,
          """
          module $Foo_module
              import $FooBase_module, $FooBase_module.typeA, $FooBase_module.GAPGroupHomomorphism
              import $FooBase_module: Wrap62047, Recur62047, ShareA62047, ShareB62047
              import $Foo2_module: $Foo2_module, override, overridenc
              import $FooBase_module.hash
              import Test
              public foo, Bar
              module Inner
                  import $FooBase_module.hash
                  using ..$Foo_module
                  import ..$Foo2_module
              end

              struct typeB
                  y::typeA
              end
              hash(x::typeB) = hash(x.y)

              # test that docs get reconnected
              @doc "foo function" foo(x) = x + 1
              include_dependency("$foo_incl_dep.jl")
              include_dependency("$foo_incl_dep.jl")
              module Bar
                  public bar
                  include_dependency("$bar_incl_dep.jl")
              end
              @doc "Bar module" Bar # this needs to define the META dictionary via eval
              @eval Bar @doc "bar function" bar(x) = x + 2

              # test for creation of some reasonably complicated type
              struct MyType{T} end
              const t17809s = Any[
                    Tuple{
                        Type{Ptr{MyType{i}}},
                        Ptr{Type{MyType{i}}},
                        Array{Ptr{MyType{MyType{:sym}()}}(0), 0},
                        Val{Complex{Int}(1, 2)},
                        Val{3},
                        Val{nothing}}
                    for i = 0:25]

              # test that types and methods get reconnected correctly
              # issue 16529 (adding a method to a type with no instances)
              (::Task)(::UInt8, ::UInt16, ::UInt32) = 2

              # issue 16471
              Base.sin(::UInt8, ::UInt16, ::UInt32; x = 52) = x
              const sinkw = Core.kwcall

              # issue 16908 (some complicated types and external method definitions)
              abstract type CategoricalPool{T, R <: Integer, V} end
              abstract type CategoricalValue{T, R <: Integer} end
              struct NominalPool{T, R <: Integer, V} <: CategoricalPool{T, R, V}
                  index::Vector{T}
                  invindex::Dict{T, R}
                  order::Vector{R}
                  ordered::Vector{T}
                  valindex::Vector{V}
              end
              struct NominalValue{T, R <: Integer} <: CategoricalValue{T, R}
                  level::R
                  pool::NominalPool{T, R, NominalValue{T, R}}
              end
              struct OrdinalValue{T, R <: Integer} <: CategoricalValue{T, R}
                  level::R
                  pool::NominalPool{T, R, NominalValue{T, R}}
              end
              (::Union{Type{NominalValue}, Type{OrdinalValue}})() = 1
              (::Union{Type{NominalValue{T}}, Type{OrdinalValue{T}}})() where {T} = 2
              (::Type{Vector{NominalValue{T, R}}})() where {T, R} = 3
              (::Type{Vector{NominalValue{T, T}}})() where {T} = 4
              (::Type{Vector{NominalValue{Int, Int}}})() = 5

              # more tests for method signature involving a complicated type
              # issue 18343
              struct Pool18343{R, V}
                  valindex::Vector{V}
              end
              struct Value18343{T, R}
                  pool::Pool18343{R, Value18343{T, R}}
              end
              Base.convert(::Type{Some{S}}, ::Value18343{Some}) where {S} = 2
              Base.convert(::Type{Some{Value18343}}, ::Value18343{Some}) = 2
              Base.convert(::Type{Ref}, ::Value18343{T}) where {T} = 3

              const GAPType1 = GAPGroupHomomorphism{Nothing, Nothing}
              const GAPType2 = GAPGroupHomomorphism{1, 2}

              # issue #62047
              const Type62047 = Wrap62047{Recur62047{Int}}
              const Shared62047 = (ShareA62047{Int}, ShareB62047{Int})

              # issue #28297
              mutable struct Result
                  result::Union{Int,Missing}
              end

              const x28297 = Result(missing)

              const d29936a = UnionAll(Dict.var, UnionAll(Dict.body.var, Dict.body.body))
              const d29936b = UnionAll(Dict.body.var, UnionAll(Dict.var, Dict.body.body))

              const gr54932 = GlobalRef(Base, gensym(:hash54932))
              const dict54932 = Dict(gr54932 => :found)

              # bindings that the image of their module doesn't have, and some that are in an image
              const binding_grs = [GlobalRef(m, name)
                  for m in (Base, Main, Base.Iterators, @__MODULE__, Bar)
                  for name in (:sum, :not_defined_1, :not_defined_2, :not_defined_3)]
              const binding_keys = Any[binding_grs; map(gr -> gr.binding, binding_grs)]
              const binding_oids = map(objectid, binding_keys)
              const binding_iddict = IdDict{Any,Int}(k => i for (i, k) in pairs(binding_keys))
              const binding_dict = Dict{Any,Int}(k => i for (i, k) in pairs(binding_keys))

              # issue #28998
              const x28998 = [missing, 2, missing, 6, missing,
                              missing, missing, missing,
                              missing, missing, missing,
                              missing, missing, 6]

              let some_method = which(Base.include, (Module, String,))
                    # global const some_method // FIXME: support for serializing a direct reference to an external Method not implemented
                  global const some_linfo = Core.Compiler.specialize_method(some_method,
                      Tuple{typeof(Base.include), Module, String}, Core.svec())
              end

              # issue #52915
              const linfos52915 = [
                  # the last one is of a method of this module, the others are not
                  Base.specialize_method(which(sig), sig, Core.svec()) for sig in Any[
                      Tuple{typeof(Base.include), Module, String},
                      Tuple{typeof(Base.include), Module, SubString{String}},
                      Tuple{typeof(Base.include), Module, Union{String, SubString{String}}},
                      Tuple{typeof(Base.include), Module, SubString{T}} where T<:AbstractString,
                      Tuple{typeof(Base.include), Module, SubString{T}} where T<:Union{String, SubString{String}},
                      Tuple{typeof(foo), Int}]]
              const oids52915 = map(objectid, linfos52915)
              const dict52915 = IdDict{Core.MethodInstance,Int}(mi => i for (i, mi) in pairs(linfos52915))

              g() = override(1.0)
              Test.@test g() === 2.0 # compile this
              gnc() = overridenc(1.0)
              Test.@test 1 < gnc() < 5 # compile this

              abigfloat_f() = big"12.34"
              const abigfloat_x = big"43.21"
              abigint_f() = big"123"
              const abigint_x = big"124"

              # issue #51111
              abigfloat_to_f32() = Float32(big"1.5")

              # issue #31488
              _v31488 = Base.StringVector(2)
              resize!(_v31488, 0)
              const a31488 = fill(String(_v31488), 100)

              const ptr1 = Ptr{UInt8}(1)
              ptr2 = Ptr{UInt8}(1)
              const ptr3 = Ptr{UInt8}(-1)
              const layout1 = Ptr{Int8}[Ptr{Int8}(0), Ptr{Int8}(1), Ptr{Int8}(-1)]
              const layout2 = Any[Ptr{Int8}(0), Ptr{Int16}(1), Ptr{Int32}(-1)]
              const layout3 = collect(x.match for x in eachmatch(r"..", "abcdefghijk"))::Vector{SubString{String}}
              mutable struct PtrFields
                  const c::Ptr{UInt8}
                  m::Ptr{UInt8}
                  const boxed_c::Any
                  boxed_m::Any
              end
              const ptrfields = PtrFields(Ptr{UInt8}(1), Ptr{UInt8}(1), Ptr{UInt8}(1), Ptr{UInt8}(1))
              const ptrmem = Memory{Int}(undef, 1)
              ptrmem_ptr() = ptrmem.ptr
              const ptrref = memoryref(ptrmem, 1)
              ptrref_ptr() = getfield(ptrref, :ptr_or_offset)
              precompile(ptrmem_ptr, ())
              precompile(ptrref_ptr, ())

              # create a backedge that includes Type{Union{}}, to ensure lookup can handle that
              call_bottom() = show(stdout, Union{})
              Core.Compiler.return_type(call_bottom, Tuple{})

              # check that @ccallable works from precompiled modules
              Base.@ccallable Cint f35014(x::Cint) = x+Cint(1)
              Base.@ccallable "f35014_other" f35014_2(x::Cint)::Cint = x+Cint(1)

              # check that Tasks work from serialized state
              ch1 = Channel(x -> nothing)
              ch2 = Channel(x -> (push!(x, 2); nothing), Inf)

              # check that Memory aliasing is respected
              a_vec_int = Int[]
              push!(a_vec_int, 1, 2)
              a_mat_int = reshape(a_vec_int, (1, 2))

              a_vec_any = Any[]
              push!(a_vec_any, 1, 2)
              a_mat_any = reshape(a_vec_any, (1, 2))

              a_vec_union = Union{Int,Nothing}[]
              push!(a_vec_union, 1, 2)
              a_mat_union = reshape(a_vec_union, (1, 2))

              a_vec_inline = Pair{Int,Any}[]
              push!(a_vec_inline, 1=>2, 3=>4)
              a_mat_inline = reshape(a_vec_inline, (1, 2))

              oid_vec_int = objectid(a_vec_int)
              oid_mat_int = objectid(a_mat_int)

              using $FooBase_module: process_state, mypid as FooBase_pid, process_state_calls
              const mypid = process_state()
          end
          """)
    # Issue #52063
    touch(foo_file); touch(bar_file)
    # Issue #12623
    @test __precompile__(false) === nothing

    # Issue #21307
    Foo2 = Base.require(Main, Foo2_module)
    @eval $Foo2.override(::Int) = 'a'
    @eval $Foo2.override(::Float32) = 'b'
    @eval $Foo2.overridenc(::Int) = rand() + 97.0
    @eval $Foo2.overridenc(::Float32) = rand() + 100.0

    # Issue #52915: `Foo` has the same specializations, but with another name for the type variable
    linfos52915 = [Base.specialize_method(which(sig), sig, Core.svec()) for sig in Any[
        Tuple{typeof(Base.include), Module, SubString{S}} where S<:AbstractString,
        Tuple{typeof(Base.include), Module, SubString{S}} where S<:Union{String, SubString{String}}]]

    Foo = Base.require(Main, Foo_module)
    Base.invokelatest() do # use invokelatest to see the results of loading the compile
        @test Foo.foo(17) == 18
        @test Foo.Bar.bar(17) == 19

        # Issue #21307
        @test Foo.g() === 97.0
        @test 96 < Foo.gnc() < 99
        @test Foo.override(1.0e0) == Float64('a')
        @test Foo.override(1.0f0) == 'b'
        @test Foo.override(UInt(1)) == 2
        @test 96 < Foo.overridenc(1.0e0) < 99
        @test 99 < Foo.overridenc(1.0f0) < 102
        @test 0 < Foo.overridenc(UInt(1)) < 3

        # Issue #15722
        @test Foo.abigfloat_f()::BigFloat == big"12.34"
        @test (Foo.abigfloat_x::BigFloat + 21) == big"64.21"
        @test Foo.abigint_f()::BigInt == big"123"
        @test Foo.abigint_x::BigInt + 1 == big"125"

        # Issue #51111
        @test Foo.abigfloat_to_f32() == 1.5f0

        @test Foo.x28297.result === missing

        @test Foo.d29936a === Dict
        @test Foo.d29936b === Dict{K,V} where {V,K}

        # the ids of bindings and `GlobalRef`s don't change when the image is loaded
        @test allunique(Foo.binding_oids)
        @test map(objectid, Foo.binding_keys) == Foo.binding_oids
        @test [get(Foo.binding_iddict, k, 0) for k in Foo.binding_keys] == eachindex(Foo.binding_keys)
        @test [get(Foo.binding_dict, k, 0) for k in Foo.binding_keys] == eachindex(Foo.binding_keys)
        # a binding of a module that isn't in an image has an id of its own
        m1, m2 = Module(:SameName), Module(:SameName)
        @test objectid(GlobalRef(m1, :x).binding) != objectid(GlobalRef(m2, :x).binding)

        gr = Foo.gr54932
        fresh = GlobalRef(gr.mod, gr.name)
        @test isequal(gr, fresh)
        @test hash(gr) == hash(fresh)
        @test Foo.dict54932[gr] === :found
        @test Foo.dict54932[fresh] === :found

        # Issue #52915
        @test Foo.linfos52915[4] === linfos52915[1]
        @test Foo.linfos52915[5] === linfos52915[2]
        @test map(objectid, Foo.linfos52915) == Foo.oids52915
        @test [get(Foo.dict52915, mi, 0) for mi in Foo.linfos52915] == 1:6

        @test Foo.x28998[end] == 6

        @test Foo.a31488 == fill("", 100)

        @test Foo.ptr1 === Ptr{UInt8}(1)
        @test Foo.ptr2 === Ptr{UInt8}(0)
        @test Foo.ptr3 === Ptr{UInt8}(-1)
        @test Foo.layout1::Vector{Ptr{Int8}} == Ptr{Int8}[Ptr{Int8}(0), Ptr{Int8}(0), Ptr{Int8}(-1)]
        @test Foo.layout2 == Any[Ptr{Int8}(0), Ptr{Int16}(0), Ptr{Int32}(-1)]
        @test typeof.(Foo.layout2) == [Ptr{Int8}, Ptr{Int16}, Ptr{Int32}]
        @test Foo.layout3 == ["ab", "cd", "ef", "gh", "ij"]
        # `const` fields keep their pointer value
        @test Foo.ptrfields.c === Ptr{UInt8}(1)
        @test Foo.ptrfields.m === Ptr{UInt8}(0)
        @test Foo.ptrfields.boxed_c === Ptr{UInt8}(1)
        @test Foo.ptrfields.boxed_m === Ptr{UInt8}(0)
        # relocated pointers are not folded at precompile-time
        @test Foo.ptrmem_ptr() === Foo.ptrmem.ptr
        @test Foo.ptrref_ptr() === Foo.ptrref.ptr_or_offset

        @test !isopen(Foo.ch1)
        @test !isopen(Foo.ch2)
        @test !isready(Foo.ch1)
        @test isready(Foo.ch2)
        @test take!(Foo.ch2) === 2
        @test !isready(Foo.ch2)

        @test Foo.process_state_calls === 0
        @test Foo.process_state() === getpid()
        @test Foo.mypid !== getpid()
        @test Foo.FooBase_pid !== getpid()
        @test Foo.mypid !== Foo.FooBase_pid
        @test Foo.process_state_calls === 1
    end

    let
        @test Foo.a_vec_int == Int[1, 2]
        @test Foo.a_mat_int == Int[1 2]
        Foo.a_mat_int[1, 2] = 3
        @test Foo.a_vec_int[2] === 3

        @test Foo.a_vec_any == Int[1, 2]
        @test Foo.a_mat_any == Int[1 2]
        Foo.a_mat_any[1, 2] = 3
        @test Foo.a_vec_any[2] === 3

        @test Foo.a_vec_union == Union{Int,Nothing}[1, 2]
        @test Foo.a_mat_union == Union{Int,Nothing}[1 2]
        Foo.a_mat_union[1, 2] = 3
        @test Foo.a_vec_union[2] === 3
        Foo.a_mat_union[1, 2] = nothing
        @test Foo.a_vec_union[2] === nothing

        @test Foo.a_vec_inline == Pair{Int,Any}[1=>2, 3=>4]
        @test Foo.a_mat_inline == Pair{Int,Any}[1=>2 3=>4]
        Foo.a_mat_inline[1, 2] = 5=>6
        @test Foo.a_vec_inline[2] === Pair{Int,Any}(5, 6)

        @test objectid(Foo.a_vec_int) === Foo.oid_vec_int
        @test objectid(Foo.a_mat_int) === Foo.oid_mat_int
        @test Foo.oid_vec_int !== Foo.oid_mat_int
        @test Base.object_build_id(Foo.a_vec_int) == Base.object_build_id(Foo.a_mat_int)
        @test Base.object_build_id(Foo) == Base.module_build_id(Foo)
        @test Base.object_build_id(Foo.a_vec_int) == Base.module_build_id(Foo)
    end

    cachedir = joinpath(dir, "compiled", "v$(VERSION.major).$(VERSION.minor)")
    cachedir2 = joinpath(dir2, "compiled", "v$(VERSION.major).$(VERSION.minor)")
    cachefile = joinpath(cachedir, "$Foo_module.ji")
    @test isfile(cachefile)
    do_pkgimg = Base.JLOptions().use_pkgimages == 1 && Base.JLOptions().permalloc_pkgimg == 1
    if do_pkgimg ||  Base.JLOptions().use_pkgimages == 0
        if do_pkgimg
            ocachefile = Base.ocachefile_from_cachefile(cachefile)::String
            @test isfile(ocachefile)
            let foo_ptr = Libdl.dlopen(ocachefile::String, RTLD_NOLOAD)
                f35014_ptr = Libdl.dlsym(foo_ptr, :f35014)
                @test ccall(f35014_ptr, Int32, (Int32,), 3) == 4
                f35014_other_ptr = Libdl.dlsym(foo_ptr, :f35014_other)
                @test ccall(f35014_other_ptr, Int32, (Int32,), 3) == 4
            end
        else
            ocachefile = nothing
        end
        # use _require_from_serialized to ensure that the test fails if
        # the module doesn't reload from the image:
        @test_logs (:warn, "Replacing module `$Foo_module`") begin
            m = Base._require_from_serialized(Base.PkgId(Foo), cachefile, ocachefile, Foo_file)
            @test isa(m, Module)
        end
    end

    @test_throws MethodError Foo.foo(17) # world shouldn't be visible yet
    Base.invokelatest() do # use invokelatest to see the results of loading the compile
        @test Foo.foo(17) == 18
        @test Foo.Bar.bar(17) == 19

        # Issue #21307
        @test Foo.g() === 97.0
        @test Foo.override(1.0e0) == Float64('a')
        @test Foo.override(1.0f0) == 'b'
        @test Foo.override(UInt(1)) == 2

        # issue #12284:
        @test string(Base.Docs.doc(Foo.foo)) == "foo function\n"
        @test string(Base.Docs.doc(Foo.Bar.bar)) == "bar function\n"
        @test string(Base.Docs.doc(Foo.Bar)) == "Bar module\n"

        modules, (deps, _, requires), required_modules, _... = Base.parse_cache_header(cachefile)
        discard_module = mod_fl_mt -> mod_fl_mt.filename
        @test modules == [ Base.PkgId(Foo) => Base.module_build_id(Foo) % UInt64 ]
        @test map(x -> x.filename, deps) == [ Foo_file, joinpath("@depot", foo_file), joinpath("@depot", bar_file) ]
        @test requires == [ Base.PkgId(Foo) => Base.PkgId(string(FooBase_module)),
                            Base.PkgId(Foo) => Base.PkgId(Foo2),
                            Base.PkgId(Foo) => Base.PkgId(Test),
                            Base.PkgId(Foo) => Base.PkgId(string(FooBase_module)) ]
        srctxt = Base.read_dependency_src(cachefile, Foo_file)
        @test !isempty(srctxt) && srctxt == read(Foo_file, String)
        @test_throws ErrorException Base.read_dependency_src(cachefile, "/tmp/nonexistent.txt")
        # dependencies declared with `include_dependency` should not be stored
        @test_throws ErrorException Base.read_dependency_src(cachefile, joinpath(dir, foo_file))

        modules, deps1 = Base.cache_dependencies(cachefile)
        modules_ok = merge(
            Dict(let m = Base.PkgId(s)
                    m => Base.module_build_id(Base.root_module(m))
                 end for s in
                 [ "Base", "Core", "Main",
                   string(Foo2_module), string(FooBase_module),]),
            # plus modules included in the system image
            Dict(let m = Base.root_module(Base, s)
                     Base.PkgId(m) => Base.module_build_id(m)
                 end for s in [Symbol(x.name) for x in Base._sysimage_modules if !(x.name in ["Base", "Core", "Main"])]),
            # plus test module,
            Dict(Base.PkgId(Base.root_module(Base, :Test)) => Base.module_build_id(Base.root_module(Base, :Test))),
            # plus dependencies of test module
            Dict(Base.PkgId(Base.root_module(Base, :InteractiveUtils)) => Base.module_build_id(Base.root_module(Base, :InteractiveUtils))),
            Dict(Base.PkgId(Base.root_module(Base, :Logging)) => Base.module_build_id(Base.root_module(Base, :Logging))),
            Dict(Base.PkgId(Base.root_module(Base, :Random)) => Base.module_build_id(Base.root_module(Base, :Random))),
            Dict(Base.PkgId(Base.root_module(Base, :Serialization)) => Base.module_build_id(Base.root_module(Base, :Serialization))),
            # and their dependencies
            Dict(Base.PkgId(Base.root_module(Base, :SHA)) => Base.module_build_id(Base.root_module(Base, :SHA))),
            Dict(Base.PkgId(Base.root_module(Base, :Markdown)) => Base.module_build_id(Base.root_module(Base, :Markdown))),
            Dict(Base.PkgId(Base.root_module(Base, :JuliaSyntaxHighlighting)) => Base.module_build_id(Base.root_module(Base, :JuliaSyntaxHighlighting))),
            Dict(Base.PkgId(Base.root_module(Base, :StyledStrings)) => Base.module_build_id(Base.root_module(Base, :StyledStrings))),

            # and their dependencies
            Dict(Base.PkgId(Base.root_module(Base, :Base64)) => Base.module_build_id(Base.root_module(Base, :Base64))),
        )
        @test Dict(modules) == modules_ok

        @test discard_module.(deps) == deps1
        modules, (_, deps, requires), required_modules, _... = Base.parse_cache_header(cachefile)
        @test map(x -> x.filename, deps) == [Foo_file]

        @test current_task()(0x01, 0x4000, 0x30031234) == 2
        @test sin(0x01, 0x4000, 0x30031234) == 52
        @test sin(0x01, 0x4000, 0x30031234; x = 9142) == 9142
        @test Foo.sinkw === Core.kwcall

        @test Foo.NominalValue() == 1
        @test Foo.OrdinalValue() == 1
        @test Foo.NominalValue{Int}() == 2
        @test Foo.OrdinalValue{Int}() == 2
        let T = Vector{Foo.NominalValue{Int}}
            @test isa(T(), T)
        end
        @test Vector{Foo.NominalValue{Int32, Int64}}() == 3
        @test Vector{Foo.NominalValue{UInt, UInt}}() == 4
        @test Vector{Foo.NominalValue{Int, Int}}() == 5
        @test all(i -> Foo.t17809s[i + 1] ===
            Tuple{
                Type{Ptr{Foo.MyType{i}}},
                Ptr{Type{Foo.MyType{i}}},
                Array{Ptr{Foo.MyType{Foo.MyType{:sym}()}}(0), 0},
                Val{Complex{Int}(1, 2)},
                Val{3},
                Val{nothing}},
            0:25)
        some_method = which(Base.include, (Module, String,))
        some_linfo = Core.Compiler.specialize_method(some_method, Tuple{typeof(Base.include), Module, String}, Core.svec())
        @test Foo.some_linfo::Core.MethodInstance === some_linfo

        ft = Base.datatype_fieldtypes
        PV = ft(Foo.Value18343{Some}.body)[1]
        VR = ft(PV)[1].parameters[1]
        @test ft(PV)[1] === Array{VR,1}
        @test pointer_from_objref(ft(PV)[1]) ===
              pointer_from_objref(ft(ft(ft(PV)[1].parameters[1])[1])[1])
        @test PV === ft(ft(PV)[1].parameters[1])[1]
        @test pointer_from_objref(PV) === pointer_from_objref(ft(ft(PV)[1].parameters[1])[1])
    end

    Nest_module = :Nest4b3a94a1a081a8cb
    Nest_file = joinpath(dir, "$Nest_module.jl")
    NestInner_file = joinpath(dir, "$(Nest_module)Inner.jl")
    NestInner2_file = joinpath(dir, "$(Nest_module)Inner2.jl")
    write(Nest_file,
        """
        module $Nest_module
        include("$(escape_string(NestInner_file))")
        end
        """)
    write(NestInner_file,
        """
        module NestInner
        include("$(escape_string(NestInner2_file))")
        end
        """)
    write(NestInner2_file,
        """
        f() = 22
        """)
    Nest = Base.require(Main, Nest_module)
    cachefile = joinpath(cachedir, "$Nest_module.ji")
    modules, (deps, _, requires), required_modules, _... = Base.parse_cache_header(cachefile)
    @test last(deps).modpath == ["NestInner"]

    UsesB_module = :UsesB4b3a94a1a081a8cb
    B_module     = :UsesB4b3a94a1a081a8cb_B
    UsesB_file = joinpath(dir, "$UsesB_module.jl")
    B_file = joinpath(dir, "$(B_module).jl")
    write(UsesB_file,
        """
        module $UsesB_module
        using $B_module
        end
        """)
    write(B_file,
        """
        module $B_module
        export bfunc
        bfunc() = 33
        end
        """)
    UsesB = Base.require(Main, UsesB_module)
    cachefile = joinpath(cachedir, "$UsesB_module.ji")
    modules, (deps, _, requires), required_modules, _... = Base.parse_cache_header(cachefile)
    id1, id2 = only(requires)
    @test Base.pkgorigins[id1].cachepath == cachefile
    @test Base.pkgorigins[id2].cachepath == joinpath(cachedir, "$B_module.ji")

    Baz_file = joinpath(dir, "Baz.jl")
    write(Baz_file,
          """
          haskey(Base.loaded_modules, Base.PkgId("UseBaz")) || __precompile__(false)
          module Baz
          baz() = 1
          end
          """)

    @test Base.compilecache(Base.PkgId("Baz")) == Base.PrecompilableError() # due to __precompile__(false)
    @test occursin("__precompile__(false)", sprint(show, Base.PrecompilableError()))

    OverwriteMethodError_file = joinpath(dir, "OverwriteMethodError.jl")
    write(OverwriteMethodError_file,
          """
          module OverwriteMethodError
              Base.:(+)(x::Bool, y::Bool) = false
          end
          """)

    @test (@test_warn "overwritten in module OverwriteMethodError" Base.compilecache(Base.PkgId("OverwriteMethodError"))) == Base.PrecompilableError() # due to piracy

    UseBaz_file = joinpath(dir, "UseBaz.jl")
    write(UseBaz_file,
          """
          module UseBaz
          biz() = 1
          @assert haskey(Base.loaded_modules, Base.PkgId("UseBaz"))
          @assert !haskey(Base.loaded_modules, Base.PkgId("Baz"))
          using Baz
          @assert haskey(Base.loaded_modules, Base.PkgId("Baz"))
          buz() = 2
          const generating = ccall(:jl_generating_output, Cint, ())
          const incremental = Base.JLOptions().incremental
          end
          """)

    @test Base.compilecache(Base.PkgId("UseBaz")) == Base.PrecompilableError() # due to __precompile__(false)
    @eval using UseBaz
    @test haskey(Base.loaded_modules, Base.PkgId("UseBaz"))
    @test haskey(Base.loaded_modules, Base.PkgId("Baz"))
    invokelatest() do
        @test UseBaz.biz() === 1
        @test UseBaz.buz() === 2
        @test UseBaz.generating == 0
        @test UseBaz.incremental == 0
    end
    @eval using Baz
    invokelatest() do
        @test Baz.baz() === 1
        @test Baz === UseBaz.Baz
    end

    # should not throw if the cachefile does not exist
    @test !isfile("DoesNotExist.ji")
    @test Base.stale_cachefile("", "DoesNotExist.ji") === true

    # Issue #12720
    FooBar1_file = joinpath(dir, "FooBar1.jl")
    write(FooBar1_file,
          """
          module FooBar1
              using FooBar
          end
          """)
    sleep(2) # give FooBar and FooBar1 different timestamps, in reverse order too
    FooBar_file = joinpath(dir, "FooBar.jl")
    write(FooBar_file,
          """
          module FooBar
          end
          """)

    cachefile, _ = @test_logs (:debug, r"Generating object cache file for FooBar") min_level=Logging.Debug match_mode=:any Base.compilecache(Base.PkgId("FooBar"))
    @test cachefile == Base.compilecache_path(Base.PkgId("FooBar"), "")
    @test isfile(joinpath(cachedir, "FooBar.ji"))
    # FooBar has no native code, so it gets no package image file
    @test !isfile(Base.ocachefile_from_cachefile(cachefile))
    # ... and, like FooBar1, is restored from the .ji alone
    Tsc = Tuple{<:Vector, Nothing, UInt128}
    @test Base.stale_cachefile(FooBar_file, joinpath(cachedir, "FooBar.ji")) isa Tsc
    @test !isdefined(Main, :FooBar)
    @test !isdefined(Main, :FooBar1)

    # `..` is resolved lexically, as `include` does
    relFooBar_file = joinpath(dir, "subfolder", "..", "FooBar.jl")
    @test Base.stale_cachefile(relFooBar_file, joinpath(cachedir, "FooBar.ji")) isa Tsc

    # a hardlink or symlink to the entry file from another directory, as when two versions
    # of a package share an identical entry file, lies beside other sources and is rejected
    hardlinked_file = joinpath(dir, "hardlinked", "FooBar.jl")
    mkdir(dirname(hardlinked_file))
    hardlink(FooBar_file, hardlinked_file)
    reasons = Dict{Symbol,Int}()
    @test Base.stale_cachefile(hardlinked_file, joinpath(cachedir, "FooBar.ji"); reasons) === true
    @test haskey(reasons, :source_path_changed)
    if !Sys.iswindows()
        symlinked_file = joinpath(dir, "symlinked", "FooBar.jl")
        mkdir(dirname(symlinked_file))
        symlink(FooBar_file, symlinked_file)
        @test Base.stale_cachefile(symlinked_file, joinpath(cachedir, "FooBar.ji")) === true
    end

    @eval using FooBar
    fb_uuid = invokelatest(()->Base.module_build_id(FooBar))
    sleep(2); touch(FooBar_file)
    insert!(DEPOT_PATH, 1, dir2)
    @test Base.stale_cachefile(FooBar_file, joinpath(cachedir, "FooBar.ji")) isa Tsc
    @eval using FooBar1
    @test !isfile(joinpath(cachedir2, "FooBar.ji"))
    @test !isfile(joinpath(cachedir, "FooBar1.ji"))
    @test isfile(joinpath(cachedir2, "FooBar1.ji"))
    @test Base.stale_cachefile(FooBar_file, joinpath(cachedir, "FooBar.ji")) isa Tsc
    @test Base.stale_cachefile(FooBar1_file, joinpath(cachedir2, "FooBar1.ji")) isa Tsc
    invokelatest() do
        @test fb_uuid == Base.module_build_id(FooBar)
        fb_uuid1 = Base.module_build_id(FooBar1)
        @test fb_uuid != fb_uuid1
    end

    # test checksum
    open(joinpath(cachedir2, "FooBar1.ji"), "a") do f
        write(f, 0x076cac96) # append 4 random bytes
    end
    @test Base.stale_cachefile(FooBar1_file, joinpath(cachedir2, "FooBar1.ji")) === true
    reasons = Dict{Symbol,Int}()
    @test Base.compilecache_freshest_path(Base.PkgId("FooBar1"); reasons) === nothing
    @test haskey(reasons, :checksum_invalid)

    # test behavior of precompile modules that throw errors
    FooBar2_file = joinpath(dir, "FooBar2.jl")
    write(FooBar2_file,
          """
          module FooBar2
          error("break me")
          end
          """)
    redirect_stderr(devnull) do
        @test_throws Base.Precompilation.PkgPrecompileError Base.require(Main, :FooBar2)
    end

    # Test that trying to eval into closed modules during precompilation is an error
    FooBar3_file = joinpath(dir, "FooBar3.jl")
    FooBar3_inc = joinpath(dir, "FooBar3_inc.jl")
    write(FooBar3_inc, "x=1\n")
    for code in ["Core.eval(Base, :(x=1))",
                 "Base.include(Base, \"FooBar3_inc.jl\")",
                 "Core.define_method(Base, :FooBar3_closed_module_gf)"]
        write(FooBar3_file, """
        module FooBar3
        $code
        end
        """)
        redirect_stderr(devnull) do
            @test_throws Base.Precompilation.PkgPrecompileError Base.require(Main, :FooBar3)
        end
    end

    # Declaring an already-existing generic function of a closed module is a
    # no-op and must not error during precompilation
    FooBar3b_file = joinpath(dir, "FooBar3b.jl")
    write(FooBar3b_file, """
    module FooBar3b
    Core.eval(Main, Expr(:function, GlobalRef(Base, :length)))
    end
    """)
    @test Base.require(Main, :FooBar3b) isa Module

    # Test transitive dependency for #21266
    FooBarT_file = joinpath(dir, "FooBarT.jl")
    write(FooBarT_file,
          """
          module FooBarT
          end
          """)
    FooBarT1_file = joinpath(dir, "FooBarT1.jl")
    write(FooBarT1_file,
          """
          module FooBarT1
              using FooBarT
          end
          """)
    FooBarT2_file = joinpath(dir, "FooBarT2.jl")
    write(FooBarT2_file,
          """
          module FooBarT2
              using FooBarT1
          end
          """)
    Base.compilecache(Base.PkgId("FooBarT2"))
    write(FooBarT1_file,
          """
          module FooBarT1
          end
          """)
    rm(FooBarT_file)
    @test Base.stale_cachefile(FooBarT2_file, joinpath(cachedir2, "FooBarT2.ji")) === true
    @test Base.require(Main, :FooBarT2) isa Module
end
end

# method root provenance & external code caching
precompile_test_harness("code caching") do dir
    Cache_module = :Cacheb8321416e8a3e2f1
    # Note: calling setindex!(::Dict{K,V}, ::Any, ::K) adds both compression and codegen roots
    write(joinpath(dir, "$Cache_module.jl"),
          """
          module $Cache_module
              struct X end
              struct X2 end
              @noinline function f(d)
                  @noinline d[X()] = nothing
              end
              @noinline fpush(dest) = @noinline push!(dest, X())
              function callboth()
                  f(Dict{X,Any}())
                  fpush(X[])
                  nothing
              end
              function getelsize(list::Vector{T}) where T
                  n = 0
                  for item in list
                      n += sizeof(T)
                  end
                  return n
              end
              precompile(callboth, ())
              precompile(getelsize, (Vector{Int32},))
          end
          """)
    pkgid = Base.PkgId(string(Cache_module))
    @test !Base.isprecompiled(pkgid)
    Base.compilecache(pkgid)
    @test Base.isprecompiled(pkgid)
    @eval using $Cache_module
    M = invokelatest(getglobal, @__MODULE__, Cache_module)
    Mid = rootid(M)
    invokelatest() do
        # Test that this cache file "owns" all the roots
        for name in (:f, :fpush, :callboth)
            func = getglobal(M, name)
            m = only(collect(methods(func)))
            @test all(i -> root_provenance(m, i) == Mid, 1:length(m.roots))
        end
        # Check that we can cache external CodeInstances:
        # length(::Vector) has an inferred specialization for `Vector{X}`
        msize = which(length, (Vector{<:Any},))
        hasspec = false
        for mi in Base.specializations(msize)
            if mi.specTypes == Tuple{typeof(length),Vector{Cacheb8321416e8a3e2f1.X}}
                if (isdefined(mi, :cache) && isa(mi.cache, Core.CodeInstance) &&
                    mi.cache.max_world == typemax(UInt) && mi.cache.inferred !== nothing)
                    hasspec = true
                    break
                end
            end
        end
        @test hasspec

        # Check that internal methods and their roots are accounted appropriately
        minternal = which(M.getelsize, (Vector,))
        mi = minternal.specializations::Core.MethodInstance
        @test mi.specTypes == Tuple{typeof(M.getelsize),Vector{Int32}}
        ci = mi.cache
        @test (codeunits(ci.inferred::String)[end]) === 0x01
        @test ci.inferred !== nothing
        # ...and that we can add "untracked" roots & non-relocatable CodeInstances to them too
        Base.invokelatest() do
            M.getelsize(M.X2[])
        end
        mispecs = minternal.specializations::Core.SimpleVector
        @test mispecs[1] === mi
        mi = mispecs[2]::Core.MethodInstance
        mi.specTypes == Tuple{typeof(M.getelsize),Vector{M.X2}}
        ci = mi.cache
        @test (codeunits(ci.inferred::String)[end]) == 0x00
    end
    # PkgA loads PkgB, and both add roots to the same `push!` method (both before and after loading B)
    Cache_module2 = :Cachea1544c83560f0c99
    write(joinpath(dir, "$Cache_module2.jl"),
          """
          module $Cache_module2
              struct Y end
              @noinline f(dest) = @noinline push!(dest, Y())
              callf() = f(Y[])
              callf()
              using $(Cache_module)
              struct Z end
              @noinline g(dest) = @noinline push!(dest, Z())
              callg() = g(Z[])
              callg()
          end
          """)
    Base.compilecache(Base.PkgId(string(Cache_module2)))
    @eval using $Cache_module2
    invokelatest() do
        M2 = getfield(@__MODULE__, Cache_module2)
        M2id = rootid(M2)
        dest = []
        Base.invokelatest() do  # use invokelatest to see the results of loading the compile
            M2.f(dest)
            M.fpush(dest)
            M2.g(dest)
            @test dest == [M2.Y(), M.X(), M2.Z()]
            @test M2.callf() == [M2.Y()]
            @test M2.callg() == [M2.Z()]
            @test M.fpush(M.X[]) == [M.X()]
        end
        mT = which(push!, (Vector{T} where T, Any))
        groups = group_roots(mT)
        @test Memory{M2.Y} ∈ groups[M2id]
        @test Memory{M2.Z} ∈ groups[M2id]
        @test Memory{M.X} ∈ groups[Mid]
        @test Memory{M.X} ∉ groups[M2id]
    end
    # backedges of external MethodInstances
    # Root gets used by RootA and RootB, and both consumers end up inferring the same MethodInstance from Root
    # Do both callers get listed as backedges?
    RootModule = :Root_0xab07d60518763a7e
    write(joinpath(dir, "$RootModule.jl"),
          """
          module $RootModule
          function f(x)
              while x < 10
                  x += oftype(x, 1)
              end
              return x
          end
          g1() = f(Int16(9))
          g2() = f(Int16(9))
          # all deliberately uncompiled
          end
          """)
    RootA = :RootA_0xab07d60518763a7e
    write(joinpath(dir, "$RootA.jl"),
          """
          module $RootA
          using $RootModule
          fA() = $RootModule.f(Int8(4))
          fA()
          $RootModule.g1()
          end
          """)
    RootB = :RootB_0xab07d60518763a7e
    write(joinpath(dir, "$RootB.jl"),
          """
          module $RootB
          using $RootModule
          fB() = $RootModule.f(Int8(4))
          fB()
          $RootModule.g2()
          end
          """)
    Base.compilecache(Base.PkgId(string(RootA)))
    Base.compilecache(Base.PkgId(string(RootB)))
    @eval using $RootA
    @eval using $RootB
    invokelatest() do
        MA = getfield(@__MODULE__, RootA)
        MB = getfield(@__MODULE__, RootB)
        M = getfield(MA, RootModule)
        function backedge_callers(mi::Core.MethodInstance)
            callers = Any[]
            i = 1
            while i <= length(mi.backedges)
                mi.backedges[i] isa Type && (i += 1)
                caller = mi.backedges[i]
                @assert caller isa Union{Core.MethodInstance,Core.CodeInstance}
                push!(callers, caller)
                i += 1
            end
            return callers
        end
        caller_method(caller::Core.MethodInstance) = caller.def::Method
        caller_method(caller::Core.CodeInstance) = caller_method(caller.def)
        m = which(M.f, (Any,))
        for mi in Base.specializations(m)
            mi === nothing && continue
            mi = mi::Core.MethodInstance
            if mi.specTypes.parameters[2] === Int8
                # external callers
                mods = Set(caller_method(caller).module
                    for caller in backedge_callers(mi))
                @test MA ∈ mods
                @test MB ∈ mods
                @test length(mods) == 2
            elseif mi.specTypes.parameters[2] === Int16
                # internal callers
                meths = Set(caller_method(caller)
                    for caller in backedge_callers(mi))
                @test which(M.g1, ()) ∈ meths
                @test which(M.g2, ()) ∈ meths
                @test length(meths) == 2
            end
        end
    end

    # Invalidations (this test is adapted from SnoopCompile)
    function hasvalid(mi, world)
        isdefined(mi, :cache) || return false
        ci = mi.cache
        while true
            ci.max_world >= world && return true
            isdefined(ci, :next) || return false
            ci = ci.next
        end
    end

    StaleA = :StaleA_0xab07d60518763a7e
    StaleB = :StaleB_0xab07d60518763a7e
    StaleC = :StaleC_0xab07d60518763a7e
    write(joinpath(dir, "$StaleA.jl"),
        """
        module $StaleA

        stale(x) = rand(1:8)
        stale(x::Int) = length(digits(x))

        not_stale(x::String) = first(x)

        use_stale(c) = stale(c[1]) + not_stale("hello")
        build_stale(x) = use_stale(Any[x])

        # bindings
        struct InvalidatedBinding
            x::Int
        end
        struct Wrapper
            ib::InvalidatedBinding
        end
        makewib(x) = Wrapper(InvalidatedBinding(x))
        const gib = makewib(1)
        fib() = gib.ib.x

        struct LogBindingInvalidation
            x::Int
        end
        const glbi = LogBindingInvalidation(1)
        flbi() = @__MODULE__().glbi.x

        # force precompilation
        build_stale(37)
        stale('c')

        ## Reporting tests (unrelated to the above)
        nbits(::Int8) = 8
        nbits(::Int16) = 16

        end
        """
    )
    write(joinpath(dir, "$StaleB.jl"),
        """
        module $StaleB

        # StaleB does not know about StaleC when it is being built.
        # However, if StaleC is loaded first, we get `"jl_insert_method_instance"`
        # invalidations.
        using $StaleA

        # This will be invalidated if StaleC is loaded
        useA() = $StaleA.stale("hello")
        useA2() = useA()

        useflbi() = $StaleA.flbi()

        # force precompilation, force call so that inlining heuristics don't affect the result
        begin
            Base.Experimental.@force_compile
            @noinline useA2()
            @noinline useflbi()
        end
        precompile($StaleA.fib, ())

        ## Reporting tests
        call_nbits(x::Integer) = $StaleA.nbits(x)
        map_nbits() = map(call_nbits, Integer[Int8(1), Int16(1)])
        map_nbits()

        end
        """
    )
    write(joinpath(dir, "$StaleC.jl"),
        """
        module $StaleC

        using $StaleA

        $StaleA.stale(x::String) = length(x)
        call_buildstale(x) = $StaleA.build_stale(x)

        call_buildstale("hey")

        end # module
        """
    )
    for pkg in (StaleA, StaleB, StaleC)
        Base.compilecache(Base.PkgId(string(pkg)))
    end
    @eval using $StaleA
    MA = invokelatest(getglobal, @__MODULE__, StaleA)
    Base.eval(MA, :(nbits(::UInt8) = 8))
    Base.eval(MA, quote
        struct InvalidatedBinding
            x::Float64
        end
        struct Wrapper
            ib::InvalidatedBinding
        end
        const gib = makewib(2.0)
    end)
    # TODO: test a "method_globalref" invalidation also
    Base.eval(MA, quote
        struct LogBindingInvalidation # binding invalidations can't be done during precompilation
            x::Float64
        end
        const glbi = LogBindingInvalidation(2.0)
    end)
    @eval using $StaleC
    invalidations = Base.ReinferUtils.debug_method_invalidation(true)
    @eval using $StaleB
    Base.ReinferUtils.debug_method_invalidation(false)
    invokelatest() do
        MB = getfield(@__MODULE__, StaleB)
        MC = getfield(@__MODULE__, StaleC)
        world = Base.get_world_counter()
        m = only(methods(MA.use_stale))
        mi = m.specializations::Core.MethodInstance
        @test hasvalid(mi, world)   # it was re-inferred by StaleC
        m = only(methods(MA.build_stale))
        mis = filter(!isnothing, collect(m.specializations::Core.SimpleVector))
        @test length(mis) == 2
        for mi in mis
            mi = mi::Core.MethodInstance
            if mi.specTypes.parameters[2] == Int
                @test mi.cache.max_world < world
            else
                # The variant for String got "healed" by recompilation in StaleC
                @test mi.specTypes.parameters[2] == String
                @test mi.cache.max_world == typemax(UInt)
            end
        end
        m = only(methods(MB.useA))
        mi = m.specializations::Core.MethodInstance
        @test !hasvalid(mi, world)      # invalidated by the stale(x::String) method in StaleC
        m = only(methods(MC.call_buildstale))
        mi = m.specializations::Core.MethodInstance
        @test hasvalid(mi, world)       # was compiled with the new method
        m = only(methods(MA.fib))
        for mi in Base.specializations(m)
            @test !hasvalid(mi, world)      # invalidated by redefining `gib` before loading StaleB
        end
        @test MA.fib() === 2.0

        # Reporting test (ensure SnoopCompile works)
        @test all(i -> isassigned(invalidations, i), eachindex(invalidations))
        m = only(methods(MB.call_nbits))
        for mi in Base.specializations(m)
            hv = hasvalid(mi, world)
            @test mi.specTypes.parameters[end] === Integer ? !hv : hv
        end

        idxs = findall(==("verify_methods"), invalidations)
        idxsbits = filter(idxs) do i
            mi = invalidations[i-1]
            mi.def.def === m
        end
        idx = only(idxsbits)
        tagbad = invalidations[idx+1]
        @test isa(tagbad, Core.CodeInstance)
        j = findfirst(==(tagbad), invalidations)
        @test invalidations[j-1] == "insert_backedges_callee"
        @test isa(invalidations[j-2], Type)
        @test isa(invalidations[j+1], Vector{Any}) # [nbits(::UInt8)]
        m = only(methods(MB.useA2))
        mi = only(Base.specializations(m))
        @test !hasvalid(mi, world)
        @test any(x -> x isa Core.CodeInstance && x.def === mi, invalidations)

        idxb = findfirst(x -> x isa Core.Binding, invalidations)
        @test invalidations[idxb+1] == "insert_backedges_callee"
        # Proof flattening may change the path from the binding to `flbi`, but the
        # downstream `useflbi` invalidation must still identify `flbi` as its cause.
        useflbi_method = only(methods(MB.useflbi))
        flbi_method = only(methods(MA.flbi))
        idxv = findfirst(eachindex(invalidations)) do i
            1 < i < length(invalidations) || return false
            invalidations[i] == "verify_methods" || return false
            caller = invalidations[i-1]
            cause = invalidations[i+1]
            return caller isa Core.CodeInstance && cause isa Core.CodeInstance &&
                caller.def.def === useflbi_method && cause.def.def === flbi_method
        end
        @test idxv !== nothing

        m = only(methods(MB.map_nbits))
        @test !hasvalid(m.specializations::Core.MethodInstance, world+1) # insert_backedges invalidations also trigger their backedges
    end
end

precompile_test_harness("precompiletools") do dir
    PrecompileToolsModule = :PCTb8321416e8a3e2f1
    write(joinpath(dir, "$PrecompileToolsModule.jl"),
        """
        module $PrecompileToolsModule
            struct MyType
                x::Int
            end

            function call_findfirst(x, list)
                # call a method defined in Base by runtime dispatch
                return findfirst(==(Base.inferencebarrier(x)), Base.inferencebarrier(list))
            end

            let
                ccall(:jl_tag_newly_inferred_enable, Cvoid, ())
                call_findfirst(MyType(2), [MyType(1), MyType(2), MyType(3)])
                ccall(:jl_tag_newly_inferred_disable, Cvoid, ())
            end
        end
        """
    )
    pkgid = Base.PkgId(string(PrecompileToolsModule))
    @test !Base.isprecompiled(pkgid)
    Base.compilecache(pkgid)
    @test Base.isprecompiled(pkgid)
    @eval using $PrecompileToolsModule
    M = invokelatest(getglobal, @__MODULE__, PrecompileToolsModule)
    invokelatest() do
        m = which(Tuple{typeof(findfirst), Base.Fix2{typeof(==), T}, Vector{T}} where T)
        success = 0
        for mi in Base.specializations(m)
            sig = Base.unwrap_unionall(mi.specTypes)
            success += sig.parameters[3] === Vector{M.MyType}
        end
        @test success == 1
    end
end

precompile_test_harness("dispatch edge") do dir
    KindDispatch = :KindDispatch_0x5e0bd2a4c1f7
    write(joinpath(dir, "$KindDispatch.jl"),
        """
        module $KindDispatch
            # Inference through a kind (`Type{T}`) reaches calls that match several
            # methods, and no cached source is available for them, so the optimizer has to
            # synthesize the call target. The dispatch edge recorded for it must not claim
            # that the target's signature has a single fully-covering match: nothing about
            # dispatch changes between precompiling this and loading it, so `f` must stay
            # valid.
            f(v::Vector{Any}) = Base.aligned_sizeof(v[1]::Type{<:Real})
            precompile(f, (Vector{Any},))
        end
        """
    )
    pkgid = Base.PkgId(string(KindDispatch))
    Base.compilecache(pkgid)
    @eval using $KindDispatch
    M = invokelatest(getglobal, @__MODULE__, KindDispatch)
    invokelatest() do
        world = Base.get_world_counter()
        mi = only(Base.specializations(only(methods(M.f))))
        @test mi.specTypes === Tuple{typeof(M.f), Vector{Any}}
        ci = mi.cache
        while ci.max_world < world && isdefined(ci, :next)
            ci = ci.next
        end
        @test ci.max_world == typemax(UInt)
    end
end

precompile_test_harness("invoke") do dir
    InvokeModule = :Invoke0x030e7e97c2365aad
    CallerModule = :Caller0x030e7e97c2365aad
    write(joinpath(dir, "$InvokeModule.jl"),
          """
          module $InvokeModule
              export f, g, h, q, fnc, gnc, hnc, qnc   # nc variants do not infer to a Const
              export f44320, g44320
              export getlast
              # f is for testing invoke that occurs within a dependency
              f(x::Real) = 0
              f(x::Int) = x < 5 ? 1 : invoke(f, Tuple{Real}, x)
              fnc(x::Real) = rand()-1
              fnc(x::Int) = x < 5 ? rand()+1 : invoke(fnc, Tuple{Real}, x)
              # g is for testing invoke that occurs from a dependent
              g(x::Real) = 0
              g(x::Int) = 1
              gnc(x::Real) = rand()-1
              gnc(x::Int) = rand()+1
              # h will be entirely superseded by a new method (full invalidation)
              h(x::Real) = 0
              h(x::Int) = x < 5 ? 1 : invoke(h, Tuple{Integer}, x)
              hnc(x::Real) = rand()-1
              hnc(x::Int) = x < 5 ? rand()+1 : invoke(hnc, Tuple{Integer}, x)
              # q will have some callers invalidated
              q(x::Integer) = 0
              qnc(x::Integer) = rand()-1
              # Issue #44320
              f44320(::Int) = 1
              f44320(::Any) = 2
              g44320() = invoke(f44320, Tuple{Any}, 0)
              g44320()
              # Issue #57115
              f57115(@nospecialize(::Any)) = error("unimplemented")
              function g57115(@nospecialize(x))
                  if @noinline rand(Bool)
                      # Add an 'invoke' edge from 'foo' to 'bar'
                      Core.invoke(f57115, Tuple{Any}, x)
                  else
                      # ... and also an identical 'call' edge
                      @noinline f57115(x)
                  end
              end

              # Adding new specializations should not invalidate `invoke`s
              function getlast(itr)
                  x = nothing
                  for y in itr
                      x = y
                  end
                  return x
              end
              getlast(a::AbstractArray) = invoke(getlast, Tuple{Any}, a)
          end
          """)
          write(joinpath(dir, "$CallerModule.jl"),
          """
          module $CallerModule
              using $InvokeModule
              import $InvokeModule: f57115, g57115

              # involving external modules
              callf(x) = f(x)
              callg(x) = x < 5 ? g(x) : invoke(g, Tuple{Real}, x)
              callh(x) = h(x)
              callq(x) = q(x)
              callqi(x) = invoke(q, Tuple{Integer}, x)
              callfnc(x) = fnc(x)
              callgnc(x) = x < 5 ? gnc(x) : invoke(gnc, Tuple{Real}, x)
              callhnc(x) = hnc(x)
              callqnc(x) = qnc(x)
              callqnci(x) = invoke(qnc, Tuple{Integer}, x)

              # Purely internal
              internal(x::Real) = 0
              internal(x::Int) = x < 5 ? 1 : invoke(internal, Tuple{Real}, x)
              internalnc(x::Real) = rand()-1
              internalnc(x::Int) = x < 5 ? rand()+1 : invoke(internalnc, Tuple{Real}, x)

              # Issue #44320
              f44320(::Real) = 3
              # Issue #57115
              f57115(::Int) = 1

              call_getlast(x) = getlast(x)

              # force precompilation, force call so that inlining heuristics don't affect the result
              begin
                  Base.Experimental.@force_compile
                  @noinline callf(3)
                  @noinline callg(3)
                  @noinline callh(3)
                  @noinline callq(3)
                  @noinline callqi(3)
                  @noinline callfnc(3)
                  @noinline callgnc(3)
                  @noinline callhnc(3)
                  @noinline callqnc(3)
                  @noinline callqnci(3)
                  @noinline internal(3)
                  @noinline internalnc(3)
                  @noinline call_getlast([1,2,3])
              end
              precompile(g57115, (Any,))

              # Now that we've precompiled, invalidate with a new method that overrides the `invoke` dispatch
              $InvokeModule.h(x::Integer) = -1
              $InvokeModule.hnc(x::Integer) = rand() - 20
              # ...and for q, override with a more specialized method that should leave only the invoked version still valid
              $InvokeModule.q(x::Int) = -1
              $InvokeModule.qnc(x::Int) = rand()+1
          end
          """)
    Base.compilecache(Base.PkgId(string(CallerModule)))
    @eval using $InvokeModule: $InvokeModule
    MI = invokelatest(getglobal, @__MODULE__, InvokeModule)
    @eval $MI.getlast(a::UnitRange) = a.stop
    @eval using $CallerModule
    invokelatest() do
        M = getfield(@__MODULE__, CallerModule)

        get_method_for_type(func, @nospecialize(T)) = which(func, (T,)) # return the method func(::T)
        function nvalid(mi::Core.MethodInstance)
            isdefined(mi, :cache) || return 0
            ci = mi.cache
            n = Int(ci.max_world == typemax(UInt))
            while isdefined(ci, :next)
                ci = ci.next
                n += ci.max_world == typemax(UInt)
            end
            return n
        end

        for func in (M.f, M.g, M.internal, M.fnc, M.gnc, M.internalnc)
            m = get_method_for_type(func, Real)
            mi = m.specializations::Core.MethodInstance
            @test length(mi.backedges) == 2 || length(mi.backedges) == 4 # internalnc might have a constprop edge
            @test mi.backedges[1] === Tuple{typeof(func), Real}
            @test isa(mi.backedges[2], Core.CodeInstance)
            if length(mi.backedges) == 4
                @test mi.backedges[3] === Tuple{typeof(func), Real}
                @test isa(mi.backedges[4], Core.CodeInstance)
                @test mi.backedges[2] !== mi.backedges[4]
                @test mi.backedges[2].def === mi.backedges[4].def
            end
            @test mi.cache.max_world == typemax(mi.cache.max_world)
        end
        for func in (M.q, M.qnc)
            m = get_method_for_type(func, Integer)
            mi = m.specializations::Core.MethodInstance
            @test length(mi.backedges) == 2
            @test mi.backedges[1] === Tuple{typeof(func), Integer}
            @test isa(mi.backedges[2], Core.CodeInstance)
            @test mi.cache.max_world == typemax(mi.cache.max_world)
        end

        m = get_method_for_type(M.h, Real)
        @test m.specializations === Core.svec()
        m = get_method_for_type(M.hnc, Real)
        @test m.specializations === Core.svec()
        m = only(methods(M.callq))
        @test nvalid(m.specializations::Core.MethodInstance) == 1
        m = only(methods(M.callqnc))
        @test nvalid(m.specializations::Core.MethodInstance) == 1
        m = only(methods(M.callqi))
        @test (m.specializations::Core.MethodInstance).specTypes == Tuple{typeof(M.callqi), Int}
        m = only(methods(M.callqnci))
        @test (m.specializations::Core.MethodInstance).specTypes == Tuple{typeof(M.callqnci), Int}

        m = only(methods(M.g44320))
        @test (m.specializations::Core.MethodInstance).cache.max_world == typemax(UInt)

        m = only(methods(M.g57115))
        mi = m.specializations::Core.MethodInstance

        f_m = get_method_for_type(M.f57115, Any)
        f_mi = f_m.specializations::Core.MethodInstance

        # Make sure that f57115(::Any) has a 'call' backedge to 'g57115'
        has_f_call_backedge = false
        i = 1
        while i ≤ length(f_mi.backedges)
            if f_mi.backedges[i] isa DataType
                # invoke edge - skip
                i += 2
            else
                caller = f_mi.backedges[i]::Core.CodeInstance
                if caller.def === mi
                    has_f_call_backedge = true
                    break
                end
                i += 1
            end
        end
        @test has_f_call_backedge

        m = which(MI.getlast, (Any,))
        @test (m.specializations::Core.MethodInstance).cache.max_world == typemax(UInt)
    end

    # Precompile specific methods for arbitrary arg types
    invokeme(x) = 1
    invokeme(::Int) = 2
    m_any, m_int = sort(collect(methods(invokeme)); by=m->(m.file,m.line))
    @test precompile(invokeme, (Int,), m_any)
    @test (m_any.specializations::Core.MethodInstance).specTypes === Tuple{typeof(invokeme), Int}
    @test isempty(Base.specializations(m_int))
end

# test --compiled-modules=no command line option
precompile_test_harness("--compiled-modules=no") do dir
    Time_module = :Time4b3a94a1a081a8cb
    write(joinpath(dir, "$Time_module.jl"),
          """
          module $Time_module
              time = Base.time()
          end
          """)
    Base.compilecache(Base.PkgId("Time4b3a94a1a081a8cb"))
    exename = `$(Base.julia_cmd()) --compiled-modules=yes --startup-file=no`
    testcode = """
        insert!(LOAD_PATH, 1, $(repr(dir)))
        insert!(DEPOT_PATH, 1, $(repr(dir)))
        using $Time_module
        getfield($Time_module, :time)
    """

    t1_yes = readchomp(`$exename --compiled-modules=yes -E $(testcode)`)
    t2_yes = readchomp(`$exename --compiled-modules=yes -E $(testcode)`)
    @test t1_yes == t2_yes

    t1_no = readchomp(`$exename --compiled-modules=no -E $(testcode)`)
    t2_no = readchomp(`$exename --compiled-modules=no -E $(testcode)`)
    @test t1_no != t2_no
    @test parse(Float64, t1_no) < parse(Float64, t2_no)
end

# test loading a package with conflicting namespace
precompile_test_harness("conflicting namespaces") do dir
    Test_module = :Test6c92f26
    write(joinpath(dir, "Iterators.jl"),
          """
          module Iterators
          end
          """)
    write(joinpath(dir, "$Test_module.jl"),
          """
          module $Test_module
               import Iterators # FIXME: use `using`
          end
          """)
    testcode = """
        insert!(LOAD_PATH, 1, $(repr(dir)))
        insert!(DEPOT_PATH, 1, $(repr(dir)))
        using $Test_module
        println(stderr, $Test_module.Iterators)
    """

    exename = `$(Base.julia_cmd()) --startup-file=no`
    let fname = tempname()
        try
            for i = 1:2
                @test readchomp(pipeline(`$exename -E $(testcode)`, stderr=fname)) == "nothing"
                @test endswith(read(fname, String), "Iterators\n")
            end
        finally
            rm(fname, force=true)
        end
    end
end

precompile_test_harness("package_callbacks") do dir
    loaded_modules = Channel{Symbol}(32)
    callback = (mod::Base.PkgId) -> put!(loaded_modules, Symbol(mod.name))
    push!(Base.package_callbacks, callback)
    try
        Test1_module = :Teste4095a81
        Test2_module = :Teste4095a82
        Test3_module = :Teste4095a83

        write(joinpath(dir, "$(Test1_module).jl"),
              """
              module $(Test1_module)
              end
              """)
        Base.compilecache(Base.PkgId("$(Test1_module)"))

        write(joinpath(dir, "$(Test2_module).jl"),
              """
              module $(Test2_module)
                  using $(Test1_module)
              end
              """)
        Base.compilecache(Base.PkgId("$(Test2_module)"))

        Base.require(Main, Test2_module)
        @test take!(loaded_modules) == Test1_module
        @test take!(loaded_modules) == Test2_module
        write(joinpath(dir, "$(Test3_module).jl"),
              """
              module $(Test3_module)
                  using $(Test3_module)
              end
              """)
        Base.require(Main, Test3_module)
        @test take!(loaded_modules) == Test3_module
    finally
        pop!(Base.package_callbacks)
    end
    L = ReentrantLock()
    E = Base.Event()
    t = errormonitor(@async lock(L) do
                     wait(E)
                     Base.root_module_key(Base)
                     end)
    Test4_module = :Teste4095a84
    write(joinpath(dir, "$(Test4_module).jl"),
          """
          module $(Test4_module)
          end
          """)
    Base.compilecache(Base.PkgId("$(Test4_module)"))
    push!(Base.package_callbacks, _->(notify(E); lock(L) do; end))
    # should not hang here
    try
        @eval using $(Symbol(Test4_module))
        wait(t)
    finally
        pop!(Base.package_callbacks)
    end
    Test5_module = :Teste4095a85
    write(joinpath(dir, "$(Test5_module).jl"),
    """
    module $(Test5_module)
    end
    """)
    Base.compilecache(Base.PkgId("$(Test5_module)"))
    cnt = 0
    push!(Base.package_callbacks, _->(cnt += 1))
    try
        @eval using $(Symbol(Test5_module))
        @eval using $(Symbol(Test5_module))
        @eval using $(Symbol(Test5_module))
        @eval using $(Symbol(Test5_module))
        @eval using $(Symbol(Test5_module))
        @test cnt == 1
    finally
        pop!(Base.package_callbacks)
    end
end

# Ensure that module-loading plays nicely with Base.delete_method
# wrapped in function scope, so we can test world errors
precompile_test_harness("delete_method") do dir
    A_module = :Aedb164bd3a126418
    B_module = :Bedb164bd3a126418
    A_file = joinpath(dir, "$A_module.jl")
    B_file = joinpath(dir, "$B_module.jl")
    write(A_file,
          """
          module $A_module

          export apc, anopc, apcnc, anopcnc

          # Infer to a const
          apc(::Int, ::Int) = 1
          apc(::Any, ::Any) = 2

          anopc(::Int, ::Int) = 1
          anopc(::Any, ::Any) = 2

          # Do not infer to a const
          apcnc(::Int, ::Int) = rand() - 1
          apcnc(::Any, ::Any) = rand() + 1

          anopcnc(::Int, ::Int) = rand() - 1
          anopcnc(::Any, ::Any) = rand() + 1

          end
          """)
    write(B_file,
          """
          module $B_module

          using $A_module

          bpc(x) = apc(x, x)
          bnopc(x) = anopc(x, x)
          bpcnc(x) = apcnc(x, x)
          bnopcnc(x) = anopcnc(x, x)

          precompile(bpc, (Int,))
          precompile(bpc, (Float64,))
          precompile(bpcnc, (Int,))
          precompile(bpcnc, (Float64,))

          end
          """)
    A = Base.require(Main, A_module)
    for mths in (collect(methods(A.apc)), collect(methods(A.anopc)), collect(methods(A.apcnc)), collect(methods(A.anopcnc)))
        idx = findfirst(m -> m.sig.parameters[end] === Int, mths)
        Base.delete_method(mths[idx])
    end
    B = Base.require(Main, B_module)
    for f in (B.bpc, B.bnopc, B.bpcnc, B.bnopcnc)
        @test Base.invokelatest(f, 1) > 1
        @test Base.invokelatest(f, 1.0) > 1
    end
end

precompile_test_harness("serialization leaves the heap unchanged") do dir
    # The package checks, in the same process right after its image is written, that
    # serializing it changed nothing that the image leaves out
    write(joinpath(dir, "SerializeNoMutate.jl"),
          """
          module SerializeNoMutate
          struct Wrap{T} end
          const kept = Wrap{Int}
          global counter::Int = 0
          # too large to inline, and inferred while loading, so that its inferred IR is kept
          # only to emit the image
          function noinline_sum(n)
              s = 0
              for i in 1:n, j in 1:i
                  s += i * j % 7
              end
              return s
          end
          noinline_sum(3)
          if ccall(:jl_generating_output, Cint, ()) == 1
              let dropped = Wrap{Float64}, # only the hook refers to it
                  b = convert(Core.Binding, GlobalRef(@__MODULE__, :counter)),
                  # a backedge from code outside this image, as from a dependent package
                  edge = Base.method_instance(sin, (Float64,)).cache
                  ccall(:jl_add_binding_backedge, Cvoid, (Any, Any), b, edge)
                  before = copy(b.backedges)
                  Base.postoutput() do
                      after = b.backedges
                      ci = Base.method_instance(noinline_sum, (Int,)).cache
                      write(joinpath(@__DIR__, "result.txt"),
                            "type cache: \$(Wrap{Float64} === dropped)\\n",
                            "backedges: \$(after == before && all(map(===, after, before)))\\n",
                            "inferred: \$(ci.inferred isa Core.CodeInfo)\\n")
                  end
              end
          end
          end
          """)
    Base.compilecache(Base.PkgId("SerializeNoMutate"))
    # post-output hooks run when the image includes native code
    if Base.JLOptions().use_pkgimages == 1
        @test readlines(joinpath(dir, "result.txt")) ==
            ["type cache: true", "backedges: true", "inferred: true"]
    end
end

precompile_test_harness("Issues #19030 and #25279") do load_path
    ModuleA = :Issue19030
    write(joinpath(load_path, "$ModuleA.jl"),
        """
        module $ModuleA
            __init__() = push!(Base.package_callbacks, sym->nothing)
        end
        """)
    l0 = length(Base.package_callbacks)
    @eval using $ModuleA
    @test length(Base.package_callbacks) == l0 + 1
end

precompile_test_harness("Issue #25604") do load_path
    write(joinpath(load_path, "A25604.jl"),
        """
        module A25604
        using B25604
        using C25604
        end
        """)
    write(joinpath(load_path, "B25604.jl"),
        """
        module B25604
        end
        """)
    write(joinpath(load_path, "C25604.jl"),
        """
        module C25604
        using B25604
        end
        """)
    Base.compilecache(Base.PkgId("A25604"))
    @test_nowarn @eval using A25604
end

precompile_test_harness("Issue #26028") do load_path
    write(joinpath(load_path, "Foo26028.jl"),
        """
        module Foo26028
        module Bar26028
            using Foo26028: Foo26028 as InnerFoo1
            using ..Foo26028: Foo26028 as InnerFoo2
            x = 0
            y = 0
        end
        function __init__()
            Baz = @eval module Baz26028
                  using Test
                  public @test_throws
                  import Foo26028.Bar26028.y as y1
                  import ..Foo26028.Bar26028.y as y2
                  end
            @eval Base \$Baz.@test_throws(ConcurrencyViolationError("deadlock detected in loading Foo26028 using Foo26028"),
                                         import Foo26028.Bar26028.x)
        end
        end
        """)
    Base.compilecache(Base.PkgId("Foo26028"))
    @test_nowarn @eval using Foo26028
    invokelatest() do
        @test Foo26028 === Foo26028.Bar26028.InnerFoo1 === Foo26028.Bar26028.InnerFoo2
    end
end

precompile_test_harness("Issue #29936") do load_path
    write(joinpath(load_path, "Foo29936.jl"),
          """
          module Foo29936
          const global m = Val{nothing}()
          const global h = Val{:hey}()
          wab = [("a", m), ("b", h),]
          end
          """)
    @eval using Foo29936
    invokelatest() do
        @test [("Plan", Foo29936.m), ("Plan", Foo29936.h),] isa Vector{Tuple{String,Val}}
    end
end

precompile_test_harness("Issue #25971") do load_path
    sourcefile = joinpath(load_path, "Foo25971.jl")
    write(sourcefile, "module Foo25971 end")
    chmod(sourcefile, 0o666)
    cachefile, _ = Base.compilecache(Base.PkgId("Foo25971"))
    @test filemode(sourcefile) == filemode(cachefile)
    chmod(sourcefile, 0o600)
    cachefile, _ = Base.compilecache(Base.PkgId("Foo25971"))
    @test filemode(sourcefile) == filemode(cachefile)
    chmod(sourcefile, 0o444)
    cachefile, _ = Base.compilecache(Base.PkgId("Foo25971"))
    # Check writable
    @test touch(cachefile) == cachefile

    # Issue #57254: the source disappearing during precompilation must not leave
    # an unreadable cache file behind
    sourcefile = joinpath(load_path, "Foo57254.jl")
    write(sourcefile, """
        module Foo57254
        ccall(:jl_generating_output, Cint, ()) == 1 && rm(@__FILE__)
        end
        """)
    cachefile, _ = Base.compilecache(Base.PkgId("Foo57254"))
    @test !isfile(sourcefile)
    @test filemode(cachefile) & 0o600 == 0o600
    @test open(Base.isvalid_cache_header, cachefile) !== nothing
end

precompile_test_harness("Issue #38312") do load_path
    TheType = """Array{Ref{Val{1}}, 1}"""
    write(joinpath(load_path, "Foo38312.jl"),
        """
        module Foo38312
        const TheType = $TheType
        end
        """)
    write(joinpath(load_path, "Bar38312.jl"),
        """
        module Bar38312
        const TheType = $TheType
        end
        """)
    Base.compilecache(Base.PkgId("Foo38312"))
    Base.compilecache(Base.PkgId("Bar38312"))
    @test pointer_from_objref((@eval (using Foo38312; Foo38312)).TheType) ===
          pointer_from_objref(eval(Meta.parse(TheType))) ===
          pointer_from_objref((@eval (using Bar38312; Bar38312)).TheType)
end

# With several CPU targets, the address of a function is known only when the image is loaded,
# also where it is in a constant, such as those that codegen makes for the fields of a closure
if Base.JLOptions().use_pkgimages == 1
    precompile_test_harness("Constants with functions for several CPU targets") do load_path
        write(joinpath(load_path, "FunctionConstants.jl"),
            """
            module FunctionConstants
            using Base.Experimental: @opaque
            callee(x) = 2x
            create() = @opaque (x::Int)->callee(x)
            precompile(create, ())
            # `@sumto` has a loop, so it is also cloned for the target without `clone_all`
            sumto(n::Int64) = Base.llvmcall((\"""
                @table = private unnamed_addr constant { i64, ptr } { i64 1, ptr @sumto }
                define internal i64 @sumto(i64 %n) noinline {
                top:
                    br label %loop
                loop:
                    %i = phi i64 [ 0, %top ], [ %inext, %loop ]
                    %s = phi i64 [ 0, %top ], [ %snext, %loop ]
                    %snext = add i64 %s, %i
                    %inext = add i64 %i, 1
                    %more = icmp ule i64 %inext, %n
                    br i1 %more, label %loop, label %done
                done:
                    ret i64 %snext
                }
                define i64 @entry(i64 %n) {
                    %p = getelementptr { i64, ptr }, ptr @table, i64 0, i32 1
                    %f = load ptr, ptr %p
                    %r = call i64 %f(i64 %n)
                    ret i64 %r
                }
                \""", "entry"), Int64, Tuple{Int64}, n)
            precompile(sumto, (Int64,))
            end
            """)
        withenv("JULIA_CPU_TARGET" => "native;native,clone_all;native,base(1)") do
            Base.compilecache(Base.PkgId("FunctionConstants"))
        end
        M = @eval (using FunctionConstants; FunctionConstants)
        invokelatest() do
            oc = M.create()
            @test oc(4) === 8
            @test Any[oc][1](4) === 8 # the entry point for boxed arguments
            @test M.sumto(Int64(4)) === Int64(10)
        end
    end
end

precompile_test_harness("Opaque Closure") do load_path
    write(joinpath(load_path, "OCPrecompile.jl"),
        """
        module OCPrecompile
        using Base.Experimental: @opaque
        f(x) = @opaque y->x+y
        end
        """)
    Base.compilecache(Base.PkgId("OCPrecompile"))
    f = (@eval (using OCPrecompile; OCPrecompile)).f
    @test Base.invokelatest(f, 1)(2) == 3
end

# A method that creates an opaque closure (issue #55073), and possibly calls it (issue #61968),
# is used from the package image, and is still invalidated together with the closure.
precompile_test_harness("Opaque Closure creation") do load_path
    write(joinpath(load_path, "OCCreation.jl"),
        """
        module OCCreation
        using Base.Experimental: @opaque
        callee(x) = 2x
        const str = "constant"
        create() = @opaque (x::Int)->callee(x)
        # the type of the environment is not concrete, so this calls the runtime
        create_dynamic(y) = (z = Base.inferencebarrier(true) ? y : []; @opaque (x::Int)->callee(x + z))
        # calls that are not inlined are linked to the code of the closure
        function create_call(y)
            oc = @opaque Tuple{Int,Int}->Int (a, b)->(@noinline; callee(100a + 10b + y))
            return oc, oc(1, 2)
        end
        function create_call_const()
            oc = @opaque Tuple{Int}->String (a)->(@noinline; str)
            return oc, oc(1)
        end
        # there is no specialized entry point with varargs
        function create_call_va(y)
            oc = @opaque Tuple{Int,Vararg{Int}}->Int (a, b...)->(@noinline; a + y + length(b))
            return oc, oc(1, 2, 3)
        end
        precompile(create, ())
        precompile(create_dynamic, (Int,))
        precompile(create_call, (Int,))
        precompile(create_call_const, ())
        precompile(create_call_va, (Int,))
        end
        """)
    Base.compilecache(Base.PkgId("OCCreation"))
    M = @eval (using OCCreation; OCCreation)
    invokelatest() do
        for (f, argtypes) in ((M.create, ()), (M.create_dynamic, (Int,)),
                              (M.create_call, (Int,)), (M.create_call_const, ()),
                              (M.create_call_va, (Int,)))
            mi = only(Base.method_instances(f, argtypes, Base.get_world_counter()))
            @test mi.cache.max_world === typemax(UInt)
            @test mi.cache.invoke != C_NULL
        end
        # use both the boxed and the specialized entry point of each closure
        call(oc::Core.OpaqueClosure, args...) = oc(args...)
        oc = M.create()
        @test oc(4) === call(oc, 4) === 8
        oc = M.create_dynamic(3)
        @test oc(4) === call(oc, 4) === 14
        oc, val = M.create_call(3)
        @test val === 246
        @test oc(4, 5) === call(oc, 4, 5) === 906
        oc, val = M.create_call_const()
        @test val === M.str
        @test oc(4) === call(oc, 4) === M.str
        oc, val = M.create_call_va(3)
        @test val === 6
        @test oc(4, 5, 6) === call(oc, 4, 5, 6) === 9
    end
    # the return type of the closure is inferred, so this affects the methods that create it
    @eval M callee(x::Int) = "new"
    invokelatest() do
        @test M.create()(4) === "new"
        @test M.create_dynamic(3)(4) === "new"
    end
end

# issue #39405
precompile_test_harness("Renamed Imports") do load_path
    write(joinpath(load_path, "RenameImports.jl"),
          """
          module RenameImports
          import Base.Experimental as ex
          test() = ex
          end
          """)
    Base.compilecache(Base.PkgId("RenameImports"))
    @test (@eval (using RenameImports; RenameImports.test())) isa Module
end

# issue #41872 (example from #38983)
precompile_test_harness("No external edges") do load_path
    write(joinpath(load_path, "NoExternalEdges.jl"),
          """
          module NoExternalEdges
          bar(x::Int) = hcat(rand())
          @inline bar() = hcat(rand())
          bar(x::Float64) = bar()
          foo1() = bar(1)
          foo2() = bar(1.0)
          foo3() = bar()
          foo4() = hcat(rand())
          precompile(foo1, ())
          precompile(foo2, ())
          precompile(foo3, ())
          precompile(foo4, ())
          end
          """)
    Base.compilecache(Base.PkgId("NoExternalEdges"))
    # Load in a fresh process: methods from earlier tests on this worker (e.g. SparseArrays' `hcat`) would invalidate the cached code
    script = """
        using NoExternalEdges
        for f in (NoExternalEdges.foo1, NoExternalEdges.foo2, NoExternalEdges.foo3, NoExternalEdges.foo4)
            println((only(methods(f)).specializations::Core.MethodInstance).cache.max_world != 0)
        end
        """
    pathsep = Sys.iswindows() ? ';' : ':'
    cmd = addenv(`$(Base.julia_cmd()) --startup-file=no -e $script`,
                 "JULIA_LOAD_PATH" => join(LOAD_PATH, pathsep), "JULIA_DEPOT_PATH" => join(DEPOT_PATH, pathsep))
    @test readlines(cmd) == fill("true", 4)
end

@testset "issue 38149" begin
    M = Module()
    @eval M begin
        @nospecialize
        f(x, y) = x + y
        f(x::Int, y) = 2x + y
    end
    @test precompile(M.f, (Int, Any))
    @test precompile(M.f, (AbstractFloat, Any))
    mis = map(methods(M.f)) do m
        m.specializations::Core.MethodInstance
    end
    @test any(mi -> mi.specTypes.parameters[2] === Any, mis)
    @test all(mi -> isa(mi.cache, Core.CodeInstance), mis)
end

# Test that the cachepath is available in pkgorigins during the
# __init__ callback
precompile_test_harness("__init__ cachepath") do load_path
    write(joinpath(load_path, "InitCachePath.jl"),
          """
          module InitCachePath
            __init__() = Base.pkgorigins[Base.PkgId(InitCachePath)]
          end
          """)
    @test isa((@eval (using InitCachePath; InitCachePath)), Module)
end

# Test that precompilation can handle invalidated methods created from `precompile`,
# not via backedges.
precompile_test_harness("Issue #46558") do load_path
    write(joinpath(load_path, "Foo46558.jl"),
        """
        module Foo46558
        foo(x::Real) = 1
        end
        """)
    write(joinpath(load_path, "Bar46558.jl"),
        """
        module Bar46558
        using Foo46558
        precompile(Foo46558.foo, (Int,))
        end
        """)
    Base.compilecache(Base.PkgId("Foo46558"))
    Base.compilecache(Base.PkgId("Bar46558"))
    Foo = (@eval (using Foo46558; Foo46558))
    @eval ($Foo.foo)(x::Int) = 2
    Bar = (@eval (using Bar46558; Bar46558))
    @test (@eval $Foo.foo(1)) == 2
end

# TODO: Decide if we need to keep supporting this.
precompile_test_harness("issue #46296") do load_path
    write(joinpath(load_path, "CodeInstancePrecompile.jl"),
        """
        module CodeInstancePrecompile

        mi = first(Base.specializations(first(methods(identity))))
        ci = Core.CodeInstance(mi, nothing, Any, Any, nothing, nothing, zero(Int32), typemin(UInt),
                               typemax(UInt), zero(UInt32), nothing, Core.DebugInfo(mi), Core.svec())

        __init__() = @assert ci isa Core.CodeInstance

        end
        """)
    Base.compilecache(Base.PkgId("CodeInstancePrecompile"))
    (@eval (using CodeInstancePrecompile))
end

@testset "Precompile external abstract interpreter" begin
    dir = @__DIR__
    @test success(pipeline(Cmd(`$(Base.julia_cmd()) --startup-file=no precompile_absint1.jl`; dir); stdout, stderr))
    @test success(pipeline(Cmd(`$(Base.julia_cmd()) --startup-file=no precompile_absint2.jl`; dir); stdout, stderr))
    @test success(pipeline(Cmd(`$(Base.julia_cmd()) --startup-file=no precompile_extmi.jl`; dir); stdout, stderr))
end

precompile_test_harness("Recursive types") do load_path
    write(joinpath(load_path, "RecursiveTypeDef.jl"),
        """
        module RecursiveTypeDef

        struct C{T,O} end
        struct A{T,N,O} <: AbstractArray{C{T,A{T,N,O}},N}
            sz::NTuple{N,Int}
        end

        end
        """)
    Base.compilecache(Base.PkgId("RecursiveTypeDef"))
    (@eval (using RecursiveTypeDef))
    invokelatest() do
        a = Base.invokelatest(RecursiveTypeDef.A{Float64,2,String}, (3, 3))
        @test isa(a, AbstractArray)
    end
end

@testset "precompile compile hint hack" begin
    # To support `precompile` statements generated on pre-TypeEgal versions
    # of julia, we rewrite Type{Int} to TypeEgal{Int}. Test this.
    hint_type(::Type{T}) where {T} = T
    m = only(methods(hint_type))
    callsig = Tuple{typeof(hint_type), Core.TypeEgal{Int}}
    @test precompile(hint_type, (Type{Int},), m)
    @test [mi.specTypes for mi in Base.specializations(m)] == [callsig]
    @test precompile(hint_type, (Type{Int},))
    @test Base.isprecompilable(hint_type, (Type{Int},))
    @test precompile(callsig)
    @test hint_type(Int) === Int
    @test [mi.specTypes for mi in Base.specializations(m)] == [callsig]

    @test Base.hint_call_signature(Tuple{typeof(hint_type), Type{Int}, Vararg{Type{Int}}}) ===
        Tuple{typeof(hint_type), Core.TypeEgal{Int}, Vararg{Type{Int}}}
    @test Base.hint_call_signature(callsig) === callsig

    # The hack does not apply to UnionAll signatures, which the precompile
    # printing does not emit on its own (#62692)
    hint_minus(a::T, b::T) where {T<:Integer} = a - b
    @test precompile(Tuple{typeof(hint_minus), T, T} where T<:Union{Int64, UInt64}) isa Bool
    @test precompile(Tuple{typeof(identity), T} where T) isa Bool
    @test precompile(Union{Tuple{typeof(sin), Float64}, Tuple{typeof(cos), Float64}}) isa Bool
    @test Base.hint_call_signature(Pair{Type{Some}, Type{Int}}) === Pair{Type{Some}, Type{Int}}
    @test !precompile(Pair{Type{Some}, Type{Int}})
    @test !Base.isprecompilable(Pair{Type{Some}, Type{Int}})
    @test precompile(Tuple{typeof(hint_minus), Int64, Int64})
end

@testset "issue 46778" begin
    f46778(::Any, ::Type{Int}) = 1
    f46778(::Any, ::DataType) = 2
    @test precompile(Tuple{typeof(f46778), Int, DataType})
    @test (which(f46778, Tuple{Any,DataType}).specializations::Core.MethodInstance).cache.invoke != C_NULL
end


precompile_test_harness("Module tparams") do load_path
    write(joinpath(load_path, "ModuleTparams.jl"),
        """
        module ModuleTparams
            module TheTParam
            end

            struct ParamStruct{T}; end
            const the_struct = ParamStruct{TheTParam}()
        end
        """)
    Base.compilecache(Base.PkgId("ModuleTparams"))
    (@eval (using ModuleTparams))
    invokelatest() do
        @test ModuleTparams.the_struct === Base.invokelatest(ModuleTparams.ParamStruct{ModuleTparams.TheTParam})
    end
end

# A module reached only through a type parameter must support immediate serialization.
precompile_test_harness("Module immediate serialization") do load_path
    write(joinpath(load_path, "ModuleImmediateInline.jl"),
        """
        module ModuleImmediateInline
            const value = Val{Module(:Anon)}()
        end
        """)
    Base.compilecache(Base.PkgId("ModuleImmediateInline"))
    (@eval (using ModuleImmediateInline))
    invokelatest() do
        m = typeof(ModuleImmediateInline.value).parameters[1]
        @test m isa Module
        @test nameof(m) === :Anon
        @test ModuleImmediateInline.value === Val(m)
    end
end

precompile_test_harness("Deserialized functions") do load_path
    # functions from `Main` are written with their methods, so `deserialize` makes new ones
    file = joinpath(load_path, "functions.jls")
    @invokelatest serialize(file, Core.eval(Main, quote
        (x -> x + 1, x -> (y -> x + y), let; kwf(x; a=2) = x * a; kwf; end)
    end))
    write(joinpath(load_path, "DeserializedFunctions.jl"),
          """
          module DeserializedFunctions
          using Serialization
          const f, g, kwf = deserialize($(repr(file)))
          # `g` is not precompiled, so that it has to find the type of the inner function
          callf(x) = f(x)
          precompile(callf, (Int,))
          end
          """)
    # another package image can refer to these functions
    write(joinpath(load_path, "UsesDeserializedFunctions.jl"),
          """
          module UsesDeserializedFunctions
          using DeserializedFunctions: f
          callf2(x) = f(f(x))
          precompile(callf2, (Int,))
          end
          """)
    Base.compilecache(Base.PkgId("DeserializedFunctions"))
    Base.compilecache(Base.PkgId("UsesDeserializedFunctions"))
    @eval using DeserializedFunctions, UsesDeserializedFunctions
    invokelatest() do
        M = DeserializedFunctions
        @test length(methods(M.f)) == 1
        @test M.f(1) == M.callf(1) == 2
        @test M.g(1)(2) == 3
        @test M.kwf(3) == 6
        @test M.kwf(3; a=3) == 9
        @test UsesDeserializedFunctions.callf2(1) == 3
    end
end

# Issue #65562: a submodule that is no longer bound under its name (here, its binding was
# deleted and the name defined again) is still in the worklist, so it is saved, but the
# pre-save walk over the module tree does not visit it, so its bindings may never have been
# resolved. (`OldSub` only lets the test reach it.)
precompile_test_harness("Deleted submodule") do load_path
    write(joinpath(load_path, "DeletedSubmodule.jl"),
        """
        module DeletedSubmodule
            module Sub
                g() = sin
            end
            const OldSub = Sub
            Base.delete_binding(@__MODULE__, :Sub)
            module Sub
                h() = cos
            end
        end
        """)
    @test Base.compilecache(Base.PkgId("DeletedSubmodule")) isa Tuple
    (@eval (using DeletedSubmodule))
    invokelatest() do
        @test DeletedSubmodule.OldSub !== DeletedSubmodule.Sub
        @test DeletedSubmodule.OldSub.g() === sin
        @test DeletedSubmodule.Sub.h() === cos
        @test !isdefined(DeletedSubmodule.Sub, :g)
    end
end

precompile_test_harness("PkgCacheInspector") do load_path
    # Test functionality needed by PkgCacheInspector.jl
    write(joinpath(load_path, "PCI.jl"),
        """
        module PCI
        Base.repl_cmd() = 55            # external method
        f() = Base.repl_cmd(7, "hello")   # external specialization (should never exist otherwise)
        try
            f()
        catch
        end
        end
        """)
    cachefile, ocachefile = Base.compilecache(Base.PkgId("PCI"))

    # Get the depmods
    local depmods
    @lock Base.require_lock begin
        local depmodnames
        io = open(cachefile, "r")
        try
            # isvalid_cache_header returns checksum id or nothing
            Base.isvalid_cache_header(io) === nothing && throw(ArgumentError("Invalid header in cache file $cachefile."))
            depmodnames = Base.parse_cache_header(io, cachefile)[3]
            Base.isvalid_file_crc(io) || throw(ArgumentError("Invalid checksum in cache file $cachefile."))
        finally
            close(io)
        end
        ndeps = length(depmodnames)
        depmods = Vector{Any}(undef, ndeps)
        for i in 1:ndeps
            modkey, build_id = depmodnames[i]
            dep = Base._tryrequire_from_serialized(modkey, build_id)
            if !isa(dep, Module)
                return dep
            end
            depmods[i] = dep
        end
    end

    if ocachefile !== nothing
        sv = ccall(:jl_restore_package_image_from_file, Any, (Cstring, Cstring, Any, Cint, Cstring, Cint),
            ocachefile, cachefile, depmods, #=completeinfo=#true, "PCI", false)
    else
        sv = ccall(:jl_restore_incremental, Any, (Cstring, Any, Cint, Cstring),
            cachefile, depmods, #=completeinfo=#true, "PCI")
    end

    modules, init_order, internal_methods, extext_methods, new_method_roots, cache_sizes = sv
    for m in internal_methods::Vector{Any}
        m isa Core.MethodInstance || continue
        m = m.func::Method
        if m.name !== :f
            @test m.name == :repl_cmd && m.nargs == 1
        end
    end
    @test any(internal_methods) do ci
        ci isa Core.CodeInstance || return false
        mi = ci.def::Core.MethodInstance
        return mi.specTypes == Tuple{typeof(Base.repl_cmd), Int, String}
    end
end

precompile_test_harness("custom MethodTable dispatch status") do load_path
    # Custom method-table methods loaded from a package image need dispatch fast-path bits restored.
    pkg = :OverlayDispatchStatus
    write(joinpath(load_path, "OverlayDispatchStatus.jl"),
        """
        module OverlayDispatchStatus
        function f end
        Base.Experimental.@MethodTable(mt)
        Base.Experimental.@overlay mt f(x::Int) = x + 1
        # generic code that resolves `f` through the overlay table when inferred
        # with an overlay-aware interpreter (like GPU runtime library functions)
        g(x) = f(x) * 2
        end
        """)
    # A dependent package whose image holds CodeInstances with call edges that
    # were resolved through the dependency's overlay table: without the dispatch
    # bits restored on the overlay method, edge revalidation drops these CIs on
    # image load (the whole cross-session cache of GPUCompiler-style consumers).
    newinterp_path = abspath(joinpath(@__DIR__, "../Compiler/test/newinterp.jl"))
    write(joinpath(load_path, "OverlayDispatchStatusUser.jl"),
        """
        module OverlayDispatchStatusUser
        import OverlayDispatchStatus

        module Custom
            import Base.Compiler: Compiler
            include($(repr(newinterp_path)))
            @newinterp OverlayDispatchStatusInterp
            import OverlayDispatchStatus
            Compiler.method_table(interp::OverlayDispatchStatusInterp) =
                Compiler.OverlayMethodTable(Compiler.get_inference_world(interp),
                                            OverlayDispatchStatus.mt)
        end

        # a call edge directly to the dependency's overlay method
        caller(x) = OverlayDispatchStatus.f(x)
        # an overlay-resolved edge reached through generic code in the dependency
        chain(x) = OverlayDispatchStatus.g(x)

        let interp = Custom.OverlayDispatchStatusInterp()
            Base.return_types(caller, (Int,); interp)
            Base.return_types(chain, (Int,); interp)
        end
        end
        """)
    Base.compilecache(Base.PkgId(string(pkg)))
    @eval using $pkg
    M = invokelatest(getglobal, @__MODULE__, pkg)
    invokelatest() do
        ms = Base._methods_by_ftype(Tuple{typeof(M.f), Int}, M.mt, 1, Base.get_world_counter())
        method = only(ms).method
        @test method.module === M
        @test !iszero(method.dispatch_status & Base.ReinferUtils.METHOD_SIG_LATEST_WHICH)
        @test isempty(method.interferences)
    end
    Base.compilecache(Base.PkgId("OverlayDispatchStatusUser"))
    @eval using OverlayDispatchStatusUser
    invokelatest() do
        U = OverlayDispatchStatusUser
        owner = U.Custom.OverlayDispatchStatusInterp
        # dependent CIs with overlay-resolved call edges must survive loading U's image
        for m in (only(methods(U.caller)),          # edge to the overlay method itself
                  only(methods(U.chain)),           # edge into dependency generic code
                  only(methods(M.g)))               # dependency code with the overlay edge
            mi = only(Base.specializations(m))
            @test check_presence(mi, owner) !== nothing
        end
    end
end

precompile_test_harness("DynamicExpressions") do load_path
    # https://github.com/JuliaLang/julia/pull/47184#issuecomment-1364716312
    write(joinpath(load_path, "Float16MWE.jl"),
        """
        module Float16MWE
        struct Node{T}
            val::T
        end
        doconvert(::Type{<:Node}, val) = convert(Float16, val)
        precompile(Tuple{typeof(doconvert), Type{Node{Float16}}, Float64})
        end # module Float16MWE
        """)
    Base.compilecache(Base.PkgId("Float16MWE"))
    @eval using Float16MWE
    invokelatest() do
        @test Float16MWE.doconvert(Float16MWE.Node{Float16}, -1.2) === Float16(-1.2)
    end
end

precompile_test_harness("BadInvalidations") do load_path
    write(joinpath(load_path, "BadInvalidations.jl"),
        """
        module BadInvalidations
        Base.Experimental.@compiler_options compile=min optimize=1
        getval() = Base.a_method_to_overwrite_in_test()
        getval()
        end # module BadInvalidations
        """)
    Base.compilecache(Base.PkgId("BadInvalidations"))
    @eval Base a_method_to_overwrite_in_test() = inferencebarrier(2)
    @eval using BadInvalidations
    invokelatest() do
        @test BadInvalidations.getval() === 2
    end
end

# On Windows, a file cannot be renamed or removed while another program has it open, but it can be copied
precompile_test_harness("new cache files that are open in another program") do load_path
    for code in (true, false)
        name = code ? "HeldCacheFile" : "HeldCacheFileNoCode"
        write(joinpath(load_path, "$name.jl"),
            """
            module $name
            f() = "something"
            $(code ? "precompile(f, ())" : "")
            end # module
            """)
        script = """
            const world = Base.get_world_counter()
            const held = Ref(true)
            const nrenames = Ref(0)
            function check_held(path)
                held[] && startswith(basename(path), "jl_") || return
                throw(Base.IOError("the file is open in another program", Base.UV_EBUSY))
            end
            @eval Base.Filesystem function rename(src::AbstractString, dst::AbstractString)
                (\$nrenames[] += 1) > 10 && error("too many attempts to move a cache file")
                \$check_held(src)
                return Base.invoke_in_world(\$world, rename, src, dst)
            end
            @eval Base.Filesystem function unlink(path::AbstractString)
                \$check_held(path)
                return Base.invoke_in_world(\$world, unlink, path)
            end
            Base.compilecache(Base.PkgId($(repr(name))))
            nrenames[] > 0 || error("the cache files were not moved with `rename`")
            held[] = false # so that the temporary files are removed at exit
            """
        pathsep = Sys.iswindows() ? ";" : ":"
        cmd = addenv(`$(Base.julia_cmd()) --startup-file=no -e $script`,
                     "JULIA_LOAD_PATH" => join(LOAD_PATH, pathsep), "JULIA_DEPOT_PATH" => join(DEPOT_PATH, pathsep))
        @test success(pipeline(cmd; stdout, stderr))
        pkg = Base.PkgId(name)
        @test Base.isprecompiled(pkg)
        # no other copies, and the temporary files are gone
        files = readdir(Base.compilecache_dir(pkg))
        @test filter(startswith("$(name)_"), files) == []
        @test filter(startswith("jl_"), files) == []
    end
end

# https://github.com/JuliaLang/julia/issues/48074
# A package without code has no .so, so its loaded .ji is the file that cannot be replaced.
precompile_test_harness("WindowsCacheOverwrite") do load_path
    for code in (true, false)
        name = code ? "WindowsCacheOverwrite" : "WindowsCacheOverwriteNoCode"
        # https://github.com/JuliaLang/julia/pull/47184#issuecomment-1364716312
        write(joinpath(load_path, "$name.jl"),
            """
            module $name
            f() = "something"
            $(code ? "precompile(f, ())" : "")
            end # module
            """)
        ji, ofile = Base.compilecache(Base.PkgId(name))
        @eval using $(Symbol(name))

        write(joinpath(load_path, "$name.jl"),
            """
            module $name
            f() = "something new"
            $(code ? "precompile(f, ())" : "")
            end # module
            """)

        ji_2, ofile_2 = Base.compilecache(Base.PkgId(name))
        @test ofile_2 == (code ? Base.ocachefile_from_cachefile(ji_2) : nothing)
    end
end

# A temporary file that cannot be removed does not change the result of the build (#61188)
precompile_test_harness("temporary file that cannot be removed") do load_path
    Base.CacheFlags().use_pkgimages || return # no object file to replace
    for (name, code) in (("KeptTempFile", ""), ("KeptTempFileOptOut", "__precompile__(false)"))
        # On Windows, this happens while another program has the file open. Here the package replaces
        # its object file, which is not written without native code, by a directory that is not empty.
        write(joinpath(load_path, "$name.jl"),
            """
            module $name
            let path = unsafe_string(Base.JLOptions().outputo)
                rm(path)
                mkpath(joinpath(path, "dir"))
            end
            $code
            end # module
            """)
        pkg = Base.PkgId(name)
        result = Base.compilecache(pkg)
        if isempty(code)
            cachefile, ocachefile = result
            @test isfile(cachefile)
            @test ocachefile === nothing
        else
            @test result == Base.PrecompilableError()
        end
        tmpdir = only(filter(isdir, readdir(Base.compilecache_dir(pkg); join=true)))
        rm(tmpdir; recursive=true)
    end
end

precompile_test_harness("Issue #48391") do load_path
    write(joinpath(load_path, "I48391.jl"),
        """
        module I48391
        struct SurrealFinite <: Real end
        precompile(Tuple{typeof(Base.isless), SurrealFinite, SurrealFinite})
        Base.:(<)(x::SurrealFinite, y::SurrealFinite) = "good"
        end
        """)
    ji, ofile = Base.compilecache(Base.PkgId("I48391"))
    @eval using I48391
    x = invokelatest(()->I48391.SurrealFinite())
    @test Base.invokelatest(isless, x, x) === "good"
    @test_throws ErrorException isless(x, x)
end

# Scenarios that load package images run in a fresh process, so each load
# order starts from the images alone.
let exename = `$(Base.julia_cmd()) --startup-file=no`
    global function trusted_edge_test_output(load_path, depot, body)
        code = """
            insert!(LOAD_PATH, 1, $(repr(load_path)))
            insert!(DEPOT_PATH, 1, $(repr(depot)))
            $body
            """
        return readchomp(`$exename -e $code`)
    end
end

# A checksum mismatch must unload the stale native image so Julia can load
# the recompiled image at the same path.
precompile_test_harness("mismatched native image") do load_path
    name = "MismatchedNativeImage"
    source = joinpath(load_path, "$name.jl")
    write(source, "module $name\nf() = 1\nprecompile(f, ())\nend\n")
    _, ofile = Base.compilecache(Base.PkgId(name))
    ofile === nothing && return # no native code in this configuration
    old_image = joinpath(load_path, "old-image")
    cp(ofile, old_image)
    write(source, "module $name\nf() = 2\nprecompile(f, ())\nend\n")
    ji, ofile = Base.compilecache(Base.PkgId(name))
    cp(old_image, ofile; force=true)

    listed = """
        using Libdl
        insert!(LOAD_PATH, 1, $(repr(load_path)))
        insert!(DEPOT_PATH, 1, $(repr(DEPOT_PATH[1])))
        using $name
        images = filter(endswith("." * Libdl.dlext), readdir($(repr(dirname(ji))); join=true))
        print($name.f(), " ", any(image -> any(path -> samefile(path, image), Libdl.dllist()), images))
        """
    julia = `$(Base.julia_cmd()) --startup-file=no`
    check_mismatch = """
        err = ccall(:jl_restore_package_image_from_file, Any, (Cstring, Cstring, Any, Cint, Cstring, Cint),
                    $(repr(ofile)), $(repr(ji)), Any[], false, $(repr(name)), false)
        print(err isa ErrorException && occursin("checksum mismatch", err.msg), " ")
        """ * listed
    out = readchomp(addenv(`$julia -e $check_mismatch`, "JULIA_PKGIMAGE_DLOPEN" => "0"))
    # dyld does not list the package images that Julia maps itself on macOS
    @test out == "true 2 $(!Sys.isapple())"
    if Sys.isapple()
        @test readchomp(addenv(`$julia -e $listed`, "JULIA_PKGIMAGE_DLOPEN" => "1")) == "2 true"
    end
end

# whether every method a signature can match came from an image or its dependencies
precompile_test_harness("method contributors") do load_path
    write(joinpath(load_path, "ContribDep.jl"),
        """
        module ContribDep
        f(x) = :dep
        end
        """)
    write(joinpath(load_path, "ContribExt.jl"),
        """
        module ContribExt
        using ContribDep
        ContribDep.f(::Integer) = :ext
        end
        """)
    Base.compilecache(Base.PkgId("ContribDep"))
    Base.compilecache(Base.PkgId("ContribExt"))
    depot = DEPOT_PATH[1]
    in_deps_def = """
        in_deps(sig, obj) = Int(0 != ccall(:jl_sig_contributors_world, Csize_t, (Any, Any, Csize_t), sig, Core.methodtable,
                                     Base.Compiler.ReinferUtils.external_blob_index(obj)))
        """
    # f has methods from ContribDep and ContribExt, which are both dependencies of ContribExt only
    out = trusted_edge_test_output(load_path, depot, in_deps_def * """
        using ContribDep, ContribExt
        sig = Tuple{typeof(ContribDep.f), Int}
        print(in_deps(sig, ContribExt), " ", in_deps(sig, which(ContribDep.f, (Integer,))), " ",
              in_deps(sig, ContribDep), " ", in_deps(sig, Base), " ", in_deps(sig, Main))
        ctor = Tuple{Type{Int}, Int}
        print(" ", in_deps(ctor, ContribExt))
        # a method on a kind can match every constructor call, but no other signature
        struct KindArg end
        (::DataType)(::KindArg) = 0
        print(" ", in_deps(ctor, ContribExt), " ", in_deps(sig, ContribExt))
        # so can a Type{Union{}} method
        (::Type{Union{}})(::Int) = 0
        print(" ", in_deps(ctor, ContribExt))
        # a method defined in the session is from no image
        ContribDep.f(::Int) = :session
        print(" ", in_deps(sig, ContribExt))
        """)
    @test out == "1 1 0 0 0 1 0 1 0 0"
    # a deletion in the session leaves no method behind but marks the function
    out = trusted_edge_test_output(load_path, depot, in_deps_def * """
        using ContribDep
        ContribDep.f(::Int) = :session
        Base.delete_method(which(ContribDep.f, (Int,)))
        using ContribExt
        print(in_deps(Tuple{typeof(ContribDep.f), Int}, ContribExt))
        """)
    @test out == "0"
end

# Activation replay: a package image replays what its worker found when activating
# each method against its dependencies, and scans live only what that record does
# not cover. One trio of packages, loaded in several orders.
precompile_test_harness("activation replay") do load_path
    write(joinpath(load_path, "ActReplayDep.jl"),
        """
        module ActReplayDep
        f(::Any) = :old
        f(::Int) = :blocker
        h(::Any) = :any
        k(::Any, ::Any) = :any
        g(::String) = :str
        end
        """)
    write(joinpath(load_path, "ActReplayLate.jl"),
        """
        module ActReplayLate
        using ActReplayDep
        ActReplayDep.h(::Integer) = :late
        ActReplayDep.k(::Int, ::Any) = :late
        callh() = ActReplayDep.h(1)
        callh()
        callg() = ActReplayDep.g(1) # no method yet: a missing-method edge
        precompile(callg, ())
        end
        """)
    # defines its methods before loading the late dependency, so the worker activated
    # them without it, and one after, which sees it
    write(joinpath(load_path, "ActReplayPkg.jl"),
        """
        module ActReplayPkg
        using ActReplayDep
        ActReplayDep.f(::Real) = :new
        ActReplayDep.h(::Int) = :pkg
        ActReplayDep.k(::Any, ::Int) = :pkg
        ActReplayDep.g(::Int) = :pkg
        using ActReplayLate
        ActReplayDep.h(::Int8) = :pkg8
        end
        """)
    Base.compilecache(Base.PkgId("ActReplayDep"))
    Base.compilecache(Base.PkgId("ActReplayLate"))
    Base.compilecache(Base.PkgId("ActReplayPkg"))
    # a dependency method deleted before loading must not keep shadowing the new one
    out = trusted_edge_test_output(load_path, DEPOT_PATH[1], """
        using ActReplayDep
        Base.delete_method(which(ActReplayDep.f, (Int,)))
        g() = ActReplayDep.f(1)
        g()
        using ActReplayPkg
        print(Base.invokelatest(g))
        """)
    @test out == "new"
    # the late dependency's caller is invalidated by the package's more specific
    # method, the two `k` methods know each other as ambiguous, and the method
    # defined after the late dependency loaded dispatches against its method
    out = trusted_edge_test_output(load_path, DEPOT_PATH[1], """
        using ActReplayLate
        ActReplayLate.callh()
        using ActReplayPkg, ActReplayDep
        ambiguous = try
            ActReplayDep.k(1, 1); false
        catch err
            occursin("ambiguous", sprint(showerror, err))
        end
        print(Base.invokelatest(ActReplayLate.callh), " ", ambiguous, " ", ActReplayDep.h(Int8(1)), " ", ActReplayDep.h(big(1)))
        """)
    @test out == "pkg true pkg8 late"
    # the late dependency's caller of a then-missing method, reached through its
    # missing-method backedge
    out = trusted_edge_test_output(load_path, DEPOT_PATH[1], """
        using ActReplayLate
        using ActReplayPkg
        print(Base.invokelatest(ActReplayLate.callg))
        """)
    @test out == "pkg"
    # a run-time method of a signature the package also defines is not covered by
    # the record, so the package's method replaces it, and the dependency's method,
    # which the record covers, must still learn of the replacement
    out = trusted_edge_test_output(load_path, DEPOT_PATH[1], """
        using ActReplayDep
        ActReplayDep.f(::Real) = :runtime
        using ActReplayPkg
        mint = which(ActReplayDep.f, (Real,))
        many = which(ActReplayDep.f, (Any,))
        inters = many.interferences
        print(ActReplayDep.f(1.0), " ", mint.module, " ", any(i -> isassigned(inters, i) && inters[i] === mint, eachindex(inters)))
        """)
    @test out == "new ActReplayPkg true"
end

# Verifying an image's edges asks first whether every method under the signature's
# typenames came from the image or its dependencies: then the worker's verdict stands.
# Otherwise the interference sets of the expected methods are probed for newcomers,
# passing over the dependencies' own methods, which the worker already saw.
precompile_test_harness("edge verification: dependency methods are trusted") do load_path
    write(joinpath(load_path, "VerifySkipDep.jl"),
        """
        module VerifySkipDep
        abstract type A end
        abstract type B <: A end
        struct C <: B end
        f(x) = :any
        f(::B) = :b
        f(::C) = :c
        k(::Integer) = :int
        function h end
        h(::Integer, ::Int) = :dep
        callh(x) = h(x, 1)
        end
        """)
    # over A this method is covered by f(::B), whose interference set is not empty, so
    # the probe cannot certify the drop and the edge needs the full lookup
    write(joinpath(load_path, "VerifySkipOther.jl"),
        """
        module VerifySkipOther
        using VerifySkipDep
        VerifySkipDep.f(::Union{VerifySkipDep.B, Char}) = :other
        VerifySkipDep.h(::Int, ::Signed) = :other # ambiguous with Dep's over (Int, Int)
        end
        """)
    # extends f without knowing about the user below
    write(joinpath(load_path, "VerifySkipExt.jl"),
        """
        module VerifySkipExt
        using VerifySkipDep
        VerifySkipDep.f(::Int) = :ext
        end
        """)
    write(joinpath(load_path, "VerifySkipUser.jl"),
        """
        module VerifySkipUser
        using VerifySkipDep, VerifySkipOther
        callf() = VerifySkipDep.f(Base.inferencebarrier(VerifySkipDep.C())::VerifySkipDep.A)
        calli() = VerifySkipDep.f(1)
        callk() = VerifySkipDep.k(Base.inferencebarrier(1)::Real) # k's one method does not cover Real
        precompile(callf, ())
        precompile(calli, ())
        precompile(callk, ())
        precompile(VerifySkipDep.callh, (Int,))
        end
        """)
    for name in ("VerifySkipDep", "VerifySkipOther", "VerifySkipExt", "VerifySkipUser")
        Base.compilecache(Base.PkgId(name))
    end
    depot = DEPOT_PATH[1]
    out = trusted_edge_test_output(load_path, depot, """
        using VerifySkipDep
        # a method of the session is in no image: it poisons the trust in every edge to f and
        # is probed in the scan, where it intersects f(1) but not f(::A)
        VerifySkipDep.f(::Int) = :session
        using VerifySkipUser
        const RU = Base.Compiler.ReinferUtils
        Dep = VerifySkipDep
        cache(f) = only(Base.specializations(only(methods(f)))).cache
        # verify the edge `sig` of `ci` as code of `image` would, reporting whether it stays
        # valid and whether that took the full lookup (which the workspace memoizes)
        function verify(ci, sig, n, fully_covers, image)
            edges = ci.edges # ..., nmatches::Int, sig, matches...
            i = findfirst(j -> edges[j] isa Int && edges[j+1] === sig, 1:length(edges)-1) + 2
            ws = RU.VerifyMethodWorkspace()
            minw, maxw = RU.verify_call(sig, edges, i, n, Base.get_world_counter(), fully_covers, false, ws, image)
            return (maxw == typemax(UInt), !isempty(ws.lookups))
        end
        blob = RU.external_blob_index
        cif = cache(VerifySkipUser.callf)
        sigf = Tuple{typeof(Dep.f), Dep.A}
        print(cif.min_world == which(Dep.f, (Dep.B,)).primary_world, " ", cif.max_world == typemax(UInt))
        # Other is a dependency of User, but not of Dep or of code in no image
        print(" ", verify(cif, sigf, 3, true, blob(VerifySkipUser)), " ", verify(cif, sigf, 3, true, blob(Dep)), " ", verify(cif, sigf, 3, true, typemax(UInt)))
        # only Dep has methods of k, so User trusts this edge, which no fast path resolves
        sigk = Tuple{typeof(Dep.k), Real}
        print(" ", verify(cache(VerifySkipUser.callk), sigk, 1, false, blob(VerifySkipUser)), " ", verify(cache(VerifySkipUser.callk), sigk, 1, false, typemax(UInt)))
        # a trusted edge without ambiguity is valid from the method it matches
        print(" ", cache(VerifySkipUser.callk).min_world == which(Dep.k, (Integer,)).primary_world)
        print(" ", Base.invokelatest(VerifySkipUser.calli))
        """)
    @test out == "true true (true, false) (true, true) (true, true) (true, false) (true, true) true session"
    # Ext's method is in an image that is no dependency of User, so loading User after
    # it must probe it. The trusted edge of `callh` is ambiguous, so it is valid only from
    # Other's world: in Dep's world `callh` still calls Dep's method.
    out = trusted_edge_test_output(load_path, depot, """
        using VerifySkipDep, VerifySkipExt, VerifySkipUser
        Dep = VerifySkipDep
        world = which(Dep.h, (Integer, Int)).primary_world
        print(Base.invokelatest(VerifySkipUser.calli), " ", Base.invoke_in_world(world, Dep.callh, 1), " ",
              try Dep.callh(1) catch err; nameof(typeof(err)) end)
        """)
    @test out == "ext dep MethodError"
end

precompile_test_harness("Generator nospecialize") do load_path
    write(joinpath(load_path, "GenNoSpec.jl"),
        """
        module GenNoSpec
        @generated function f(x...)
            :((\$(Base.Meta.quot(x)),))
        end
        @assert precompile(only(methods(which(f, (Any,Any)).generator.gen)).sig)
        end
        """)
    ji, ofile = Base.compilecache(Base.PkgId("GenNoSpec"))
    @eval using GenNoSpec
end

precompile_test_harness("Issue #50538") do load_path
    write(joinpath(load_path, "I50538.jl"),
        """
        module I50538
        const newglobal = try
            eval(Expr(:global, GlobalRef(Base, :newglobal)))
        catch ex
            ex isa ErrorException || rethrow()
            ex
        end
        const newtype = try
            Core.eval(Base, :(global newglobal::Any))
        catch ex
            ex isa ErrorException || rethrow()
            ex
        end
        global undefglobal::Any
        end
        """)
    ji, ofile = Base.compilecache(Base.PkgId("I50538"))
    @eval using I50538
    invokelatest() do
        @test I50538.newglobal.msg == "Creating a new global in closed module `Base` (`newglobal`) breaks incremental compilation because the side effects will not be permanent."
        @test I50538.newtype.msg == "Evaluation into the closed module `Base` breaks incremental compilation because the side effects will not be permanent. This is likely due to some other module mutating `Base` with `eval` during precompilation - don't do this."
        @test_throws(ErrorException("cannot set type for global I50538.undefglobal. It already has a value or is already set to a different type."),
                    Core.eval(I50538, :(global undefglobal::Int)))
        Core.eval(I50538, :(global undefglobal::Any))
        invokelatest() do
            @test Core.get_binding_type(I50538, :undefglobal) === Any
            @test !isdefined(I50538, :undefglobal)
        end
    end
end

precompile_test_harness("Test flags") do load_path
    write(joinpath(load_path, "TestFlags.jl"),
          """
          module TestFlags
          end
          """)

    ji, ofile = Base.compilecache(Base.PkgId("TestFlags"); flags=`--check-bounds=no -O3`)
    open(ji, "r") do io
        Base.isvalid_cache_header(io)
        _, _, _, _, _, _, cacheflags = Base.parse_cache_header(io, ji)
        @test cacheflags.check_bounds == 2
        @test cacheflags.opt_level == 3
    end
end

if Base.get_bool_env("CI", false) && (Sys.ARCH === :x86_64 || Sys.ARCH === :aarch64)
    @testset "Multiversioning" begin # This test isn't the most robust because it relies on being in CI,
        pkg = Base.identify_package("Test")  # but we need better target reflection to make a better one.
        cachefiles = Base.find_all_in_cache_path(pkg)
        pkgspec = Base.locate_package_load_spec(pkg)
        idx = findfirst(cachefiles) do cf
            Base.stale_cachefile(pkgspec, cf) !== true
        end
        targets = Base.parse_image_targets(Base.parse_cache_header(cachefiles[idx])[6])
        @test length(targets) > 1
    end
end

# The process that writes a package image also runs code for the first target, so that target
# is limited to the features of the host, but the other targets are not (issue #65613)
if Sys.ARCH === :x86_64 && Base.JLOptions().use_pkgimages == 1
    precompile_test_harness("First CPU target beyond the host") do load_path
        write(joinpath(load_path, "FirstTarget.jl"),
              """
              module FirstTarget
              @noinline f(x) = x & (x + 1) # one instruction with TBM
              const y = f(11)
              end
              """)
        # Only some old AMD CPUs have TBM
        ji, _ = withenv("JULIA_CPU_TARGET" => "native,tbm;native,tbm,clone_all") do
            Base.compilecache(Base.PkgId("FirstTarget"))
        end
        targets = Base.parse_image_targets(Base.parse_cache_header(ji)[6])
        host_has_tbm = occursin("+tbm", ccall(:jl_get_cpu_features, String, ()))
        @test occursin("+tbm", targets[1].features_en) == host_has_tbm
        @test occursin("+tbm", targets[2].features_en)
        @eval using FirstTarget
        @test invokelatest(() -> FirstTarget.y) == 8
    end
end

precompile_test_harness("No backedge precompile") do load_path
    # Test that the system doesn't accidentally forget to revalidate a method without backedges
    write(joinpath(load_path, "NoBackEdges.jl"),
          """
          module NoBackEdges
          @eval f(a::Int, b::Int) = \$(Core.Intrinsics.add_int)(a, b)
          precompile(f, (Int, Int))
          end
          """)
    ji, ofile = Base.compilecache(Base.PkgId("NoBackEdges"))
    @eval using NoBackEdges
    invokelatest() do
        @test first(methods(NoBackEdges.f)).specializations.cache.max_world === typemax(UInt)
    end
end

precompile_test_harness("Method roots without spare capacity") do load_path
    write(joinpath(load_path, "TrimmedRoots.jl"),
          """
          module TrimmedRoots
          struct S{N} end
          @noinline h(@nospecialize x) = x
          g(::S{N}) where {N} = h(S{N})
          for N in 1:9
              precompile(g, (S{N},))
          end
          end
          """)
    Base.compilecache(Base.PkgId("TrimmedRoots"))
    @eval using TrimmedRoots
    invokelatest() do
        m = only(methods(TrimmedRoots.g))
        @test !isempty(m.roots)
        @test length(m.roots) == length(m.roots.ref.mem)
    end
end

precompile_test_harness("Pre-compile Core methods") do load_path
    # Core methods should support pre-compilation as external CI's like anything else
    # https://github.com/JuliaLang/julia/issues/58497
    write(joinpath(load_path, "CorePrecompilation.jl"),
          """
          module CorePrecompilation
          struct Foo end
          precompile(Tuple{Type{Vector{Foo}}, UndefInitializer, Tuple{Int}})
          end
          """)
    ji, ofile = Base.compilecache(Base.PkgId("CorePrecompilation"))
    @eval using CorePrecompilation
    invokelatest() do
        # the compiled (dispatch) specialization is the `TypeEgal`-keyed one
        let tt = Tuple{Core.TypeEgal{Vector{CorePrecompilation.Foo}}, UndefInitializer, Tuple{Int}},
            match = first(Base._methods_by_ftype(tt, -1, Base.get_world_counter())),
            mi = Base.specialize_method(match)
            @test isdefined(mi, :cache)
            @test mi.cache.max_world === typemax(UInt)
            @test mi.cache.invoke != C_NULL
        end
    end
end

# Test precompilation of generated functions that return opaque closures
# (with constprop marker set to false).
precompile_test_harness("Generated Opaque") do load_path
    write(joinpath(load_path, "GeneratedOpaque.jl"),
        """
        module GeneratedOpaque
        using Base.Experimental: @opaque
        using InteractiveUtils
        const_int_barrier() = Base.inferencebarrier(1)::typeof(1)
        const lno = LineNumberNode(1, :none)

        const ci = @code_lowered const_int_barrier()
        @generated function oc_re_generated_no_partial()
            Expr(:new_opaque_closure, Tuple{}, Any, Any, false,
                Expr(:opaque_closure_method, nothing, 0, false, lno, ci))
        end
        @assert oc_re_generated_no_partial()() === 1
        @generated function oc_re_generated_no_partial_macro()
            AT = nothing
            RT = nothing
            allow_partial = false # makes this legal to generate during pre-compile
            return Expr(:opaque_closure, AT, RT, RT, allow_partial, :(()->const_int_barrier()))
        end
        @assert oc_re_generated_no_partial_macro()() === 1
        end
        """)
    Base.compilecache(Base.PkgId("GeneratedOpaque"))
    @eval using GeneratedOpaque
    let oc = invokelatest(()->GeneratedOpaque.oc_re_generated_no_partial())
        @test oc.source.specializations.cache.max_world === typemax(UInt)
        @test oc() === 1
    end
end

# issue #62180: an opaque closure refers to native code and a world of the process that created it
precompile_test_harness("Opaque Closure instances") do load_path
    for (i, ex) in enumerate(("oc", "Ref(oc)", "[(1, oc)]"))
        write(joinpath(load_path, "OCInstance$i.jl"),
            """
            module OCInstance$i
            oc = Base.Experimental.@opaque (x::Int) -> 2x
            const value = $ex
            oc = nothing
            end
            """)
        err = IOBuffer()
        @test_throws "Failed to precompile OCInstance$i" Base.compilecache(Base.PkgId("OCInstance$i"), err, err)
        @test occursin("OpaqueClosure cannot be serialized", String(take!(err)))
    end
    # places for one that are empty are no problem
    write(joinpath(load_path, "OCUnset.jl"),
        """
        module OCUnset
        mutable struct Lazy{T}
            oc::T
            Lazy{T}() where {T} = new{T}()
        end
        new_oc() = Base.Experimental.@opaque (x::Int) -> 2x
        const lazy = Lazy{typeof(new_oc())}()
        const cache = Dict(1 => new_oc())
        empty!(cache)
        end
        """)
    Base.compilecache(Base.PkgId("OCUnset"))
    M = @eval (using OCUnset; OCUnset)
    invokelatest() do
        @test !isdefined(M.lazy, :oc)
        M.lazy.oc = M.cache[1] = M.new_oc()
        @test M.lazy.oc(2) == M.cache[1](2) == 4
    end
end

precompile_test_harness("Issue #52063") do load_path
    fname = joinpath(load_path, "i_do_not_exist.jl")
    @test try
        include_dependency(fname); false
    catch e
        @test e isa SystemError
        @test e.prefix == "opening file or folder $(repr(fname))"
        @test e.errnum == Libc.ENOENT
        true
    end
    touch(fname)
    @test include_dependency(fname) === nothing
    not_in_dir = joinpath(fname, "file")
    @test try
        include_dependency(not_in_dir); false
    catch e
        @test e isa SystemError
        @test e.prefix == "opening file or folder $(repr(not_in_dir))"
        @test e.errnum == (Sys.iswindows() ? Libc.ENOENT : Libc.ENOTDIR)
        true
    end
    chmod(fname, 0x000)
    @test try
        include_dependency(fname); false
    catch e
        @test e isa SystemError
        @test e.prefix == "opening file or folder $(repr(fname))"
        @test e.errnum == Libc.EACCES
        true
    end skip = (Sys.isunix() && Libc.geteuid() == 0)
    dir = mktempdir() do dir
        @test include_dependency(dir) === nothing
        chmod(dir, 0x000)
        @test try
             include_dependency(dir); false
        catch e
            @test e isa SystemError
            @test e.prefix == "opening file or folder $(repr(dir))"
            @test e.errnum == Libc.EACCES
            true
        end skip = (Sys.isunix() && Libc.geteuid() == 0)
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

# a directory dependency whose size changes while its listing does not (ext4 never shrinks a directory)
precompile_test_harness("directory include_dependency size") do load_path
    data = joinpath(load_path, "DirDepData")
    mkpath(data)
    touch(joinpath(data, "a"))
    pkgfile = joinpath(load_path, "DirDep.jl")
    write(pkgfile, """
        module DirDep
        include_dependency(joinpath(@__DIR__, "DirDepData"))
        end
        """)
    cachefile, _ = Base.compilecache(Base.PkgId("DirDep"))
    for i in 1:300
        touch(joinpath(data, "file_with_a_rather_long_name_$i"))
    end
    for i in 1:300
        rm(joinpath(data, "file_with_a_rather_long_name_$i"))
    end
    @test Base.stale_cachefile(pkgfile, cachefile) !== true
    touch(joinpath(data, "b"))
    reasons = Dict{Symbol,Int}()
    @test Base.stale_cachefile(pkgfile, cachefile; reasons) === true
    @test reasons == Dict(:content_changed => 1)
end

precompile_test_harness("Binding Unique") do load_path
    write(joinpath(load_path, "UniqueBinding1.jl"),
        """
        module UniqueBinding1
            export x
            global x = 1
        end
        """)
    write(joinpath(load_path, "UniqueBinding2.jl"),
        """
        module UniqueBinding2
            using UniqueBinding1
            const thebinding = ccall(:jl_get_module_binding, Ref{Core.Binding}, (Any, Any, Cint), UniqueBinding1, :x, true)
            const thebinding2 = ccall(:jl_get_module_binding, Ref{Core.Binding}, (Any, Any, Cint), @__MODULE__, :thebinding, true)
        end
        """)

    @eval using UniqueBinding1
    @eval using UniqueBinding2
    invokelatest() do
        @test UniqueBinding2.thebinding === ccall(:jl_get_module_binding, Ref{Core.Binding}, (Any, Any, Cint), UniqueBinding1, :x, true)
        @test UniqueBinding2.thebinding2 === ccall(:jl_get_module_binding, Ref{Core.Binding}, (Any, Any, Cint), UniqueBinding2, :thebinding, true)
    end
end

# A WeakRef from a package image must be cleared once its value is dead
precompile_test_harness("Image WeakRef") do load_path
    write(joinpath(load_path, "ImageWeakRef.jl"),
        """
        module ImageWeakRef
            mutable struct Box; x::Int; end
            const W = WeakRef(nothing)
            const held = Ref{Any}(nothing)
            @noinline set!() = (W.value = Box(1); nothing)
            @noinline sethold!() = (W.value = held[] = Box(2); nothing)
            @noinline cleared() = W.value === nothing
            @noinline holds() = W.value === held[]
        end
        """)
    @eval using ImageWeakRef
    invokelatest() do
        ImageWeakRef.set!()
        GC.gc(true)
        @test ImageWeakRef.cleared() skip=!Base.USING_STOCK_GC
        ImageWeakRef.sethold!()
        GC.gc(false); GC.gc(true); GC.gc(false)
        @test ImageWeakRef.holds()
        ImageWeakRef.held[] = nothing
        GC.gc(true); GC.gc(true)
        @test ImageWeakRef.cleared() skip=!Base.USING_STOCK_GC
    end
end

# An object of a package image is never freed, and must keep alive what it refers to even
# once nothing refers to it: an image that is loaded later can still refer to it, by its
# address in the first image. (This is why such an object retains memory: issue #65162.)
precompile_test_harness("Image object revived by a later image") do load_path
    write(joinpath(load_path, "ImageRevivedA.jl"),
        """
        module ImageRevivedA
            mutable struct Node
                next::Any
            end
            mutable struct Payload
                v::Vector{Int}
            end
            const holder = Ref{Any}(Node(nothing))
            # store a new object in the `Node` of the image, then drop the node
            @noinline function drop!()
                node = holder[]::Node
                node.next = Payload(collect(1:100))
                holder[] = nothing
                return WeakRef(node.next)
            end
        end
        """)
    write(joinpath(load_path, "ImageRevivedB.jl"),
        """
        module ImageRevivedB
            using ImageRevivedA
            # while this is precompiled, the other image still holds its `Node`
            const kept = ImageRevivedA.holder[]::ImageRevivedA.Node
            @noinline getnext() = kept.next
        end
        """)
    @eval using ImageRevivedA
    payload, junk = invokelatest() do
        payload = ImageRevivedA.drop!()
        GC.gc(true); GC.gc(true)
        junk = [ImageRevivedA.Payload([i]) for i in 1:100_000] # reuse what was freed, if anything
        GC.gc(true); GC.gc(true)
        payload, junk
    end
    # MMTk does not treat image objects as permalloc'd, so it frees the payload
    # (but this is a bug, since semantically it should be immortal)
    @test payload.value !== nothing broken=!Base.USING_STOCK_GC
    if Base.USING_STOCK_GC # otherwise this reads freed memory
        @eval using ImageRevivedB
        invokelatest() do
            @test ImageRevivedA.holder[] === nothing
            next = ImageRevivedB.getnext()
            @test next === payload.value
            @test sum((next::ImageRevivedA.Payload).v) == 5050
            @test length(junk) == 100_000
        end
    end
end

precompile_test_harness("Detecting importing outside of a package module") do load_path
    io = IOBuffer()
    write(joinpath(load_path, "ImportBeforeMod.jl"),
    """
    import Printf
    module ImportBeforeMod
    end #module
    """)
    @test_throws r"Failed to precompile ImportBeforeMod" Base.compilecache(Base.identify_package("ImportBeforeMod"), io, io)
    @test occursin(
        "`using/import Printf` outside of a Module detected. Importing a package outside of a module is not allowed during package precompilation.",
        String(take!(io)))


    write(joinpath(load_path, "HarmlessComments.jl"),
    """
    # import Printf
    #=
    import Printf
    =#
    module HarmlessComments
    end #module
    # import Printf
    #=
    import Printf
    =#
    """)
    Base.compilecache(Base.identify_package("HarmlessComments"))


    write(joinpath(load_path, "ImportAfterMod.jl"), """
    module ImportAfterMod
    end #module
    import Printf
    """)
    @test_throws r"Failed to precompile ImportAfterMod" Base.compilecache(Base.identify_package("ImportAfterMod"), io, io)
    @test occursin(
        "`using/import Printf` outside of a Module detected. Importing a package outside of a module is not allowed during package precompilation.",
        String(take!(io)))
end

precompile_test_harness("No package module") do load_path
    io = IOBuffer()
    write(joinpath(load_path, "NoModule.jl"),
    """
    1
    """)
    @test_throws r"Failed to precompile NoModule" Base.compilecache(Base.identify_package("NoModule"), io, io)
    @test occursin(
        "package `NoModule` did not define the expected module `NoModule`, check for typos in package module name",
        String(take!(io)))


    write(joinpath(load_path, "WrongModuleName.jl"),
    """
    module DifferentName
    x = 1
    end #module
    """)
    @test_throws r"Failed to precompile WrongModuleName" Base.compilecache(Base.identify_package("WrongModuleName"), io, io)
    @test occursin(
        "package `WrongModuleName` did not define the expected module `WrongModuleName`, check for typos in package module name",
        String(take!(io)))


    write(joinpath(load_path, "NoModuleWithImport.jl"), """
    import Printf
    """)
    @test_throws r"Failed to precompile NoModuleWithImport" Base.compilecache(Base.identify_package("NoModuleWithImport"), io, io)
    @test occursin(
        "`using/import Printf` outside of a Module detected. Importing a package outside of a module is not allowed during package precompilation.",
        String(take!(io)))

    write(joinpath(load_path, "RequireStdlibInPackage.jl"), """
    module RequireStdlibInPackage
    Base.require_stdlib(Base.PkgId(Base.UUID("de0858da-6303-5e67-8744-51eddeeeb8d7"), "Printf"))
    end
    """)
    @test_throws r"Failed to precompile RequireStdlibInPackage" Base.compilecache(Base.identify_package("RequireStdlibInPackage"), io, io)
    @test occursin("package code should instead use it directly from that stdlib", String(take!(io)))

    # a module with the wrong name can't load the dependencies of the package (issue #50952)
    mkpath(joinpath(load_path, "WrongNameWithImport", "src"))
    write(joinpath(load_path, "WrongNameWithImport", "Project.toml"), """
    name = "WrongNameWithImport"
    uuid = "c5e8c0f2-5d0a-4e0c-9b57-3c1d0c7d1f7e"
    [deps]
    Printf = "de0858da-6303-5e67-8744-51eddeeeb8d7"
    """)
    entryfile = joinpath(load_path, "WrongNameWithImport", "src", "WrongNameWithImport.jl")
    message = "package `WrongNameWithImport` is expected to load its dependencies in the module `WrongNameWithImport`"
    write(entryfile, """
    module DifferentName
    import Printf
    end
    """)
    pkg = Base.identify_package("WrongNameWithImport")
    @test_throws r"Failed to precompile WrongNameWithImport" Base.compilecache(pkg, io, io)
    err = String(take!(io))
    @test occursin("Cannot load (`using/import`) module Printf into module DifferentName\n", err)
    @test occursin(message, err)
    @test !occursin("in its dependencies", err)
    # without precompilation, and in a submodule
    write(entryfile, """
    __precompile__(false)
    module DifferentName
    module Submodule
    import Printf
    end
    end
    """)
    @test_throws message Base.require(pkg)
    # outside of a module
    write(entryfile, """
    __precompile__(false)
    import Printf
    """)
    @test_throws message Base.require(pkg)
    # here the dependency is missing whatever the name of the module is
    write(entryfile, """
    module DifferentName
    import NotADependency
    end
    """)
    @test_throws r"Failed to precompile WrongNameWithImport" Base.compilecache(pkg, io, io)
    @test occursin("because package WrongNameWithImport does not have NotADependency in its dependencies", String(take!(io)))
end

# If LLVM reports an error, the code it generated must not get into a package image.
if Base.JLOptions().use_pkgimages == 1
    precompile_test_harness("Errors from LLVM code generation") do load_path
        io = IOBuffer()
        write(joinpath(load_path, "LLVMErrorInImage.jl"),
            """
            module LLVMErrorInImage
            f() = Base.llvmcall((\"""
                define i32 @entry() alwaysinline {
                    %r = call i32 asm "", "={nosuchreg}"()
                    ret i32 %r
                }\""", "entry"), Int32, Tuple{})
            precompile(f, ())
            end
            """)
        @test_throws r"Failed to precompile LLVMErrorInImage" Base.compilecache(Base.identify_package("LLVMErrorInImage"), io, io)
        err = String(take!(io))
        @test occursin(r"error: .*nosuchreg", err)
        @test occursin("LLVM reported errors", err)
    end
end

precompile_test_harness("Constprop CodeInstance invalidation") do load_path
    write(joinpath(load_path, "DefineTheMethod.jl"),
        """
        module DefineTheMethod
            export the_method
            the_method_val(::Val{x}) where {x} = x
            the_method_val(::Val{1}) = 0xdeadbeef
            the_method_val(::Val{2}) = 2
            the_method_val(::Val{3}) = 3
            the_method_val(::Val{4}) = 4
            the_method_val(::Val{5}) = 5
            Base.@constprop :aggressive the_method(x) = the_method_val(Val{x}())
            the_method(2)
        end
        """)
    Base.compilecache(Base.PkgId("DefineTheMethod"))
    write(joinpath(load_path, "CallTheMethod.jl"),
        """
        module CallTheMethod
            using DefineTheMethod
            call_the_method() = the_method(1)
            call_the_method()
        end
        """)
    Base.compilecache(Base.PkgId("CallTheMethod"))
    @eval using DefineTheMethod
    @eval using CallTheMethod
    @eval DefineTheMethod.the_method_val(::Val{1}) = Int(0)
    invokelatest() do
        @test Int(0) == CallTheMethod.call_the_method()
    end
end

precompile_test_harness("Invalidation through a cached recursion cycle") do load_path
    write(joinpath(load_path, "CycleUp.jl"),
        """
        module CycleUp
            struct Thing
                payload::Any
            end
            describe(x) = 1
            inner(t::Thing) = describe(t.payload)
            function f(t::Thing; flag = false)
                t.payload isa Thing && return f(t.payload; flag = flag)
                return inner(t)
            end
        end
        """)
    write(joinpath(load_path, "CycleMid.jl"),
        """
        module CycleMid
            using CycleUp
            go(t::CycleUp.Thing, @nospecialize(flag)) = CycleUp.f(t; flag = flag)
            ccall(:jl_tag_newly_inferred_enable, Cvoid, ())
            go(CycleUp.Thing(CycleUp.Thing(1)), Base.inferencebarrier(false))
            ccall(:jl_tag_newly_inferred_disable, Cvoid, ())
        end
        """)
    Base.compilecache(Base.PkgId("CycleMid"))
    @eval using CycleUp, CycleMid
    @eval begin
        struct CycleB2 end
        CycleUp.describe(::CycleB2) = "three"
        cycle_loose(t, @nospecialize(flag)) = CycleUp.f(t; flag = flag)
    end
    invokelatest() do
        @test Base.infer_return_type(cycle_loose, (CycleUp.Thing, Any)) == Union{Int, String}
        @test cycle_loose(CycleUp.Thing(CycleB2()), Base.inferencebarrier(false)) == "three"
    end
end

# Caches written without native code keep the same inferred code as those with it (#63752)
precompile_test_harness("inferred code without pkgimages") do load_path
    write(joinpath(load_path, "InferredCache63752.jl"),
        """
        module InferredCache63752
        struct T; x::Int; end
        Base.:+(a::T, b::T) = T(a.x + b.x)
        @noinline own(x) = sum(abs2, [x, x + 1])
        # runtime-dispatched call into Base
        findT(x, list) = findfirst(==(Base.inferencebarrier(x)), Base.inferencebarrier(list))
        findT(T(2), [T(1), T(2)])
        # explicit directives for an external method and an own method
        precompile(sum, (Vector{T},))
        precompile(own, (Int,))
        end
        """)
    testcode = """
        insert!(LOAD_PATH, 1, $(repr(load_path)))
        insert!(DEPOT_PATH, 1, $(repr(load_path)))
        using InferredCache63752
        const T = InferredCache63752.T
        function usable(ci)
            ci.max_world == typemax(UInt) || return false
            ci.invoke != C_NULL && return true
            inferred = @atomic :monotonic ci.inferred
            return inferred isa String || inferred isa Core.CodeInfo
        end
        function cached(f, A)
            for m in methods(f), mi in Base.specializations(m)
                A in mi.specTypes.parameters || continue
                isdefined(mi, :cache) || continue
                ci = mi.cache
                while true
                    usable(ci) && return true
                    isdefined(ci, :next) || break
                    ci = ci.next
                end
            end
            return false
        end
        (cached(findfirst, Vector{T}), cached(sum, Vector{T}), cached(InferredCache63752.own, Int))
    """
    for pkgimages in ("yes", "no")
        @test readchomp(`$(Base.julia_cmd()) --startup-file=no --pkgimages=$pkgimages -E $(testcode)`) == "(true, true, true)"
    end
end

# Each part of an image has a copy of the operators of `@atomic`, so that it can inline them, but
# only one part can define the slot with the address of the version for the CPU
if Base.JLOptions().use_pkgimages == 1
    precompile_test_harness("Atomic operators in images in several parts for several CPU targets") do load_path
        write(joinpath(load_path, "AtomicOpParts.jl"),
            raw"""
            module AtomicOpParts
            using Base.Cartesian: @nexprs
            mutable struct A
                @atomic x::Int64
            end
            function op(x, y) # has a loop, so it is also cloned for the target without `clone_all`
                for _ in 1:3
                    x = 3x + y
                end
                return x
            end
            f(a, y) = @atomic a.x op y
            g(a, y) = @atomic a.x op y
            precompile(f, (A, Int64))
            precompile(g, (A, Int64))
            for i in 1:80 # enough code for two parts
                h = Symbol(:h, i)
                @eval function $h(s)
                    for _ in 1:3
                        @nexprs 50 j -> s = (s * $i) ⊻ j
                    end
                    return s
                end
                @eval precompile($h, (Int64,))
            end
            end
            """)
        withenv("JULIA_CPU_TARGET" => "native;native,clone_all;native,base(1)",
                "JULIA_IMAGE_THREADS" => "2") do
            Base.compilecache(Base.PkgId("AtomicOpParts"))
        end
        M = @eval (using AtomicOpParts; AtomicOpParts)
        invokelatest() do
            a = M.A(1)
            @test M.f(a, Int64(2)) === (Int64(1) => Int64(53))
            @test M.g(a, Int64(2)) === (Int64(53) => Int64(1457))
        end
    end
end

precompile_test_harness("llvmcall validation") do load_path
    write(joinpath(load_path, "LLVMCall.jl"),
        """
        module LLVMCall
        using Base: llvmcall
        @noinline do_llvmcall() = llvmcall("ret i32 0", UInt32, Tuple{})
        do_llvmcall2() = do_llvmcall()
        do_llvmcall2()
        # package images can't share a global that an `llvmcall` defines
        shared_global() = llvmcall((\"\"\"
            @shared = global i32 0
            define i32 @entry() {
                %v = load i32, ptr @shared
                ret i32 %v
            }\"\"\", "entry"), UInt32, Tuple{})
        precompile(shared_global, ())
        end
        """)
    # Also test with --pkgimages=no
    testcode = """
        insert!(LOAD_PATH, 1, $(repr(load_path)))
        insert!(DEPOT_PATH, 1, $(repr(load_path)))
        using LLVMCall
        LLVMCall.do_llvmcall2()
    """
    @test readchomp(`$(Base.julia_cmd()) --startup-file=no --pkgimages=no -E $(testcode)`) == repr(UInt32(0))
    # Now the regular way
    @eval using LLVMCall
    invokelatest() do
        @test LLVMCall.do_llvmcall2() == UInt32(0)
        @test_throws "must have internal or private linkage" LLVMCall.shared_global()
        @test first(methods(LLVMCall.do_llvmcall)).specializations.cache.max_world === typemax(UInt)
    end
end

precompile_test_harness("llvmcall 3-tuple global relocations") do load_path
    al = sizeof(Ptr{Cvoid})
    write(joinpath(load_path, "LLVMCallReloc.jl"),
        """
        module LLVMCallReloc
        using Base: llvmcall

        struct CustomType
            x::Int
        end

        const MY_REF = Ref(123)
        const MY_BITS = (987654, 321)
        const MY_SYM = :llvmcall_precompile_sym
        const MY_BINDING = convert(Core.Binding, GlobalRef(@__MODULE__, :MY_REF))

        const LOAD_IR = \"\"\"
            @llvmcall_jl_global_0 = external global ptr
            define ptr addrspace(10) @entry() {
                %v = load ptr addrspace(10), ptr @llvmcall_jl_global_0, align $al
                ret ptr addrspace(10) %v
            }
        \"\"\"

        @noinline get_ref() = llvmcall((LOAD_IR, "entry", (MY_REF,)), Any, Tuple{})
        @noinline get_bits() = llvmcall((LOAD_IR, "entry", (MY_BITS,)), Any, Tuple{})
        @noinline get_smalltag() = llvmcall((LOAD_IR, "entry", (Int64,)), Any, Tuple{})
        @noinline get_custom_type() = llvmcall((LOAD_IR, "entry", (CustomType,)), Any, Tuple{})
        @noinline get_sym() = llvmcall((LOAD_IR, "entry", (MY_SYM,)), Any, Tuple{})
        @noinline get_nothing() = llvmcall((LOAD_IR, "entry", (nothing,)), Any, Tuple{})
        @noinline get_binding() = llvmcall((LOAD_IR, "entry", (MY_BINDING,)), Any, Tuple{})

        @noinline function check_all()
            return (
                get_ref() === MY_REF,
                get_bits() === MY_BITS,
                get_smalltag() === Int64,
                get_custom_type() === CustomType,
                get_sym() === MY_SYM,
                get_nothing() === nothing,
                get_binding() === MY_BINDING,
            )
        end

        check_all()
        end
        """)
    testcode = """
        insert!(LOAD_PATH, 1, $(repr(load_path)))
        insert!(DEPOT_PATH, 1, $(repr(load_path)))
        using LLVMCallReloc
        LLVMCallReloc.check_all()
    """
    for pkgimages in ("yes", "no")
        @test readchomp(`$(Base.julia_cmd()) --startup-file=no --pkgimages=$pkgimages -E $(testcode)`) ==
              "(true, true, true, true, true, true, true)"
    end
end

precompile_test_harness("inlined frames of code compiled after loading") do load_path
    write(joinpath(load_path, "InlinedFrames.jl"),
        """
        module InlinedFrames
        @noinline inner() = backtrace()
        @inline middle() = inner()
        @noinline outer() = middle()
        outer()
        end
        """)
    # Without native code in the cache, `outer` is compiled from re-inferred source
    testcode = """
        insert!(LOAD_PATH, 1, $(repr(load_path)))
        insert!(DEPOT_PATH, 1, $(repr(load_path)))
        using InlinedFrames
        st = stacktrace(InlinedFrames.outer())
        any(fr -> fr.func === :middle && fr.inlined && basename(String(fr.file)) == "InlinedFrames.jl", st)
    """
    @test readchomp(`$(Base.julia_cmd()) --startup-file=no --pkgimages=no -E $(testcode)`) == "true"
end

precompile_test_harness("line numbers of code inferred again for the image") do load_path
    write(joinpath(load_path, "InferredAgain.jl"),
        """
        module InferredAgain
        g(n) = n <= 0 ? 0 : f(n - 1)
        @noinline function f(n)
            x = g(n - 1) + g(n - 2) + g(n - 3)
            n == 0 && error("stop") # line 5
            return x
        end
        # Infer `f` as part of a cycle, where `g` is not inlined into it, and compile that
        Base.infer_return_type(g, (Int,))
        f(1)
        # Drop its source, as loading it from an image does. The code of this image is then
        # from another inference, which inlines `g`
        let ci = Base.method_instance(f, (Int,)).cache
            @atomic :release ci.inferred = nothing
        end
        end
        """)
    testcode = """
        insert!(LOAD_PATH, 1, $(repr(load_path)))
        insert!(DEPOT_PATH, 1, $(repr(load_path)))
        using InferredAgain
        st = try InferredAgain.f(0) catch; stacktrace(catch_backtrace()) end
        only(fr.line for fr in st if fr.func === :f)
    """
    @test readchomp(`$(Base.julia_cmd()) --startup-file=no --pkgimages=yes -E $(testcode)`) == "5"
end

precompile_test_harness("BindingReplaceDisallow") do load_path
    write(joinpath(load_path, "BindingReplaceDisallow.jl"),
        """
        module BindingReplaceDisallow
        const sinreplace = try
            eval(Expr(:block,
                Expr(:const, GlobalRef(Base, :sin), 1),
                nothing))
        catch ex
            ex isa ErrorException || rethrow()
            ex
        end
        end
        """)
    ji, ofile = Base.compilecache(Base.PkgId("BindingReplaceDisallow"))
    @eval using BindingReplaceDisallow
    invokelatest() do
        @test BindingReplaceDisallow.sinreplace.msg == "Creating a new global in closed module `Base` (`sin`) breaks incremental compilation because the side effects will not be permanent."
    end
end

# Like method overwriting, redefining a constant is not permitted during precompilation
# (#65562), but explicitly deleting its binding first is
precompile_test_harness("ConstRedefineDisallow") do load_path
    write(joinpath(load_path, "ConstRedefineDisallow.jl"),
        """
        module ConstRedefineDisallow
            macro caught(ex)
                quote
                    try
                        Core.eval(@__MODULE__, \$(QuoteNode(ex)))
                    catch e
                        e isa Core.PrecompilableError || rethrow()
                        e
                    end
                end
            end
            const x = 1
            const x_redefined = @caught const x = 2
            module Sub
                f() = sin
            end
            const Sub_redefined = @caught module Sub end
            const Sub_replaced = @caught const Sub = 1
            # Definitions that do not change the value are fine
            const x = 1
            Core.declare_const(@__MODULE__, :y)
            const y = 3
            export Sub
            # Deleting the binding explicitly allows defining the name again
            module Del
                const x = 1
            end
            const OldDel = Del
            Base.delete_binding(@__MODULE__, :Del)
            module Del
                const x = 2
            end
        end
        """)
    err = IOBuffer()
    Base.compilecache(Base.PkgId("ConstRedefineDisallow"), err)
    errs = String(take!(err))
    @test count("ERROR: Redefinition of constant `ConstRedefineDisallow.x` is not permitted", errs) == 1
    @test count("ERROR: Redefinition of constant `ConstRedefineDisallow.Sub` is not permitted", errs) == 2
    @eval using ConstRedefineDisallow
    invokelatest() do
        M = ConstRedefineDisallow
        @test M.x_redefined isa Core.PrecompilableError
        @test M.Sub_redefined isa Core.PrecompilableError
        @test M.Sub_replaced isa Core.PrecompilableError
        @test M.x == 1
        @test M.y == 3
        @test M.Sub isa Module && parentmodule(M.Sub) === M
        @test M.Sub.f() === sin
        @test Base.isexported(M, :Sub)
        @test M.OldDel.x == 1
        @test M.Del.x == 2
    end

    # Uncaught, the package is not precompiled, as with `__precompile__(false)`
    write(joinpath(load_path, "ConstRedefineUncaught.jl"),
        """
        module ConstRedefineUncaught
            module Sub
                g() = sin
            end
            module Sub
            end
        end
        """)
    @test Base.compilecache(Base.PkgId("ConstRedefineUncaught"), err) isa Base.PrecompilableError
    @test occursin("ERROR: Redefinition of constant `ConstRedefineUncaught.Sub` is not permitted", String(take!(err)))
end

precompile_test_harness("MainImportDisallow") do load_path
    write(joinpath(load_path, "MainImportDisallow.jl"),
        """
        module MainImportDisallow
            const importvar = try
                import Base.Main: cant_get_at_me
            catch ex
                ex isa ErrorException || rethrow()
                ex
            end
            const usingmain = try
                using Base.Main
            catch ex
                ex isa ErrorException || rethrow()
                ex
            end
            # Import `Main` is permitted, because it does not look at bindings inside `Main`
            import Base.Main
        end
        """)
    ji, ofile = Base.compilecache(Base.PkgId("MainImportDisallow"))
    @eval using MainImportDisallow
    invokelatest() do
        @test MainImportDisallow.importvar.msg == "Any `import` or `using` from `Main` is prohibited during incremental compilation."
        @test MainImportDisallow.usingmain.msg == "Any `import` or `using` from `Main` is prohibited during incremental compilation."
    end
end

precompile_test_harness("Package top-level load itself") do load_path
    write(joinpath(load_path, "UsingSelf.jl"),
        """
        __precompile__(false)
        module UsingSelf
        using UsingSelf
        x = 3
        end
          """)
    @eval using UsingSelf
    invokelatest() do
        @test UsingSelf.x == 3
    end
end

precompile_test_harness("Package precompilation works without manifest") do load_path
    pkg_dir = joinpath(load_path, "TestPkgNoManifest")
    mkpath(pkg_dir)

    # Create Project.toml with stdlib dependencies
    write(joinpath(pkg_dir, "Project.toml"), """
        name = "TestPkgNoManifest"
        uuid = "f47a8e44-5f82-4c5c-9076-4b4e8b7e8e8e"
        version = "0.1.0"

        [deps]
        Test = "8dfed614-e22c-5e08-85e1-65c5234f0b40"
        Random = "9a3f8284-a2c9-5f02-9a11-845980a1fd5c"
        """)

    # Create src directory and main module file
    src_dir = joinpath(pkg_dir, "src")
    mkpath(src_dir)
    write(joinpath(src_dir, "TestPkgNoManifest.jl"), """
        module TestPkgNoManifest
        end
        """)

    old_active_project = Base.active_project()
    try
        # Activate the new package environment
        Base.set_active_project(joinpath(pkg_dir, "Project.toml"))

        # Ensure there's no manifest file (this is the key to the test)
        manifest_path = joinpath(pkg_dir, "Manifest.toml")
        isfile(manifest_path) && rm(manifest_path)

        # This should work without errors - precompiling a package with no manifest
        @eval using TestPkgNoManifest
    finally
        # Restore original load path and active project
        Base.set_active_project(old_active_project)
    end
end

# Verify that inference / caching was not performed for any macros in the sysimage
let m = only(methods(Base.var"@lazy_str"))
    for mi in Base.specializations(m)
        isdefined(mi, :cache) || continue
        ci = mi.cache
        @test !isdefined(ci, :inferred)
        @test !isdefined(ci, :next)
    end
end

# Issue #58841 - make sure we don't accidentally throw away code for inference
let io = IOBuffer()
    run(pipeline(`$(Base.julia_cmd()) --startup-file=no --trace-compile=stderr -e 'f() = sin(1.) == 0. ? 1 : 0; exit(f())'`, stderr=io))
    @test isempty(String(take!(io)))
end

# Test --compiled-modules=strict in precompilepkgs
@testset "compiled-modules=strict with dependencies" begin
    mkdepottempdir() do depot
        # Create three packages: one that fails to precompile, one that loads it, one that doesn't,
        # plus a package that triggers an extension of the failing one and a non-project package
        # between the failing one and the one that loads it
        project_path = joinpath(depot, "testenv")
        mkpath(project_path)

        # Create FailPkg - a package that can't be precompiled
        fail_pkg_path = joinpath(depot, "dev", "FailPkg")
        mkpath(joinpath(fail_pkg_path, "src"))
        mkpath(joinpath(fail_pkg_path, "ext"))
        write(joinpath(fail_pkg_path, "Project.toml"),
              """
              name = "FailPkg"
              uuid = "10000000-0000-0000-0000-000000000001"
              version = "0.1.0"

              [weakdeps]
              TriggerPkg = "40000000-0000-0000-0000-000000000004"

              [extensions]
              FailPkgTriggerExt = "TriggerPkg"
              """)
        write(joinpath(fail_pkg_path, "src", "FailPkg.jl"),
              """
              module FailPkg
              print("Now FailPkg is running.\n")
              error("expected fail")
              end
              """)
        write(joinpath(fail_pkg_path, "ext", "FailPkgTriggerExt.jl"),
              """
              module FailPkgTriggerExt
              print("Now FailPkgTriggerExt is running.\n")
              end
              """)

        # Create TriggerPkg - has no dependencies, triggers FailPkg's extension
        trigger_pkg_path = joinpath(depot, "dev", "TriggerPkg")
        mkpath(joinpath(trigger_pkg_path, "src"))
        write(joinpath(trigger_pkg_path, "Project.toml"),
              """
              name = "TriggerPkg"
              uuid = "40000000-0000-0000-0000-000000000004"
              version = "0.1.0"
              """)
        write(joinpath(trigger_pkg_path, "src", "TriggerPkg.jl"),
              """
              module TriggerPkg
              print("Now TriggerPkg is running.\n")
              end
              """)

        # Create MidPkg - not a project dep, depends on FailPkg but doesn't load it
        mid_pkg_path = joinpath(depot, "dev", "MidPkg")
        mkpath(joinpath(mid_pkg_path, "src"))
        write(joinpath(mid_pkg_path, "Project.toml"),
              """
              name = "MidPkg"
              uuid = "50000000-0000-0000-0000-000000000005"
              version = "0.1.0"

              [deps]
              FailPkg = "10000000-0000-0000-0000-000000000001"
              """)
        write(joinpath(mid_pkg_path, "src", "MidPkg.jl"),
              """
              module MidPkg
              print("Now MidPkg is running.\n")
              end
              """)

        # Create LoadsFailPkg - depends on and loads FailPkg (should fail with strict)
        loads_pkg_path = joinpath(depot, "dev", "LoadsFailPkg")
        mkpath(joinpath(loads_pkg_path, "src"))
        write(joinpath(loads_pkg_path, "Project.toml"),
              """
              name = "LoadsFailPkg"
              uuid = "20000000-0000-0000-0000-000000000002"
              version = "0.1.0"

              [deps]
              FailPkg = "10000000-0000-0000-0000-000000000001"
              MidPkg = "50000000-0000-0000-0000-000000000005"
              """)
        write(joinpath(loads_pkg_path, "src", "LoadsFailPkg.jl"),
              """
              module LoadsFailPkg
              print("Now LoadsFailPkg is running.\n")
              import FailPkg
              print("unreachable\n")
              end
              """)

        # Create DependsOnly - depends on FailPkg but doesn't load it (should succeed)
        depends_pkg_path = joinpath(depot, "dev", "DependsOnly")
        mkpath(joinpath(depends_pkg_path, "src"))
        write(joinpath(depends_pkg_path, "Project.toml"),
              """
              name = "DependsOnly"
              uuid = "30000000-0000-0000-0000-000000000003"
              version = "0.1.0"

              [deps]
              FailPkg = "10000000-0000-0000-0000-000000000001"
              """)
        write(joinpath(depends_pkg_path, "src", "DependsOnly.jl"),
              """
              module DependsOnly
              # Has FailPkg as a dependency but doesn't load it
              print("Now DependsOnly is running.\n")
              end
              """)

        # Create main project with all packages
        write(joinpath(project_path, "Project.toml"),
              """
              [deps]
              LoadsFailPkg = "20000000-0000-0000-0000-000000000002"
              DependsOnly = "30000000-0000-0000-0000-000000000003"
              TriggerPkg = "40000000-0000-0000-0000-000000000004"
              """)
        write(joinpath(project_path, "Manifest.toml"),
              """
              julia_version = "1.13.0"
              manifest_format = "2.0"

              [[DependsOnly]]
              deps = ["FailPkg"]
              uuid = "30000000-0000-0000-0000-000000000003"
              version = "0.1.0"

              [[FailPkg]]
              uuid = "10000000-0000-0000-0000-000000000001"
              version = "0.1.0"

              [[LoadsFailPkg]]
              deps = ["FailPkg", "MidPkg"]
              uuid = "20000000-0000-0000-0000-000000000002"
              version = "0.1.0"

              [[deps.DependsOnly]]
              deps = ["FailPkg"]
              path = "../dev/DependsOnly/"
              uuid = "30000000-0000-0000-0000-000000000003"
              version = "0.1.0"

              [[deps.FailPkg]]
              weakdeps = ["TriggerPkg"]
              path = "../dev/FailPkg/"
              uuid = "10000000-0000-0000-0000-000000000001"
              version = "0.1.0"

                  [deps.FailPkg.extensions]
                  FailPkgTriggerExt = "TriggerPkg"

              [[deps.LoadsFailPkg]]
              deps = ["FailPkg", "MidPkg"]
              path = "../dev/LoadsFailPkg/"
              uuid = "20000000-0000-0000-0000-000000000002"
              version = "0.1.0"

              [[deps.MidPkg]]
              deps = ["FailPkg"]
              path = "../dev/MidPkg/"
              uuid = "50000000-0000-0000-0000-000000000005"
              version = "0.1.0"

              [[deps.TriggerPkg]]
              path = "../dev/TriggerPkg/"
              uuid = "40000000-0000-0000-0000-000000000004"
              version = "0.1.0"
              """)

        # Call precompilepkgs with output redirected to a file
        Skipped_output = joinpath(depot, "Skipped_output.txt")
        LoadsFailPkg_output = joinpath(depot, "LoadsFailPkg_output.txt")
        NoskipExt_output = joinpath(depot, "NoskipExt_output.txt")
        DependsOnly_output = joinpath(depot, "DependsOnly_output.txt")
        Fresh_output = joinpath(depot, "Fresh_output.txt")
        Forced_output = joinpath(depot, "Forced_output.txt")
        original_depot_path = copy(Base.DEPOT_PATH)
        old_proj = Base.active_project()
        try
            push!(empty!(DEPOT_PATH), depot)
            Base.set_active_project(project_path)
            precompile_capture(file, pkgs; kwargs...) = open(file, "w") do io
                try
                    Base.Precompilation.precompilepkgs(pkgs isa String ? [pkgs] : pkgs; io, fancyprint=true, kwargs...)
                catch ex
                    ex isa Base.Precompilation.PkgPrecompileError || rethrow()
                    ex
                end
            end
            # By default a package whose dependency failed is skipped, not attempted. Only skipped
            # project deps are named: MidPkg is implied by LoadsFailPkg, and FailPkg's extension
            # is skipped too but not reported, as its parent failing implies it.
            skipped = precompile_capture(Skipped_output, ["LoadsFailPkg", "TriggerPkg"])
            @test skipped isa Base.Precompilation.PkgPrecompileError
            @test occursin("2 packages were skipped because a dependency failed to precompile, including LoadsFailPkg\n", skipped.msg)
            @test occursin("skip_dependents=false", skipped.msg)
            @test !occursin("MidPkg", skipped.msg)
            @test !occursin("FailPkgTriggerExt", skipped.msg)
            loadsfailpkg = precompile_capture(LoadsFailPkg_output, "LoadsFailPkg"; skip_dependents=false)
            @test loadsfailpkg isa Base.Precompilation.PkgPrecompileError
            @test !occursin("skipped", loadsfailpkg.msg)
            # the extension is never attempted, even when dependents are
            noskipext = precompile_capture(NoskipExt_output, ["LoadsFailPkg", "TriggerPkg"]; skip_dependents=false)
            @test noskipext isa Base.Precompilation.PkgPrecompileError
            @test !occursin("skipped", noskipext.msg)
            @test !occursin("FailPkgTriggerExt", noskipext.msg)
            dependsonly = precompile_capture(DependsOnly_output, "DependsOnly"; skip_dependents=false)
            @test dependsonly isa Vector{String} && length(dependsonly) == 1
            # A fresh cache is reused unless `force` is passed
            fresh = precompile_capture(Fresh_output, "DependsOnly"; skip_dependents=false)
            @test fresh isa Vector{String} && fresh == dependsonly
            forced = precompile_capture(Forced_output, "DependsOnly"; skip_dependents=false, force=true)
            @test forced isa Vector{String} && length(forced) == 1
        finally
            Base.set_active_project(old_proj)
            append!(empty!(DEPOT_PATH), original_depot_path)
        end

        output = read(Skipped_output, String)
        # LoadsFailPkg is skipped once FailPkg fails, so it never runs
        @test count("✗ FailPkg", output) > 0
        @test count("✗ LoadsFailPkg", output) > 0
        @test count("skipped, FailPkg failed to precompile", output) > 0
        @test count("2 skipped because a dependency failed to precompile", output) == 1
        @test count("Now FailPkg is running.", output) == 1
        @test count("Now LoadsFailPkg is running.", output) == 0
        @test count("Now TriggerPkg is running.", output) == 1
        # MidPkg is not a project dep, so it is skipped without a line of its own
        @test count("Now MidPkg is running.", output) == 0
        @test count("MidPkg", output) == 0
        # the extension of FailPkg is neither attempted nor listed
        @test count("Now FailPkgTriggerExt is running.", output) == 0
        @test count("FailPkgTriggerExt", output) == 0

        output = read(NoskipExt_output, String)
        @test count("Now LoadsFailPkg is running.", output) == 1
        @test count("Now MidPkg is running.", output) == 0 # already precompiled by the run above
        @test count("Now FailPkgTriggerExt is running.", output) == 0
        @test count("FailPkgTriggerExt", output) == 0

        output = read(LoadsFailPkg_output, String)
        # LoadsFailPkg should fail because it tries to load FailPkg with --compiled-modules=strict
        @test count("LoadError: expected fail", output) == 1
        @test count("expected fail", output) == 1
        @test count("✗ FailPkg", output) > 0
        @test count("✗ LoadsFailPkg", output) > 0
        @test count("Now FailPkg is running.", output) == 1
        @test count("Now LoadsFailPkg is running.", output) == 1
        @test count("Now MidPkg is running.", output) == 1
        @test count("DependsOnly precompiling.", output) == 0

        # DependsOnly should succeed because it doesn't actually load FailPkg
        output = read(DependsOnly_output, String)
        @test count("LoadError: expected fail", output) == 0
        @test count("expected fail", output) == 0
        @test count("✗ FailPkg", output) > 0
        @test count("Precompiling DependsOnly finished.", output) == 1
        @test count("Now FailPkg is running.", output) == 0
        @test count("Now DependsOnly is running.", output) == 1

        # nothing to do: the fresh cache is reused, so no package runs and no summary is printed
        output = read(Fresh_output, String)
        @test count("Now DependsOnly is running.", output) == 0
        @test count("successfully precompiled", output) == 0
        output = read(Forced_output, String)
        @test count("Now DependsOnly is running.", output) == 1
        @test count("1 dependency successfully precompiled", output) == 1
    end
end

# Requesting precompilation of a package that lives in the sysimage has nothing to do
# and must not error, even when it is the only dependency of the environment (#63189)
@testset "precompilepkgs on a sysimage package" begin
    mkdepottempdir() do depot
        project_path = joinpath(depot, "testenv")
        mkpath(project_path)
        sha_uuid = "ea8e919c-243c-51af-8825-aaa63cd721ce"
        @test Base.in_sysimage(Base.PkgId(Base.UUID(sha_uuid), "SHA"))
        write(joinpath(project_path, "Project.toml"), """
            [deps]
            SHA = "$sha_uuid"
            """)
        write(joinpath(project_path, "Manifest.toml"), """
            manifest_format = "2.0"

            [[deps.SHA]]
            uuid = "$sha_uuid"
            version = "1.0.0"
            """)
        original_depot_path = copy(Base.DEPOT_PATH)
        old_proj = Base.active_project()
        try
            push!(empty!(DEPOT_PATH), depot)
            Base.set_active_project(project_path)
            io = IOBuffer()
            @test Base.Precompilation.precompilepkgs(["SHA"]; io, fancyprint=false) === nothing
            @test Base.Precompilation.precompilepkgs(; io, fancyprint=false) === nothing
            @test isempty(takestring!(io))
        finally
            Base.set_active_project(old_proj)
            append!(empty!(DEPOT_PATH), original_depot_path)
        end
    end
end

@testset "ExplicitEnv of a project with only stdlibs and no manifest" begin
    mktempdir() do dir
        dates = Base.UUID("ade2ca70-3891-5945-98fb-dc099432e06a")
        printf = Base.UUID("de0858da-6303-5e67-8744-51eddeeeb8d7")
        project_file = joinpath(dir, "Project.toml")
        write(project_file, "[deps]\nDates = \"$dates\"\n")
        env = Base.Precompilation.precompile_env(project_file)
        @test env.project_deps == Dict("Dates" => dates)
        @test printf in env.deps[dates]
        @test env.lookup_strategy[dates] === nothing
        @test env.lookup_strategy[printf] === nothing

        write(project_file, "[deps]\nDates = \"$dates\"\nExample = \"7876af07-990d-54b4-ab0e-23690620f79a\"\n")
        @test isempty(Base.Precompilation.precompile_env(project_file).project_deps)

        # a project without a uuid is not a package to precompile
        write(project_file, "name = \"App\"\n[deps]\nDates = \"$dates\"\n")
        @test Base.Precompilation.precompile_env(project_file).project_deps == Dict("Dates" => dates)
    end
end

# The project lists dependencies that the manifest lacks, as after adding them without `Pkg.resolve()` (#60053)
@testset "dependencies missing from the manifest" begin
    mkdepottempdir() do depot
        root, other, notinstalled = "e2000000-0000-0000-0000-00000000000" .* ("1", "2", "3")
        dates = "ade2ca70-3891-5945-98fb-dc099432e06a"
        otherpath = mkpath(joinpath(depot, "dev", "Other"))
        mkpath(joinpath(otherpath, "src"))
        mkpath(joinpath(otherpath, "ext"))
        write(joinpath(otherpath, "Project.toml"), """
            name = "Other"
            uuid = "$other"

            [weakdeps]
            NotInstalled = "$notinstalled"

            [extensions]
            OtherExt = "NotInstalled"
            """)
        write(joinpath(otherpath, "src", "Other.jl"), "module Other end")
        write(joinpath(otherpath, "ext", "OtherExt.jl"), "module OtherExt\nusing Other, NotInstalled\nend")
        deps = """
            [deps]
            Dates = "$dates"
            NotInstalled = "$notinstalled"
            Other = "$other"
            """
        # `extra` is what the entry of `Other` has besides
        function write_env(name, project, extra="")
            dir = mkpath(joinpath(depot, name))
            write(joinpath(dir, "Project.toml"), project)
            write(joinpath(dir, "Manifest.toml"), """
                manifest_format = "2.0"

                [[deps.Other]]
                path = $(repr(otherpath))
                uuid = "$other"
                $extra
                    [deps.Other.weakdeps]
                    NotInstalled = "$notinstalled"

                    [deps.Other.extensions]
                    OtherExt = "NotInstalled"
                """)
            return dir
        end
        # The depot path lacks the caches of the standard libraries, so Dates has to be precompiled before Root.
        function run_env(dir, code)
            out, err = IOBuffer(), IOBuffer()
            cmd = addenv(`$(Base.julia_cmd()) --startup-file=no --color=no --project=$dir -e $code`,
                         "JULIA_DEPOT_PATH" => depot, "JULIA_LOAD_PATH" => "@")
            ok = success(pipeline(cmd; stdout=out, stderr=err))
            return ok, takestring!(out), takestring!(err)
        end

        rootdir = write_env("Root", "name = \"Root\"\nuuid = \"$root\"\n" * deps)
        rootfile = joinpath(mkpath(joinpath(rootdir, "src")), "Root.jl")
        write(rootfile, "module Root\nusing Dates, Other\nend")
        env = Base.Precompilation.precompile_env(joinpath(rootdir, "Project.toml"))
        @test issetequal(env.deps[Base.UUID(root)], Base.UUID.((dates, other)))
        @test env.lookup_strategy[Base.UUID(dates)] === nothing
        @test env.lookup_strategy[Base.UUID(notinstalled)] === missing

        ok, out, err = run_env(rootdir, "using Root; print(Root.Dates.Day(1))")
        @test ok && out == "1 day"
        ok, out, err = run_env(rootdir, "print(length(Base.Precompilation.precompilepkgs()))")
        @test ok && out == "3" # Root, Dates and Other
        # a package that does load what is missing gets the error of loading
        write(rootfile, "module Root\nusing NotInstalled\nend")
        ok, out, err = run_env(rootdir, "using Root")
        @test !ok && occursin("Package NotInstalled [$notinstalled] is required but does not seem to be installed", err)

        # In a project that isn't a package, the missing dependency is only the trigger of an extension
        ok, out, err = run_env(write_env("plain", deps), "using Other; print(length(Base.Precompilation.precompilepkgs()))")
        @test ok && out == "2" # Dates and Other
        @test !occursin("OtherExt", err)

        # The manifest itself can list a dependency that has no entry. If it does so by name, loading reports it.
        ok, out, err = run_env(write_env("uuids", deps, "deps = {Foo = \"$root\"}"), "using Other; print(length(Base.Precompilation.precompilepkgs()))")
        @test ok && out == "2"
    end
end

@testset "ExplicitEnv takes the project and stdlib extensions from where loading does" begin
    mktempdir() do dir
        root, dep1, dep2 = Base.UUID.("e1000000-0000-0000-0000-00000000000" .* ("1", "2", "3"))
        statistics = Base.UUID("10745b16-79ce-11e8-11f9-7d13ad32a3b2")
        project_file = joinpath(dir, "Project.toml")
        # a project that is also in its manifest, as a workspace member is, and that changed since it was resolved
        write(project_file, """
            name = "Root"
            uuid = "$root"

            [deps]
            Dep = "$dep2"

            [weakdeps]
            Statistics = "$statistics"

            [extensions]
            RootExt = "Statistics"
            """)
        explicit_env(statistics_source) = (write(joinpath(dir, "Manifest.toml"), """
            manifest_format = "2.0"

            [[deps.Dep]]
            path = "Dep1"
            uuid = "$dep1"

            [[deps.Dep]]
            path = "Dep2"
            uuid = "$dep2"

            [[deps.Root]]
            path = "."
            uuid = "$root"

                [deps.Root.deps]
                Dep = "$dep1"

            [[deps.Statistics]]
            $statistics_source
            uuid = "$statistics"
            """); Base.Precompilation.precompile_env(project_file))
        env = explicit_env("")
        @test env.deps[root] == [dep2]
        @test env.extensions[root] == Dict("RootExt" => [statistics])
        # a stdlib has the extensions of the copy that is loaded
        has_stdlib_ext(env) = haskey(get(Dict{String, Vector{Base.UUID}}, env.extensions, statistics), "SparseArraysExt")
        @test has_stdlib_ext(env)
        @test !has_stdlib_ext(explicit_env("path = \"Statistics\""))
        tree = "1"^40
        @test has_stdlib_ext(explicit_env("git-tree-sha1 = \"$tree\"")) # not installed, so the stdlib is loaded
        mkpath(joinpath(dir, "packages", "Statistics", Base.version_slug(statistics, Base.SHA1(tree))))
        pushfirst!(DEPOT_PATH, dir)
        try
            @test !has_stdlib_ext(explicit_env("git-tree-sha1 = \"$tree\""))
        finally
            popfirst!(DEPOT_PATH)
        end
    end
end

@testset "extensions that an extension depends on" begin
    mktempdir() do dir
        a, b, c, d, e = Base.UUID.("e5000000-0000-0000-0000-00000000000" .* string.(1:5))
        project_file = joinpath(dir, "Project.toml")
        write(project_file, """
            [deps]
            A = "$a"
            B = "$b"
            D = "$d"
            """)
        write(joinpath(dir, "Manifest.toml"), """
            manifest_format = "2.0"

            [[deps.A]]
            path = "A"
            uuid = "$a"
            weakdeps = ["B", "C"]

                [deps.A.extensions]
                ABExt = "B"
                ABCExt = ["B", "C"]

            [[deps.B]]
            deps = ["C", "E"]
            path = "B"
            uuid = "$b"

            [[deps.C]]
            path = "C"
            uuid = "$c"
            weakdeps = ["B"]

                [deps.C.extensions]
                CBExt = "B"

            [[deps.D]]
            path = "D"
            uuid = "$d"
            weakdeps = ["A"]

                [deps.D.extensions]
                DAExt = "A"

            [[deps.E]]
            path = "E"
            uuid = "$e"
            weakdeps = ["B"]

                [deps.E.extensions]
                EBExt = "B"
            """)
        env = Base.Precompilation.ExplicitEnv(project_file)
        graph = Base.Precompilation.build_dep_graph(env, false, false, Base.PkgId[])
        ext_deps(name) = sort!([dep.name for (ext, deps) in graph.direct_deps if ext.name == name for dep in deps if haskey(graph.ext_to_parent, dep)])
        # B depends on C and E, so it loads these extensions alone, and neither depends on the other
        @test ext_deps("CBExt") == ext_deps("EBExt") == []
        @test ext_deps("ABExt") == ["CBExt", "EBExt"]
        # a strict superset of the triggers of ABExt and CBExt
        @test ext_deps("ABCExt") == ["ABExt", "CBExt", "EBExt"]
        @test ext_deps("DAExt") == []
    end
end

# Write dev packages, given as (name, uuid, deps), into the depot, and a project that depends on all of them
function write_precompile_env(depot, pkgs)
    project = "[deps]\n"
    manifest = "manifest_format = \"2.0\"\n"
    for (name, uuid, deps) in pkgs
        pkg_path = joinpath(depot, "dev", name)
        mkpath(joinpath(pkg_path, "src"))
        write(joinpath(pkg_path, "Project.toml"), """
            name = "$name"
            uuid = "$uuid"
            version = "0.1.0"
            """)
        write(joinpath(pkg_path, "src", "$name.jl"), string("module $name\n", join(("import $dep\n" for dep in deps)), "end\n"))
        project *= "$name = \"$uuid\"\n"
        manifest *= """

            [[deps.$name]]
            $(isempty(deps) ? "" : "deps = [$(join(repr.(deps), ", "))]")
            path = "../dev/$name"
            uuid = "$uuid"
            version = "0.1.0"
            """
    end
    project_path = joinpath(depot, "project")
    mkpath(project_path)
    write(joinpath(project_path, "Project.toml"), project)
    write(joinpath(project_path, "Manifest.toml"), manifest)
    return project_path
end

function with_precompile_env(f, depot, project_path)
    original_depot_path = copy(Base.DEPOT_PATH)
    old_proj = Base.active_project()
    try
        push!(empty!(DEPOT_PATH), depot)
        Base.set_active_project(project_path)
        f()
    finally
        Base.set_active_project(old_proj)
        append!(empty!(DEPOT_PATH), original_depot_path)
    end
end

has_cachefile(depot, name) =
    (dir = joinpath(depot, "compiled", "v$(VERSION.major).$(VERSION.minor)", name); isdir(dir) && any(endswith(".ji"), readdir(dir)))

# If the pipe for a worker can't be opened, the next package still gets the slot.
# Runs in a subprocess so a regression can be timed out and killed.
Sys.isunix() && @testset "precompilepkgs without a file descriptor for a worker" begin
    mkdepottempdir() do depot
        project_path = write_precompile_env(depot, [
            ("FirstPkg", "c2300000-0000-0000-0000-000000000004", String[]),
            ("SecondPkg", "c2300000-0000-0000-0000-000000000005", String[])])
        script = """
            files = IOStream[]
            try; while true; push!(files, open("/dev/null")); end; catch; end
            close(pop!(files)) # a pipe needs two
            Base.Precompilation.precompilepkgs(; io=devnull)
            """
        cmd = `sh -c 'ulimit -n 100 && exec "$@"' sh $(Base.julia_cmd()) --startup-file=no --project=$project_path -e $script`
        cmd = addenv(cmd, "JULIA_DEPOT_PATH" => depot, "JULIA_NUM_PRECOMPILE_TASKS" => "1")
        errors = IOBuffer()
        p = run(pipeline(ignorestatus(cmd); stderr=errors); wait=false)
        timer = Timer(_ -> kill(p, Base.SIGKILL), 120)
        wait(p)
        close(timer)
        @test count("EMFILE", takestring!(errors)) == 2
    end
end

# Packages in a dependency cycle, and their dependents, are reported and skipped
@testset "precompilepkgs with circular dependencies" begin
    mkdepottempdir() do depot
        project_path = write_precompile_env(depot, [
            ("CycA", "a1000000-0000-0000-0000-000000000001", ["CycB"]),
            ("CycB", "a1000000-0000-0000-0000-000000000002", ["CycC"]),
            ("CycC", "a1000000-0000-0000-0000-000000000003", ["CycA"]),
            ("CycUser", "a1000000-0000-0000-0000-000000000004", ["CycA"]),
            ("CycFree", "a1000000-0000-0000-0000-000000000005", String[]),
        ])
        with_precompile_env(depot, project_path) do
            io = IOBuffer()
            paths = Base.Precompilation.precompilepkgs(; io=IOContext(io, :color => false), fancyprint=false)
            output = takestring!(io)
            @test length(paths) == 1 && occursin("CycFree", only(paths))
            @test occursin("Circular dependency detected.\nPrecompilation will be skipped for dependencies in this cycle:\n", output)
            @test all(name -> occursin(Regex("^ [┌│└].* $name\$", "m"), output), ("CycA", "CycB", "CycC"))
            @test occursin("which depend on the above cycle:\n  CycUser\n", output)
            @test occursin("1 dependency successfully precompiled in", output)
            @test occursin("4 skipped due to circular dependency", output)
            @test !any(name -> has_cachefile(depot, name), ("CycA", "CycB", "CycC", "CycUser"))
        end
    end

    a, b, c, d, e = (Base.PkgId(name) for name in ("A", "B", "C", "D", "E"))
    ext = Base.PkgId("AExt")
    ext_to_parent = Dict(ext => a)
    io = IOContext(IOBuffer(), :color => false)
    @test Base.Precompilation.excluded_circular_deps_explanation(io, ext_to_parent, [a, b, c, d, e, ext], [[a, b, c], [d]]) == """
        Circular dependency detected.
        Precompilation will be skipped for dependencies in these cycles:
         ┌ A
         │  B
         └── C
         ─ D
        Precompilation will also be skipped for the following, which depend on the above cycles:
          E
          A → AExt"""
    @test Base.Precompilation.excluded_circular_deps_explanation(io, ext_to_parent, [a, b], [[a, b]]) == """
        Circular dependency detected.
        Precompilation will be skipped for dependencies in this cycle:
         ┌ A
         └─ B
        """
end

# TOML reads `deps = []` as a `Vector{Any}`, which must still count as no dependencies
@testset "precompilepkgs with an empty deps list in the manifest" begin
    mkdepottempdir() do depot
        project_path = write_precompile_env(depot, [
            ("EmptyDepsA", "b0000000-0000-0000-0000-000000000001", String[]),
            ("EmptyDepsB", "b0000000-0000-0000-0000-000000000002", ["EmptyDepsA"]),
        ])
        manifest_path = joinpath(project_path, "Manifest.toml")
        write(manifest_path, replace(read(manifest_path, String),
            "path = \"../dev/EmptyDepsA\"" => "deps = []\nweakdeps = []\npath = \"../dev/EmptyDepsA\""))
        with_precompile_env(depot, project_path) do
            paths = Base.Precompilation.precompilepkgs(; io=IOBuffer(), fancyprint=false)
            @test length(paths) == 2
        end
    end
end

# Workers are handed what the driver resolved for their dependencies
@testset "precompilepkgs hands its resolution to workers" begin
    mkdepottempdir() do depot
        project_path = write_precompile_env(depot, [
            ("PreresA", "b1000000-0000-0000-0000-000000000001", String[]),
            ("PreresB", "b1000000-0000-0000-0000-000000000002", ["PreresA"]),
        ])
        write(joinpath(depot, "dev", "PreresB", "src", "PreresB.jl"), """
            module PreresB
            import PreresA
            let A = Base.PkgId(PreresA), table = Base.preresolved_table()
                table.names[(Base.PkgId(PreresB), "PreresA")] == A || error("name not handed over")
                haskey(table.specs, A) && haskey(table.cachefiles, A) || error("location not handed over")
                isempty(table.exts[A]) || error("extensions not handed over")
                # the table only describes the load path the worker started with
                push!(LOAD_PATH, "@stdlib")
                Base.preresolved_table() === nothing || error("table used on another load path")
                pop!(LOAD_PATH)
            end
            end
            """)
        with_precompile_env(depot, project_path) do
            paths = Base.Precompilation.precompilepkgs(; io=IOBuffer(), fancyprint=false)
            @test length(paths) == 2
        end
    end

    a, b = Base.PkgId(Base.UUID(1), "A"), Base.PkgId(Base.UUID(2), "B")
    entries = [Base.PreresolvedPkg(a, [b, a], Base.PkgLoadSpec("/src/\$A.jl", (1, 14)), "/A.ji", UInt128(0), ["AExt" => [b]], false),
               Base.PreresolvedPkg(b, Base.PkgId[], nothing, nothing, UInt128(7) << 64 | 9, nothing, true)]
    roundtrip = Core.eval(Main, Meta.parse(Base._preresolved_str(entries)))
    @test roundtrip isa Vector{Base.PreresolvedPkg}
    @test all(e -> all(f -> getfield(e[1], f) == getfield(e[2], f), fieldnames(Base.PreresolvedPkg)), zip(entries, roundtrip))
    @test isempty(Core.eval(Main, Meta.parse(Base._preresolved_str(Base.PreresolvedPkg[]))))
end

# A package that loads one with `__precompile__(false)`, directly or not, cannot be precompiled
# either. That is not a failure, so loading falls back to its source.
@testset "dependents of a package with `__precompile__(false)`" begin
    mkdepottempdir() do depot
        project_path = write_precompile_env(depot, [
            ("OptOutTrigger", "b2000000-0000-0000-0000-000000000001", String[]),
            ("OptOut", "b2000000-0000-0000-0000-000000000002", ["OptOutTrigger"]),
            ("OptOutDirect", "b2000000-0000-0000-0000-000000000003", ["OptOut"]),
            ("OptOutIndirect", "b2000000-0000-0000-0000-000000000004", ["OptOutDirect"]),
            ("OptOutUnused", "b2000000-0000-0000-0000-000000000005", ["OptOut"]),
        ])
        opt_out_path = joinpath(depot, "dev", "OptOut")
        write(joinpath(opt_out_path, "src", "OptOut.jl"), "__precompile__(false)\nmodule OptOut\nimport OptOutTrigger\nend\n")
        # requested along with OptOut when that is loaded
        mkpath(joinpath(opt_out_path, "ext"))
        write(joinpath(opt_out_path, "ext", "OptOutExt.jl"), "module OptOutExt\nimport OptOut\nend\n")
        manifest_path = joinpath(project_path, "Manifest.toml")
        write(manifest_path, replace(read(manifest_path, String),
            "path = \"../dev/OptOut\"" => "extensions = {OptOutExt = \"OptOutTrigger\"}\npath = \"../dev/OptOut\""))
        # depends on OptOut without loading it, so it can be precompiled
        write(joinpath(depot, "dev", "OptOutUnused", "src", "OptOutUnused.jl"), "module OptOutUnused\nend\n")
        with_precompile_env(depot, project_path) do
            io = IOBuffer()
            paths = Base.Precompilation.precompilepkgs(; io=IOContext(io, :color => false), fancyprint=false)
            output = takestring!(io)
            @test length(paths) == 2
            @test all(name -> occursin(Regex("✓ $name\$", "m"), output), ("OptOutTrigger", "OptOutUnused"))
            @test all(name -> occursin(Regex("\\? $name\$", "m"), output),
                      ("OptOut", "OptOut → OptOutExt", "OptOutDirect", "OptOutIndirect"))
            @test !occursin("not available with flags", output)
        end

        julia = addenv(`$(Base.julia_cmd()) --startup-file=no --project=$project_path`,
                       "JULIA_DEPOT_PATH" => depot, "JULIA_LOAD_PATH" => "@")
        for preload in ("", "using OptOut; ")
            script = preload * "using OptOutIndirect; print(OptOutIndirect.OptOutDirect.OptOut)"
            err = IOBuffer()
            @test read(pipeline(ignorestatus(`$julia -e $script`); stderr=err), String) == "OptOut"
            @test !occursin("not available with flags", takestring!(err))
        end
    end
end

# Verbose mode prints a per-package breakdown of where the precompile time went
@testset "precompilepkgs verbose timing" begin
    mkdepottempdir() do depot
        project_path = write_precompile_env(depot, [
            ("VerboseA", "b1000000-0000-0000-0000-000000000001", String[]),
            ("VerboseB", "b1000000-0000-0000-0000-000000000002", ["VerboseA"]),
        ])
        with_precompile_env(depot, project_path) do
            io = IOBuffer()
            paths = Base.Precompilation.precompilepkgs(; io=IOContext(io, :color => false), verbose=true)
            output = takestring!(io)
            @test length(paths) == 2
            @test occursin(Base.Precompilation.format_verbose_timing_header() * "\n", output)
            for name in ("VerboseA", "VerboseB")
                @test occursin(Regex("^ +[\\d.]+ s │ +[\\d.]+s +[\\d.]+s +[\\d.]+s │ +\\d+ +[\\d.]+s +[\\d.]+MB +(\\d+MB|-)  ✓ $name\$", "m"), output)
            end
            @test !occursin(Base.PRECOMPILE_VERBOSE_TIMING_MARKER, output)

            # asking for the status afterwards reports the last run
            io = IOBuffer()
            Base.Precompilation.monitor_background_precompile(IOContext(io, :color => false))
            @test occursin(r"^Info Background precompilation completed \d+ (seconds|minutes) ago\n    2 dependencies successfully precompiled in"m, takestring!(io))
            @test !Base.Precompilation.stop_background_precompile()
        end
    end

    fmt = Base.Precompilation.format_verbose_timing
    @test fmt("", 1.0, 0, UInt64(0), false) == ""
    @test fmt("methods=3", 1.0, 0, UInt64(0), false) == ""
    payload = "include_ns=1500000000 deps_ns=250000000 compilation_ns=1000000000 methods=12"
    @test fmt(payload, 2.0, 3 * 1024^2, UInt64(200 * 1024^2), false) ==
        " │   1.50s    0.25s    1.00s │      12    0.50s     3.0MB    200MB"
    @test fmt("include_ns=0", 0.0, 0, UInt64(0), false) ==
        " │   0.00s    0.00s    0.00s │       0    0.00s         -        -"
    @test occursin(Base.text_colors[:light_black], fmt("include_ns=0", 0.0, 0, UInt64(0), true))
    @test !occursin(Base.text_colors[:light_black], fmt(payload, 2.0, 3 * 1024^2, UInt64(200 * 1024^2), true))
end

@testset "precompile worker process stats" begin
    PC = Base.Precompilation
    pid = Int32(getpid())
    stats = PC.process_stats(pid)
    @test PC.process_stats(Int32(-1)) == (cpu_ns=UInt64(0), rss_bytes=UInt64(0))
    packages = PC.RequestedPackages("", PC.build_dep_graph(Base.ExplicitEnv(nothing), false, false, Base.PkgId[]))
    job = PC.PrecompileJob(packages)
    PC.set_pid!(job, pid)
    jobs = Dict{PC.PkgConfig, PC.PrecompileJob}(
        (Base.PkgId("WithPid"), `` => Base.CacheFlags()) => job,
        (Base.PkgId("NoPid"), `` => Base.CacheFlags()) => PC.PrecompileJob(packages))
    cpu_pcts = Dict{Int32, Float64}()
    rss = Dict{Int32, UInt64}()
    prev_cpu_times = Dict{Int32, UInt64}()
    PC.poll_process_stats!(cpu_pcts, rss, prev_cpu_times, jobs, 1.0)
    if Sys.islinux() || Sys.isapple()
        @test stats.cpu_ns > 0 && stats.rss_bytes > 0
        @test cpu_pcts == Dict(pid => 0.0)
        @test rss[pid] > 0
        @test job.peak_rss_bytes > 0
        @test haskey(prev_cpu_times, pid)
        job.peak_rss_bytes = 0
        PC.sample_peak_rss!(jobs)
        @test job.peak_rss_bytes > 0
        # a worker that has exited is dropped from the history
        PC.clear_pid!(job)
        PC.poll_process_stats!(cpu_pcts, rss, prev_cpu_times, jobs, 1.0)
        @test isempty(cpu_pcts) && isempty(rss) && isempty(prev_cpu_times)
    else
        @test stats == (cpu_ns=UInt64(0), rss_bytes=UInt64(0))
        @test isempty(cpu_pcts) && isempty(rss)
    end
end

# Make a package mark that it has started precompiling, then wait for a signal file
function write_blocking_pkg(depot, name, deps, started, signal)
    write(joinpath(depot, "dev", name, "src", "$name.jl"), """
        module $name
        $(join(("import $dep\n" for dep in deps)))
        write($(repr(started)), string(getpid()))
        while !isfile($(repr(signal)))
            sleep(0.05)
        end
        end
        """)
end

wait_until(f) = while !f(); sleep(0.05); end

# Each request gets the cache files and the errors of its own packages and flags, whether it started
# the run or was merged into it
@testset "results of merged precompilepkgs requests" begin
    mkdepottempdir() do depot
        flagfile(name) = joinpath(depot, name)
        project_path = write_precompile_env(depot, [
            ("BlockingPkg", "c1400000-0000-0000-0000-000000000001", String[]),
            ("UserPkg", "c1400000-0000-0000-0000-000000000002", ["BlockingPkg"]),
            ("FailingPkg", "c1400000-0000-0000-0000-000000000003", String[]),
            ("DependentPkg", "c1400000-0000-0000-0000-000000000004", ["FailingPkg"]),
            ("PickyPkg", "c1400000-0000-0000-0000-000000000005", String[]),
        ])
        write_blocking_pkg(depot, "BlockingPkg", String[], flagfile("started"), flagfile("signal"))
        write_blocking_pkg(depot, "FailingPkg", String[], flagfile("failing"), flagfile("fail"))
        check_bounds = Base.CacheFlags().check_bounds == 1 ? 2 : 1
        other_flags = `--check-bounds=$(check_bounds == 1 ? "yes" : "no")` => Base.CacheFlags(; check_bounds)
        for (name, fails) in ("FailingPkg" => "true", "PickyPkg" => "Base.JLOptions().check_bounds == $check_bounds")
            open(io -> print(io, "$fails && error(\"expected failure\")"), joinpath(depot, "dev", name, "src", "$name.jl"), "a")
        end
        with_precompile_env(depot, project_path) do
            BG = Base.Precompilation.BG
            request(names...; kws...) = @async sort!(basename.(dirname.(Base.Precompilation.precompilepkgs(
                collect(Base.identify_package.(names)); ignore_loaded=false, io=IOBuffer(), fancyprint=false, kws...))))
            starter = request("BlockingPkg", "PickyPkg"; _from_loading=true)
            local same, internal, unknown, gone, user, failing
            try
                wait_until(() -> isfile(flagfile("started")) && has_cachefile(depot, "PickyPkg") || istaskdone(starter))
                same = request("BlockingPkg", "PickyPkg")
                internal = request("PickyPkg"; configs=other_flags, internal_call=true)
                unknown = @async Base.Precompilation.precompilepkgs(["UnknownPkg"]; io=devnull)
                gone = request("FailingPkg"; _from_loading=true)
                wait_until(() -> isfile(flagfile("failing")) || istaskdone(starter))
                schedule(gone, ErrorException("gone"); error=true)
                user = request("UserPkg"; configs=other_flags) # BlockingPkg is pending for the usual flags
                failing = [request("FailingPkg"), request("DependentPkg"; _from_loading=true)]
                touch(flagfile("fail"))
                @test timedwait(() -> istaskdone(failing[2]), 300) === :ok # doesn't wait for BlockingPkg
                @test !istaskdone(starter)
            finally
                foreach(name -> touch(flagfile(name)), ("fail", "signal"))
            end
            @test fetch(starter) == fetch(same) == ["BlockingPkg", "PickyPkg"]
            @test fetch(user) == ["UserPkg"]
            for t in failing
                @test_throws r"The following 1 package failed to precompile:\s+FailingPkg" wait(t)
            end
            @test_throws "Unknown package: UnknownPkg" wait(unknown)
            # the monitor shows the failures of the calls that can't throw, here PickyPkg for `internal`
            # and FailingPkg for `gone`
            @test isempty(fetch(internal))
            result = BG.result
            @test occursin("The following 2 packages failed to precompile:", result)
            @test !occursin("package was skipped", result)
            @test occursin("4 dependencies successfully precompiled", result) # two for each set of flags
            # another run starts as soon as that of `starter` is over
            starter = request("BlockingPkg")
            while BG.task === nothing && !istaskdone(starter); yield(); end
            while BG.task !== nothing; yield(); end
            Base.Precompilation.precompilepkgs(["PickyPkg"]; ignore_loaded=false, io=devnull)
            @test fetch(starter) == ["BlockingPkg"]
        end
    end
end

# After Ctrl-C, loading stops for the packages that the run did not get to finish
@testset "loading a package in a merged request that is interrupted" begin
    mkdepottempdir() do depot
        flagfile(name) = joinpath(depot, name)
        names = ("BlockingPkg", "MergedPkg")
        project_path = write_precompile_env(depot, [
            (name, "c1800000-0000-0000-0000-00000000000$i", String[]) for (i, name) in enumerate(names)])
        for name in names
            write_blocking_pkg(depot, name, String[], flagfile("started_$name"), flagfile("signal"))
        end
        with_precompile_env(depot, project_path) do
            starter, merged = map(names) do name
                t = @async Base.Precompilation.precompilepkgs([Base.identify_package(name)];
                    _from_loading=true, ignore_loaded=false, io=IOBuffer(), fancyprint=false)
                wait_until(() -> isfile(flagfile("started_$name")) || istaskdone(t))
                t
            end
            # as the monitor does for Ctrl-C if the workers don't end by themselves
            Base.Precompilation.stop_background_precompile(; graceful=true)
            Base.Precompilation.broadcast_signal(Base.SIGKILL)
            @test_throws "Precompilation was canceled, so the package was not loaded" wait(merged)
            wait(starter; throw=false)
        end
    end
end

# A request made while a run is going is merged into it
@testset "precompilepkgs request merged into a running session" begin
    mkdepottempdir() do depot
        started = joinpath(depot, "started")
        signal = joinpath(depot, "signal")
        project_path = write_precompile_env(depot, [
            ("BlockingPkg", "c1000000-0000-0000-0000-000000000001", String[]),
            ("MergedPkg", "c1000000-0000-0000-0000-000000000002", String[]),
        ])
        write_blocking_pkg(depot, "BlockingPkg", String[], started, signal)
        with_precompile_env(depot, project_path) do
            io1 = IOBuffer()
            io2 = IOBuffer()
            t1 = @async Base.Precompilation.precompilepkgs(["BlockingPkg"]; io=IOContext(io1, :color => false), fancyprint=false)
            local t2, t3
            try
                wait_until(() -> isfile(started))
                @test Base.Precompilation.is_precompiling_in_background()
                # other tasks see a change to the environment made while the run is going
                push!(LOAD_PATH, depot)
                @test depot in Base.load_path()
                pop!(LOAD_PATH)
                t2 = @async Base.Precompilation.precompilepkgs(["MergedPkg"]; io=IOContext(io2, :color => false), fancyprint=false)
                wait_until(() -> has_cachefile(depot, "MergedPkg"))
                # a package that only the environment of the merged request has
                Base.set_active_project(write_precompile_env(joinpath(depot, "other"), [
                    ("OtherPkg", "c1000000-0000-0000-0000-000000000003", String[])]))
                t3 = @async Base.Precompilation.precompilepkgs(["OtherPkg"]; io=IOBuffer())
                @test timedwait(() -> has_cachefile(depot, "OtherPkg"), 300) === :ok
                @test !istaskdone(t1)
            finally
                touch(signal)
            end
            paths1 = fetch(t1)
            paths2 = fetch(t2)
            @test occursin("OtherPkg", only(fetch(t3)))
            @test any(path -> occursin("BlockingPkg", path), paths1)
            @test length(paths2) == 1 && occursin("MergedPkg", only(paths2))
            @test occursin("Merging precompilation request into existing run...", takestring!(io2))
            output = takestring!(io1)
            @test occursin("✓ MergedPkg", output) && occursin("✓ BlockingPkg", output)
            @test occursin("3 dependencies successfully precompiled in", output)
        end
    end
end

# Loading a package that is being precompiled in the background waits until that is done. The run goes
# on meanwhile, and still precompiles for its own environment if another one is active now.
# Runs in a subprocess so a regression can be timed out and killed.
@testset "loading a package that is being precompiled in the background" begin
    mkdepottempdir() do depot
        started, signal, waited_started, waited_signal = joinpath.(depot, ("started", "signal", "waited_started", "waited_signal"))
        waited = ("WaitedPkg", "c2100000-0000-0000-0000-000000000001", String[])
        other_project_path = mv(write_precompile_env(depot, [waited]), joinpath(depot, "other_project"))
        project_path = write_precompile_env(depot, [
            waited,
            ("BlockingPkg", "c2100000-0000-0000-0000-000000000002", String[]),
            ("DependentPkg", "c2100000-0000-0000-0000-000000000003", ["BlockingPkg"]),
        ])
        write_blocking_pkg(depot, "WaitedPkg", String[], waited_started, waited_signal)
        write_blocking_pkg(depot, "BlockingPkg", String[], started, signal)
        script = """
            wait_until(f) = while !f(); sleep(0.05); end
            waited, dependent = Base.identify_package.(["WaitedPkg", "DependentPkg"])
            run = @async Base.Precompilation.precompilepkgs(; io=IOBuffer(), fancyprint=false)
            wait_until(() -> isfile($(repr(started))) && isfile($(repr(waited_started))))
            Base.set_active_project($(repr(other_project_path)))
            t = @async begin
                # stands for a `using` in this task; `require` must keep its environment
                @assert Base.pin_env_stack()
                stack = Base.pinned_env_stack()
                m = Base.require(waited)
                @assert Base.pinned_env_stack() === stack
                m
            end
            # `require` has the lock until it waits for the run
            wait_until(() -> @lock Base.require_lock haskey(Base.package_locks, waited))
            touch($(repr(signal)))
            wait_until(() -> !Base.Precompilation.is_package_pending(dependent))
            @assert !istaskdone(t)
            touch($(repr(waited_signal)))
            @assert Base.PkgId(fetch(t)) == waited
            @assert length(fetch(run)) == 3
            """
        cmd = addenv(`$(Base.julia_cmd()) --startup-file=no --project=$project_path -e $script`, "JULIA_DEPOT_PATH" => depot)
        p = run(pipeline(cmd; stdout, stderr); wait=false)
        timer = Timer(_ -> kill(p, Base.SIGKILL), 300)
        passed = success(p)
        close(timer)
        @test passed
    end
end

# Code that runs while a package is loaded can call `require`. The outer one still uses its environment.
@testset "nested require keeps the environment of the outer one" begin
    mkdepottempdir() do depot
        project_path = write_precompile_env(depot, [
            ("OuterPkg", "c2100000-0000-0000-0000-000000000004", String[]),
            ("OtherPkg", "c2100000-0000-0000-0000-000000000005", String[])])
        write(joinpath(depot, "dev", "OuterPkg", "src", "OuterPkg.jl"), """
            __precompile__(false)
            module OuterPkg
            Base.require(Base.PkgId(Base))
            Base.set_active_project(nothing) # as another task can do at any time
            const other = Base.require(Main, :OtherPkg)
            end
            """)
        with_precompile_env(depot, project_path) do
            @test nameof(invokelatest(getglobal, Base.require(Main, :OuterPkg), :other)) === :OtherPkg
        end
    end
end

# Stopping a run kills its workers, or with `graceful` lets them finish, and starts no new ones
@testset "stop_background_precompile (graceful=$graceful)" for graceful in (false, true)
    mkdepottempdir() do depot
        started = joinpath(depot, "started")
        signal = joinpath(depot, "signal")
        project_path = write_precompile_env(depot, [
            ("FirstPkg", "c2000000-0000-0000-0000-000000000001", String[]),
            ("BlockingPkg", "c2000000-0000-0000-0000-000000000002", ["FirstPkg"]),
            ("LastPkg", "c2000000-0000-0000-0000-000000000003", ["BlockingPkg"]),
        ])
        write_blocking_pkg(depot, "BlockingPkg", ["FirstPkg"], started, signal)
        with_precompile_env(depot, project_path) do
            io = IOBuffer()
            t = @async Base.Precompilation.precompilepkgs(; io=IOContext(io, :color => false), fancyprint=false)
            try
                wait_until(() -> isfile(started))
                @test Base.Precompilation.stop_background_precompile(; graceful)
                graceful && touch(signal)
                wait(t)
            finally
                touch(signal)
            end
            output = takestring!(io)
            @test has_cachefile(depot, "FirstPkg")
            @test has_cachefile(depot, "BlockingPkg") == graceful
            @test !has_cachefile(depot, "LastPkg")
            @test !Base.Precompilation.is_precompiling_in_background()
            summary = graceful ? r"2 dependencies precompiled, then interrupted after \d+ seconds" :
                                 r"1 dependency precompiled, \d+ canceled after \d+ seconds"
            @test occursin(summary, output)
            # asking for the status afterwards repeats the summary
            io = IOBuffer()
            Base.Precompilation.monitor_background_precompile(IOContext(io, :color => false))
            @test occursin(summary, takestring!(io))
        end
    end
end

# A cancelled `require` waits for `require_lock` to clean up. Otherwise the package stays marked as
# being loaded, and can't be loaded any more.
@testset "loading is cancelled while another task has `require_lock`" begin
    mkdepottempdir() do depot
        started = joinpath(depot, "started")
        block = "touch($(repr(started))); sleep(60)"
        sources = [
            "PrecompiledPkg" => "module PrecompiledPkg; $block; end",
            "SourcePkg" => "__precompile__(false); module SourcePkg; $block; end",
            "InitPkg" => "module InitPkg; __init__() = ($block); end",
        ]
        project_path = write_precompile_env(depot, [
            (name, "c3300000-0000-0000-0000-00000000000$i", String[]) for (i, (name, _)) in pairs(sources)])
        with_precompile_env(depot, project_path) do
            for (name, source) in sources
                write(joinpath(depot, "dev", name, "src", "$name.jl"), source)
                pkg = Base.identify_package(name)
                token_source = Base.CancellationTokenSource()
                t = Base.ScopedValues.with(Base.CANCEL_TOKEN => Base.CancellationToken(token_source)) do
                    @async Base.require(pkg)
                end
                wait_until(() -> isfile(started) || istaskdone(t))
                @lock Base.require_lock begin
                    Base.cancel!(token_source)
                    timedwait(() -> istaskdone(t), 0.5) # a task that doesn't wait for the lock ends now
                end
                @test_throws TaskFailedException wait(t)
                @test !haskey(Base.package_locks, pkg)
                rm(started)
            end
        end
    end
end

# A run stopped before any package finished still reports, and keeps the report for later
@testset "stop_background_precompile with nothing finished" begin
    mkdepottempdir() do depot
        started = joinpath(depot, "started")
        signal = joinpath(depot, "signal")
        project_path = write_precompile_env(depot, [("BlockingPkg", "c2100000-0000-0000-0000-000000000001", String[])])
        write_blocking_pkg(depot, "BlockingPkg", String[], started, signal)
        with_precompile_env(depot, project_path) do
            io = IOBuffer()
            t = @async Base.Precompilation.precompilepkgs(; io=IOContext(io, :color => false), fancyprint=false)
            try
                wait_until(() -> isfile(started))
                @test Base.Precompilation.stop_background_precompile(; graceful=false)
                wait(t)
            finally
                touch(signal)
            end
            @test occursin(r"\n  0 dependencies precompiled, 1 canceled after \d+ seconds\n", takestring!(io))
            @test !has_cachefile(depot, "BlockingPkg")
            io = IOBuffer()
            Base.Precompilation.monitor_background_precompile(IOContext(io, :color => false))
            @test occursin(r"\n    0 dependencies precompiled, 1 canceled after \d+ seconds\n", takestring!(io))
        end
    end
end

# A run that is cancelled with its launcher still cleans up if another task has a lock of the state, and
# ends its workers
@testset "precompilepkgs cancelled while $name is locked" for name in (:lock, :pkg_done)
    BG = Base.Precompilation.BG
    mkdepottempdir() do depot
        started = joinpath(depot, "started")
        signal = joinpath(depot, "signal")
        project_path = write_precompile_env(depot, [("BlockingPkg", "c2200000-0000-0000-0000-000000000001", String[])])
        write_blocking_pkg(depot, "BlockingPkg", String[], started, signal)
        with_precompile_env(depot, project_path) do
            source = Base.CancellationTokenSource()
            output = Pipe()
            Base.link_pipe!(output; reader_supports_async=true, writer_supports_async=true)
            t = @async Base.ScopedValues.with(Base.CANCEL_TOKEN => Base.CancellationToken(source)) do
                Base.Precompilation.precompilepkgs(; io=IOContext(output.in, :force_fancyprint => true))
            end
            try
                wait_until(() -> filesize(started) > 0)
                readuntil(output, "\e[?25l") # the progress display hides the cursor
                shown = @async readuntil(output, "\e[?25h")
                run = BG.task
                @lock getfield(BG, name) begin
                    Base.cancel!(source)
                    timedwait(() -> istaskdone(run), 1) # it fails or waits for the lock
                end
                @test timedwait(() -> istaskdone(run), 60) === :ok
                @test !istaskfailed(run)
                @test_throws TaskFailedException wait(t)
                @test timedwait(() -> istaskdone(shown), 10) === :ok
                worker_exists() = ccall(:uv_kill, Cint, (Cint, Cint), parse(Cint, read(started, String)), 0) == 0
                @test timedwait(() -> !worker_exists(), 60) === :ok
            finally
                close(output)
                touch(signal)
            end
        end
    end
end

# A task of a cancelled run that ends late doesn't change what the next run is precompiling
@testset "precompilepkgs while a cancelled run still ends" begin
    BG = Base.Precompilation.BG
    mkdepottempdir() do depot
        started = joinpath(depot, "started")
        signal = joinpath(depot, "signal")
        project_path = write_precompile_env(depot, [("BlockingPkg", "c2200000-0000-0000-0000-000000000002", String[])])
        write_blocking_pkg(depot, "BlockingPkg", String[], started, signal)
        with_precompile_env(depot, project_path) do
            pkg = Base.identify_package("BlockingPkg")
            source = Base.CancellationTokenSource()
            reached, gate = Base.Event(), Base.Event()
            Base.CACHE_FETCH_HOOK[] = function (_, _) # finishes what it does, although it is cancelled
                notify(reached)
                Base.ScopedValues.@with Base.CANCEL_TOKEN => nothing wait(gate)
            end
            try
                cancelled = @async Base.ScopedValues.with(Base.CANCEL_TOKEN => Base.CancellationToken(source)) do
                    Base.Precompilation.precompilepkgs(; io=devnull)
                end
                wait(reached)
                Base.CACHE_FETCH_HOOK[] = nothing
                Base.cancel!(source)
                wait(cancelled; throw=false)
                wait_until(() -> BG.task === nothing)
                next = @async Base.Precompilation.precompilepkgs(; io=devnull)
                wait_until(() -> isfile(started) || istaskdone(next))
                notify(gate)
                @test timedwait(() -> !Base.Precompilation.is_package_pending(pkg), 2) === :timed_out
                touch(signal)
                @test length(fetch(next)) == 1
            finally
                Base.CACHE_FETCH_HOOK[] = nothing
                notify(gate)
                touch(signal)
            end
        end
    end
end

# A package with `__precompile__(false)` can be loaded during a run that the user started. This is
# logged as without a run, so not with `-q`.
@testset "loading a package that disables precompilation during a run" for flags in (``, `-q`)
    mkdepottempdir() do depot
        started = joinpath(depot, "started")
        signal = joinpath(depot, "signal")
        project_path = write_precompile_env(depot, [
            ("BlockingPkg", "c2200000-0000-0000-0000-000000000001", String[]),
            ("NoPrecompilePkg", "c2200000-0000-0000-0000-000000000002", String[]),
        ])
        write_blocking_pkg(depot, "BlockingPkg", String[], started, signal)
        write(joinpath(depot, "dev", "NoPrecompilePkg", "src", "NoPrecompilePkg.jl"), "__precompile__(false)\nmodule NoPrecompilePkg end")
        script = """
            run = @async Base.Precompilation.precompilepkgs(["BlockingPkg"]; io=IOBuffer(), fancyprint=false)
            while !isfile($(repr(started))); sleep(0.05); end
            Timer(_ -> touch($(repr(signal))), 60) # ends the run if loading waits for it
            using NoPrecompilePkg
            @assert !istaskdone(run)
            touch($(repr(signal)))
            wait(run)
            """
        julia = `$(filter(!=("-q"), collect(Base.julia_cmd())))`
        cmd = addenv(`$julia $flags --startup-file=no --color=no --project=$project_path -e $script`, "JULIA_DEPOT_PATH" => depot)
        io = IOBuffer()
        passed = success(pipeline(cmd; stderr=io))
        output = String(take!(io))
        passed &= occursin("Info: Disabled precompiling NoPrecompilePkg", output) == isempty(flags)
        @test passed
        passed || println(output)
    end
end

# An error outside of a worker is reported as a failure of the package, and ends a request for it.
# Here it comes from logging that precompilation is disabled, or from looking for cache files.
struct ThrowingLogger <: Logging.AbstractLogger end
Logging.min_enabled_level(::ThrowingLogger) = Logging.Debug # the level of this message with `-q`
Logging.shouldlog(::ThrowingLogger, args...) = true
Logging.catch_exceptions(::ThrowingLogger) = false
Logging.handle_message(::ThrowingLogger, level, message, args...; kws...) =
    startswith(message, "Disabled precompiling") && error("logging failed")
@testset "merged requests for packages that fail outside of a worker" begin
    mkdepottempdir() do depot
        started = joinpath(depot, "started")
        signal = joinpath(depot, "signal")
        project_path = write_precompile_env(depot, [
            ("BlockingPkg", "c2300000-0000-0000-0000-000000000001", String[]),
            ("NoPrecompilePkg", "c2300000-0000-0000-0000-000000000002", String[]),
            ("LoopPkg", "c2300000-0000-0000-0000-000000000003", String[]),
        ])
        write_blocking_pkg(depot, "BlockingPkg", String[], started, signal)
        write(joinpath(depot, "dev", "NoPrecompilePkg", "src", "NoPrecompilePkg.jl"), "__precompile__(false)\nmodule NoPrecompilePkg end")
        errors = Dict("NoPrecompilePkg" => r"NoPrecompilePkg \n *logging failed", "LoopPkg" => r"LoopPkg \n *IOError: stat")
        Sys.iswindows() && delete!(errors, "LoopPkg") # its symlink needs privileges there
        with_precompile_env(depot, project_path) do
            t = @async Logging.with_logger(ThrowingLogger()) do
                Base.Precompilation.precompilepkgs(["BlockingPkg"]; io=IOBuffer(), fancyprint=false)
            end
            wait_until(() -> isfile(started))
            # `stat` throws for a link to itself
            Sys.iswindows() || symlink("LoopPkg", joinpath(depot, "compiled", "v$(VERSION.major).$(VERSION.minor)", "LoopPkg"))
            try
                for name in keys(errors)
                    request = @async Base.Precompilation.precompilepkgs([name]; _from_loading=true, io=IOBuffer(), fancyprint=false)
                    @test timedwait(() -> istaskdone(request), 60) === :ok
                end
            finally
                touch(signal)
            end
            @test_throws collect(values(errors)) fetch(t)
        end
    end
end

# If a run is cancelled while other tasks hold the locks, its worker slots are still released
@testset "finish_worker! in a cancelled scope" begin
    limiter = Base.Precompilation.WorkerLimiter(1, false)
    graph = Base.Precompilation.build_dep_graph(Base.ExplicitEnv(nothing), false, false, Base.PkgId[])
    job = Base.Precompilation.PrecompileJob(Base.Precompilation.RequestedPackages("", graph))
    print_lock, pid_channel = ReentrantLock(), Channel{Int32}(1)
    Base.acquire(limiter)
    Base.Precompilation.set_pid!(job, Int32(1))
    source = Base.CancellationTokenSource()
    Base.cancel!(source)
    t = @lock print_lock @lock pid_channel begin
        t = Base.ScopedValues.with(Base.CANCEL_TOKEN => Base.CancellationToken(source)) do
            @async Base.Precompilation.finish_worker!(limiter, print_lock, job, pid_channel)
        end
        yield()
        @test !istaskdone(t) # waits for the locks
        t
    end
    wait(t)
    @test !isopen(pid_channel)
    @test !Base.Precompilation.has_pid(job)
    @test limiter.active == 0
end

# A package whose cache file lock is held elsewhere waits for it, and says who holds it
@testset "precompilepkgs waits for a held cache file lock" begin
    mkdepottempdir() do depot
        uuid = "c3000000-0000-0000-0000-000000000001"
        project_path = write_precompile_env(depot, [("LockedPkg", uuid, String[])])
        with_precompile_env(depot, project_path) do
            pidfile = Base.compilecache_pidfile_path(Base.PkgId(Base.UUID(uuid), "LockedPkg"))
            mkpath(dirname(pidfile))
            pidlock = Base.mkpidlock_hook(pidfile; stale_age=Base.compilecache_pidlock_stale_age)
            io = Base.BufferStream()
            t = @async try
                Base.Precompilation.precompilepkgs(; io=IOContext(io, :color => false), fancyprint=false)
            finally
                close(io)
            end
            lines = String[]
            try
                while !eof(io)
                    push!(lines, readline(io))
                    occursin("Being precompiled by", last(lines)) && break
                end
            finally
                close(pidlock)
            end
            paths = fetch(t)
            append!(lines, readlines(io))
            @test length(paths) == 1
            @test "    LockedPkg Being precompiled by an async task in this process (pidfile: $pidfile)" in lines
            @test any(startswith("  1 dependency successfully precompiled in"), lines)
        end
    end
end

# While `require` waits for another process to compile the package, other tasks can load and precompile
# packages, also from another environment
@testset "loading a package whose cache file lock is held elsewhere" begin
    mkdepottempdir() do depot
        project_path = write_precompile_env(depot, [("LockedPkg", "c3100000-0000-0000-0000-000000000001", String[])])
        other_project_path = write_precompile_env(joinpath(depot, "other"), [
            ("OtherPkg", "c3100000-0000-0000-0000-000000000002", String[])])
        with_precompile_env(depot, project_path) do
            locked = Base.identify_package("LockedPkg")
            pidfile = Base.compilecache_pidfile_path(locked)
            mkpath(dirname(pidfile))
            pidlock = Base.mkpidlock_hook(pidfile; stale_age=Base.compilecache_pidlock_stale_age)
            t = @async Base.require(locked)
            wait_until(() -> haskey(Base.package_locks, locked))
            Base.set_active_project(other_project_path)
            other = @async Base.require(Base.identify_package("OtherPkg"))
            # SparseArrays calls this without having `require_lock`
            unlocked = @async Base.maybe_cachefile_lock(Returns(:not_held), locked, "")
            try
                @test timedwait(() -> istaskdone(other), 60) === :ok
                @test !istaskdone(t)
            finally
                close(pidlock)
            end
            @test Base.PkgId(fetch(other)).name == "OtherPkg"
            @test Base.PkgId(fetch(t)) == locked
            @test fetch(unlocked) === nothing
        end
    end
end

# A failure relaying a worker's output must not strand the worker on a full pipe.
# Runs in a subprocess so a regression can be timed out and killed.
@testset "precompilepkgs with a failing output stream (single=$single)" for single in (false, true)
    mkdepottempdir() do depot
        project_path = write_precompile_env(depot, [("NoisyPkg", "c4000000-0000-0000-0000-000000000001", String[])])
        write(joinpath(depot, "dev", "NoisyPkg", "src", "NoisyPkg.jl"), """
            module NoisyPkg
            # far more than a pipe buffer holds, in one write: 20000 separate writes take
            # minutes on a loaded Windows machine
            let io = IOBuffer()
                println(io, "NOISY-FIRST")
                for i in 1:20000
                    println(io, "noisy line ", i, " ", "x"^50)
                end
                println(io, "NOISY-LAST")
                write(stdout, take!(io))
            end
            end
            """)
        script = """
            # if this hangs, dump the tasks before the parent kills it; stdout is a buffered
            # file, so the flushes below keep the log showing how far it got
            Timer(270) do _
                ccall(:jl_print_task_backtraces, Cvoid, (Cint,), 0)
                # the precompile worker too, which is waited on and thus in `uvhandles`: on Unix
                # SIGQUIT has it print its tasks into the reported output, on Windows libuv
                # writes a dump of it when CI configures a dump folder. Other tasks mutate
                # `uvhandles`, so snapshot it under its lock and signal outside of it.
                procs = @lock Base.preserve_handle_lock begin
                    filter(h -> h isa Base.Process, collect(keys(Base.uvhandles)))
                end
                for p in procs
                    process_running(p) && kill(p, Base.SIGQUIT)
                end
            end
            # fails the first write of the package's output, then works
            mutable struct FailOnceIO <: IO
                buf::IOBuffer
                failed::Bool
            end
            function Base.unsafe_write(io::FailOnceIO, p::Ptr{UInt8}, n::UInt)
                if !io.failed && occursin("NOISY-FIRST", unsafe_string(p, n))
                    io.failed = true
                    throw(Base.IOError("write: broken pipe (EPIPE)", Base.UV_EPIPE))
                end
                return unsafe_write(io.buf, p, n)
            end
            Base.write(io::FailOnceIO, x::UInt8) = write(io.buf, x)
            io = FailOnceIO(IOBuffer(), false)
            println("precompiling"); flush(stdout)
            paths = try
                Base.Precompilation.precompilepkgs($(single ? "[\"NoisyPkg\"]" : "String[]"); io, fancyprint=false)
            catch
                # the end of the worker's output, which holds its tasks after a hang
                print(last(String(take!(io.buf)), 50_000))
                rethrow()
            end
            println("precompiled"); flush(stdout)
            output = String(take!(io.buf))
            r = findlast("had output during precompilation:", output)
            report = r === nothing ? "" : output[last(r)+1:end]
            println("failed=", io.failed, " cached=", isfile(only(paths)),
                    " reported=", occursin("NOISY-FIRST", report) && occursin("NOISY-LAST", report))
            flush(stdout)
            """
        cmd = addenv(`$(Base.julia_cmd()) --startup-file=no --project=$project_path -e $script`,
                     "JULIA_DEPOT_PATH" => depot)
        log = joinpath(depot, "log.txt")
        p = open(log, "w") do logio
            run(pipeline(cmd; stdout=logio, stderr=logio); wait=false)
        end
        finished = try
            timedwait(() -> process_exited(p), 420) === :ok # leaves time to dump the worker
        finally
            process_exited(p) || kill(p, Base.SIGKILL)
            wait(p)
        end
        output = read(log, String)
        passed = occursin("failed=true cached=true reported=true", output)
        @test finished
        @test success(p)
        @test passed
        finished && success(p) && passed || println(output)
    end
end

# `require` doesn't hold the lock file of a package while it waits for a run that needs it
# Runs in a subprocess so a regression can be timed out and killed.
@testset "loading a package that a running session has not queued yet" begin
    mkdepottempdir() do depot
        project_path = write_precompile_env(depot, [("RequestedPkg", "c3200000-0000-0000-0000-000000000001", String[])])
        script = """
            pkg = Base.identify_package("RequestedPkg")
            run = @async Base.Precompilation.precompilepkgs(; io=devnull)
            while !Base.Precompilation.is_precompiling_in_background()
                yield()
            end
            pending = Base.Precompilation.is_package_pending(pkg)
            Base.require(pkg)
            println("pending=", pending, " cached=", Base.pkgorigins[pkg].cachepath in fetch(run))
            """
        cmd = addenv(`$(Base.julia_cmd()) --startup-file=no --threads=1,0 --project=$project_path -e $script`,
                     "JULIA_DEPOT_PATH" => depot)
        output = IOBuffer()
        p = run(pipeline(cmd; stdout=output, stderr); wait=false)
        timedwait(() -> process_exited(p), 300) === :ok || kill(p, Base.SIGKILL)
        wait(p)
        @test takestring!(output) == "pending=false cached=true\n"
    end
end

# A job for a loading request also waits for a held lock file, but stopping the run ends the wait.
# Outside of the REPL only `JULIA_DEBUG=loading` shows who holds it.
@testset "loading waits for a held cache file lock" begin
    mkdepottempdir() do depot
        uuid = "c3300000-0000-0000-0000-000000000001"
        project_path = write_precompile_env(depot, [("LockedPkg", uuid, String[])])
        with_precompile_env(depot, project_path) do
            pkg = Base.PkgId(Base.UUID(uuid), "LockedPkg")
            pidfile = Base.compilecache_pidfile_path(pkg)
            mkpath(dirname(pidfile))
            pidlock = Base.mkpidlock_hook(pidfile; stale_age=Base.compilecache_pidlock_stale_age)
            load(io) = Base.Precompilation.precompilepkgs([pkg]; _from_loading=true, ignore_loaded=false, io=IOContext(io, :color => false))
            io, merged_io = IOBuffer(), IOBuffer()
            logger = Test.TestLogger(min_level=Logging.Debug)
            waiting() = @lock logger.lock any(logger.logs) do l
                l.group === :loading && occursin("LockedPkg is being precompiled by", l.message)
            end
            t = @async with_logger(() -> load(io), logger)
            local merged
            try
                @test timedwait(waiting, 300) === :ok
                merged = @async load(merged_io)
                wait_until(() -> position(merged_io) > 0 || istaskdone(merged)) # prints that it is merged
                Base.Precompilation.stop_background_precompile(; graceful=false)
                @test timedwait(() -> istaskdone(t), 300) === :ok
            finally
                close(pidlock)
            end
            @test_throws "Precompilation was canceled, so the package was not loaded" wait(merged)
            output = takestring!(io)
            @test !occursin("Being precompiled by", output)
            @test !occursin("failed", output)
        end
    end
end

precompile_test_harness("invalidation for 'foreign-keyed' Preferences") do load_path
    # Test that compile-time preferences invalidate, even when queried from a
    # "foreign" UUID / package namespace
    foreign_uuid_str = "b5f1a95c-d45e-4b9e-84c6-b7ea3b5e5f22"
    foreign_uuid = Base.UUID(foreign_uuid_str)

    # Package that records compile-time preferences for a "foreign" UUID
    write(joinpath(load_path, "PkgCrossPrefs.jl"),
          """
          module PkgCrossPrefs
              # Query preferences for a foreign package UUID (cross-UUID tracking)
              Base.record_compiletime_preference(Base.UUID("$foreign_uuid_str"), "debug")
              # Also query a preference that won't be set
              Base.record_compiletime_preference(Base.UUID("$foreign_uuid_str"), "unset_opt")
          end
          """)

    env_base_dir    = mkpath(joinpath(load_path, "env_base"))
    env_changed_dir = mkpath(joinpath(load_path, "env_changed"))
    env_unset_dir   = mkpath(joinpath(load_path, "env_unset_set"))

    env_base      = joinpath(env_base_dir, "Project.toml")
    env_changed   = joinpath(env_changed_dir, "Project.toml")
    env_unset_set = joinpath(env_unset_dir, "Project.toml")

    write(env_base, """
    [deps]
    PkgForeign = "$foreign_uuid_str"

    [preferences.PkgForeign]
    debug = false
    """)
    write(env_changed, """
    [deps]
    PkgForeign = "$foreign_uuid_str"

    [preferences.PkgForeign]
    debug = true
    """)
    write(env_unset_set, """
    [deps]
    PkgForeign = "$foreign_uuid_str"

    [preferences.PkgForeign]
    debug = false
    unset_opt = "now_set"
    """)

    old_proj = Base.active_project()
    try
        Base.set_active_project(env_base)
        cachefile, _ = Base.compilecache(Base.PkgId("PkgCrossPrefs"))
        pkg_file = joinpath(load_path, "PkgCrossPrefs.jl")

        # Cache is not stale with the original preferences
        @test Base.stale_cachefile(pkg_file, cachefile) !== true
        # Changing the (foreign) preferences makes the cache stale
        Base.set_active_project(env_changed)
        @test Base.stale_cachefile(pkg_file, cachefile) === true
        # Restoring the original preferences makes it not stale again
        Base.set_active_project(env_base)
        @test Base.stale_cachefile(pkg_file, cachefile) !== true
        # Setting a previously-unset preference also causes staleness
        Base.set_active_project(env_unset_set)
        @test Base.stale_cachefile(pkg_file, cachefile) === true
    finally
        Base.set_active_project(old_proj)
    end
end

precompile_test_harness("invalidation for Array and Dict Preferences") do load_path
    # A cache stays valid for equal structured values and goes stale for changed ones
    uuid_str = "c6e1d3a8-4b57-4a0f-9f43-0a6f4f1c2b11"
    write(joinpath(load_path, "PkgStructuredPrefs.jl"),
          """
          module PkgStructuredPrefs
              Base.record_compiletime_preference(Base.UUID("$uuid_str"), "levels")
              Base.record_compiletime_preference(Base.UUID("$uuid_str"), "options")
          end
          """)
    function env(prefs)
        project = joinpath(mkpath(joinpath(load_path, "env_$(hash(prefs))")), "Project.toml")
        write(project, """
              [deps]
              PkgStructured = "$uuid_str"

              [preferences.PkgStructured]
              $prefs
              """)
        return project
    end
    levels = "levels = [1, 2]"
    options = "options = {a = 1, b = [\"x\", {c = true}]}"
    old_proj = Base.active_project()
    try
        Base.set_active_project(env("$levels\n$options"))
        cachefile, _ = Base.compilecache(Base.PkgId("PkgStructuredPrefs"))
        pkg_file = joinpath(load_path, "PkgStructuredPrefs.jl")
        @test Base.stale_cachefile(pkg_file, cachefile) !== true
        Base.set_active_project(env("$levels\noptions = {b = [\"x\", {c = true}], a = 1}"))
        @test Base.stale_cachefile(pkg_file, cachefile) !== true
        Base.set_active_project(env("levels = [1, 2, 3]\n$options"))
        @test Base.stale_cachefile(pkg_file, cachefile) === true
        Base.set_active_project(env("$levels\noptions = {a = 1, b = [\"x\", {c = false}]}"))
        @test Base.stale_cachefile(pkg_file, cachefile) === true
    finally
        Base.set_active_project(old_proj)
    end
end

precompile_test_harness("Preferences hash collision (issue #59344), part 1") do load_path
    # Test for the preference hash collision bug (https://github.com/JuliaLang/julia/issues/59344)
    # related to skipping unset preferences in preference hash
    pkg_uuid_str = "c9de8a70-0fad-4996-b3e2-f9c45bce31af"
    pkg_uuid = Base.UUID(pkg_uuid_str)

    pkg_src_dir = mkpath(joinpath(load_path, "PkgHashCollision", "src"))
    write(joinpath(pkg_src_dir, "PkgHashCollision.jl"),
          """
          module PkgHashCollision
              Base.record_compiletime_preference(Base.UUID("$pkg_uuid_str"), "xyz")
              Base.record_compiletime_preference(Base.UUID("$pkg_uuid_str"), "abc")
          end
          """)
    write(joinpath(load_path, "PkgHashCollision", "Project.toml"), """
          name = "PkgHashCollision"
          uuid = "$pkg_uuid_str"
          """)

    env_xyz_dir = mkpath(joinpath(load_path, "env_xyz"))
    env_abc_dir = mkpath(joinpath(load_path, "env_abc"))

    env_xyz = joinpath(env_xyz_dir, "Project.toml")
    env_abc = joinpath(env_abc_dir, "Project.toml")

    # First config: xyz has the value, abc is unset
    write(env_xyz, """
    [deps]
    PkgHashCollision = "$pkg_uuid_str"

    [preferences.PkgHashCollision]
    xyz = "same_value"
    """)
    # Second config: abc has the same value, xyz is unset
    write(env_abc, """
    [deps]
    PkgHashCollision = "$pkg_uuid_str"

    [preferences.PkgHashCollision]
    abc = "same_value"
    """)

    old_proj = Base.active_project()
    try
        Base.set_active_project(env_xyz)
        cachefile, _ = Base.compilecache(Base.PkgId(pkg_uuid, "PkgHashCollision"))
        pkg_file = joinpath(load_path, "PkgHashCollision", "src", "PkgHashCollision.jl")

        @test Base.stale_cachefile(pkg_file, cachefile) !== true
        Base.set_active_project(env_abc)
        @test Base.stale_cachefile(pkg_file, cachefile) === true
    finally
        Base.set_active_project(old_proj)
    end
end

precompile_test_harness("Preferences hash collision (issue #59344), part 2") do load_path
    # On Julia ≥1.13, `pref = false` and an unset preference triggered a hash collision,
    # causing preference changes not to invalidate. Test that this invalidates as expected.
    pkg_uuid_str = "d2e8c371-1b3f-4f5a-8c7e-9a2b1d4e6f8c"
    pkg_uuid = Base.UUID(pkg_uuid_str)

    pkg_src_dir = mkpath(joinpath(load_path, "PkgFalsePrefs", "src"))
    write(joinpath(pkg_src_dir, "PkgFalsePrefs.jl"),
          """
          module PkgFalsePrefs
              Base.record_compiletime_preference(Base.UUID("$pkg_uuid_str"), "flag")
          end
          """)
    write(joinpath(load_path, "PkgFalsePrefs", "Project.toml"), """
          name = "PkgFalsePrefs"
          uuid = "$pkg_uuid_str"
          """)

    env_false_dir = mkpath(joinpath(load_path, "env_false"))
    env_none_dir  = mkpath(joinpath(load_path, "env_none"))

    env_false = joinpath(env_false_dir, "Project.toml")
    env_none  = joinpath(env_none_dir,  "Project.toml")

    # Compiled with flag = false
    write(env_false, """
    [deps]
    PkgFalsePrefs = "$pkg_uuid_str"

    [preferences.PkgFalsePrefs]
    flag = false
    """)
    # Preference removed entirely
    write(env_none, """
    [deps]
    PkgFalsePrefs = "$pkg_uuid_str"
    """)

    old_proj = Base.active_project()
    try
        Base.set_active_project(env_false)
        cachefile, _ = Base.compilecache(Base.PkgId(pkg_uuid, "PkgFalsePrefs"))
        pkg_file = joinpath(load_path, "PkgFalsePrefs", "src", "PkgFalsePrefs.jl")

        @test Base.stale_cachefile(pkg_file, cachefile) !== true
        Base.set_active_project(env_none)
        @test Base.stale_cachefile(pkg_file, cachefile) === true
    finally
        Base.set_active_project(old_proj)
    end
end

# A request that was merged into a run doesn't wait for the next run, which can start while the request
# still prints its message
struct GatedIO <: IO
    reached::Base.Event
    gate::Base.Event
end
Base.unsafe_write(io::GatedIO, ::Ptr{UInt8}, n::UInt) = (notify(io.reached); wait(io.gate); Int(n))
@testset "precompilation run that starts before a merged request monitors its own" begin
    mkdepottempdir() do depot
        flagfile(name) = joinpath(depot, name)
        names = ("FirstPkg", "MergedPkg", "NextPkg")
        project_path = write_precompile_env(depot, [(name, "c1900000-0000-0000-0000-00000000001$i", String[]) for (i, name) in enumerate(names)])
        for name in ("FirstPkg", "NextPkg")
            write_blocking_pkg(depot, name, String[], flagfile("started_$name"), flagfile("signal_$name"))
        end
        with_precompile_env(depot, project_path) do
            request(name, io=devnull) = @async Base.Precompilation.precompilepkgs([Base.identify_package(name)]; _from_loading=true, io)
            io = GatedIO(Base.Event(), Base.Event())
            try
                first = request("FirstPkg")
                wait_until(() -> isfile(flagfile("started_FirstPkg")) || istaskdone(first))
                merged = request("MergedPkg", io)
                wait(io.reached)
                touch(flagfile("signal_FirstPkg"))
                wait(first)
                next = request("NextPkg")
                wait_until(() -> isfile(flagfile("started_NextPkg")) || istaskdone(next))
                notify(io.gate)
                @test timedwait(() -> istaskdone(merged), 20) === :ok
                @test !istaskdone(next)
                touch(flagfile("signal_NextPkg"))
                @test occursin("MergedPkg", only(fetch(merged)))
                wait(next)
            finally
                foreach(name -> touch(flagfile("signal_$name")), names)
                notify(io.gate)
            end
        end
    end
end

# When the packages that a run was started for are done, it goes on with those of merged requests, but
# takes no more requests. The next request then waits for the run and doesn't interrupt it.
@testset "precompilepkgs request during the merged part of a run" begin
    mkdepottempdir() do depot
        flagfile(name) = joinpath(depot, name)
        names = ("FirstPkg", "MergedPkg", "LatePkg")
        project_path = write_precompile_env(depot, [(name, "c1300000-0000-0000-0000-00000000000$i", String[]) for (i, name) in enumerate(names)])
        for name in ("FirstPkg", "MergedPkg")
            write_blocking_pkg(depot, name, String[], flagfile("started_$name"), flagfile("signal_$name"))
        end
        with_precompile_env(depot, project_path) do
            (; BG, launch_lock) = Base.Precompilation
            request(name) = @async Base.Precompilation.precompilepkgs([Base.identify_package(name)];
                _from_loading=true, ignore_loaded=false, io=IOBuffer(), fancyprint=false)
            requests = Task[]
            try
                for name in ("FirstPkg", "MergedPkg")
                    push!(requests, request(name))
                    wait_until(() -> isfile(flagfile("started_$name")) || istaskdone(requests[1]))
                end
                touch(flagfile("signal_FirstPkg"))
                wait_until(() -> !isopen(BG.work_channel))
                push!(requests, request("LatePkg"))
                wait_until(() -> islocked(launch_lock) || istaskdone(requests[3]))
            finally
                foreach(name -> touch(flagfile("signal_$name")), names)
            end
            for (name, t) in zip(names, requests)
                @test occursin(name, only(fetch(t)))
            end
        end
    end
end

# The requests that are still in the queue when a run stops taking more are handled as well
@testset "requests that are queued when a run stops taking more" begin
    mkdepottempdir() do depot
        project_path = write_precompile_env(depot, [("FirstPkg", "c2000000-0000-0000-0000-000000000001", String[])])
        with_precompile_env(depot, project_path) do
            (; BG, precompilepkgs) = Base.Precompilation
            request() = @async precompilepkgs(["FirstPkg"]; io=devnull)
            wait(request()) # so that the next run is short
            channel = BG.work_channel
            requests = [request()]
            while BG.work_channel === channel || isopen(BG.work_channel)
                append!(requests, [request() for _ in 1:3])
                yield()
            end
            @test all(t -> only(fetch(t)) isa String, requests)
        end
    end
end

# A run can start as soon as the one before it ends. The call that started the earlier one, here
# reading the keys of a terminal, still notices the end.
if !Sys.iswindows() # child-on-fake-pty tests are skipped on Windows (see misc.jl)
    @testset "precompilation run that starts when another one ends" begin
        isdefined(Main, :FakePTYs) || @eval Main include("testhelpers/FakePTYs.jl")
        mkdepottempdir() do depot
            project_path = write_precompile_env(depot, [
                ("FirstPkg", "c1900000-0000-0000-0000-000000000001", String[]),
                ("LatePkg", "c1900000-0000-0000-0000-000000000002", String[])])
            script = """
                (; BG, precompilepkgs) = Base.Precompilation
                load(name) = precompilepkgs([Base.identify_package(name)]; _from_loading=true, ignore_loaded=false)
                channel = BG.work_channel
                late = @async begin
                    while BG.work_channel === channel || isopen(BG.work_channel)
                        yield()
                    end
                    load("LatePkg")
                end
                try load("FirstPkg") catch end
                wait(late; throw=false)
                exit()
                """
            cmd = addenv(`$(Base.julia_cmd()) --startup-file=no -i --project=$project_path -e $script`,
                         "JULIA_DEPOT_PATH" => depot, "TERM" => "dumb")
            pts, ptm = Main.FakePTYs.open_fake_pty()
            p = run(cmd, pts, pts, pts; wait=false)
            Base.close_stdio(pts)
            timeout = Timer(_ -> kill(p, Base.SIGKILL), 300)
            try
                read(ptm)
            catch # EIO once the child has closed its end of the pty
            end
            wait(p)
            close(timeout)
            close(ptm)
            @test success(p)
        end
    end
end

# Workspace sub-environment precompilation should not precompile packages from other sub-environments
@testset "workspace sub-environment precompilation scoping" begin
    mkdepottempdir() do depot
        workspace_path = joinpath(@__DIR__, "project", "Workspaces", "PrecompileExt")
        fooenv_path = joinpath(workspace_path, "FooEnv")

        original_depot_path = copy(Base.DEPOT_PATH)
        old_proj = Base.active_project()
        try
            push!(empty!(DEPOT_PATH), depot)
            # Activate FooEnv (only depends on Foo, not Bar)
            Base.set_active_project(fooenv_path)

            io = IOBuffer()
            ioc = IOContext(io, :color => false)
            Base.Precompilation.precompilepkgs(; io=ioc, fancyprint=false)
            output = String(take!(io))

            # Foo should be precompiled
            @test occursin("Foo", output)
            # Bar should NOT be precompiled (it's in another sub-environment)
            @test !occursin("Bar", output)
        finally
            Base.set_active_project(old_proj)
            append!(empty!(DEPOT_PATH), original_depot_path)
        end
    end
end

# Full workspace precompilation should find the root and recursively include member packages.
@testset "full workspace precompilation" begin
    workspace_path = joinpath(@__DIR__, "project", "Workspaces", "PrecompileExt")
    nested_member_path = joinpath(workspace_path, "Nested", "Baz")
    for active_project in (workspace_path, nested_member_path)
        mkdepottempdir() do depot
            original_depot_path = copy(Base.DEPOT_PATH)
            old_proj = Base.active_project()
            try
                push!(empty!(DEPOT_PATH), depot)
                Base.set_active_project(active_project)

                io = IOBuffer()
                ioc = IOContext(io, :color => false)
                Base.Precompilation.precompilepkgs(; io=ioc, fancyprint=false, manifest=true)
                output = String(take!(io))

                @test occursin("Foo", output)
                @test occursin("Bar", output)
                @test occursin("Baz", output)
            finally
                Base.set_active_project(old_proj)
                append!(empty!(DEPOT_PATH), original_depot_path)
            end
        end
    end
end

# A run compiles the packages of each request for the environment that was active when the request was made,
# also if the environments have different versions of a package, or different preferences for it
@testset "precompilepkgs requests from other environments merged into a running session" begin
    mkdepottempdir() do depot
        started = joinpath(depot, "started")
        signal = joinpath(depot, "signal")
        pkg = Base.PkgId(Base.UUID("c1100000-0000-0000-0000-000000000002"), "DependentPkg")
        project_path = write_precompile_env(depot, [
            ("BlockingPkg", "c1100000-0000-0000-0000-000000000001", String[]),
            (pkg.name, string(pkg.uuid), ["BlockingPkg"]),
            ("UserPkg", "c1100000-0000-0000-0000-000000000003", [pkg.name])])
        write_blocking_pkg(depot, "BlockingPkg", String[], started, signal)
        other_project_path = write_precompile_env(joinpath(depot, "other"), [(pkg.name, string(pkg.uuid), String[])])
        # an environment that only has another preference for the package
        open(joinpath(depot, "dev", pkg.name, "src", "$(pkg.name).jl"), "a") do io
            print(io, "Base.record_compiletime_preference($(repr(pkg.uuid)), \"key\")")
        end
        preference_path = cp(project_path, joinpath(depot, "preference"))
        for (path, key) in (project_path => true, preference_path => 1) # not the same, although `true == 1`
            write(joinpath(path, "LocalPreferences.toml"), "[$(pkg.name)]\nkey = $key\n")
        end
        precompile(io=devnull) = Base.Precompilation.precompilepkgs(; io)
        with_precompile_env(depot, project_path) do
            t = @async precompile()
            try
                wait_until(() -> isfile(started) || istaskdone(t))
                Base.set_active_project(preference_path)
                io = IOBuffer()
                same_version = @async precompile(io)
                wait_until(() -> position(io) > 0) # merged
                Base.set_active_project(other_project_path)
                other = @async precompile()
                @test timedwait(() -> Base.isprecompiled(pkg), 300) === :ok
                touch(signal)
                foreach(wait, (t, other, same_version))
                @test occursin("6 dependencies successfully precompiled", Base.Precompilation.BG.result)
                for path in (project_path, preference_path)
                    Base.set_active_project(path)
                    @test Base.isprecompiled(Base.identify_package("UserPkg"))
                end
            finally
                touch(signal)
            end
        end
    end
end

# `using` looks up its packages in the environment that was active at its start, also if another task
# activates another environment and loads a package from it
@testset "loading packages from two environments at the same time" begin
    mkdepottempdir() do depot
        started = joinpath(depot, "started")
        signal = joinpath(depot, "signal")
        project_path = write_precompile_env(depot, [
            ("BlockingPkg", "c2500000-0000-0000-0000-000000000001", String[]),
            ("FourthPkg", "c2500000-0000-0000-0000-000000000006", String[]),
            ("ThirdPkg", "c2500000-0000-0000-0000-000000000005", ["FourthPkg"]),
            ("SecondPkg", "c2500000-0000-0000-0000-000000000002", ["ThirdPkg"]),
            ("DependentPkg", "c2500000-0000-0000-0000-000000000003", ["BlockingPkg", "SecondPkg"])])
        write_blocking_pkg(depot, "BlockingPkg", String[], started, signal)
        # its code runs in the task of the `using`, and so do the `using` in it
        write(joinpath(depot, "dev", "DependentPkg", "src", "DependentPkg.jl"), """
            __precompile__(false)
            module DependentPkg
            using BlockingPkg
            using SecondPkg
            end
            """)
        other_project_path = write_precompile_env(joinpath(depot, "other"), [
            ("OtherPkg", "c2500000-0000-0000-0000-000000000004", String[])])
        with_precompile_env(depot, project_path) do
            t = @async Base.require(Main, :DependentPkg)
            try
                wait_until(() -> isfile(started) || istaskdone(t))
                Base.set_active_project(other_project_path)
                @test nameof(Base.require(Main, :OtherPkg)) === :OtherPkg
            finally
                touch(signal)
            end
            @test nameof(fetch(t)) === :DependentPkg
            # also where the dependencies of a cache file are looked up
            Base.set_active_project(project_path)
            @test all(name -> haskey(Base.loaded_precompiles, Base.identify_package(name)), ["SecondPkg", "ThirdPkg", "FourthPkg"])
        end
    end
end

# A package is not loaded with its own version of a dependency if another task has loaded another version
# while the package was compiled, but is compiled again for that one
@testset "loading another version of a dependency at the same time" begin
    mkdepottempdir() do depot
        started = joinpath(depot, "started")
        signal = joinpath(depot, "signal")
        dep = ("SharedPkg", "c2700000-0000-0000-0000-000000000001", String[])
        project_path = write_precompile_env(depot, [dep, ("BlockingPkg", "c2700000-0000-0000-0000-000000000002", ["SharedPkg"])])
        write_blocking_pkg(depot, "BlockingPkg", ["SharedPkg"], started, signal)
        other_project_path = write_precompile_env(joinpath(depot, "other"), [dep])
        with_precompile_env(depot, project_path) do
            t = @async Base.require(Main, :BlockingPkg)
            local shared
            try
                wait_until(() -> isfile(started) || istaskdone(t))
                Base.set_active_project(other_project_path)
                shared = Base.require(Main, :SharedPkg)
            finally
                touch(signal)
            end
            pkg = fetch(t)
            @test @invokelatest(getglobal(pkg, :SharedPkg)) === shared
            @test Base.pkgorigins[Base.PkgId(pkg)].cachepath !== nothing # not loaded from source
        end
    end
end

# A run keeps the cache files of another environment that is active when a package has been compiled
@testset "precompilepkgs while another environment is active" begin
    mkdepottempdir() do depot
        started = joinpath(depot, "started")
        signal = joinpath(depot, "signal")
        pkgs = [("BlockingPkg", "c1200000-0000-0000-0000-000000000001", String[]),
                ("DependentPkg", "c1200000-0000-0000-0000-000000000002", ["BlockingPkg"])]
        project_path = write_precompile_env(depot, pkgs)
        write_blocking_pkg(depot, "BlockingPkg", String[], started, signal)
        other_project_path = write_precompile_env(joinpath(depot, "other"), pkgs)
        with_precompile_env(depot, other_project_path) do
            dependent = only(Base.Precompilation.precompilepkgs(["DependentPkg"]; io=devnull))
            Base.set_active_project(project_path)
            t = @async Base.Precompilation.precompilepkgs(; io=devnull)
            try
                wait_until(() -> isfile(started) || istaskdone(t))
                Base.set_active_project(other_project_path)
            finally
                touch(signal)
            end
            wait(t)
            @test isfile(dependent)
        end
    end
end

# If a package is updated or edited during a run, the earlier and the later request can need different
# cache files for it, which have the same slot
@testset "precompilepkgs request after a change of the packages" begin
    mkdepottempdir() do depot
        started = joinpath(depot, "started")
        signal = joinpath(depot, "signal")
        uuid(i) = "c2600000-0000-0000-0000-00000000000$i"
        project_path = write_precompile_env(depot, [
            ("BlockingPkg", uuid(1), String[]),
            ("EarlyPkg", uuid(2), String[]), # both versions are compiled before BlockingPkg is done
            ("LatePkg", uuid(3), ["BlockingPkg"]), # only the new version is
            ("DependentPkg", uuid(4), ["BlockingPkg", "EarlyPkg", "LatePkg"]),
            ("EditedPkg", uuid(5), String[]), # edited without a new version
            ("NextPkg", uuid(6), ["EditedPkg"]), # compiled when the job for EditedPkg is done
            ("LastPkg", uuid(7), ["NextPkg"]), # compiled when the job for NextPkg is done
            ("SharedJobPkg", uuid(8), ["BlockingPkg", "EditedPkg"])])
        write_blocking_pkg(depot, "BlockingPkg", String[], started, signal)
        write_precompile_env(joinpath(depot, "new"), [("EarlyPkg", uuid(2), String[]), ("LatePkg", uuid(3), String[])])
        manifest = joinpath(project_path, "Manifest.toml")
        new_manifest = replace(read(manifest, String), "deps = [\"BlockingPkg\"]\n" => "",
            r"\.\./dev/(EarlyPkg|LatePkg)" => s"../new/dev/\1")
        with_precompile_env(depot, project_path) do
            precompile() = @async Base.Precompilation.precompilepkgs(; io=devnull)
            isprecompiled(name) = Base.isprecompiled(Base.identify_package(name); ignore_loaded=true)
            Base.require(Main, :EditedPkg) # so that its first cache file is not deleted
            requests = [precompile()]
            try
                wait_until(() -> isfile(started) && has_cachefile(depot, "EarlyPkg") && has_cachefile(depot, "LastPkg") ||
                    istaskdone(requests[1]))
                write(manifest, new_manifest)
                write(joinpath(depot, "dev", "EditedPkg", "src", "EditedPkg.jl"), "module EditedPkg\nedited = true\nend\n")
                push!(requests, precompile())
                @test timedwait(() -> all(isprecompiled, ("EarlyPkg", "LatePkg", "NextPkg")), 300) === :ok
            finally
                touch(signal)
            end
            for t in requests
                @test all(isfile, fetch(t))
            end
            @test all(isprecompiled, ("DependentPkg", "SharedJobPkg"))
            # only the files of another version are kept
            @test length(Base.find_all_in_cache_path(Base.identify_package("NextPkg"))) == 1
        end
    end
end

# TypeEq payloads that mention package-image datatypes must be restored as new
# before restore-side type-cache lookup compares them to cached types.
@testset "precompile TypeEq references to new datatypes" begin
    mkdepottempdir() do depot
        project_path = joinpath(depot, "testenv")
        dev_path = joinpath(depot, "dev")
        mkpath(project_path)
        mkpath(dev_path)

        trigger_uuid = "10000000-0000-0000-0000-000000000103"
        parent_uuid = "10000000-0000-0000-0000-000000000104"

        trigger_dir = joinpath(dev_path, "TypeEqTrigger")
        mkpath(joinpath(trigger_dir, "src"))
        write(joinpath(trigger_dir, "Project.toml"), """
            name = "TypeEqTrigger"
            uuid = "$trigger_uuid"
            version = "0.1.0"
            """)
        write(joinpath(trigger_dir, "src", "TypeEqTrigger.jl"), """
            module TypeEqTrigger
            macro latestworld_if_toplevel()
                Expr(Symbol("latestworld-if-toplevel"))
            end
            workload() = tuple(values(Dict(:a => 1))...)
            if ccall(:jl_generating_output, Cint, ()) == 1
                ccall(:jl_tag_newly_inferred_enable, Cvoid, ())
                try
                    @latestworld_if_toplevel
                    workload()
                finally
                    ccall(:jl_tag_newly_inferred_disable, Cvoid, ())
                end
            end
            end
            """)

        parent_dir = joinpath(dev_path, "TypeEqParent")
        mkpath(joinpath(parent_dir, "src"))
        write(joinpath(parent_dir, "Project.toml"), """
            name = "TypeEqParent"
            uuid = "$parent_uuid"
            version = "0.1.0"
            """)
        write(joinpath(parent_dir, "src", "TypeEqParent.jl"), """
            module TypeEqParent
            import Base: range

            abstract type Left{N} end
            abstract type Right{N} end
            struct Iter{C}
                c::C
            end

            Base.iterate(itr::Iter{C}, state::Int=0) where
                {N, C <: Union{Left{N},Right{N}}} =
                    state >= N ? nothing : (0, state + 1)
            Base.BroadcastStyle(::Type{<:Iter{C}}) where
                {N, C <: Union{Left{N},Right{N}}} =
                    Base.BroadcastStyle(NTuple{N,Int})
            Base.broadcastable(itr::Iter{C}) where
                {N, C <: Union{Left{N},Right{N}}} =
                    (itr...,)::NTuple{N,Int}

            comps(c::C) where {N, C <: Union{Left{N},Right{N}}} = Iter(c)
            range(start::T; stop::T, length::Integer=100) where
                {N, T <: Union{Left{N},Right{N}}} =
                    comps(start) .+ comps(stop)
            range(start::T, stop::T; kwargs...) where
                {N, T <: Union{Left{N},Right{N}}} =
                    range(start; stop=stop, kwargs...)

            macro latestworld_if_toplevel()
                Expr(Symbol("latestworld-if-toplevel"))
            end
            function workload()
                for T in (Float64, Int)
                    range(one(T), T(2); length=2)
                end
            end
            if ccall(:jl_generating_output, Cint, ()) == 1
                ccall(:jl_tag_newly_inferred_enable, Cvoid, ())
                try
                    @latestworld_if_toplevel
                    workload()
                finally
                    ccall(:jl_tag_newly_inferred_disable, Cvoid, ())
                end
            end
            end
            """)

        write(joinpath(project_path, "Project.toml"), """
            [deps]
            TypeEqParent = "$parent_uuid"
            TypeEqTrigger = "$trigger_uuid"
            """)
        write(joinpath(project_path, "Manifest.toml"), """
            manifest_format = "2.0"

            [[deps.TypeEqParent]]
            path = "../dev/TypeEqParent"
            uuid = "$parent_uuid"
            version = "0.1.0"

            [[deps.TypeEqTrigger]]
            path = "../dev/TypeEqTrigger"
            uuid = "$trigger_uuid"
            version = "0.1.0"
            """)

        original_depot_path = copy(Base.DEPOT_PATH)
        old_proj = Base.active_project()
        try
            push!(empty!(DEPOT_PATH), depot)
            Base.set_active_project(project_path)
            Base.Precompilation.precompilepkgs(; io=IOBuffer(), fancyprint=false)
            @test Base.require(Main, :TypeEqParent) isa Module
            @test Base.require(Main, :TypeEqTrigger) isa Module
        finally
            Base.set_active_project(old_proj)
            append!(empty!(DEPOT_PATH), original_depot_path)
        end
    end
end

# Issue #61198 - extensions with superset triggers must be in the precompilation dep graph
@testset "precompilation dep graph includes transitively-triggered extensions" begin
    mkdepottempdir() do depot
        project_path = joinpath(depot, "testenv")
        mkpath(project_path)

        parent_uuid = "10000000-0000-0000-0000-000000000023"
        triga_uuid  = "10000000-0000-0000-0000-000000000050"
        trigb_uuid  = "20000000-0000-0000-0000-000000000001"
        top_uuid    = "10000000-0000-0000-0000-000000000064"

        # ParentPkg with two extensions: ExtA triggered by TrigA,
        # ExtAB triggered by [TrigA, TrigB] (superset of ExtA's triggers)
        parent_dir = joinpath(depot, "dev", "ParentPkg")
        mkpath(joinpath(parent_dir, "src"))
        mkpath(joinpath(parent_dir, "ext"))
        write(joinpath(parent_dir, "Project.toml"), """
            name = "ParentPkg"
            uuid = "$parent_uuid"
            version = "0.1.0"

            [weakdeps]
            TrigA = "$triga_uuid"
            TrigB = "$trigb_uuid"

            [extensions]
            ExtA = "TrigA"
            ExtAB = ["TrigA", "TrigB"]
            """)
        write(joinpath(parent_dir, "src", "ParentPkg.jl"), """
            module ParentPkg
            end
            """)
        write(joinpath(parent_dir, "ext", "ExtA.jl"), """
            module ExtA
            using ParentPkg, TrigA
            end
            """)
        write(joinpath(parent_dir, "ext", "ExtAB.jl"), """
            module ExtAB
            using ParentPkg, TrigA, TrigB
            end
            """)

        triga_dir = joinpath(depot, "dev", "TrigA")
        mkpath(joinpath(triga_dir, "src"))
        write(joinpath(triga_dir, "Project.toml"), """
            name = "TrigA"
            uuid = "$triga_uuid"
            version = "0.1.0"
            """)
        write(joinpath(triga_dir, "src", "TrigA.jl"), """
            module TrigA
            end
            """)

        trigb_dir = joinpath(depot, "dev", "TrigB")
        mkpath(joinpath(trigb_dir, "src"))
        write(joinpath(trigb_dir, "Project.toml"), """
            name = "TrigB"
            uuid = "$trigb_uuid"
            version = "0.1.0"
            """)
        write(joinpath(trigb_dir, "src", "TrigB.jl"), """
            module TrigB
            end
            """)

        # TopPkg depends on ParentPkg + both triggers, so both extensions fire
        top_dir = joinpath(depot, "dev", "TopPkg")
        mkpath(joinpath(top_dir, "src"))
        write(joinpath(top_dir, "Project.toml"), """
            name = "TopPkg"
            uuid = "$top_uuid"
            version = "0.1.0"

            [deps]
            ParentPkg = "$parent_uuid"
            TrigA = "$triga_uuid"
            TrigB = "$trigb_uuid"
            """)
        write(joinpath(top_dir, "src", "TopPkg.jl"), """
            module TopPkg
            using ParentPkg, TrigA, TrigB
            end
            """)

        write(joinpath(project_path, "Project.toml"), """
            [deps]
            ParentPkg = "$parent_uuid"
            TrigA = "$triga_uuid"
            TrigB = "$trigb_uuid"
            TopPkg = "$top_uuid"
            """)

        write(joinpath(project_path, "Manifest.toml"), """
            manifest_format = "2.0"

            [[deps.ParentPkg]]
            path = "../dev/ParentPkg/"
            uuid = "$parent_uuid"
            version = "0.1.0"

            [deps.ParentPkg.weakdeps]
            TrigA = "$triga_uuid"
            TrigB = "$trigb_uuid"

            [deps.ParentPkg.extensions]
            ExtA = "TrigA"
            ExtAB = ["TrigA", "TrigB"]

            [[deps.TrigA]]
            path = "../dev/TrigA/"
            uuid = "$triga_uuid"
            version = "0.1.0"

            [[deps.TrigB]]
            path = "../dev/TrigB/"
            uuid = "$trigb_uuid"
            version = "0.1.0"

            [[deps.TopPkg]]
            deps = ["ParentPkg", "TrigA", "TrigB"]
            path = "../dev/TopPkg/"
            uuid = "$top_uuid"
            version = "0.1.0"
            """)

        original_depot_path = copy(Base.DEPOT_PATH)
        old_proj = Base.active_project()
        try
            push!(empty!(DEPOT_PATH), depot)
            Base.set_active_project(project_path)

            # a request builds the extensions it triggers only in packages already precompiled
            parent = Base.PkgId(Base.UUID(parent_uuid), "ParentPkg")
            exta = Base.PkgId(Base.uuid5(parent.uuid, "ExtA"), "ExtA")
            extab = Base.PkgId(Base.uuid5(parent.uuid, "ExtAB"), "ExtAB")
            Base.Precompilation.precompilepkgs(["TrigA"]; io=IOBuffer(), fancyprint=false)
            @test Base.isprecompiled([parent, exta]) == [false, false]
            Base.Precompilation.precompilepkgs(["ParentPkg"]; io=IOBuffer(), fancyprint=false)
            @test Base.isprecompiled([exta, extab]) == [true, false]
            Base.Precompilation.precompilepkgs(["TrigB"]; io=IOBuffer(), fancyprint=false)
            @test Base.isprecompiled(extab)

            # First precompilation: compile everything
            Base.Precompilation.precompilepkgs(; io=IOBuffer(), fancyprint=false)

            # Second precompilation: should not recompile anything
            io = IOBuffer()
            Base.Precompilation.precompilepkgs(; io, fancyprint=false)
            @test isempty(takestring!(io))
        finally
            Base.set_active_project(old_proj)
            append!(empty!(DEPOT_PATH), original_depot_path)
        end
    end
end

# Test that warn_loaded names loaded packages and counts affected dependents
@testset "warn_loaded names packages and counts dependents" begin
    Sys.iswindows() || isdefined(Main, :FakePTYs) || @eval Main include("testhelpers/FakePTYs.jl")
    mkdepottempdir() do depot; mktempdir() do dir
        # Create LoadedDep old source — loaded at the start of the script
        loaded_dep_old_path = joinpath(dir, "dev", "LoadedDepOld")
        mkpath(joinpath(loaded_dep_old_path, "src"))
        write(joinpath(loaded_dep_old_path, "Project.toml"),
              """
              name = "LoadedDep"
              uuid = "a1a1a1a1-0000-0000-0000-000000000001"
              version = "0.1.0"
              """)
        write(joinpath(loaded_dep_old_path, "src", "LoadedDep.jl"),
              """
              module LoadedDep
              const _v = 1  # old version marker forces a different build_id
              end
              """)

        # Create LoadedDep new source — resolved by the environment after switching
        loaded_dep_new_path = joinpath(dir, "dev", "LoadedDepNew")
        mkpath(joinpath(loaded_dep_new_path, "src"))
        write(joinpath(loaded_dep_new_path, "Project.toml"),
              """
              name = "LoadedDep"
              uuid = "a1a1a1a1-0000-0000-0000-000000000001"
              version = "0.2.0"
              """)
        write(joinpath(loaded_dep_new_path, "src", "LoadedDep.jl"),
              """
              module LoadedDep
              const _v = 2  # new version marker forces a different build_id
              end
              """)

        # Create DepUser — depends on LoadedDep
        depuser_path = joinpath(dir, "dev", "DepUser")
        mkpath(joinpath(depuser_path, "src"))
        write(joinpath(depuser_path, "Project.toml"),
              """
              name = "DepUser"
              uuid = "b2b2b2b2-0000-0000-0000-000000000002"
              version = "0.1.0"

              [deps]
              LoadedDep = "a1a1a1a1-0000-0000-0000-000000000001"
              """)
        write(joinpath(depuser_path, "src", "DepUser.jl"),
              """
              module DepUser
              import LoadedDep
              end
              """)

        # old_project: used to load the old version of LoadedDep
        old_project_path = joinpath(dir, "old_project")
        mkpath(old_project_path)
        write(joinpath(old_project_path, "Project.toml"),
              """
              [deps]
              LoadedDep = "a1a1a1a1-0000-0000-0000-000000000001"
              """)
        write(joinpath(old_project_path, "Manifest.toml"),
              """
              manifest_format = "2.0"

              [[deps.LoadedDep]]
              path = "../dev/LoadedDepOld/"
              uuid = "a1a1a1a1-0000-0000-0000-000000000001"
              version = "0.1.0"
              """)

        # new_project: resolved after loading old version; has LoadedDep new source
        new_project_path = joinpath(dir, "new_project")
        mkpath(new_project_path)
        write(joinpath(new_project_path, "Project.toml"),
              """
              [deps]
              DepUser = "b2b2b2b2-0000-0000-0000-000000000002"
              LoadedDep = "a1a1a1a1-0000-0000-0000-000000000001"
              """)
        write(joinpath(new_project_path, "Manifest.toml"),
              """
              manifest_format = "2.0"

              [[deps.DepUser]]
              deps = ["LoadedDep"]
              path = "../dev/DepUser/"
              uuid = "b2b2b2b2-0000-0000-0000-000000000002"
              version = "0.1.0"

              [[deps.LoadedDep]]
              path = "../dev/LoadedDepNew/"
              uuid = "a1a1a1a1-0000-0000-0000-000000000001"
              version = "0.2.0"
              """)

        # Load the old LoadedDep first, then switch to the new project whose manifest
        # resolves a different source for LoadedDep — this causes a build_id mismatch
        # and should trigger the warn_loaded warning.
        script = """
            using LoadedDep
            Base.set_active_project($(repr(new_project_path)))
            Base.Precompilation.precompilepkgs(; fancyprint=false, warn_loaded=true)
            """

        cmd = addenv(`$(Base.julia_cmd()) --startup-file=no --project=$(old_project_path) -e $script`,
                     "JULIA_DEPOT_PATH" => depot)

        out = Base.PipeEndpoint()
        log = @async read(out, String)
        try
            proc = run(pipeline(cmd, stdout=out, stderr=out))
            @test success(proc)
        catch
            @show fetch(log)
            rethrow()
        end
        output = fetch(log)
        @test occursin("currently loaded", output)
        @test occursin("LoadedDep", output)

        # Run `script` in a child that loads packages as in the REPL: `-i` so the loading-time
        # precompile output is not suppressed; the script ends with `exit()` so the fallback
        # REPL never starts on the non-tty stdin afterwards (EPIPE on CI).
        function loading_output(script; flags=``, project=old_project_path, env=(), depot=depot)
            cmd = addenv(`$(Base.julia_cmd()) --startup-file=no --color=no -i $flags --project=$project -e $script`,
                         "JULIA_DEPOT_PATH" => depot, env...)
            out = Base.PipeEndpoint()
            log = @async read(out, String)
            try
                proc = run(pipeline(cmd, stdin=devnull, stdout=out, stderr=out))
                @test success(proc)
            catch
                @show fetch(log)
                rethrow()
            end
            return fetch(log)
        end
        conflict_script(disable_parallel) = """
            using LoadedDep
            Base.set_active_project($(repr(new_project_path)))
            Base.disable_parallel_precompile = $disable_parallel
            using DepUser
            exit()
            """
        flags_message = "The existing caches were built with different compilation options"
        check_bounds = Base.JLOptions().check_bounds == 1 ? "no" : "yes"

        # Loading DepUser with the old LoadedDep still loaded recompiles it for the loaded
        # version; the cause is explained under the header (no tty here, so no `c` to cancel
        # offered) and not repeated in the summary.
        output = loading_output(conflict_script(false))
        @test occursin("LoadedDep is loaded at a different version than in the manifest, so its dependents are being precompiled.", output)
        @test occursin("Mixing versions may violate compat requirements and cause unexpected errors.", output)
        @test occursin("To use the manifest version instead, restart julia with `--project` set.", output)
        @test !occursin("were precompiled", output)
        @test !occursin("currently loaded", output)
        @test !occursin(flags_message, output)

        # With other compilation options every cache is rejected for its flags, which is explained.
        using_depuser = "using DepUser\nexit()"
        output = loading_output(using_depuser; flags=`--check-bounds=$check_bounds`, project=new_project_path)
        @test occursin(flags_message, output)
        @test !occursin("is loaded at a different version", output)

        # Once the source changes, the cache left with the other options is still rejected for
        # its flags, but that is not why DepUser is precompiling.
        depuser_src = joinpath(depuser_path, "src", "DepUser.jl")
        edit_depuser(line) = write(depuser_src, replace(read(depuser_src, String), "module DepUser\n" => "module DepUser\n$line\n"))
        edit_depuser("const EDITED = true")
        output = loading_output(using_depuser; project=new_project_path)
        @test occursin("DepUser", output)
        @test !occursin(flags_message, output)

        # Without a parallel session, loading compiles serially and must still say so.
        # Flip `--check-bounds` and edit DepUser again so none of the caches above can be reused.
        edit_depuser("const EDITED_AGAIN = true")
        output = loading_output(conflict_script(true); flags=`--check-bounds=$check_bounds`)
        @test occursin("Info: Precompiling DepUser", output)

        # With DepUser only in an environment later in the load path, the loader takes LoadedDep
        # from the active project, at another version than DepUser's manifest gives.
        edit_depuser("const EDITED_STACKED = true")
        stacked = ("JULIA_LOAD_PATH" => join(["@", new_project_path, "@stdlib"], Sys.iswindows() ? ';' : ':'),)
        output = loading_output(using_depuser; env=stacked)
        @test occursin("DepUser is from ", output)
        @test occursin("where LoadedDep has a different version than in the active environment,\n  so it is being precompiled against the active environment's version.", output)
        @test occursin("To avoid this, give LoadedDep the same version in both environments.", output)
        @test !occursin("is loaded at a different version", output)
        output = loading_output(using_depuser; env=stacked)
        @test !occursin("has a different version", output)

        # Outside the REPL the report is brief: a header naming the package and a summary, with
        # no line per package and no escape codes. `-q` silences it.
        julia_without_q = `$(filter(!=("-q"), collect(Base.julia_cmd())))`
        function noninteractive_output(flags)
            cmd = addenv(`$julia_without_q --startup-file=no --color=no $flags --project=$new_project_path -e "using DepUser"`,
                         "JULIA_DEPOT_PATH" => depot)
            out = Pipe()
            proc = run(pipeline(cmd, stdin=devnull, stdout=out, stderr=out); wait=false)
            close(out.in)
            output = read(out, String)
            @test success(proc)
            return output
        end
        edit_depuser("const EDITED_BRIEF = true")
        output = noninteractive_output(``)
        @test startswith(output, "Precompiling DepUser...\n")
        @test occursin("1 dependency successfully precompiled", output)
        @test !occursin("✓", output)
        @test !occursin('\e', output)
        edit_depuser("const EDITED_QUIET = true")
        @test isempty(noninteractive_output(`-q`))

        # On a tty the explanation offers `c`; canceling must stop the load, not load DepUser
        # from source without a cache. DepUser's precompile sleeps so there is time to cancel.
        if !Sys.iswindows()
            edit_depuser("get(ENV, \"DEPUSER_SLOW\", \"\") == \"1\" && sleep(60)")
            script = """
                using LoadedDep
                Base.set_active_project($(repr(new_project_path)))
                Base.disable_parallel_precompile = false
                try
                    @eval using DepUser
                catch err
                    println("load failed: ", sprint(showerror, err))
                end
                println("DepUser defined: ", isdefined(Main, :DepUser))
                exit()
                """
            cmd = addenv(`$(Base.julia_cmd()) --startup-file=no --color=no -i --project=$(old_project_path) -e $script`,
                         "JULIA_DEPOT_PATH" => depot, "DEPUSER_SLOW" => "1", "TERM" => "dumb")
            pts, ptm = Main.FakePTYs.open_fake_pty()
            p = run(cmd, pts, pts, pts; wait=false)
            Base.close_stdio(pts)
            output = readuntil(ptm, "press `c` to cancel", keep=true)
            write(ptm, "c")
            sleep(0.5)
            write(ptm, "\r")
            buf = IOBuffer()
            try
                while !eof(ptm)
                    write(buf, readavailable(ptm))
                end
            catch # EIO once the child has closed its end of the pty
            end
            wait(p)
            close(ptm)
            output *= String(take!(buf))
            @test success(p)
            @test occursin("LoadedDep is loaded at a different version", output)
            @test occursin("load failed: Precompilation was canceled", output)
            @test occursin("DepUser defined: false", output)

            # Keys are only read on the foreground task, so a load from another task
            # must not offer `c`.
            edit_depuser("const EDITED_BACKGROUND = true")
            script = """
                using LoadedDep
                Base.set_active_project($(repr(new_project_path)))
                Base.disable_parallel_precompile = false
                wait(@async @eval using DepUser)
                println("DepUser defined: ", isdefined(Main, :DepUser))
                exit()
                """
            cmd = addenv(`$(Base.julia_cmd()) --startup-file=no --color=no -i --project=$(old_project_path) -e $script`,
                         "JULIA_DEPOT_PATH" => depot, "TERM" => "dumb")
            pts, ptm = Main.FakePTYs.open_fake_pty()
            p = run(cmd, pts, pts, pts; wait=false)
            Base.close_stdio(pts)
            buf = IOBuffer()
            try
                while !eof(ptm)
                    write(buf, readavailable(ptm))
                end
            catch # EIO once the child has closed its end of the pty
            end
            wait(p)
            close(ptm)
            output = String(take!(buf))
            @test success(p)
            @test occursin("LoadedDep is loaded at a different version", output)
            @test occursin("restart julia with `--project` set.", output)
            @test !occursin("press `c`", output)
            @test occursin("DepUser defined: true", output)
        end

        # many conflicting packages are listed five at a time
        @test Base.Precompilation.format_names_list(["A"]) == "A"
        @test Base.Precompilation.format_names_list(["A", "B"]) == "A and B"
        @test Base.Precompilation.format_names_list(["A", "B", "C", "D", "E", "F", "G"]) == "A, B, C, D, E, and 2 more"
        @test endswith(Base.Precompilation.loaded_conflicts_message(["A"], false; ongoing=true, cancelable=false, default_env=true),
                       "  To use the manifest version instead, restart julia.")
        @test Base.Precompilation.loaded_conflicts_message(["A", "B"], false; ongoing=false, cancelable=true, default_env=false) ==
            "  A and B are loaded at different versions than in the manifest, so their dependents were precompiled.\n" *
            "  Mixing versions may violate compat requirements and cause unexpected errors.\n" *
            "  To use the manifest versions instead, restart julia with `--project` set."
        @test Base.Precompilation.env_display_name(joinpath(DEPOT_PATH[1], "environments", "v1.14")) == "@v1.14"
        @test Base.Precompilation.env_display_name(new_project_path) == Base.contractuser(new_project_path)

        # When the manifest moves a loaded package to another version, as an update in the
        # REPL does, loading a dependent builds only the dependent, against the loaded version.
        mkdepottempdir() do depot
            same_project_path = joinpath(dir, "same_project")
            mkpath(same_project_path)
            for file in ("Project.toml", "Manifest.toml")
                cp(joinpath(old_project_path, file), joinpath(same_project_path, file))
            end
            script = """
                using LoadedDep
                for file in ("Project.toml", "Manifest.toml")
                    cp(joinpath($(repr(new_project_path)), file), joinpath($(repr(same_project_path)), file); force=true)
                end
                using DepUser
                println(stderr, "DepUser defined: ", isdefined(Main, :DepUser))
                exit()
                """
            output = loading_output(script; project=same_project_path, depot)
            @test occursin("LoadedDep is loaded at a different version", output)
            @test count("✓ LoadedDep", output) == 1
            @test !occursin("missing from the cache", output)
            @test !occursin("failed", output)
            @test occursin("DepUser defined: true", output)
        end
    end end
end

# Test that precompilepkgs recompiles a cached dependent of a loaded package when the
# environment now resolves a different version of that package. The dependent's cache is
# built against the loaded version, so a check that trusts loaded modules considers it fresh.
@testset "precompilepkgs recompiles dependents of a loaded package at another version" begin
    mkdepottempdir() do depot; mktempdir() do dir
        for (dirname, marker, version) in (("LoadedDepOld", 1, "0.1.0"), ("LoadedDepNew", 2, "0.2.0"))
            path = joinpath(dir, "dev", dirname)
            mkpath(joinpath(path, "src"))
            write(joinpath(path, "Project.toml"),
                  """
                  name = "LoadedDep"
                  uuid = "a1a1a1a1-0000-0000-0000-000000000001"
                  version = "$version"
                  """)
            write(joinpath(path, "src", "LoadedDep.jl"),
                  """
                  module LoadedDep
                  const _v = $marker
                  end
                  """)
        end
        depuser_path = joinpath(dir, "dev", "DepUser")
        mkpath(joinpath(depuser_path, "src"))
        write(joinpath(depuser_path, "Project.toml"),
              """
              name = "DepUser"
              uuid = "b2b2b2b2-0000-0000-0000-000000000002"
              version = "0.1.0"

              [deps]
              LoadedDep = "a1a1a1a1-0000-0000-0000-000000000001"
              """)
        write(joinpath(depuser_path, "src", "DepUser.jl"),
              """
              module DepUser
              import LoadedDep
              end
              """)
        for (project, loaded_dep_dir, version) in (("old_project", "LoadedDepOld", "0.1.0"), ("new_project", "LoadedDepNew", "0.2.0"))
            project_path = joinpath(dir, project)
            mkpath(project_path)
            write(joinpath(project_path, "Project.toml"),
                  """
                  [deps]
                  DepUser = "b2b2b2b2-0000-0000-0000-000000000002"
                  LoadedDep = "a1a1a1a1-0000-0000-0000-000000000001"
                  """)
            write(joinpath(project_path, "Manifest.toml"),
                  """
                  manifest_format = "2.0"

                  [[deps.DepUser]]
                  deps = ["LoadedDep"]
                  path = "../dev/DepUser/"
                  uuid = "b2b2b2b2-0000-0000-0000-000000000002"
                  version = "0.1.0"

                  [[deps.LoadedDep]]
                  path = "../dev/$loaded_dep_dir/"
                  uuid = "a1a1a1a1-0000-0000-0000-000000000001"
                  version = "$version"
                  """)
        end
        old_project_path = joinpath(dir, "old_project")
        new_project_path = joinpath(dir, "new_project")

        # Cache DepUser against the old LoadedDep
        @test success(addenv(`$(Base.julia_cmd()) --startup-file=no --project=$(old_project_path) -e 'using DepUser'`,
                             "JULIA_DEPOT_PATH" => depot))

        # Load the old LoadedDep, switch to the project that resolves the new one, and precompile.
        # DepUser has to be rebuilt against the new LoadedDep although the loaded one still matches
        # its existing cache. Report which LoadedDep build the freshest DepUser cache requires.
        script = """
            using LoadedDep
            Base.set_active_project($(repr(new_project_path)))
            Base.Precompilation.precompilepkgs(; fancyprint=false)
            dep = Base.identify_package("LoadedDep")
            depuser = Base.identify_package("DepUser")
            new_dep_build, _ = Base.parse_cache_buildid(Base.compilecache_freshest_path(dep; ignore_loaded=true))
            depuser_cache = Base.compilecache_freshest_path(depuser; ignore_loaded=true)
            io = open(depuser_cache)
            Base.isvalid_cache_header(io)
            required_modules = Base.parse_cache_header(io, depuser_cache)[3]
            close(io)
            required_dep_build = only(build_id for (pkg, build_id) in required_modules if pkg == dep)
            println("DEPUSER_REBUILT_AGAINST_NEW_DEP=", required_dep_build == new_dep_build)
            """
        cmd = addenv(`$(Base.julia_cmd()) --startup-file=no --project=$(old_project_path) -e $script`,
                     "JULIA_DEPOT_PATH" => depot)
        logfile = joinpath(dir, "precompile.log")
        proc = run(pipeline(ignorestatus(cmd), stdout=logfile, stderr=logfile))
        output = read(logfile, String)
        @test success(proc) || (println(output); false)
        @test occursin("DEPUSER_REBUILT_AGAINST_NEW_DEP=true", output)
    end end
end

# Test that warn_loaded does not warn when the loaded dep is already at the correct version
@testset "warn_loaded does not warn when loaded dep matches env version" begin
    mkdepottempdir() do depot; mktempdir() do dir
        loaded_dep_path = joinpath(dir, "dev", "LoadedDep")
        mkpath(joinpath(loaded_dep_path, "src"))
        write(joinpath(loaded_dep_path, "Project.toml"),
              """
              name = "LoadedDep"
              uuid = "a1a1a1a1-0000-0000-0000-000000000001"
              version = "0.1.0"
              """)
        write(joinpath(loaded_dep_path, "src", "LoadedDep.jl"),
              """
              module LoadedDep
              end
              """)

        depuser_path = joinpath(dir, "dev", "DepUser")
        mkpath(joinpath(depuser_path, "src"))
        write(joinpath(depuser_path, "Project.toml"),
              """
              name = "DepUser"
              uuid = "b2b2b2b2-0000-0000-0000-000000000002"
              version = "0.1.0"

              [deps]
              LoadedDep = "a1a1a1a1-0000-0000-0000-000000000001"
              """)
        write(joinpath(depuser_path, "src", "DepUser.jl"),
              """
              module DepUser
              import LoadedDep
              end
              """)

        project_path = joinpath(dir, "project")
        mkpath(project_path)
        write(joinpath(project_path, "Project.toml"),
              """
              [deps]
              DepUser = "b2b2b2b2-0000-0000-0000-000000000002"
              LoadedDep = "a1a1a1a1-0000-0000-0000-000000000001"
              """)
        # Manifest points to the same source as what gets loaded — versions match
        write(joinpath(project_path, "Manifest.toml"),
              """
              manifest_format = "2.0"

              [[deps.DepUser]]
              deps = ["LoadedDep"]
              path = "../dev/DepUser/"
              uuid = "b2b2b2b2-0000-0000-0000-000000000002"
              version = "0.1.0"

              [[deps.LoadedDep]]
              path = "../dev/LoadedDep/"
              uuid = "a1a1a1a1-0000-0000-0000-000000000001"
              version = "0.1.0"
              """)

        # Load LoadedDep first (caching it), then run precompilepkgs — the env resolves the
        # same version that is loaded, so no version-mismatch warning should appear.
        script = """
            using LoadedDep
            Base.Precompilation.precompilepkgs(; fancyprint=false, warn_loaded=true)
            """

        cmd = addenv(`$(Base.julia_cmd()) --startup-file=no --project=$(project_path) -e $script`,
                     "JULIA_DEPOT_PATH" => depot)

        out = Base.PipeEndpoint()
        log = @async read(out, String)
        try
            proc = run(pipeline(cmd, stdout=out, stderr=out))
            @test success(proc)
        catch
            @show fetch(log)
            rethrow()
        end
        output = fetch(log)
        @test !occursin("currently loaded", output)
    end end
end

# PR #61915: a precompiled value with an inline `Type{Union{}}` field used to abort
# in `record_memoryrefs_inside` while writing the cache, because the `TypeEq` field
# type is laid out as the singleton `typeof(Union{})` `DataType`.
precompile_test_harness("Type{Union{}} inline field") do dir
    TypeBottomField = :TypeBottomField61915
    write(joinpath(dir, "$TypeBottomField.jl"),
          """
          module $TypeBottomField
              struct HoldsBottom
                  t::Type{Union{}}
                  x::Int
              end
              const X = HoldsBottom(Union{}, 7)
          end
          """)
    @test Base.compilecache(Base.PkgId(string(TypeBottomField))) isa Tuple
    @eval using $TypeBottomField
    @test (@eval $TypeBottomField.X.x) == 7
    @test (@eval $TypeBottomField.X.t) === Union{}
end

# A package image activates all its methods in one world, so the dispatch cache entries
# they shadow are invalidated in one pass afterwards. When several of its methods shadow
# the same specialization, that pass must check each of their signatures.
precompile_test_harness("dispatch cache entries shadowed by one image") do dir
    write(joinpath(dir, "ShadowedBase.jl"),
          """
          module ShadowedBase
              # the cache entries for other arguments are guarded against AbstractString
              j(@nospecialize(x)) = :old
              j(::AbstractString) = :str
              k(@nospecialize(x)) = :old
              k(::AbstractString) = :str
          end
          """)
    write(joinpath(dir, "ShadowingMethods.jl"),
          """
          module ShadowingMethods
              using ShadowedBase
              # the guard covers one of the two new methods; the other must still
              # invalidate, whichever of them is checked first
              ShadowedBase.j(::Int) = :new_int
              ShadowedBase.j(::String) = :new_string
              ShadowedBase.k(::String) = :new_string
              ShadowedBase.k(::Int) = :new_int
          end
          """)
    @test Base.compilecache(Base.PkgId("ShadowedBase")) isa Tuple
    @test Base.compilecache(Base.PkgId("ShadowingMethods")) isa Tuple
    @eval using ShadowedBase
    j, k = @eval (ShadowedBase.j, ShadowedBase.k)
    # fill the dispatch caches
    for fn in (j, k)
        @test Base.invokelatest(fn, 1) === :old
        @test Base.invokelatest(fn, :s) === :old
        @test Base.invokelatest(fn, "s") === :str
    end
    @eval using ShadowingMethods
    for fn in (j, k)
        @test Base.invokelatest(fn, 1) === :new_int
        @test Base.invokelatest(fn, :s) === :old
        @test Base.invokelatest(fn, "s") === :new_string
    end
end

# `--math-mode=ieee` changes the generated code, so sessions with and without it need
# package images of their own.
precompile_test_harness("package images and --math-mode") do dir
    Base.CacheFlags().use_pkgimages || return
    for (name, uuid, deps, body) in (
            ("MathModeDep", "3a5b7c3e-41b5-4a53-8f7c-6a4c3ce0f7a1", "",
             "hasnan(x) = @fastmath x != x"),
            ("MathModePkg", "9d2b6a52-0c0e-4c6b-b0f5-0f7e5e0f3f52",
             "[deps]\nMathModeDep = \"3a5b7c3e-41b5-4a53-8f7c-6a4c3ce0f7a1\"",
             "using MathModeDep; hasnan(x) = @fastmath x != x"))
        mkpath(joinpath(dir, name, "src"))
        write(joinpath(dir, name, "Project.toml"),
              """
              name = "$name"
              uuid = "$uuid"
              version = "0.1.0"
              $deps
              """)
        write(joinpath(dir, name, "src", "$name.jl"),
              """
              module $name
              $body
              precompile(hasnan, (Float64,))
              end
              """)
    end
    code = """
        using MathModePkg
        for m in (MathModePkg.MathModeDep, MathModePkg)
            println(m.hasnan(NaN))
            println(Base.pkgorigins[Base.PkgId(m)].cachepath)
        end
        """
    sep = Sys.iswindows() ? ';' : ':'
    function run_mode(mode)
        cmd = addenv(`$(Base.julia_cmd()) --startup-file=no --math-mode=$mode -e $code`,
                     "JULIA_LOAD_PATH" => dir,
                     "JULIA_DEPOT_PATH" => joinpath(dir, "depot") * sep)
        dep, depcache, pkg, pkgcache = readlines(cmd)
        return (dep, pkg), (depcache, pkgcache)
    end

    result, user = run_mode("user")
    @test result == ("false", "false")
    result, ieee = run_mode("ieee")
    @test result == ("true", "true")
    # both images are kept, and used again
    @test run_mode("user") == (("false", "false"), user)
    @test run_mode("ieee") == (("true", "true"), ieee)
    for (a, b) in zip(user, ieee)
        @test sort(filter(endswith(".ji"), readdir(dirname(a); join=true))) == sort([a, b])
    end
end

# Options in `JULIA_LLVM_ARGS` can change the code, so a session without them must not use a
# package image that was compiled with them.
precompile_test_harness("package images and JULIA_LLVM_ARGS") do dir
    Base.CacheFlags().use_pkgimages || return
    mkpath(joinpath(dir, "LLVMArgsPkg", "src"))
    write(joinpath(dir, "LLVMArgsPkg", "Project.toml"),
          """
          name = "LLVMArgsPkg"
          uuid = "3c0e6d0b-58a5-4c0b-9b43-1f0c3b7f2d11"
          version = "0.1.0"
          """)
    write(joinpath(dir, "LLVMArgsPkg", "src", "LLVMArgsPkg.jl"),
          """
          module LLVMArgsPkg
          f(x) = x + 1
          precompile(f, (Int,))
          end
          """)
    code = "using LLVMArgsPkg; print(Base.pkgorigins[Base.PkgId(LLVMArgsPkg)].cachepath)"
    sep = Sys.iswindows() ? ';' : ':'
    image_used(llvm_args) = read(addenv(`$(Base.julia_cmd()) --startup-file=no -e $code`,
                                        "JULIA_LOAD_PATH" => dir,
                                        "JULIA_DEPOT_PATH" => joinpath(dir, "depot") * sep,
                                        "JULIA_LLVM_ARGS" => llvm_args), String)

    special = image_used("-vectorize-loops=false")
    @test image_used("-vectorize-loops=false") == special
    plain = image_used(nothing)
    @test plain != special
    @test image_used("") == plain
    # an image without options serves all sessions
    @test image_used("-vectorize-slp=false") == plain
    # both are kept
    @test isfile(special)
    @test sort(filter(endswith(".ji"), readdir(dirname(plain); join=true))) == sort([plain, special])
end

# Cache rejection reasons and how they are reported when loading triggers precompilation:
# caches left behind by another version of Julia collapse into one generic message, while
# actionable reasons (e.g. changed source) are reported by name without version noise.
precompile_test_harness("cache rejection reasons") do dir
    pkgfile = joinpath(dir, "RejectReasons.jl")
    write(pkgfile,
          """
          module RejectReasons
          end
          """)
    cachefile, _ = Base.compilecache(Base.PkgId("RejectReasons"))

    # fresh cache: nothing recorded, nothing reported
    reasons = Dict{Symbol,Int}()
    @test Base.stale_cachefile(pkgfile, cachefile; reasons) !== true
    @test isempty(reasons)
    @test Base.list_reasons(reasons) == ""

    # a cache left in the depot after updating Julia fails the header check, which
    # embeds the Julia version and commit (simulated here with junk bytes); that
    # alone reports only the generic version message
    oldcache = joinpath(dirname(cachefile), "RejectReasons_oldversion.ji")
    write(oldcache, fill(0xff, 1024))
    reasons = Dict{Symbol,Int}()
    @test Base.stale_cachefile(pkgfile, oldcache; reasons) === true
    @test reasons == Dict(:incompatible_header => 1)
    @test Base.list_reasons(reasons) == " (no compatible cache for this version of Julia)"

    # a cache for different flags is rejected before the rest of its header is read,
    # so this works even for a cache file that ends right after the flags
    if Base.CacheFlags().use_pkgimages # without pkgimages, the flags are not checked
        flagscache = joinpath(dirname(cachefile), "RejectReasons_flagsonly.ji")
        header = open(cachefile) do io
            Base.isvalid_cache_header(io)
            Base.read_cache_flags(io)
            nbytes = position(io)
            read(seekstart(io), nbytes)
        end
        write(flagscache, header)
        cf = Base.CacheFlags()
        requested_flags = Base.CacheFlags(cf; check_bounds = cf.check_bounds == 1 ? 2 : 1)
        reasons = Dict{Symbol,Int}()
        @test Base.stale_cachefile(pkgfile, flagscache; reasons, requested_flags) === true
        @test reasons == Dict(:flags_mismatch => 1)
    end

    # changing the source makes the compatible cache stale for an actionable reason
    write(pkgfile,
          """
          module RejectReasons
          f() = 1
          end
          """)
    reasons = Dict{Symbol,Int}()
    @test Base.stale_cachefile(pkgfile, cachefile; reasons) === true
    @test length(reasons) == 1
    @test only(keys(reasons)) in (:mtime_changed, :fsize_changed, :content_changed)
    msg = Base.list_reasons(reasons)
    @test startswith(msg, " (cache not reused: ")

    # actionable reasons are reported over rejections of other-version caches
    Base.record_reason(reasons, :incompatible_header)
    @test Base.list_reasons(reasons) == msg

    # a dependency loaded at a different version is reported by name
    @test Base.list_reasons(Dict(Symbol("dep_loaded_incompatible:Foo") => 1)) ==
        " (cache not reused: Foo is already loaded at a different version)"

    # rejections of caches that weren't the ones searched for are never reported
    @test Base.list_reasons(Dict(:buildid_mismatch => 2)) == ""
    @test Base.list_reasons(nothing) == ""

    # the full counted list, including internal reasons, is available at debug level
    @test_logs (:debug, r"Caches not reused: 2 for different build identifier") min_level=Logging.Debug match_mode=:any Base.list_reasons(Dict(:buildid_mismatch => 2))
end

# `include(mapexpr, …)` records its non-identity `mapexpr` into a per-root-module side-table
# (`Base.include_mapexprs`) that is serialized into the package image, so the exact transform
# used at precompile time is recoverable after load (used by revision tools such as Revise).
precompile_test_harness("include mapexpr persistence") do dir
    Pkg = :IncludeMapexpr9f2c
    write(joinpath(dir, "plain.jl"), "p = 1\n")
    write(joinpath(dir, "named.jl"), "n = 2\n")
    write(joinpath(dir, "closure.jl"), "c = 2\n")
    write(joinpath(dir, "submod.jl"), "s = 2\n")
    write(joinpath(dir, "$Pkg.jl"),
          """
          module $Pkg
              # named-function transform: bump an integer rhs by 40
              bump40(ex) = (Meta.isexpr(ex, :(=)) && ex.args[2] isa Int && (ex.args[2] = ex.args[2] + 40); ex)
              # closure capturing state computed at load time -- the case that could NOT be
              # reconstructed by re-parsing, only by serializing the actual object
              const OFFSET = 40
              addoffset = let off = OFFSET
                  ex -> (Meta.isexpr(ex, :(=)) && ex.args[2] isa Int && (ex.args[2] = ex.args[2] + off); ex)
              end

              include("plain.jl")               # identity: must NOT be recorded
              include(bump40, "named.jl")       # include(mapexpr, path)
              include(addoffset, "closure.jl")  # state-capturing closure
              module Sub end
              Base.include(bump40, Sub, "submod.jl")  # include(mapexpr, mod, path)
          end
          """)
    @test Base.compilecache(Base.PkgId(string(Pkg))) isa Tuple
    @eval using $Pkg
    M = @eval $Pkg

    # The transforms actually executed (load-time behavior), via the package's own includes
    @test M.p == 1                # untransformed
    @test M.n == 42               # bump40
    @test M.c == 42               # addoffset (closure)
    @test M.Sub.s == 42           # include(mapexpr, mod, path)

    # A package with only identity includes records nothing (the common, zero-allocation case).
    NoMx = :IncludeMapexprNone9f2c
    write(joinpath(dir, "$NoMx.jl"), "module $NoMx\n    include(\"plain.jl\")\nend\n")
    @test Base.compilecache(Base.PkgId(string(NoMx))) isa Tuple
    @eval using $NoMx
    @test Base.include_mapexprs(@eval $NoMx) === nothing

    # The side-table survived precompilation and is keyed by (including_module, abspath)
    mapexprs = Base.include_mapexprs(M)
    @test mapexprs isa Dict{Tuple{Module,String},Any}
    plainpath   = normpath(joinpath(dir, "plain.jl"))
    namedpath   = normpath(joinpath(dir, "named.jl"))
    closurepath = normpath(joinpath(dir, "closure.jl"))
    submodpath  = normpath(joinpath(dir, "submod.jl"))
    @test !haskey(mapexprs, (M, plainpath))           # identity is never recorded
    @test haskey(mapexprs, (M, namedpath))
    @test haskey(mapexprs, (M, closurepath))
    @test haskey(mapexprs, (M.Sub, submodpath))       # keyed by the including (sub)module

    # The recorded objects are the actual functions, captured state and all: applying the
    # deserialized closure reproduces the +OFFSET transform. `invokelatest` because the package
    # (hence these methods) was loaded in this same world.
    @test Base.invokelatest(mapexprs[(M, namedpath)], Expr(:(=), :z, 2)) == Expr(:(=), :z, 42)
    @test Base.invokelatest(mapexprs[(M, closurepath)], Expr(:(=), :z, 2)) == Expr(:(=), :z, 42)

    # Exactly the three non-identity includes were recorded (the identity one was not).
    @test length(mapexprs) == 3
end

precompile_test_harness("cancellation source relinking") do dir
    write(joinpath(dir, "CancelRelink.jl"),
          """
          module CancelRelink
              using Base: CancellationToken, CancellationTokenSource
              const ROOT = CancellationTokenSource()
              const LEFT = CancellationTokenSource(CancellationToken(ROOT))
              const RIGHT = CancellationTokenSource(CancellationToken(ROOT))
              const CHILD = CancellationTokenSource(CancellationToken(LEFT), CancellationToken(RIGHT))
          end
          """)
    Base.compilecache(Base.PkgId("CancelRelink"))
    @eval using CancelRelink
    invokelatest() do
        # the sources were serialized into the package image with their weak
        # child lists dropped; loading must have relinked them under their
        # parents so that cancellation still propagates through the diamond
        @test CancelRelink.CHILD.nparents == 2
        @test Base._cancel_parent(CancelRelink.CHILD, 1) === CancelRelink.LEFT
        @test !Base.iscancelled(CancelRelink.CHILD)
        Base.cancel!(CancelRelink.ROOT)
        @test Base.iscancelled(CancelRelink.LEFT)
        @test Base.iscancelled(CancelRelink.RIGHT)
        @test Base.iscancelled(CancelRelink.CHILD)
    end
end

precompile_test_harness("cancellation relink under cancelled external parent") do dir
    write(joinpath(dir, "CancelExtA.jl"),
          """
          module CancelExtA
              using Base: CancellationTokenSource
              const A_ROOT = CancellationTokenSource()
          end
          """)
    write(joinpath(dir, "CancelExtB.jl"),
          """
          module CancelExtB
              using CancelExtA
              using Base: CancellationToken, CancellationTokenSource
              const B_MID = CancellationTokenSource(CancellationToken(CancelExtA.A_ROOT))
              const B_CHILD = CancellationTokenSource(CancellationToken(B_MID))
              const B_GRAND = CancellationTokenSource(CancellationToken(B_CHILD))
              # a cancel! interrupted mid-walk (state raised, children not
              # visited) captured in the image: load-time propagation must
              # not treat the already-raised state as having been walked
              Base._raise_state!(B_CHILD, 0x01)
          end
          """)
    Base.compilecache(Base.PkgId("CancelExtA"))
    Base.compilecache(Base.PkgId("CancelExtB"))
    @eval using CancelExtA
    invokelatest() do
        Base.cancel!(CancelExtA.A_ROOT)
    end
    @eval using CancelExtB
    invokelatest() do
        # CancelExtB's sources re-attached at load time under the already-
        # cancelled A_ROOT: B_MID is born cancelled during its relink, and
        # that state must reach every descendant regardless of the order in
        # which the image's fixups relinked them - including through
        # B_CHILD, whose already-cancelled (but never walked) state must
        # not prune the propagation
        @test Base.iscancelled(CancelExtB.B_MID)
        @test Base.iscancelled(CancelExtB.B_CHILD)
        @test Base.iscancelled(CancelExtB.B_GRAND)
    end
end

precompile_test_harness("pkgimage type cache dedup") do dir
    # Check deduplication when a type precedes its supertype in the image.
    # The unused IFD binding preserves that order.
    write(joinpath(dir, "DedupColors.jl"),
          """
          module DedupColors
              export CAbstractGray, CGray
              abstract type CAbstractGray{T} end
              struct CGray{T} <: CAbstractGray{T}
                  val::T
              end
              Base.adjoint(c::CAbstractGray) = c
          end
          """)
    write(joinpath(dir, "DedupTrigger.jl"),
          """
          module DedupTrigger
              using DedupColors

              const IFD = Dict{UInt16, Any}

              function readdata!(target::AbstractArray)
                  fill!(reinterpret(UInt8, view(target, 1:length(target))), 0x00)
              end

              function load()
                  ifd = IFD()
                  ifd[0x0106] = UInt16(1)
                  type = Int(ifd[0x0106]) == 2 ? Ref : CGray
                  pixeltype = type{UInt8}
                  cache = Array{pixeltype}(undef, 2, 2)
                  readdata!(cache)
                  Matrix(cache')
              end

              load()
          end
          """)
    Base.compilecache(Base.PkgId("DedupColors"))
    Base.compilecache(Base.PkgId("DedupTrigger"))
    @eval using DedupColors
    M = invokelatest() do
        Memory{DedupColors.CGray{UInt8}}
    end
    @eval using DedupTrigger
    invokelatest() do
        CGrayU8 = DedupColors.CGray{UInt8}
        for T in (Memory{CGrayU8}, DenseVector{CGrayU8})
            tn = T.name
            n = 0
            for t in tn.cache
                if t isa DataType && t.name === tn &&
                        length(t.parameters) == length(T.parameters) &&
                        all(i -> t.parameters[i] === T.parameters[i], eachindex(T.parameters))
                    n += 1
                end
            end
            @test n == 1
        end
        @test M === Memory{DedupColors.CGray{UInt8}}
    end
end

precompile_test_harness("pkgimage types with a new parameter are cached before they are compared") do dir
    # Caching `X` compares it with the cached arrays of unions, which computes the
    # supertype of `Matrix{W}` and so instantiates `Y`: it must find the image's.
    write(joinpath(dir, "NewParamSuper.jl"),
          """
          module NewParamSuper
              struct W end
              const X = Vector{Union{Nothing, Matrix{W}}}
              const Y = DenseMatrix{W}
              const Z = AbstractMatrix{W}
          end
          """)
    Base.compilecache(Base.PkgId("NewParamSuper"))
    @eval using NewParamSuper
    invokelatest() do
        W = NewParamSuper.W
        # `===` compares types by name and parameters
        same(a, b) = pointer_from_objref(a) == pointer_from_objref(b)
        @test same(supertype(Matrix{W}), NewParamSuper.Y)
        @test same(DenseMatrix{W}, NewParamSuper.Y)
        @test same(supertype(NewParamSuper.Y), NewParamSuper.Z)
        @test same(AbstractMatrix{W}, NewParamSuper.Z)
    end
end

precompile_test_harness("pkgimage types with a new parameter are cached after the uniquing loop") do dir
    # Until the uniquing loop is done, the parameters of `F1` and `F2` may reach
    # image copies of types, so the lookups of `K1`, `K2` and `K3` in that loop
    # must not find them in the cache to compare with.
    write(joinpath(dir, "NewParamUnion.jl"),
          """
          module NewParamUnion
              struct W end
              struct P{T} end
              const F1 = Pair{Union{Missing, P{Tuple{Int8,UInt16}}}, W}
              const F2 = Pair{Union{Missing, Vector{P{Int8}}}, W}
              const K1 = Pair{Union{Missing, Tuple{Int16,UInt8}}, Tuple{Int8,UInt16}}
              const K2 = Pair{Union{Nothing, Vector{Tuple{Int8,UInt16}}}, Int}
              const K3 = Pair{Union{Missing, Vector{Tuple{UInt8,UInt16}}}, Vector{Tuple{Int8,UInt16}}}
              f(x::Pair{Union{Missing, Vector{Tuple{Int8,UInt16}}}, W}) = 1
          end
          """)
    Base.compilecache(Base.PkgId("NewParamUnion"))
    @eval using NewParamUnion
    invokelatest() do
        M = NewParamUnion
        same(a, b) = pointer_from_objref(a) == pointer_from_objref(b)
        @test same(M.F1, Pair{Union{Missing, M.P{Tuple{Int8,UInt16}}}, M.W})
        @test same(M.F2, Pair{Union{Missing, Vector{M.P{Int8}}}, M.W})
        @test same(M.K1, Pair{Union{Missing, Tuple{Int16,UInt8}}, Tuple{Int8,UInt16}})
        @test same(M.K2, Pair{Union{Nothing, Vector{Tuple{Int8,UInt16}}}, Int})
        @test same(M.K3, Pair{Union{Missing, Vector{Tuple{UInt8,UInt16}}}, Vector{Tuple{Int8,UInt16}}})
    end
end

precompile_test_harness("pkgimage type cache dedup with unset supertype") do dir
    # An existing instantiation whose supertype, unset in the image it came from, was
    # never computed must be reused even though another image brings that supertype
    # in as a new type (#64260).
    write(joinpath(dir, "UnsetSuperDep.jl"),
          """
          module UnsetSuperDep
              abstract type A{T} end
              struct S{T} <: A{Vector{T}} end
              const V{T} = S{Vector{T}}
              struct Bounded{T,U<:S{T}} end
              const P0 = S{Tuple{Int}}
              const P1 = S{Tuple{Char}}
          end
          """)
    write(joinpath(dir, "UnsetSuperUser.jl"),
          """
          module UnsetSuperUser
              using UnsetSuperDep: S
              # the supertype precedes the type itself in the image
              const P = Any[supertype(S{Tuple{Int}}), S{Tuple{Int}}]
          end
          """)
    Base.compilecache(Base.PkgId("UnsetSuperDep"))
    Base.compilecache(Base.PkgId("UnsetSuperUser"))
    @eval using UnsetSuperDep
    T = invokelatest(() -> UnsetSuperDep.P0)
    @test !isdefined(T, :super)
    # inference looks at the supertype of the bound, which is unset, too
    B = invokelatest(() -> UnsetSuperDep.Bounded)
    @test !isdefined(Base.unwrap_unionall(B).parameters[2].ub, :super)
    @test invokelatest(() -> Base.infer_return_type((T, U) -> UnsetSuperDep.Bounded{T,U}, (Type, Type))) <: Type
    # a raw read of the unset slot is not folded to a throw
    @test invokelatest(() -> Base.infer_return_type(() -> getfield(UnsetSuperDep.P0, :super))) !== Union{}
    # nor is it moved out of a loop, in front of the call that fills the slot
    last_supertype(t::DataType, n) = (s = nothing; for _ in 1:n; s = supertype(t); end; s)
    P1 = invokelatest(() -> UnsetSuperDep.P1)
    @test !isdefined(P1, :super)
    @test invokelatest(last_supertype, P1, 1) === supertype(P1)
    @eval using UnsetSuperUser
    invokelatest() do
        @test UnsetSuperUser.P[2] === T
        @test UnsetSuperUser.P[1] === supertype(T)
    end
    # the loaded body of `V` has its supertype unset; instantiating it after the
    # definition must not grow `partial`, which only a definition drains
    tn = T.name
    npartial() = isdefined(tn, :partial) ? length(tn.partial) : 0
    n = npartial()
    for i in 1:3
        @eval $(Symbol(:unset_super_f, i))(::UnsetSuperDep.V{X}, ::X) where {X} = $i
    end
    @test npartial() == n
end

precompile_test_harness("system image without native code of a type with an unset supertype") do dir
    # `Vector{S}` is loaded with its supertype unset. Whether the image stores the source
    # of `f` depends on a subtype query, which computes it after the type was queued.
    write(joinpath(dir, "HeapImageDep.jl"),
          """
          module HeapImageDep
              struct S end
              # foldable but not inlineable, so the package image stores its source
              Base.@assume_effects :foldable @noinline f(v::AbstractVector, n::Int) =
                  n < 2 ? length(v) : f(v, n - 1) + f(v, n - 2)
              precompile(f, (Vector{S}, Int))
          end
          """)
    Base.compilecache(Base.PkgId("HeapImageDep"))
    ji_file = joinpath(dir, "sys.ji")
    cmd = addenv(`$(Base.julia_cmd()) --startup-file=no --output-ji $ji_file -e "using HeapImageDep"`,
                 "JULIA_LOAD_PATH" => join(LOAD_PATH, Sys.iswindows() ? ';' : ':'),
                 "JULIA_DEPOT_PATH" => join(DEPOT_PATH, Sys.iswindows() ? ';' : ':'))
    err = IOBuffer()
    @test success(pipeline(cmd; stderr=err))
    @test String(take!(err)) == "" # shows the objects that were not queued
    @test isfile(ji_file)
end

precompile_test_harness("pkgimage value parameters of new types") do dir
    # A lookup hashes a value parameter through its type's field types, so a type that
    # is new to the process must have them while the imports are resolved.
    write(joinpath(dir, "NewValueTypesDep.jl"),
          """
          module NewValueTypesDep
              struct P{T}; a::Int8; b::T; end
          end
          """)
    write(joinpath(dir, "NewValueTypesUser.jl"),
          """
          module NewValueTypesUser
              using NewValueTypesDep: P
              const V = Any[Val{P{Int}(1, 2)}, Val{(:a, P{Float64}(1, 2.0))},
                            Val{P{P{Int}}(1, P{Int}(3, 4))}]
          end
          """)
    Base.compilecache(Base.PkgId("NewValueTypesDep"))
    Base.compilecache(Base.PkgId("NewValueTypesUser"))
    @eval using NewValueTypesDep
    @eval using NewValueTypesUser
    invokelatest() do
        P, V = NewValueTypesDep.P, NewValueTypesUser.V
        @test V[1] === Val{P{Int}(1, 2)}
        @test V[2] === Val{(:a, P{Float64}(1, 2.0))}
        @test V[3] === Val{P{P{Int}}(1, P{Int}(3, 4))}
    end
end

precompile_test_harness("pkgimage objects with TypeVars") do dir
    # types that are `===` can have different `TypeVar`s, which must not change in an image
    write(joinpath(dir, "BoundTypeVars.jl"),
          """
          module BoundTypeVars
              const DictAlias = Dict{K,V} where {K,V}
              samevar() = Base.inferencebarrier(DictAlias).var === DictAlias.var
              precompile(samevar, ())
              const nt1 = (; type = Ref{T} where T<:Real)
              const nt2 = (; type = Ref{T} where T<:Real)
              const var2 = nt2.type.var
          end
          """)
    Base.compilecache(Base.PkgId("BoundTypeVars"))
    @eval using BoundTypeVars
    invokelatest() do
        @test BoundTypeVars.samevar()
        @test BoundTypeVars.nt2.type.var === BoundTypeVars.var2
    end
end

precompile_test_harness("pkgimage type lookup that instantiates a supertype") do dir
    # Looking up `Y` compares it with `X`, which an assertions build does by
    # renaming a `UnionAll` parameter. That instantiates `Lvl{Info{1},(2,),T}`,
    # and with it the supertype `Sup{Info{1}}`, new to the process.
    write(joinpath(dir, "LookupSuperDep.jl"),
          """
          module LookupSuperDep
              abstract type Sup{L} end
              struct Lvl{L,S,T} <: Sup{L} end
              struct Info{N} end
          end
          """)
    write(joinpath(dir, "LookupSuperUser.jl"),
          """
          module LookupSuperUser
              using LookupSuperDep: Lvl, Info
              const X = Pair{Lvl{Info{1}, (1,)}, Int}
              const Y = Pair{Lvl{Info{1}, (2,)}, Float64}
          end
          """)
    Base.compilecache(Base.PkgId("LookupSuperDep"))
    Base.compilecache(Base.PkgId("LookupSuperUser"))
    @eval using LookupSuperDep
    @eval using LookupSuperUser
    invokelatest() do
        Lvl, Info, Sup = LookupSuperDep.Lvl, LookupSuperDep.Info, LookupSuperDep.Sup
        @test LookupSuperUser.X === Pair{Lvl{Info{1}, (1,)}, Int}
        @test LookupSuperUser.Y === Pair{Lvl{Info{1}, (2,)}, Float64}
        @test supertype(Lvl{Info{1}, (2,), Int}) === Sup{Info{1}}
    end
end

precompile_test_harness("pkgimage lazy supertype asked for by its own declaration") do dir
    # `S{Int}` loads with its supertype unset. Instantiating its declaration looks
    # up `W{Union{S{Int}, Nothing}}`, and comparing that with `W{Union{Z, Nothing}}`
    # asks `S{Int} <: Z`, which needs the supertype being computed. In the same way,
    # `W{Union{Int, A}}` is compared with `W{Union{Int, S1{Int}}}` from the image, and
    # `W{Union{Nothing, A{Int}}}` with `W{Union{Nothing, A{Int}, S2{Int}}}`.
    write(joinpath(dir, "SelfSuperDep.jl"),
          """
          module SelfSuperDep
              abstract type Z end
              abstract type A{X} end
              struct W{X} end
          end
          """)
    write(joinpath(dir, "SelfSuperUser.jl"),
          """
          module SelfSuperUser
              using SelfSuperDep: A, W
              struct S{T} <: A{W{Union{S{T}, Nothing}}} end
              struct S1{T} <: A{W{Union{T, A}}}; x::W{Union{T, S1{T}}}; end
              struct S2{T} <: A{W{Union{Nothing, A{T}}}}; x::W{Union{Nothing, A{T}, S2{T}}}; end
              const X, X1, X2 = S{Int}, S1{Int}, S2{Int}
          end
          """)
    Base.compilecache(Base.PkgId("SelfSuperDep"))
    Base.compilecache(Base.PkgId("SelfSuperUser"))
    @eval using SelfSuperDep
    @eval SelfSuperDep.W{Union{SelfSuperDep.Z, Nothing}}
    @eval using SelfSuperUser
    invokelatest() do
        X = Base.inferencebarrier(SelfSuperUser.X)
        A, W = SelfSuperDep.A, SelfSuperDep.W
        @test supertype(X) === A{W{Union{X, Nothing}}}
        @test supertype(SelfSuperUser.X1) === A{W{Union{Int, A}}}
        @test supertype(SelfSuperUser.X2) === A{W{Union{Nothing, A{Int}}}}
    end
end

# Interactive precompile output has to keep its colors: a TTY's implied `:color` must survive
# the driver's conversion of a raw stream to `IOContext{IO}` (#62970 dropped it). Run a real
# precompile in a child whose stderr is a pty and look for the color escapes in its output.
if !Sys.iswindows() # child-on-fake-pty tests are skipped on Windows (see misc.jl)
    @testset "precompile output to a TTY is colored" begin
        isdefined(Main, :FakePTYs) || @eval Main include("testhelpers/FakePTYs.jl")
        mkdepottempdir() do depot
            pkg_path = joinpath(depot, "dev", "ColorTTY")
            mkpath(joinpath(pkg_path, "src"))
            write(joinpath(pkg_path, "src", "ColorTTY.jl"), "module ColorTTY end\n")
            write(joinpath(pkg_path, "Project.toml"),
                """
                name = "ColorTTY"
                uuid = "c010f000-0000-0000-0000-000000000001"
                version = "0.1.0"
                """)
            write(joinpath(pkg_path, "Manifest.toml"),
                """
                julia_version = "$(VERSION.major).$(VERSION.minor).0"
                manifest_format = "2.0"

                [[deps.ColorTTY]]
                path = "."
                uuid = "c010f000-0000-0000-0000-000000000001"
                version = "0.1.0"
                """)
            # `stderr` is passed through untouched so the driver has to wrap the raw TTY itself
            cmd = addenv(`$(Base.julia_cmd()) --color=yes --startup-file=no --project=$pkg_path -e 'Base.Precompilation.precompilepkgs(["ColorTTY"]; fancyprint=false)'`,
                         "JULIA_DEPOT_PATH" => depot)
            pts, ptm = Main.FakePTYs.open_fake_pty()
            p = run(cmd, devnull, pts, pts; wait=false)
            Base.close_stdio(pts)
            output = IOBuffer()
            try
                while !eof(ptm)
                    write(output, readavailable(ptm))
                end
            catch # EIO once the child has closed its end of the pty
            end
            wait(p)
            close(ptm)
            out = String(take!(output))
            @test success(p)
            @test occursin("ColorTTY", out)
            @test occursin("\e[32m", out) # the green ✓ of the precompiled package
        end
    end
end

# A package loaded in this session whose cache file has since been evicted (#63187):
# a dependent or extension precompiled afterwards cannot be built against the loaded
# build id, so it must be loaded from source in this session rather than fail.
# Windows keeps a loaded package's .ji open, so the eviction cannot be staged there.
@testset "loaded dependency with evicted cache" begin
    Sys.iswindows() && return
    mkdepottempdir() do depot
        project_path = joinpath(depot, "testenv")
        mkpath(project_path)
        parent_uuid = "c1000000-0000-0000-0000-000000000001"
        trigger_uuid = "c2000000-0000-0000-0000-000000000002"
        dependent_uuid = "c3000000-0000-0000-0000-000000000003"

        parent_dir = joinpath(depot, "dev", "EvictParent")
        mkpath(joinpath(parent_dir, "src"))
        mkpath(joinpath(parent_dir, "ext"))
        write(joinpath(parent_dir, "Project.toml"), """
            name = "EvictParent"
            uuid = "$parent_uuid"
            version = "0.1.0"

            [weakdeps]
            EvictTrigger = "$trigger_uuid"

            [extensions]
            EvictParentTriggerExt = "EvictTrigger"
            """)
        write(joinpath(parent_dir, "src", "EvictParent.jl"), """
            module EvictParent
            f(x) = error("extension not loaded")
            end
            """)
        write(joinpath(parent_dir, "ext", "EvictParentTriggerExt.jl"), """
            module EvictParentTriggerExt
            using EvictParent, EvictTrigger
            EvictParent.f(x::Int) = "extension loaded"
            end
            """)

        trigger_dir = joinpath(depot, "dev", "EvictTrigger")
        mkpath(joinpath(trigger_dir, "src"))
        write(joinpath(trigger_dir, "Project.toml"), """
            name = "EvictTrigger"
            uuid = "$trigger_uuid"
            version = "0.1.0"
            """)
        write(joinpath(trigger_dir, "src", "EvictTrigger.jl"), """
            module EvictTrigger
            end
            """)

        dependent_dir = joinpath(depot, "dev", "EvictDependent")
        mkpath(joinpath(dependent_dir, "src"))
        write(joinpath(dependent_dir, "Project.toml"), """
            name = "EvictDependent"
            uuid = "$dependent_uuid"
            version = "0.1.0"

            [deps]
            EvictParent = "$parent_uuid"
            """)
        write(joinpath(dependent_dir, "src", "EvictDependent.jl"), """
            module EvictDependent
            using EvictParent
            const parent = EvictParent
            end
            """)

        write(joinpath(project_path, "Project.toml"), """
            [deps]
            EvictParent = "$parent_uuid"
            EvictTrigger = "$trigger_uuid"
            EvictDependent = "$dependent_uuid"
            """)
        write(joinpath(project_path, "Manifest.toml"), """
            manifest_format = "2.0"

            [[deps.EvictParent]]
            path = "../dev/EvictParent/"
            uuid = "$parent_uuid"
            version = "0.1.0"

            [deps.EvictParent.weakdeps]
            EvictTrigger = "$trigger_uuid"

            [deps.EvictParent.extensions]
            EvictParentTriggerExt = "EvictTrigger"

            [[deps.EvictTrigger]]
            path = "../dev/EvictTrigger/"
            uuid = "$trigger_uuid"
            version = "0.1.0"

            [[deps.EvictDependent]]
            deps = ["EvictParent"]
            path = "../dev/EvictDependent/"
            uuid = "$dependent_uuid"
            version = "0.1.0"
            """)

        julia = addenv(`$(Base.julia_cmd()) --startup-file=no --project=$project_path`,
                       "JULIA_DEPOT_PATH" => depot, "JULIA_LOAD_PATH" => "@")
        run(`$julia -e "using EvictParent, EvictTrigger, EvictDependent"`)

        # Load the parent, then evict every cache file, as a concurrent process compiling
        # the same packages for other flags under JULIA_MAX_NUM_PRECOMPILE_FILES would.
        # Only the .ji files go; a missing .ji is enough for a cache miss. The dependent
        # and the extension then have to be recompiled against a parent whose loaded build
        # id is no longer on disk.
        preamble = """
            using EvictParent
            const parent = EvictParent
            for (root, _, files) in walkdir(joinpath(DEPOT_PATH[1], "compiled")), file in files
                endswith(file, ".ji") && rm(joinpath(root, file))
            end
            """
        function run_after_eviction(name, body)
            outfile = joinpath(depot, "evict_$(name)_out.txt")
            errfile = joinpath(depot, "evict_$(name)_err.txt")
            proc = run(pipeline(ignorestatus(`$julia -e $(preamble * body)`); stdout=outfile, stderr=errfile))
            out = read(outfile, String)
            err = read(errfile, String)
            if !success(proc) || !occursin("evicted cache ok", out)
                println(stderr, "evicted-cache $name run failed\nstdout:\n", out, "stderr:\n", err)
            end
            @test success(proc)
            @test occursin("evicted cache ok", out)
            # the strict worker must not fail outright, and the session must not load a
            # second copy of the parent from the recompiled cache
            @test !occursin("not available with flags", err)
            @test !occursin("Replacing module", err)
            @test !occursin("failed to create a usable precompiled cache file", err)
            @test !occursin("Error during loading of extension", err)
        end
        run_after_eviction("dependent", """
            using EvictDependent
            EvictDependent.parent === parent || error("EvictDependent is bound to a different EvictParent")
            Base.loaded_modules[Base.PkgId(parent)] === parent || error("EvictParent was replaced")
            println("evicted cache ok")
            """)
        run_after_eviction("extension", """
            using EvictTrigger
            EvictParent.f(1) == "extension loaded" || error("extension not loaded")
            Base.loaded_modules[Base.PkgId(parent)] === parent || error("EvictParent was replaced")
            println("evicted cache ok")
            """)
    end
end

# Issue #63268: containers sharing a depot can hold different environments at the same
# project path, so the cache file name also carries the manifest's `environment_id`
# (the project uuid, or one Pkg generates). Loading reads file contents, so the name only
# decides which existing file a compile overwrites.
@testset "cache file names carry the manifest environment_id" begin
    mkdepottempdir() do depot; mktempdir() do dir
        dep_uuid = "a1a1a1a1-0000-0000-0000-000000000001"
        top_uuid = "b2b2b2b2-0000-0000-0000-000000000002"
        for (dirname, marker, version) in (("DepOld", 1, "0.1.0"), ("DepNew", 2, "0.2.0"))
            path = joinpath(dir, "dev", dirname)
            mkpath(joinpath(path, "src"))
            write(joinpath(path, "Project.toml"),
                  """
                  name = "Dep"
                  uuid = "$dep_uuid"
                  version = "$version"
                  """)
            write(joinpath(path, "src", "Dep.jl"),
                  """
                  module Dep
                  const _v = $marker
                  end
                  """)
        end
        top_path = joinpath(dir, "dev", "Top")
        mkpath(joinpath(top_path, "src"))
        write(joinpath(top_path, "Project.toml"),
              """
              name = "Top"
              uuid = "$top_uuid"
              version = "0.1.0"

              [deps]
              Dep = "$dep_uuid"
              """)
        function write_top(edit)
            write(joinpath(top_path, "src", "Top.jl"),
                  """
                  module Top
                  using Dep
                  const _edit = $edit
                  end
                  """)
        end
        write_top(0)
        project_path = joinpath(dir, "project")
        mkpath(project_path)
        write(joinpath(project_path, "Project.toml"),
              """
              [deps]
              Top = "$top_uuid"
              """)
        # the same project path resolving one version of Dep or the other, as two
        # containers with their projects mounted at the same path would
        function use_dep(dirname, version, environment_id)
            id_line = environment_id === nothing ? "" : "environment_id = \"$environment_id\""
            write(joinpath(project_path, "Manifest.toml"),
                  """
                  $id_line
                  manifest_format = "2.0"

                  [[deps.Dep]]
                  path = "../dev/$dirname/"
                  uuid = "$dep_uuid"
                  version = "$version"

                  [[deps.Top]]
                  deps = ["Dep"]
                  path = "../dev/Top/"
                  uuid = "$top_uuid"
                  version = "0.1.0"
                  """)
            # A same-size rewrite can keep the same mtime on Windows, so this process's
            # TOML cache would still return the old id
            @lock Base.require_lock delete!(Base.TOML_CACHE.d, joinpath(project_path, "Manifest.toml"))
        end
        script = """
            top = Base.identify_package("Top")
            println("PRECOMPILED=", Base.isprecompiled(top))
            using Top
            println("DEP_VERSION=", Top.Dep._v)
            """
        function run_top()
            cmd = addenv(`$(Base.julia_cmd()) --startup-file=no --project=$(project_path) -e $script`,
                         "JULIA_DEPOT_PATH" => depot)
            logfile = joinpath(dir, "run.log")
            proc = run(pipeline(ignorestatus(cmd), stdout=logfile, stderr=logfile))
            output = read(logfile, String)
            @test success(proc) || (println(output); false)
            return output
        end
        compiled = joinpath(depot, "compiled", "v$(VERSION.major).$(VERSION.minor)")
        cachefiles(name) = filter(endswith(".ji"), readdir(joinpath(compiled, name)))
        id_a = "c3c3c3c3-0000-0000-0000-00000000000a"
        id_b = "c3c3c3c3-0000-0000-0000-00000000000b"

        # Incompatible versions written under different ids coexist, dependents included,
        # and alternating between them reuses the caches
        use_dep("DepOld", "0.1.0", id_a)
        output = run_top()
        @test occursin("PRECOMPILED=false", output)
        @test occursin("DEP_VERSION=1", output)
        @test length(cachefiles("Dep")) == 1
        @test length(cachefiles("Top")) == 1
        use_dep("DepNew", "0.2.0", id_b)
        output = run_top()
        @test occursin("PRECOMPILED=false", output)
        @test occursin("DEP_VERSION=2", output)
        @test length(cachefiles("Dep")) == 2
        @test length(cachefiles("Top")) == 2
        use_dep("DepOld", "0.1.0", id_a)
        output = run_top()
        @test occursin("PRECOMPILED=true", output)
        @test occursin("DEP_VERSION=1", output)
        use_dep("DepNew", "0.2.0", id_b)
        output = run_top()
        @test occursin("PRECOMPILED=true", output)
        @test occursin("DEP_VERSION=2", output)
        @test length(cachefiles("Dep")) == 2
        @test length(cachefiles("Top")) == 2

        # A compatible cache is reused under any other id, or none
        use_dep("DepNew", "0.2.0", "c3c3c3c3-0000-0000-0000-00000000000c")
        output = run_top()
        @test occursin("PRECOMPILED=true", output)
        @test occursin("DEP_VERSION=2", output)
        use_dep("DepNew", "0.2.0", nothing)
        output = run_top()
        @test occursin("PRECOMPILED=true", output)
        @test length(cachefiles("Dep")) == 2
        @test length(cachefiles("Top")) == 2

        # A rebuild under the same id and project takes the old build's place in its slot
        use_dep("DepNew", "0.2.0", id_b)
        top_files = cachefiles("Top")
        write_top(1)
        output = run_top()
        @test occursin("PRECOMPILED=false", output)
        slots(files) = sort(replace.(files, r"_[0-9a-f]{16}\.ji$" => ""))
        @test slots(cachefiles("Top")) == slots(top_files)
        @test cachefiles("Top") != top_files

        # Without an id the name only depends on the project path, as before
        pkg = Base.PkgId(Base.UUID(dep_uuid), "Dep")
        project_file = joinpath(project_path, "Project.toml")
        use_dep("DepNew", "0.2.0", nothing)
        @test Base.project_environment_id(project_file) == ""
        no_id = Base.compilecache_path(pkg, ""; project=project_file)
        @test no_id == Base.compilecache_path(pkg, ""; project=project_file, environment_id="")
        use_dep("DepNew", "0.2.0", id_a)
        @test Base.project_environment_id(project_file) == id_a
        with_a = Base.compilecache_path(pkg, ""; project=project_file)
        @test with_a == Base.compilecache_path(pkg, ""; project=project_file, environment_id=id_a)
        @test with_a != no_id
        use_dep("DepNew", "0.2.0", id_b)
        @test Base.compilecache_path(pkg, ""; project=project_file) != with_a
        @test Base.project_environment_id("") == ""
        @test Base.project_environment_id(joinpath(dir, "missing", "Project.toml")) == ""
        # the pidfile path ignores the id so locking stays shared
        @test Base.compilecache_pidfile_path(pkg) == Base.compilecache_path(pkg, ""; project="", environment_id="") * ".pidfile"
    end end
end

precompile_test_harness("JIT names of image methods") do dir
    # When JIT-compiled code calls into a package image, the callee's symbol is
    # named after its method plus a counter. These names must not collide, e.g.
    # the 21st `jitname` and the first `jitname2` used to both end in `jitname20`.
    write(joinpath(dir, "JITNames.jl"),
          """
          module JITNames
              @noinline jitname(::Val{N}, x::Int) where {N} = x + N
              @noinline jitname2(::Val{N}, x::Int) where {N} = -x
              for i in 0:30
                  precompile(jitname, (Val{i}, Int))
              end
              precompile(jitname2, (Val{0}, Int))
          end
          """)
    Base.compilecache(Base.PkgId("JITNames"))
    @eval using JITNames
    @test invokelatest(@eval(x -> JITNames.jitname2(Val(0), x)), 5) == -5
    for i in 0:30
        @test invokelatest(@eval(x -> JITNames.jitname(Val($i), x)), 5) == 5 + i
    end
end

precompile_test_harness("SIMD vectors passed between code for different CPUs") do dir
    # The image is made for the least CPU that the system image supports (on x86-64, usually
    # one without AVX), and the functions that call into it are compiled for this CPU
    write(joinpath(dir, "NarrowVectors.jl"),
          """
          module NarrowVectors
              @noinline digits(v) = foldl((s, x) -> 10s + Int(x.value), v; init=0)
              @noinline shift(v, x) = map(e -> VecElement(typeof(e.value)(e.value + x)), v)
              for (N, T) in ((2, Float64), (4, Float64), (8, Float64), (8, Float32), (8, Int64))
                  precompile(digits, (NTuple{N, VecElement{T}},))
                  precompile(shift, (NTuple{N, VecElement{T}}, Int))
              end
          end
          """)
    withenv("JULIA_CPU_TARGET" => first(eachsplit(Sys.sysimage_target(), ';'))) do
        Base.compilecache(Base.PkgId("NarrowVectors"))
    end
    @eval using NarrowVectors
    for (N, T, d) in ((2, Float64, 12), (4, Float64, 1234), (8, Float64, 12345678),
                      (8, Float32, 12345678), (8, Int64, 12345678))
        v = ntuple(i -> VecElement(T(i)), N)
        @test invokelatest(@eval(v -> NarrowVectors.digits(v)), v) == d
        @test invokelatest(@eval(v -> NarrowVectors.shift(v, 1)), v) ===
              ntuple(i -> VecElement(T(i + 1)), N)
    end
end

# A worker whose parent gets killed should not keep precompiling as an orphan
@testset "precompilation worker exits with its parent" begin
    julia = `$(Base.julia_cmd()) --startup-file=no`
    # the request is not passed on to the worker's own children
    @test readchomp(addenv(`$julia -e 'print(get(ENV, "JULIA_EXIT_WITH_PARENT_PID", "unset"))'`,
                           "JULIA_EXIT_WITH_PARENT_PID" => getpid())) == "unset"
    @test success(addenv(`$julia -e 'exit()'`, "JULIA_EXIT_WITH_PARENT_PID" => "invalid"))
    supported = Sys.islinux() || Sys.isfreebsd() || Sys.isapple()
    # the worker exits immediately if its parent isn't the expected one (anymore)
    supported && @test !success(addenv(`$julia -e 'exit()'`, "JULIA_EXIT_WITH_PARENT_PID" => typemax(Cint)))
    @testset "$how" for how in (supported ? (Base.SIGKILL, Base.SIGTERM, "exit(3)") : ())
        dir = mkdepottempdir()
        pidfile = joinpath(dir, "worker.pid")
        # the worker connects to us, and that connection only closes once it
        # has exited (regardless of whether its new parent reaps it)
        server = listen(joinpath(dir, "worker.sock"))
        write(joinpath(dir, "Orphaned.jl"), """
            module Orphaned
            using Sockets
            # a parent that isn't killed has to kill the worker, whose own exit never ends
            $(how == Base.SIGKILL ? "" : "atexit(() -> sleep(300))")
            let conn = connect($(repr(joinpath(dir, "worker.sock"))))
                write($(repr(pidfile)) * ".tmp", string(getpid()))
                mv($(repr(pidfile)) * ".tmp", $(repr(pidfile)))
                # precompilation that doesn't yield, and would outlast the test
                # SIGTERM runs the parent's exit in its current task: with this output, the one that reads it
                t = time(); while time() - t < 300; Core.println(); Libc.systemsleep(0.05); end
                close(conn)
            end
            end
            """)
        exiter = "Threads.@spawn :default (while !isfile($(repr(pidfile))); sleep(0.1); end; exit(3))"
        cmd = addenv(`$julia -e "$(how == "exit(3)" ? exiter : ""); using Orphaned"`,
                     "JULIA_LOAD_PATH" => "$dir:@stdlib", "JULIA_DEPOT_PATH" => "$dir:")
        accepted = @async accept(server)
        parent = run(pipeline(cmd; stdout=devnull, stderr=devnull); wait=false)
        closed = nothing
        try
            ready = timedwait(() -> isfile(pidfile) && istaskdone(accepted), 120) === :ok
            @test ready
            if ready
                closed = @async read(fetch(accepted))
                how isa Integer && kill(parent, how)
                @test timedwait(() -> process_exited(parent), 60) === :ok
                @test how isa Integer ? parent.termsignal == how : parent.exitcode == 3
                @test timedwait(() -> istaskdone(closed), 60) === :ok
            end
        finally
            kill(parent, Base.SIGKILL)
            wait(parent)
            if (closed === nothing || !istaskdone(closed)) && isfile(pidfile)
                worker = parse(Cint, read(pidfile, String))
                ccall(:kill, Cint, (Cint, Cint), worker, Base.SIGKILL)
            end
            close(server)
        end
    end
end

precompile_test_harness("Ambiguities and package-image edge validation") do load_path
    write(joinpath(load_path, "AmbigEdgeA.jl"),
        """
        module AmbigEdgeA
        pruned(x::Integer, y) = 1
        seen(x::Integer, y) = 1
        seen(x, y::AbstractString) = 2
        added(x::Integer, y) = 1
        added(x, y::AbstractString) = 2
        uncovered(x::Integer, y::Integer) = 1
        reachable(x::Integer, y) = 1
        reachable(x, y::AbstractString) = 2
        removed(x::Integer, y) = 1
        removed(x, y::AbstractString) = 2
        pair(x::Int8, y) = 1
        pair(x, y::AbstractString) = 2
        pair_reachable(x::Int8, y) = 1
        pair_reachable(x, y::AbstractString) = 2
        end
        """)
    write(joinpath(load_path, "AmbigEdgeB.jl"),
        """
        module AmbigEdgeB
        using AmbigEdgeA
        pruned(x::Int8, @nospecialize(y)) = AmbigEdgeA.pruned(x, y)
        seen(x::Int8, @nospecialize(y)) = AmbigEdgeA.seen(x, y)
        added(x::Int8, @nospecialize(y)) = AmbigEdgeA.added(x, y)
        uncovered(x::Int8, @nospecialize(y)) = AmbigEdgeA.uncovered(x, y)
        reachable(x::Int8, @nospecialize(y)) = AmbigEdgeA.reachable(x, y)
        removed(x::Int8, @nospecialize(y)) = AmbigEdgeA.removed(x, y)
        pair(@nospecialize(x), @nospecialize(y)) = AmbigEdgeA.pair(x, y)
        pair_reachable(@nospecialize(x), @nospecialize(y)) = AmbigEdgeA.pair_reachable(x, y)
        precompile(pruned, (Int8, Any))
        precompile(seen, (Int8, Any))
        precompile(added, (Int8, Any))
        precompile(uncovered, (Int8, Any))
        precompile(reachable, (Int8, Any))
        precompile(removed, (Int8, Any))
        precompile(pair, (Any, Any))
        precompile(pair_reachable, (Any, Any))
        end
        """)
    Base.compilecache(Base.PkgId("AmbigEdgeB"))

    @eval using AmbigEdgeA
    # `pruned(x, y::AbstractString)` is fully ambiguous with `pruned(x::Integer, y)` for
    # `(Int8, AbstractString)`, so it doesn't appear in the `ml_matches` result but should
    # still invalidate
    @eval AmbigEdgeA.pruned(x, y::AbstractString) = 2
    # `seen` does not change
    @eval AmbigEdgeA.added(x, y::AbstractChar) = 3
    # ambiguous with each other for `(Int8, String)`
    @eval AmbigEdgeA.uncovered(x::Union{Int8,Int16}, y::String) = 2
    @eval AmbigEdgeA.uncovered(x::Union{Int8,Int32}, y::String) = 3
    # more specific than `reachable(x::Integer, y)` for `(Int8, Int)`, and not ambiguous
    @eval AmbigEdgeA.reachable(x::Int8, y::Int) = 3
    invokelatest() do
        Base.delete_method(which(AmbigEdgeA.removed, (Any, AbstractString)))
    end
    # `pair` does not change
    # more specific than both methods for `(Int8, String)`
    @eval AmbigEdgeA.pair_reachable(x::Int8, y::String) = 3
    @eval using AmbigEdgeB

    invokelatest() do
        B = AmbigEdgeB
        # the CodeInstance from the image, if it is still valid
        function image_ci(caller, argtypes...)
            target = Tuple{typeof(caller), argtypes...}
            mi = nothing
            for spec in Base.specializations(only(methods(caller)))
                spec === nothing && continue
                if spec.specTypes == target
                    mi = spec
                    break
                end
            end
            @test mi !== nothing
            ci = mi !== nothing && isdefined(mi, :cache) ? mi.cache : nothing
            while ci !== nothing
                ci.max_world == typemax(UInt) && return ci
                ci = isdefined(ci, :next) ? ci.next : nothing
            end
            return nothing
        end
        # look before the call to each caller, because the call makes a new CodeInstance
        pruned_ci = image_ci(B.pruned, Int8, Any)
        seen_ci = image_ci(B.seen, Int8, Any)
        added_ci = image_ci(B.added, Int8, Any)
        uncovered_ci = image_ci(B.uncovered, Int8, Any)
        reachable_ci = image_ci(B.reachable, Int8, Any)
        removed_ci = image_ci(B.removed, Int8, Any)
        pair_ci = image_ci(B.pair, Any, Any)
        pair_reachable_ci = image_ci(B.pair_reachable, Any, Any)
        # `inferencebarrier` prevents inference of a caller when this closure compiles

        # Fully ambiguous method invalidates a not-possibly-ambiguous call
        @test pruned_ci === nothing
        @test_throws MethodError Base.inferencebarrier(B.pruned)(Int8(1), "hi")

        # Ambiguity that inference saw keeps a possibly-ambiguous edge valid:
        # the ambiguity already existed when the image is built, so the possibly ambiguous edge
        # should not invalidate
        @test seen_ci !== nothing
        @test Base.inferencebarrier(B.seen)(Int8(1), 2) === 1
        @test_throws MethodError Base.inferencebarrier(B.seen)(Int8(1), "hi")

        # New ambiguity keeps a possibly-ambiguous edge valid
        @test added_ci !== nothing
        @test Base.inferencebarrier(B.added)(Int8(1), 2) === 1
        @test_throws MethodError Base.inferencebarrier(B.added)(Int8(1), "hi")
        @test_throws MethodError Base.inferencebarrier(B.added)(Int8(1), 'c')

        # Ambiguities exclusively in the "uncovered" region of a dispatch should not cause invalidation
        # (they already MethodError / dynamic-dispatch, even w/o ambiguity)
        #
        # ml_matches is overly-conservative in the presence of an ambiguity, even if it does not overlap
        # with any valid dispatch and currently reports `has_ambig` (arguably incorrectly) so this test
        # is broken.
        @test_broken uncovered_ci !== nothing
        @test Base.inferencebarrier(B.uncovered)(Int8(1), 2) === 1
        @test_throws MethodError Base.inferencebarrier(B.uncovered)(Int8(1), "hi")

        # New dispatch-reachable method invalidates a possibly-ambiguous edge
        @test reachable_ci === nothing
        @test Base.inferencebarrier(B.reachable)(Int8(1), 2) === 3
        @test Base.inferencebarrier(B.reachable)(Int8(1), 1.5) === 1
        @test_throws MethodError Base.inferencebarrier(B.reachable)(Int8(1), "hi")

        # Removed ambiguity keeps a possibly-ambiguous edge valid
        @test removed_ci !== nothing
        @test Base.inferencebarrier(B.removed)(Int8(1), "hi") === 1
        @test Base.inferencebarrier(B.removed)(Int8(1), 2) === 1

        # Possibly-ambiguous edge with two matches:
        # the edge stays valid while the ambiguity does not change, but a new dispatch-reachable
        # method invalidates it
        @test pair_ci !== nothing
        if pair_ci !== nothing
            edgelist = collect(Any, pair_ci.edges)
            idx = findfirst(e -> e isa Int && e == -2, edgelist)
            @test idx !== nothing
            if idx !== nothing
                @test idx > 1 && edgelist[idx-1] isa Core.PossiblyAmbiguous
                @test edgelist[idx+1] isa Type
                @test edgelist[idx+2] isa Core.CodeInstance
                @test edgelist[idx+3] isa Core.CodeInstance
            end
            @test count(e -> e isa Core.PossiblyAmbiguous, edgelist) == 1
        end
        @test Base.inferencebarrier(B.pair)(Int8(1), 1.5) === 1
        @test Base.inferencebarrier(B.pair)("a", "b") === 2
        @test_throws MethodError Base.inferencebarrier(B.pair)(Int8(1), "hi")
        @test pair_reachable_ci === nothing
        @test Base.inferencebarrier(B.pair_reachable)(Int8(1), "hi") === 3
    end
end

# A .ji paired with the .so of another build is rejected without unloading anything
# needed later, so the package is recompiled to the same path and loaded from it.
precompile_test_harness("mismatched package image .so is recompiled") do load_path
    srcfile = joinpath(load_path, "MismatchedSo.jl")
    write(srcfile, "module MismatchedSo\nf(x) = x + 1\nprecompile(f, (Int,))\nend\n")
    pkg = Base.PkgId("MismatchedSo")
    Base.compilecache(pkg)
    cachefile = only(Base.find_all_in_cache_path(pkg))
    ocachefile = Base.ocachefile_from_cachefile(cachefile)
    oldso = read(ocachefile)
    write(srcfile, "module MismatchedSo\nf(x) = x + 2\nprecompile(f, (Int,))\nend\n")
    Base.compilecache(pkg)
    @test only(Base.find_all_in_cache_path(pkg)) == cachefile
    write(ocachefile, oldso)
    script = "using MismatchedSo; MismatchedSo.f(1) == 3 && Base.pkgorigins[Base.PkgId(MismatchedSo)].cachepath !== nothing || exit(1)"
    pathsep = Sys.iswindows() ? ';' : ':'
    cmd = addenv(`$(Base.julia_cmd()) --startup-file=no -e $script`,
                 "JULIA_DEPOT_PATH" => join(DEPOT_PATH, pathsep),
                 "JULIA_LOAD_PATH" => join([load_path, "@stdlib"], pathsep))
    @test success(pipeline(cmd; stdout, stderr))
    @test read(ocachefile) != oldso
end

# Asking about several packages at once gives the same answers as asking about each one.
precompile_test_harness("isprecompiled for several packages") do load_path
    depfile = joinpath(load_path, "BatchDep.jl")
    write(depfile, "module BatchDep\nend\n")
    write(joinpath(load_path, "BatchTop.jl"), "module BatchTop\nusing BatchDep\nend\n")
    write(joinpath(load_path, "BatchOther.jl"), "module BatchOther\nend\n")
    top, dep, other = Base.PkgId("BatchTop"), Base.PkgId("BatchDep"), Base.PkgId("BatchOther")
    nosource = Base.PkgId("BatchNoSource")
    pkgs = [top, dep, other, nosource]
    @test Base.isprecompiled(pkgs) == [false, false, false, false]
    Base.compilecache(top)
    @test Base.isprecompiled(pkgs) == [true, true, false, false]
    @test Base.isprecompiled(pkgs) == [Base.isprecompiled(top), Base.isprecompiled(dep), Base.isprecompiled(other), false]
    @test Base.isprecompiled(Base.PkgId[]) == Bool[]
    # a package in the system image never has to be precompiled
    sysimage_pkg = first(pkg for pkg in keys(Base.loaded_modules) if Base.in_sysimage(pkg))
    @test Base.isprecompiled(sysimage_pkg)
    @test Base.isprecompiled([sysimage_pkg, top]) == [true, true]
    # changing a dependency makes its dependents stale as well
    write(depfile, "module BatchDep\nconst changed = true\nend\n")
    @test Base.isprecompiled(pkgs) == [false, false, false, false]
end

# A cycle of imports remains undefined after precompilation, until one of the imports is replaced
precompile_test_harness("import cycles") do load_path
    write(joinpath(load_path, "ImportCyclePkg.jl"),
          """
          module ImportCyclePkg
          export a
          module Source; const a = 1; end
          module Inner; import ..ImportCyclePkg: a; end
          import .Inner: a
          geta() = a
          precompile(geta, ())
          end
          """)
    write(joinpath(load_path, "ImportCycleUser.jl"),
          """
          module ImportCycleUser
          using ImportCyclePkg: ImportCyclePkg, a
          geta() = a
          precompile(geta, ())
          end
          """)
    @eval using ImportCycleUser: ImportCycleUser, ImportCyclePkg
    invokelatest() do
        @test Base.binding_kind(ImportCyclePkg, :a) == Base.PARTITION_KIND_CYCLIC_IMPORTED
        @test_throws UndefVarError ImportCyclePkg.geta()
        @test_throws UndefVarError ImportCycleUser.geta()
        Core.eval(ImportCyclePkg.Inner, :(import ..Source: a))
        @test invokelatest(ImportCyclePkg.geta) == invokelatest(ImportCycleUser.geta) == 1
    end
end

# Loading marks the accepted cache file as recently used, but only in the depot that
# `compilecache` writes to: other depots may be read-only, shared, or bundled with Julia.
precompile_test_harness("isdefinedglobal of a replaced import") do load_path
    write(joinpath(load_path, "ReplacedImportA.jl"), "module ReplacedImportA; export x; const x = 5; end")
    write(joinpath(load_path, "ReplacedImportB.jl"), "module ReplacedImportB; using ReplacedImportA; x; end")
    write(joinpath(load_path, "ReplacedImportC.jl"), """
        module ReplacedImportC
        using ReplacedImportB
        isdefined_in_b() = isdefinedglobal(ReplacedImportB, :x, false)
        const during_precompile = isdefined_in_b()
        end
        """)
    Base.compilecache(Base.PkgId("ReplacedImportC"))
    @eval using ReplacedImportB
    @eval Core.eval(ReplacedImportB, :(const x = 5)) # the same value as before
    @eval using ReplacedImportC
    @eval @test !ReplacedImportC.during_precompile
    @eval @test ReplacedImportC.isdefined_in_b()
end

precompile_test_harness("cache files are only touched in the primary depot") do load_path
    function set_mtime(path, t)
        f = Base.Filesystem.open(path, Base.Filesystem.JL_O_WRONLY)
        try
            Base.Filesystem.futime(f, t, t)
        finally
            close(f)
        end
        return mtime(path) # as stored by the filesystem
    end
    past = floor(time()) - 3600
    cachefiles = map(("TouchPrimary", "TouchSecondary")) do name
        mkpath(joinpath(load_path, name, "src"))
        write(joinpath(load_path, name, "Project.toml"),
              "name = \"$name\"\nuuid = \"$(Base.UUID(rand(UInt128)))\"\n")
        write(joinpath(load_path, name, "src", "$name.jl"), "module $name end")
        cachefile, _ = Base.compilecache(Base.identify_package(name))
        # Only a file that was not the first candidate gets touched, so put an
        # invalid cache file ahead of the real one.
        decoy = replace(cachefile, r"_[^_]*\.ji$" => "_decoy.ji")
        write(decoy, "not a cache file")
        touch(Base.ocachefile_from_cachefile(decoy))
        return cachefile
    end
    primary, secondary = cachefiles

    pkg = Base.identify_package("TouchPrimary")
    set_mtime(primary, past)
    @test Base.isprecompiled(pkg)
    @test mtime(primary) > past
    set_mtime(primary, past)
    @eval using TouchPrimary
    @test Base.pkgorigins[pkg].cachepath == primary
    @test mtime(primary) > past

    mkdepottempdir() do new_primary_depot
        pushfirst!(DEPOT_PATH, new_primary_depot)
        try
            pkg = Base.identify_package("TouchSecondary")
            old = set_mtime(secondary, past)
            @test Base.isprecompiled(pkg)
            @eval using TouchSecondary
            @test Base.pkgorigins[pkg].cachepath == secondary
            @test mtime(secondary) == old
        finally
            filter!((≠)(new_primary_depot), DEPOT_PATH)
        end
    end

    # not even when the bundled depot comes first
    bundled_depot = dirname(dirname(Sys.STDLIB))
    pkg = Base.PkgId(Base.UUID("8dfed614-e22c-5e08-85e1-65c5234f0b40"), "Test")
    pushfirst!(DEPOT_PATH, bundled_depot)
    try
        for cachefile in Base.find_all_in_cache_path(pkg)
            startswith(cachefile, bundled_depot) || continue
            old = mtime(cachefile)
            Base.touch_cachefile(pkg, cachefile)
            @test mtime(cachefile) == old
        end
    finally
        popfirst!(DEPOT_PATH)
    end
end

# Issue #63945
@testset "timing marker after output without trailing newline" begin
    mkdepottempdir() do depot
        project_path = joinpath(depot, "testenv")
        pkg_path = joinpath(depot, "dev", "NoNewline")
        mkpath(project_path)
        mkpath(joinpath(pkg_path, "src"))
        pkg_uuid = "d4000000-0000-0000-0000-000000000001"
        write(joinpath(pkg_path, "Project.toml"), """
            name = "NoNewline"
            uuid = "$pkg_uuid"
            version = "0.1.0"
            """)
        write(joinpath(pkg_path, "src", "NoNewline.jl"), """
            module NoNewline
            print(stderr, "foo")
            end
            """)
        write(joinpath(project_path, "Project.toml"), """
            [deps]
            NoNewline = "$pkg_uuid"
            """)
        write(joinpath(project_path, "Manifest.toml"), """
            manifest_format = "2.0"

            [[deps.NoNewline]]
            path = "../dev/NoNewline"
            uuid = "$pkg_uuid"
            version = "0.1.0"
            """)

        original_depot_path = copy(Base.DEPOT_PATH)
        old_proj = Base.active_project()
        try
            push!(empty!(DEPOT_PATH), depot)
            Base.set_active_project(project_path)
            io = IOBuffer()
            Base.Precompilation.precompilepkgs(; io=IOContext(io, :color => false), fancyprint=false)
            output = String(take!(io))
            @test occursin("foo", output)
            @test !occursin(Base.PRECOMPILE_VERBOSE_TIMING_MARKER, output)
        finally
            Base.set_active_project(old_proj)
            append!(empty!(DEPOT_PATH), original_depot_path)
        end
    end
end

# Issue #65862
@testset "non-boolean JULIA_PRECOMP_REPORT_TIMING" begin
    mkdepottempdir() do depot
        project_path = joinpath(depot, "TimingEnvPkg")
        mkpath(joinpath(project_path, "src"))
        write(joinpath(project_path, "Project.toml"), """
            name = "TimingEnvPkg"
            uuid = "d4000000-0000-0000-0000-000000000002"
            version = "0.1.0"
            """)
        write(joinpath(project_path, "src", "TimingEnvPkg.jl"), """
            module TimingEnvPkg
            f(x) = x + 1
            end
            """)
        script = """Base.compilecache(Base.identify_package("TimingEnvPkg"))"""
        for (val, marker) in (("maybe", false), ("0", false), ("1", true))
            rm(joinpath(depot, "compiled"); force=true, recursive=true)
            cmd = addenv(`$(Base.julia_cmd()) --startup-file=no --project=$project_path -e $script`,
                         "JULIA_DEPOT_PATH" => depot, "JULIA_PRECOMP_REPORT_TIMING" => val)
            err = IOBuffer()
            p = run(pipeline(ignorestatus(cmd); stdout=devnull, stderr=err))
            output = String(take!(err))
            @test success(p)
            @test !occursin("non-boolean (Nothing)", output)
            @test occursin(Base.PRECOMPILE_VERBOSE_TIMING_MARKER, output) == marker
        end
    end
end

@testset "jl_set_newly_inferred rejects a typed vector" begin
    @test_throws TypeError ccall(:jl_set_newly_inferred, Cvoid, (Any,), Core.CodeInstance[])
    ccall(:jl_set_newly_inferred, Cvoid, (Any,), Any[])
    ccall(:jl_set_newly_inferred, Cvoid, (Any,), nothing)
end

@testset "a new build does not replace the cache file of a loaded package" begin
    mkdepottempdir() do depot; mktempdir() do dir
        dep_uuid = "a1a1a1a1-0000-0000-0000-000000000001"
        top_uuid = "b2b2b2b2-0000-0000-0000-000000000002"
        for (dirname, version) in (("DepOld", "0.1.0"), ("DepNew", "0.2.0"))
            path = joinpath(dir, "dev", dirname)
            mkpath(joinpath(path, "src"))
            write(joinpath(path, "Project.toml"), "name = \"Dep\"\nuuid = \"$dep_uuid\"\nversion = \"$version\"\n")
            write(joinpath(path, "src", "Dep.jl"), "module Dep\nconst v = \"$version\"\nend\n")
        end
        top_path = joinpath(dir, "dev", "Top")
        mkpath(joinpath(top_path, "src"))
        write(joinpath(top_path, "Project.toml"),
              "name = \"Top\"\nuuid = \"$top_uuid\"\nversion = \"0.1.0\"\n\n[deps]\nDep = \"$dep_uuid\"\n")
        write(joinpath(top_path, "src", "Top.jl"), "module Top\nusing Dep\nend\n")
        project_path = joinpath(dir, "project")
        mkpath(project_path)
        write(joinpath(project_path, "Project.toml"), "[deps]\nDep = \"$dep_uuid\"\nTop = \"$top_uuid\"\n")
        manifest(dirname, version) = """
            manifest_format = "2.0"

            [[deps.Dep]]
            path = "../dev/$dirname/"
            uuid = "$dep_uuid"
            version = "$version"

            [[deps.Top]]
            deps = ["Dep"]
            path = "../dev/Top/"
            uuid = "$top_uuid"
            version = "0.1.0"
            """
        manifest_file = joinpath(project_path, "Manifest.toml")
        write(manifest_file, manifest("DepOld", "0.1.0"))
        new_manifest_file = joinpath(dir, "NewManifest.toml")
        write(new_manifest_file, manifest("DepNew", "0.2.0"))
        run_script(script) = addenv(`$(Base.julia_cmd()) --startup-file=no --project=$project_path -e $script`,
                                    "JULIA_DEPOT_PATH" => depot)
        compiled = joinpath(depot, "compiled", "v$(VERSION.major).$(VERSION.minor)")
        cachefiles(name) = filter(endswith(".ji"), readdir(joinpath(compiled, name)))

        # The manifest moves the loaded Dep to another version, as an update in the REPL does
        @test success(run_script("""
            using Test
            dep = Base.PkgId(Base.UUID("$dep_uuid"), "Dep")
            top = Base.PkgId(Base.UUID("$top_uuid"), "Top")
            using Dep
            loaded_file = Base.pkgorigins[dep].cachepath
            @test occursin(r"_[0-9a-f]{16}\\.ji\$", loaded_file)
            cp($(repr(new_manifest_file)), $(repr(manifest_file)); force=true)
            # the manifest may change within the cache's timestamp resolution, so drop its entry
            @lock Base.require_lock delete!(Base.TOML_CACHE.d, $(repr(manifest_file)))
            new_file, _ = Base.compilecache(dep)
            @test new_file != loaded_file
            @test Base.pkgorigins[dep].cachepath == loaded_file
            @test first(Base.parse_cache_buildid(loaded_file)) == Base.module_build_id(Dep)
            @test first(Base.parse_cache_buildid(new_file)) != Base.module_build_id(Dep)
            env_top, _ = Base.compilecache(top, Base.locate_package_load_spec(top), devnull, devnull, false)
            # Top is built against the loaded Dep, which its worker must still find, and that
            # build must not remove the one for the environment, even with the directory full
            Base.MAX_NUM_PRECOMPILE_FILES[] = 1
            session_top, _ = Base.compilecache(top)
            @test session_top != env_top
            @test isfile(env_top)
            """))
        @test length(cachefiles("Dep")) == 2
        @test length(cachefiles("Top")) == 2
        @test success(run_script("exit(Base.isprecompiled(Base.PkgId(Base.UUID(\"$top_uuid\"), \"Top\")) ? 0 : 1)"))

        old_manifest_file = joinpath(dir, "OldManifest.toml")
        write(old_manifest_file, manifest("DepOld", "0.1.0"))
        switch_manifest(file) = """
            cp($(repr(file)), $(repr(manifest_file)); force=true)
            @lock Base.require_lock delete!(Base.TOML_CACHE.d, $(repr(manifest_file)))
            """

        # Once no session uses them, the next build of the slot removes the other builds,
        # including one under the name used before builds were named by their id
        dep_dir = joinpath(compiled, "Dep")
        old = first(sort(cachefiles("Dep"); by = x -> mtime(joinpath(dep_dir, x))))
        bare = replace(old, r"_[0-9a-f]{16}\.ji$" => ".ji")
        cp(joinpath(dep_dir, old), joinpath(dep_dir, bare))
        @test success(run_script("""
            $(switch_manifest(old_manifest_file))
            Base.compilecache(Base.PkgId(Base.UUID("$dep_uuid"), "Dep"))
            """))
        @test length(cachefiles("Dep")) == 1

        # Where file locks do not work, the newest two older builds of a slot are kept, as other
        # running sessions may still use them
        for next_manifest_file in (new_manifest_file, old_manifest_file, new_manifest_file, old_manifest_file)
            @test success(run_script("""
                @eval Base.Filesystem trylockfile(f::File; shared::Bool=false) = throw(SystemError("trylockfile", Libc.ENOLCK))
                dep = Base.PkgId(Base.UUID("$dep_uuid"), "Dep")
                using Dep
                $(switch_manifest(next_manifest_file))
                Base.compilecache(dep)
                """))
        end
        @test length(cachefiles("Dep")) == 3
    end end
end

@testset "a build against an edited, loaded dev package keeps the environment's build" begin
    mkdepottempdir() do depot; mktempdir() do dir
        dep_uuid = "a1a1a1a1-0000-0000-0000-000000000001"
        top_uuid = "b2b2b2b2-0000-0000-0000-000000000002"
        dep_path = joinpath(dir, "dev", "Dep")
        mkpath(joinpath(dep_path, "src"))
        write(joinpath(dep_path, "Project.toml"), "name = \"Dep\"\nuuid = \"$dep_uuid\"\nversion = \"0.1.0\"\n")
        write(joinpath(dep_path, "src", "Dep.jl"), "module Dep\nconst v = 1\nend\n")
        top_path = joinpath(dir, "dev", "Top")
        mkpath(joinpath(top_path, "src"))
        write(joinpath(top_path, "Project.toml"),
              "name = \"Top\"\nuuid = \"$top_uuid\"\nversion = \"0.1.0\"\n\n[deps]\nDep = \"$dep_uuid\"\n")
        write(joinpath(top_path, "src", "Top.jl"), "module Top\nusing Dep\nend\n")
        project_path = joinpath(dir, "project")
        mkpath(project_path)
        write(joinpath(project_path, "Project.toml"), "[deps]\nDep = \"$dep_uuid\"\nTop = \"$top_uuid\"\n")
        write(joinpath(project_path, "Manifest.toml"), """
            manifest_format = "2.0"

            [[deps.Dep]]
            path = "../dev/Dep/"
            uuid = "$dep_uuid"
            version = "0.1.0"

            [[deps.Top]]
            deps = ["Dep"]
            path = "../dev/Top/"
            uuid = "$top_uuid"
            version = "0.1.0"
            """)
        run_script(script) = addenv(`$(Base.julia_cmd()) --startup-file=no --project=$project_path -e $script`,
                                    "JULIA_DEPOT_PATH" => depot)
        dep_src = joinpath(dep_path, "src", "Dep.jl")
        @test success(run_script("""
            using Test
            dep = Base.PkgId(Base.UUID("$dep_uuid"), "Dep")
            top = Base.PkgId(Base.UUID("$top_uuid"), "Top")
            using Dep
            write($(repr(dep_src)), "module Dep\\nconst v = 22\\nend\\n")
            Base.compilecache(dep)
            env_top, _ = Base.compilecache(top, Base.locate_package_load_spec(top), devnull, devnull, false)
            # built against the loaded Dep, whose source has changed since
            session_top, _ = Base.compilecache(top)
            @test session_top != env_top
            @test isfile(env_top)
            # each new session build replaces the last one
            for _ in 1:3
                Base.compilecache(top)
            end
            @test !isfile(session_top)
            @test count(endswith(".ji"), readdir(dirname(env_top))) == 2
            """))
        @test success(run_script("exit(Base.isprecompiled(Base.PkgId(Base.UUID(\"$top_uuid\"), \"Top\")) ? 0 : 1)"))
    end end
end

@testset "a cache file removed before it is opened is reported, not thrown" begin
    pkg = Base.PkgId(Base.UUID("a1a1a1a1-0000-0000-0000-000000000001"), "Dep")
    missing_file = joinpath(mktempdir(), "Dep_abcde_0000000000000000.ji")
    @test (@lock Base.require_lock Base._tryrequire_from_serialized(pkg, missing_file, nothing)) isa SystemError
    @test Base.lock_cachefile_shared(missing_file) === false
end

@testset "a build that another running session loaded stays until it exits" begin
    mkdepottempdir() do depot; mktempdir() do dir
        dep_uuid = "a1a1a1a1-0000-0000-0000-000000000001"
        dep_path = joinpath(dir, "dev", "Dep")
        mkpath(joinpath(dep_path, "src"))
        write(joinpath(dep_path, "Project.toml"), "name = \"Dep\"\nuuid = \"$dep_uuid\"\nversion = \"0.1.0\"\n")
        write(joinpath(dep_path, "src", "Dep.jl"), "module Dep\nend\n")
        project_path = joinpath(dir, "project")
        mkpath(project_path)
        write(joinpath(project_path, "Project.toml"), "[deps]\nDep = \"$dep_uuid\"\n")
        write(joinpath(project_path, "Manifest.toml"), """
            manifest_format = "2.0"

            [[deps.Dep]]
            path = "../dev/Dep/"
            uuid = "$dep_uuid"
            version = "0.1.0"
            """)
        julia(script, env::Pair...) = addenv(`$(Base.julia_cmd()) --startup-file=no --project=$project_path -e $script`,
                                             "JULIA_DEPOT_PATH" => depot, env...)
        compiled = joinpath(depot, "compiled", "v$(VERSION.major).$(VERSION.minor)", "Dep")
        builds() = [first(Base.parse_cache_buildid(joinpath(compiled, f))) for f in readdir(compiled) if endswith(f, ".ji")]
        rebuild = "Base.compilecache(Base.PkgId(Base.UUID(\"$dep_uuid\"), \"Dep\"))"

        session = open(pipeline(julia("using Dep; println(Base.module_build_id(Dep)); readline()"); stderr=devnull), "r+")
        local loaded_build
        try
            loaded_build = parse(UInt128, readline(session))
            # Other processes build Dep under the name the session loaded it from, then evict
            # with the directory full
            @test success(julia(rebuild))
            @test loaded_build in builds()
            @test success(julia(rebuild, "JULIA_MAX_NUM_PRECOMPILE_FILES" => "1"))
            @test loaded_build in builds()
        finally
            println(session)
            wait(session)
        end
        @test success(session)
        # Once the session exits, the next build removes its file
        @test success(julia(rebuild))
        @test !(loaded_build in builds())
        @test length(builds()) == 1

        # Another process removes the new build before this session loads it
        write(joinpath(dep_path, "src", "Dep.jl"), "module Dep\nconst edited = true\nend\n")
        script = """
            using Test
            import FileWatching
            const removed = Ref(false)
            const trymkpidlock = Base.trymkpidlock_hook
            Base.trymkpidlock_hook = function (f, pidfile; kw...)
                built = trymkpidlock(f, pidfile; kw...)
                built isa Tuple && !removed[] && (removed[] = true; rm(built[1]))
                return built
            end
            Base.disable_parallel_precompile = true
            using Dep
            @test removed[]
            @test isfile(Base.pkgorigins[Base.PkgId(Dep)].cachepath)
            """
        @test success(addenv(`$(Base.julia_cmd()) --startup-file=no --project=$project_path -e $script`,
                             "JULIA_DEPOT_PATH" => depot))
    end end
end

# Windows reuses PIDs, so the jobserver pool of an exited process can still carry the
# name a fresh process picks first; adopting it would start with its leftover tokens.
Sys.iswindows() && @testset "precompile jobserver skips a stale pool" begin
    script = """
        stale = ccall((:CreateSemaphoreA, "kernel32"), stdcall, Ptr{Cvoid},
                      (Ptr{Cvoid}, Clong, Clong, Cstring), C_NULL, 0, 4, "jl_pc_\$(getpid())_1")
        @assert stale != C_NULL
        @assert Base.Precompilation.setup_precompile_jobserver!(4) === :created
        @assert ENV["JULIA_PRECOMPILE_JOBSERVER"] != "jl_pc_\$(getpid())_1"
        print(ccall(:jl_precompile_jobserver_acquire, Cint, ()))
        """
    @test readchomp(`$(Base.julia_cmd()) --startup-file=no -e $script`) == "1"
end

# If no thread can be created (at a limit on threads or memory), package images should be
# compiled on the main thread instead of being written empty, and the object cache, whose
# writer is a thread, should be off. Emulate this with a stack size limit of 1 PiB: new threads
# get stacks of that size, which do not fit into the address space.
Sys.islinux() && Sys.WORD_SIZE == 64 && success(`sh -c "ulimit -S -s 1099511627776"`) &&
precompile_test_harness("no threads for imaging and the object cache") do load_path
    write(joinpath(load_path, "NoThreads.jl"),
          raw"""
          module NoThreads
          function raise_stack_limit()
              RLIMIT_STACK = 3
              lim = Ref((Culong(0), Culong(0)))
              ccall(:getrlimit, Cint, (Cint, Ref{NTuple{2, Culong}}), RLIMIT_STACK, lim) == 0 || return false
              lim[] = (Culong(1) << 50, lim[][2])
              return ccall(:setrlimit, Cint, (Cint, Ref{NTuple{2, Culong}}), RLIMIT_STACK, lim) == 0
          end
          precompile(raise_stack_limit, ())
          # enough code for several shards
          for i in 1:60
              f = Symbol(:f, i)
              @eval $f(x::Vector{Float64}) = string(sum(sin.(x .+ $i)), length(x), x)
              @eval precompile($f, (Vector{Float64},))
          end
          raise_stack_limit() || error("could not raise the stack size limit")
          end
          """)
    ntokens = 4
    jobserver = Base.Precompilation.setup_precompile_jobserver!(ntokens)
    cachefile, ocachefile = try
        cachefiles = withenv("JULIA_IMAGE_THREADS" => "4") do
            Base.compilecache(Base.PkgId("NoThreads"))
        end
        # the tokens for threads that could not be created are returned
        @test jobserver !== :created ||
            count(_ -> ccall(:jl_precompile_jobserver_acquire, Cint, ()) == 1, 1:ntokens) == ntokens
        cachefiles
    finally
        jobserver === :created && Base.Precompilation.teardown_precompile_jobserver!()
    end
    @test isfile(cachefile)
    @test ocachefile === nothing || isfile(ocachefile)

    # Nothing may be compiled before the limit is raised, since that starts the writer
    script = """
        using NoThreads
        ARGS[1] == "raise" && !NoThreads.raise_stack_limit() && exit(1)
        notice = ccall(:jl_objcache_disabled_notice, Ptr{UInt8}, ())
        print(ccall(:jl_objcache_kv_enabled, Cint, ()) != 0, " ",
              notice == C_NULL ? "" : unsafe_string(notice))
        """
    objcache(arg) = read(addenv(`$(Base.julia_cmd()) --startup-file=no -e $script $arg`,
                                "JULIA_LOAD_PATH" => load_path,
                                "JULIA_DEPOT_PATH" => join(DEPOT_PATH, ':'),
                                "JULIA_OBJCACHE" => "1",
                                "JULIA_OBJCACHE_PATH" => joinpath(load_path, "objcache")), String)
    if ocachefile === nothing || objcache("keep") != "true "
        @test_skip false # raise_stack_limit is not in an image, or no cache here
    else
        @test objcache("raise") == "false its writer thread could not be created"
    end
end

precompile_test_harness("@ccallable name conflicts") do load_path
    # unrelated packages using the same name
    for (name, val) in (("CCallableConflictA", 1), ("CCallableConflictD", 4))
        write(joinpath(load_path, "$name.jl"),
        """
        module $name
        Base.@ccallable ccallable_conflict()::Cint = Cint($val)
        end
        """)
    end
    # unrelated packages which define the same method, with the same name
    write(joinpath(load_path, "CCallableConflictE.jl"),
    """
    module CCallableConflictE
    function shared end
    end
    """)
    for (name, val) in (("CCallableConflictF", 6), ("CCallableConflictG", 7))
        write(joinpath(load_path, "$name.jl"),
        """
        module $name
        using CCallableConflictE
        Base.@ccallable "ccallable_shared" CCallableConflictE.shared()::Cint = Cint($val)
        end
        """)
    end

    function run_script(script; output_o::Bool)
        mktempdir() do dir
            cmd = `$(Base.julia_cmd()) --startup-file=no --color=no`
            if output_o
                o_file = joinpath(dir, "out.o")
                cmd = `$cmd --strip-ir --strip-metadata --output-o $o_file`
                # write a trimmed image, as a build script does
                script *= """
                    const Compiler = Base.Compiler
                    function build()
                    Compiler.wait_for_other_tasks()
                    code = try
                        Compiler.collect_and_infer_code(UInt[Base.get_world_counter()]; trim = true,
                                                        compile_all = false)
                    catch e
                        e isa Compiler.CCallableConflict || rethrow()
                        println(stderr, e.msg)
                        exit(1)
                    end
                    native = Compiler.create_native(code; use_method_roots = false)
                    Base.__finish_build()
                    heap = Compiler.serialize_heap(code, native; trim = true, strip_ir = true,
                                                   strip_metadata = true)
                    Compiler.write_image!(heap, native; o = $(repr(o_file)))
                    end
                    var"#__write_compiler_output__#" = build
                    """
            end
            cmd = addenv(`$cmd -e $script`,
                         "JULIA_LOAD_PATH" => join(LOAD_PATH, Sys.iswindows() ? ';' : ':'),
                         "JULIA_DEPOT_PATH" => join(DEPOT_PATH, Sys.iswindows() ? ';' : ':'))
            io = IOBuffer()
            ok = success(pipeline(cmd; stdout=io, stderr=io))
            return ok, String(take!(io))
        end
    end
    # Packages which do not know about each other can be loaded together, since each
    # package image exports its own symbols
    script = "using CCallableConflictA, CCallableConflictD\n"
    ok, output = run_script(script; output_o=false)
    @test ok
    @test !occursin("@ccallable", output)
    # but they cannot both be put in the same image
    ok, output = run_script(script * "Base.Compiler.add_ccallable_entrypoints!()\n"; output_o=true)
    @test !ok
    @test occursin("@ccallable: the C symbol \"ccallable_conflict\" is defined by both", output)
    @test occursin("`CCallableConflictA.ccallable_conflict`", output)
    @test occursin("`CCallableConflictD.ccallable_conflict`", output)
    # unless only one of them is selected for it
    ok, output = run_script(script * "Base.Experimental.entrypoint(CCallableConflictA.ccallable_conflict, ())\n"; output_o=true)
    @test ok
    @test !occursin("@ccallable", output)
    # A method which a package replaces when it is loaded is not a conflict
    script = """
        using CCallableConflictF, CCallableConflictG
        Base.Compiler.add_ccallable_entrypoints!()
        """
    ok, output = run_script(script; output_o=true)
    @test ok
    @test !occursin("@ccallable", output)
    # A method which was replaced does not conflict with its replacement
    ok, output = run_script("""
        Base.@ccallable ccallable_replaced()::Cint = Cint(1)
        Base.@ccallable ccallable_replaced()::Cint = Cint(2)
        Base.Compiler.add_ccallable_entrypoints!()
        """; output_o=true)
    @test ok
    @test !occursin("@ccallable", output)
    # ... including if it was registered as an entrypoint before being replaced
    ok, output = run_script("""
        Base.@ccallable "ccallable_stale" f()::Cint = Cint(1)
        Base.Experimental.entrypoint(f, ())
        f() = Cint(2)
        Base.@ccallable "ccallable_stale" g()::Cint = Cint(3)
        Base.Compiler.add_ccallable_entrypoints!()
        """; output_o=true)
    @test ok
    @test !occursin("@ccallable", output)
end

"Run a package-image subprocess and report its output and command on failure."
function check_image_process(label::AbstractString, command::Cmd;
                             target::AbstractString, check_target::Bool=false)
    output = IOBuffer()
    process = run(pipeline(ignorestatus(command); stdout=output, stderr=output))
    diagnostics = String(take!(output))
    incompatible = occursin("Unable to find compatible target", diagnostics) ||
                   occursin("Your CPU does not support the CX16", diagnostics)
    if check_target && process.exitcode != 0 && incompatible
        @info "Skipping package-image test: incompatible sysimage" label target diagnostics
        @test_skip process.exitcode == 0
        return false
    end

    context = Text("""
    $label (exit code $(process.exitcode))
        Target: $target
        $diagnostics
        Command: $(Cmd(command.exec))
    """)
    @test process.exitcode == 0 context=context

    return process.exitcode == 0
end

"Write and run a package-image check script without expanding its source in failure reports."
function check_image_script(dir::AbstractString, name::AbstractString,
                            command::Cmd, code::AbstractString;
                            target::AbstractString, label::AbstractString=name)
    script = joinpath(dir, name * ".jl")
    write(script, code)
    return check_image_process(label, `$command $script`; target)
end

function _libm_write_checks(dir, image, cases)
    checks = joinpath(dir, "check-libm.jl")
    write(checks, """
        using LibmImage, Libdl
        image = $(repr(image))

        function check_entry(operation, types)
            signature = Tuple{typeof(operation), types...}
            instance = only(mi for mi in Base.specializations(which(operation, types))
                            if mi.specTypes === signature)
            pointer = instance.cache.specptr
            @assert pointer != C_NULL "Missing precompiled native entry point: " * string(signature)

            handle = ccall(:jl_find_dynamic_library_by_addr, Ptr{Cvoid},
                            (Ptr{Cvoid}, Cint, Cint), pointer, 0, 1)
            @assert handle != C_NULL "Native entry point is not in a loaded library: " * string(signature)

            owner = Libdl.dlpath(handle)
            @assert samefile(owner, image) string(signature, ": expected image=", image, "; actual image=", owner)
        end

        function check_result(case)
            println("Case: ", case.name)
            println("Inputs: ", repr(case.args))
            results = map(case.operations) do name
                operation = getproperty(LibmImage, name)
                actual = operation(case.args...)
                matches = isequal(actual, case.expected)
                println(operation, ": ", matches ? "PASS" : "FAIL")
                if !matches
                    println("  expected: ", repr(case.expected))
                    println("  actual:   ", repr(actual))
                end
                matches
            end
            exit(all(results) ? 0 : 1)
        end

        check_entry(LibmImage.has_fma, ())
        for operation in (LibmImage.public_fma, LibmImage.intrinsic), T in (Float32, Float64)
            check_entry(operation, (T, T, T))
        end
        features = LibmImage.has_fma()
        @assert features == (false, false) "Unexpected pkgimage FMA support: " * string(features)

        cases = $(repr(cases))
        if !isempty(ARGS)
            check_result(cases[parse(Int, only(ARGS))])
        end
        """)
    return checks
end

function _libm_test_pkgimage(dir)
    write(joinpath(dir, "LibmImage.jl"), """
        module LibmImage
            @noinline has_fma() = (Core.Intrinsics.have_fma(Float32), Core.Intrinsics.have_fma(Float64))
            @assert precompile(has_fma, ())
            @noinline intrinsic(a::T, b::T, c::T) where T = Core.Intrinsics.fma_float(a, b, c)
            @noinline public_fma(a::T, b::T, c::T) where T = fma(a, b, c)
            for operation in (intrinsic, public_fma), T in (Float32, Float64)
                @assert precompile(operation, (T, T, T))
            end
        end
        """)
    depot = joinpath(dir, "depot")
    target = Sys.matched_sysimage_target() * ",-fma,-fma4"
    separator = Sys.iswindows() ? ';' : ':'
    env = ("JULIA_LOAD_PATH" => string(dir, separator, "@stdlib"),
           "JULIA_DEPOT_PATH" => depot,
           "JULIA_CPU_TARGET" => target)
    julia = addenv(`$(Base.julia_cmd()) --startup-file=no --compiled-modules=yes --pkgimages=yes`, env...)

    compatible = false
    @testset "target compatibility" begin
        probe = `$(Base.julia_cmd(; cpu_target=target)) --startup-file=no -e 'exit()'`
        compatible = check_image_process("target compatibility", probe; target, check_target=true)
    end
    compatible || return

    built = false
    images = String[]
    @testset "image build" begin
        built = check_image_script(dir, "build-libm", julia, "using LibmImage"; target)
        if built
            for (root, dirs, files) in walkdir(depot)
                # macOS dSYM bundles contain a debug file with the same name as the package image.
                filter!(dir -> !endswith(dir, ".dSYM"), dirs)
                append!(images, (joinpath(root, file) for file in files
                    if endswith(file, "." * Libdl.dlext) && occursin("LibmImage", joinpath(root, file))))
            end
            @test length(images) == 1 context=images
        end
    end
    built && length(images) == 1 || return

    operations = (:public_fma, :intrinsic)
    cases = Tuple(case for T in (Float32, Float64) for case in (
        (; name="fma / $T / cancellation", operations,
         args=(one(T) + eps(T), one(T) - eps(T), -one(T)), expected=-eps(T)^2),
        (; name="fma / $T / intermediate overflow", operations,
         args=(floatmax(T), T(2), -floatmax(T)), expected=floatmax(T)),
    ))
    checks = _libm_write_checks(dir, only(images), cases)
    julia = `$julia --compiled-modules=strict`
    loaded = false
    @testset "image load" begin
        loaded = check_image_process("load libm image", `$julia $checks`; target)
    end
    loaded || return

    @testset "pkgimage results" begin
        for (index, case) in enumerate(cases)
            check_image_process(case.name, `$julia $checks $index`; target)
        end
    end
end

# Check single-rounding FMA semantics in x86 package images compiled without FMA instructions.
# Cover cancellation and intermediate overflow through software libcalls.
@testset "FMA in package images without hardware FMA" begin
    if Sys.ARCH in (:x86_64, :i686)
        mkdepottempdir(_libm_test_pkgimage)
    else
        @test_skip Sys.ARCH in (:x86_64, :i686)
    end
end

# Check dynamic rounding and signed zero in x86 package images using rint instructions and libcalls.
@testset "rint in package images" begin
    if Sys.ARCH in (:x86_64, :i686)
        mkdepottempdir() do dir
            write(joinpath(dir, "RintImage.jl"), raw"""
                module RintImage
                    for (T, ir, intrinsic, libcall) in ((Float32, "float", "llvm.rint.f32", "rintf"),
                                                        (Float64, "double", "llvm.rint.f64", "rint"))
                        for (operation, symbol, attribute) in ((:intrinsic, intrinsic, ""),
                                                               (:libcall, libcall, "nobuiltin"))
                            code = "declare $ir @$symbol($ir)\ndefine $ir @entry($ir %x) {\n" *
                                   "%r = call $ir @$symbol($ir %x) $attribute\nret $ir %r\n}"
                            @eval @noinline $operation(x::$T) = Base.llvmcall(
                                ($code, "entry"), $T, Tuple{$T}, x)
                            @assert precompile(getfield(@__MODULE__, operation), (T,))
                        end
                    end
                end
                """)
            target = Sys.matched_sysimage_target() * ",-sse4.1,-avx"
            probe = `$(Base.julia_cmd(; cpu_target=target)) --startup-file=no -e 'exit()'`
            if !check_image_process("rint target compatibility", probe; target, check_target=true)
                return
            end
            depot = joinpath(dir, "depot")
            separator = Sys.iswindows() ? ';' : ':'
            julia = addenv(`$(Base.julia_cmd()) --startup-file=no --compiled-modules=yes --pkgimages=yes`,
                "JULIA_LOAD_PATH" => string(dir, separator, "@stdlib"),
                "JULIA_DEPOT_PATH" => depot, "JULIA_CPU_TARGET" => target)
            built = false
            images = String[]
            @testset "image build" begin
                built = check_image_script(dir, "build-rint", julia, "using RintImage"; target)
                if built
                    for (root, dirs, files) in walkdir(depot)
                        filter!(dir -> !endswith(dir, ".dSYM"), dirs)
                        append!(images, (joinpath(root, file) for file in files
                            if endswith(file, "." * Libdl.dlext) && occursin("RintImage", joinpath(root, file))))
                    end
                    @test length(images) == 1 context=images
                end
            end
            built && length(images) == 1 || return
            checks = joinpath(dir, "check-rint.jl")
            write(checks, "using RintImage, Libdl\nimage = " * repr(only(images)) * "\n" * raw"""
                for operation in (RintImage.intrinsic, RintImage.libcall), T in (Float32, Float64)
                    signature = Tuple{typeof(operation), T}
                    instance = only(mi for mi in Base.specializations(which(operation, (T,)))
                                    if mi.specTypes === signature)
                    pointer = instance.cache.specptr
                    @assert pointer != C_NULL "Missing native entry: " * string(signature)
                    handle = ccall(:jl_find_dynamic_library_by_addr, Ptr{Cvoid},
                                   (Ptr{Cvoid}, Cint, Cint), pointer, 0, 1)
                    @assert handle != C_NULL "Missing image owner: " * string(signature)
                    owner = Libdl.dlpath(handle)
                    @assert samefile(owner, image) string(signature, ": expected image=", image, "; actual image=", owner)
                end
                isempty(ARGS) && exit()
                T = ARGS[1] == "Float32" ? Float32 : Float64
                column = parse(Int, ARGS[2])
                mode = (RoundNearest, RoundDown, RoundUp, RoundToZero)[column]
                rows = ((2.25, (2., 2., 3., 2.)), (-2.25, (-2., -3., -2., -2.)),
                        (2.5, (2., 2., 3., 2.)), (-2.5, (-2., -3., -2., -2.)),
                        (0.5, (0., 0., 1., 0.)), (-0.5, (-0., -1., -0., -0.)),
                        (0., (0., 0., 0., 0.)), (-0., (-0., -0., -0., -0.)))
                original = Base.Rounding.rounding_raw(Float64)
                for operation in (RintImage.intrinsic, RintImage.libcall), (input, expected) in rows
                    x = Base.inferencebarrier(T(input))
                    actual = try
                        Base.Rounding.setrounding_raw(Float64, Base.Rounding.to_fenv(mode))
                        Base.invokelatest(operation, x)
                    finally
                        Base.Rounding.setrounding_raw(Float64, original)
                    end
                    @assert isequal(actual, T(expected[column])) string(
                        "operation=", operation, "; type=", T, "; mode=", mode,
                        "; input=", repr(x), "; expected=", repr(T(expected[column])), "; actual=", repr(actual))
                end
                """)
            julia = `$julia --compiled-modules=strict`
            loaded = false
            @testset "image load" begin
                loaded = check_image_process("load rint image", `$julia $checks`; target)
            end
            loaded || return
            @testset "pkgimage results" begin
                for T in (Float32, Float64), (column, mode) in enumerate((RoundNearest, RoundDown, RoundUp, RoundToZero))
                    check_image_process("rint / $T / $mode", `$julia $checks $T $column`; target)
                end
            end
        end
    else
        @test_skip Sys.ARCH in (:x86_64, :i686)
    end
end

finish_precompile_test!()
if original_num_precompile_tasks === nothing
    delete!(ENV, "JULIA_NUM_PRECOMPILE_TASKS")
else
    ENV["JULIA_NUM_PRECOMPILE_TASKS"] = original_num_precompile_tasks
end

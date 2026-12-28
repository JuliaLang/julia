# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test

include("setup_Compiler.jl")
include("irutils.jl")

using .Compiler: IncrementalCompact, insert_node_here!, finish,
    NewInstruction, verify_ir, ReturnNode, SSAValue, cfg_insert_edge!, finish_current_bb!

foo_test_function(i) = i == 1 ? 1 : 2

@testset "IncrementalCompact statefulness" begin
    ir = only(Base.code_ircode(foo_test_function, (Int,)))[1]
    compact = IncrementalCompact(ir)

    # set up first iterator
    x = Compiler.iterate(compact)
    x = Compiler.iterate(compact, x[2])

    # set up second iterator
    x = Compiler.iterate(compact)

    # consume remainder
    while x !== nothing
        x = Compiler.iterate(compact, x[2])
    end

    ir = finish(compact)
    @test Compiler.verify_ir(ir) === nothing
end

# Test early finish of IncrementalCompact
@testset "IncrementalCompact early finish" begin
    ir = only(Base.code_ircode(foo_test_function, (Int,)))[1]
    compact = IncrementalCompact(ir)

    insert_node_here!(compact, NewInstruction(ReturnNode(1), Union{}, ir[SSAValue(1)][:line]))
    new_ir = finish(compact)
    # TODO: Should IncrementalCompact be doing this internally?
    empty!(new_ir.cfg.blocks[1].succs)
    verify_ir(new_ir)
    @test length(new_ir.cfg.blocks) == 1
end

# Test reverse affinity insert at start of compact
@testset "IncrementalCompact reverse affinity insert" begin
    ir = only(Base.code_ircode(foo_test_function, (Int,)))[1]
    compact = IncrementalCompact(ir)
    @test !Compiler.did_just_finish_bb(compact)

    insert_node_here!(compact, NewInstruction(ReturnNode(1), Union{}, ir[SSAValue(1)][:line]), true)
    new_ir = finish(compact)
    # TODO: Should IncrementalCompact be doing this internally?
    empty!(new_ir.cfg.blocks[1].succs)
    verify_ir(new_ir)
    @test length(new_ir.cfg.blocks) == 1
end

# Test that inserting after the last basic block makes new ones (#54318)
@testset "IncrementalCompact insert at the end" for allow_cfg_transforms in (false, true)
    ir = make_ircode(Any[GotoIfNot(Argument(2), 3), ReturnNode(1), ReturnNode(2)];
                     slottypes=Any[Any,Bool])
    compact = IncrementalCompact(ir, allow_cfg_transforms)
    while Compiler.iterate(compact) !== nothing end

    # let the last block go on to two new ones
    line = compact[SSAValue(3)][:line]
    compact[SSAValue(3)] = GotoNode(4)
    compact[SSAValue(3)][:type] = Any
    tup = insert_node_here!(compact, NewInstruction(Expr(:call, tuple, Argument(2)), Tuple{Bool}, line))
    tup = insert_node_here!(compact, NewInstruction(Expr(:call, tuple, tup), Tuple{Tuple{Bool}}, line))
    finish_current_bb!(compact, 0)
    insert_node_here!(compact, NewInstruction(ReturnNode(tup), Union{}, line))
    new_ir = finish(compact)
    cfg_insert_edge!(new_ir.cfg, 3, 4)
    cfg_insert_edge!(new_ir.cfg, 4, 5)

    @test verify_ir(new_ir) === nothing
    @test [bb.stmts for bb in new_ir.cfg.blocks] == [1:1, 2:2, 3:3, 4:5, 6:6]
    oc = Core.OpaqueClosure(new_ir)
    @test oc(true) === 1
    @test oc(false) === ((false,),)
end

# Test that skipping a dead block keeps what was inserted before it, in the next block or a new one
@testset "IncrementalCompact insert before a dead block" for code in (
        Any[GotoNode(3), ReturnNode(1), ReturnNode(2)],
        Any[ReturnNode(1), ReturnNode(2)])
    compact = IncrementalCompact(make_ircode(code), true)
    Compiler.iterate(compact)
    line = compact[SSAValue(1)][:line]
    insert_node_here!(compact, NewInstruction(Expr(:call, tuple), Tuple{}, line))
    while Compiler.iterate(compact) !== nothing end
    new_ir = finish(compact)
    @test verify_ir(new_ir) === nothing
    @test [bb.stmts for bb in new_ir.cfg.blocks] == [1:1, 2:length(new_ir.stmts)]
end

# This file is a part of Julia. License is MIT: https://julialang.org/license

include("setup_Compiler.jl")
include("irutils.jl")

using Test

using .Compiler: BasicBlock, CFG, NewSSAValue

make_bb(preds, succs) = BasicBlock(Compiler.StmtRange(0, 0), preds, succs)

# TODO: this test is broken
#let code = Any[
#        GotoIfNot(SlotNumber(2), 4),
#        Expr(:(=), SlotNumber(3), 2),
#        # Test a SlotNumber as a value of a PhiNode
#        PhiNode(Int32[2,3], Any[1, SlotNumber(3)]),
#        ReturnNode(SSAValue(3))
#    ]
#
#    ci = eval(Expr(:new, CodeInfo,
#        code,
#        nothing,
#        Any[Any, Any, Any],
#        Any[Any],
#        UInt8[0, 0, 0],
#        Any[Symbol("Self"), :arg, :slot],
#        false, false, false, false
#    ))
#
#    Compiler.run_passes(ci, 1, [NullLineInfo])
#    # XXX: missing @test
#end

# Issue #31121

# We have the following CFG and corresponding DFS numbering:
#
#     CFG     DFS
#
#      A       1
#      | \     | \
#      B C     2 5
#     /|/     /|/
#    | D     | 3
#     \|      \|
#      E       4
#
# In the bug `E` got the wrong dominator (`B` instead of `A`), because the DFS
# tree had the wrong parent (i.e. we recorded the parent of `4` as `2` rather
# than `3`, so the idom search missed that `1` is `3`'s semi-dominator). Here
# we manually construct that CFG and verify that the DFS records the correct
# parent.
let cfg = CFG(BasicBlock[
    make_bb([]     , [2, 3]),
    make_bb([1]    , [4, 5]),
    make_bb([1]    , [4]   ),
    make_bb([2, 3] , [5]   ),
    make_bb([2, 4] , []    ),
], Int[])
    dfs = Compiler.DFS(cfg.blocks)
    @test dfs.from_pre[dfs.to_parent_pre[dfs.to_pre[5]]] == 4
    let correct_idoms = Compiler.naive_idoms(cfg.blocks),
        correct_pidoms = Compiler.naive_idoms(cfg.blocks, true)
        @test Compiler.construct_domtree(cfg).idoms_bb == correct_idoms
        @test Compiler.construct_postdomtree(cfg).idoms_bb == correct_pidoms
        # For completeness, reverse the order of pred/succ in the CFG and verify
        # the answer doesn't change (it does change the which node is chosen
        # as the semi-dominator, since it changes the DFS numbering).
        for (a, b, c, d) in Iterators.product(((true, false) for _ = 1:4)...)
            let blocks = copy(cfg.blocks)
                a && (blocks[1] = make_bb(blocks[1].preds, reverse(blocks[1].succs)))
                b && (blocks[2] = make_bb(blocks[2].preds, reverse(blocks[2].succs)))
                c && (blocks[4] = make_bb(reverse(blocks[4].preds), blocks[4].succs))
                d && (blocks[5] = make_bb(reverse(blocks[5].preds), blocks[5].succs))
                cfg′ = CFG(blocks, cfg.index)
                @test Compiler.construct_domtree(cfg′).idoms_bb == correct_idoms
                @test Compiler.construct_postdomtree(cfg′).idoms_bb == correct_pidoms
            end
        end
    end
end

# test code execution with the default compile-mode
module CompilerExecTest
include("interpreter_exec.jl")
end

# test code execution with the interpreter mode (compile=min)
module InterpreterExecTest
Base.Experimental.@compiler_options compile=min
include("interpreter_exec.jl")
end

# Test that a long row of dead blocks does not overflow the stack
let code = Any[GotoIfNot(true, 3), (ReturnNode(i) for i in 1:100_000)...]
    ir = make_ircode(code; verify=false)
    ir = Compiler.compact!(ir, true)
    @test Compiler.verify_ir(ir) === nothing
    @test length(ir.cfg.blocks) == 3
end

# PR #32145
# Make sure IncrementalCompact can handle blocks with predecessors of index 0
# while removing blocks with no predecessors.
let cfg = CFG(BasicBlock[
    make_bb([]        , [2, 4]),
    make_bb([1]       , [4, 5]),
    make_bb([]        , [4]   ), # should be removed
    make_bb([0, 1, 2] , [5]   ), # 0 predecessor should be preserved
    make_bb([2, 3]    , []    ),
], Int[])
    insts = Compiler.InstructionStream([], [], Compiler.CallInfo[], Int32[], UInt32[])
    di = Compiler.DebugInfoStream(insts.line)
    ir = Compiler.IRCode(insts, cfg, di, Any[], Expr[], Compiler.VarState[])
    compact = Compiler.IncrementalCompact(ir, true)
    @test length(compact.cfg_transform.result_bbs) == 4 && 0 in compact.cfg_transform.result_bbs[3].preds
end

# Test that removing a self-edge during compaction only scans compacted phi statements.
let code = Any[
        # Block 1
        Compiler.GotoNode(2),
        # Block 2
        Core.PhiNode(Int32[1, 3], Any[1, 2]),
        Compiler.GotoIfNot(true, 2),
        # Block 3
        Compiler.ReturnNode(0),
    ]
    ir = make_ircode(code)
    ir = Compiler.compact!(ir, true)
    @test Compiler.verify_ir(ir) === nothing
end

# Test that killing a long chain of blocks doesn't overflow the stack
let
    # Only block n+1 leads to the chain from block 2 to block n
    dead_chain(n) = make_ircode(Any[
        GotoNode(n + 1), (GotoNode(i + 1) for i in 2:n)..., GotoIfNot(true, 2), ReturnNode(0)]; verify=false)
    is_killed(ir, n) = ir.cfg.blocks[n + 1].preds == [1] &&
        all(bb -> isempty(bb.preds) && isempty(bb.succs), ir.cfg.blocks[2:n])
    ir = dead_chain(100_000)
    Compiler.kill_edge!(ir, 100_001, 2)
    @test is_killed(ir, 100_000)
    ir = Compiler.compact!(dead_chain(50_000), true)
    @test Compiler.verify_ir(ir) === nothing
    @test is_killed(ir, 50_000)
end

# Test that a dead loop is removed if it leads to a block that isn't dead
let code = Any[
        # Block 1
        GotoIfNot(true, 3),
        # Block 2
        GotoNode(4),
        # Block 3
        GotoIfNot(Argument(1), 6),
        # Block 4
        PhiNode(Int32[2, 3], Any[1, 2]),
        ReturnNode(SSAValue(4)),
        # Block 5
        GotoNode(3),
    ]
    ir = Compiler.compact!(make_ircode(code; slottypes=Any[Any]), true)
    @test Compiler.verify_ir(ir) === nothing
    @test Any[phi.edges => phi.values for phi in ir.stmts.stmt if phi isa PhiNode] == Any[Int32[2] => Any[1]]
end

# Issue #32579 - Optimizer bug involving type constraints
function f32579(x::Int, b::Bool)
    if b
        x = nothing
    end
    if isa(x, Int)
        y = x
    else
        y = x
    end
    if isa(y, Nothing)
        z = y
    else
        z = y
    end
    return z === nothing
end
@test f32579(0, true) === true
@test f32579(0, false) === false

# Test that DCE keeps the `unreachable` that marks the end of a dead block, whatever the statement was
# that it replaced
ends_in_terminator(ir::Compiler.IRCode) = all(ir.cfg.blocks) do bb
    !isempty(bb.succs) || isa(ir[SSAValue(last(bb.stmts))][:stmt], ReturnNode)
end
let code = Any[
        # Block 1
        GotoNode(3),
        # Block 2 (falls through, and is compacted before the branch to it is folded)
        Expr(:call, tuple),
        # Block 3
        GotoIfNot(true, 2),
        # Block 4
        ReturnNode(1),
    ]
    # Block 3 dominates block 2, so the input is not in dominance order
    ir = make_ircode(code; verify=false)
    ir[SSAValue(2)][:flag] = Compiler.IR_FLAGS_REMOVABLE
    ir = Compiler.compact!(ir, true)
    @test ends_in_terminator(ir)
end
# Here constant propagation finds that the division throws. The control flow graph of a cached
# function is computed from its statements again. Without the `unreachable`, the branch that throws
# would lead to the multiplication, where `3x` is not defined
throws_in_branch(c, k, x) = 2 * (c > 0 ? 3x : div(1, k) + x)
calls_throws_in_branch(c, x) = throws_in_branch(c, 0, x)
let ir = only(Base.code_ircode((c, x) -> calls_throws_in_branch(c, x) + 1, (Int, Int)))[1]
    @test Compiler.verify_ir(ir) === nothing
end

# The same if the statement that throws is the last one of a block that falls through
throws_at_block_end(c, k, x) = 2 * (c > 0 ? 3x : div(1, k))
calls_throws_at_block_end(c, x) = throws_at_block_end(c, 0, x)
let ir = only(Base.code_ircode(calls_throws_at_block_end, (Int, Int)))[1]
    @test ends_in_terminator(ir)
end

# Test for bug caused by renaming blocks improperly, related to PR #32145
let code = Any[
        # block 1
        Expr(:boundscheck),
        Compiler.GotoIfNot(SSAValue(1), 6),
        # block 2
        Expr(:call, size, Compiler.Argument(3)),
        Compiler.ReturnNode(),
        # block 3
        Core.PhiNode(),
        Compiler.ReturnNode(),
        # block 4
        GlobalRef(Main, :something),
        GlobalRef(Main, :somethingelse),
        Expr(:call, Core.SSAValue(7), Core.SSAValue(8)),
        Compiler.GotoIfNot(Core.SSAValue(9), 12),
        # block 5
        Compiler.ReturnNode(Core.SSAValue(9)),
        # block 6
        Compiler.ReturnNode(Core.SSAValue(9))
    ]
    ir = make_ircode(code)
    ir = Compiler.compact!(ir, true)
    @test Compiler.verify_ir(ir) === nothing
end

# Test that the verifier accepts a syntactic-tuple first argument to :foreignglobal (cglobal)
let code = Any[
        Expr(:foreignglobal, Expr(:tuple, QuoteNode(:c))),
        Compiler.ReturnNode()
    ]
    ir = make_ircode(code)
    @test Compiler.verify_ir(ir) === nothing
end

# Test that GlobalRef in value position is non-canonical
let code = Any[
        Expr(:call, GlobalRef(Main, :something_not_defined_please))
        ReturnNode(SSAValue(1))
    ]
    ir = make_ircode(code; verify=false)
    ir = Compiler.compact!(ir, true)
    @test_throws ["IR verification failed.", "Code location: "] Compiler.verify_ir(ir, false)
end

# Test that static_parameter in value position is non-canonical
let code = Any[
        Expr(:call, identity, Expr(:static_parameter, 1))
        ReturnNode(SSAValue(1))
    ]
    ir = make_ircode(code; verify=false)
    ir = Compiler.compact!(ir, true)
    @test_throws ["IR verification failed.", "Code location: "] Compiler.verify_ir(ir, false)
end

# Test that the verifier rejects each kind of malformed IR, and says why
function verifier_output(f)
    return mktemp() do path, io
        err = redirect_stdio(; stdout=io, stderr=io) do
            try
                f()
            catch err
                err
            end
        end
        flush(io)
        return err, read(path, String)
    end
end
function set_bb_stmts!(ir::Compiler.IRCode, bb::Int, first::Int, last::Int)
    (; preds, succs) = ir.cfg.blocks[bb]
    ir.cfg.blocks[bb] = BasicBlock(Compiler.StmtRange(first, last), preds, succs)
    return ir
end
function retarget_edge!(ir::Compiler.IRCode, from::Int, old::Int, new::Int)
    blocks = ir.cfg.blocks
    replace!(blocks[from].succs, old => new)
    filter!(!=(from), blocks[old].preds)
    push!(blocks[new].preds, from)
    return ir
end
tuple_call(args...) = Expr(:call, GlobalRef(Core, :tuple), args...)
branch_ir() = make_ircode(Any[GotoIfNot(true, 3), ReturnNode(1), ReturnNode(2)])
enter_ir() = make_ircode(Any[EnterNode(3), ReturnNode(1), ReturnNode(2)])
modified(f, ir::Compiler.IRCode=branch_ir()) = (f(ir); ir)
let cases = Pair{String,Compiler.IRCode}[
        "CFG index length (0) does not correspond to # of blocks 3" =>
            modified(ir -> empty!(ir.cfg.index)),
        "IR type length is invalid 4 / 3" => modified(ir -> push!(ir.stmts.type, Any)),
        "IR info length is invalid 4 / 3" => modified(ir -> push!(ir.stmts.info, Compiler.NoCallInfo())),
        "IR line length is invalid 10 / 9" => modified(ir -> push!(ir.stmts.line, 0)),
        "IR flag length is invalid 4 / 3" => modified(ir -> push!(ir.stmts.flag, 0x0)),
        "Predecessor 9 of block 2 out of bounds for IR" =>
            modified(ir -> push!(ir.cfg.blocks[2].preds, 9)),
        "Predecessor 2 of block 3 not in successor list" =>
            modified(ir -> push!(ir.cfg.blocks[3].preds, 2)),
        "Double edge from 1 to 2 not correctly accounted" =>
            modified(ir -> (ir.cfg.blocks[1].succs .= 2; empty!(ir.cfg.blocks[3].preds))),
        "Successor 9 of block 2 out of bounds for IR" =>
            modified(ir -> push!(ir.cfg.blocks[2].succs, 9)),
        "Successor 3 of block 2 not in predecessor list" =>
            modified(ir -> push!(ir.cfg.blocks[2].succs, 3)),
        "First statement of BB 3 (0) out of bounds for IR (length=3)" =>
            modified(ir -> set_bb_stmts!(ir, 3, 0, 3)),
        "Last statement of BB 3 (9) out of bounds for IR (length=3)" =>
            modified(ir -> set_bb_stmts!(ir, 3, 3, 9)),
        "End of BB 1 (1) is not one less than CFG index (3)" =>
            modified(ir -> (ir.cfg.index[1] = 3)),
        "First statement of BB 2 (3) does not match end of previous (1)" =>
            modified(ir -> (set_bb_stmts!(ir, 2, 3, 3); ir.cfg.index[2] = 4)),
        "Block 2 comes before its immediate dominator 3" =>
            make_ircode(Any[GotoNode(3), ReturnNode(1), GotoNode(2)]; verify=false),
        "Block 2 ends in return or unreachable, but has successors" =>
            modified(ir -> (push!(ir.cfg.blocks[2].succs, 3); push!(ir.cfg.blocks[3].preds, 2))),
        "does not match GotoNode terminator (3)" =>
            modified(ir -> retarget_edge!(ir, 1, 3, 2),
                make_ircode(Any[GotoNode(3), ReturnNode(1), ReturnNode(2)])),
        "Block 1 terminator forms a double edge to block 2" =>
            make_ircode(Any[GotoIfNot(true, 2), ReturnNode(1)]; verify=false),
        "does not match GotoIfNot terminator" => modified(ir -> retarget_edge!(ir, 1, 3, 1)),
        "does not match :enter terminator" =>
            modified(ir -> (filter!(!=(3), ir.cfg.blocks[1].succs); empty!(ir.cfg.blocks[3].preds)),
                enter_ir()),
        "does not match :enter terminator" => modified(ir -> (ir.stmts.stmt[1] = EnterNode(2)), enter_ir()),
        "does not match fall-through terminator %2" =>
            modified(ir -> retarget_edge!(ir, 2, 3, 1),
                make_ircode(Any[GotoIfNot(true, 3), tuple_call(), ReturnNode(1)])),
        # an `:enter` must end its block too
        "does not match fall-through terminator %2" =>
            modified(make_ircode(Any[EnterNode(4), tuple_call(), ReturnNode(1), ReturnNode(2)])) do ir
                set_bb_stmts!(ir, 1, 1, 2)
                set_bb_stmts!(ir, 2, 3, 3)
                ir.cfg.index[1] = 3
            end,
        "End of last BB 1 does not match last IR statement 2" =>
            modified(ir -> (empty!(ir.cfg.index); resize!(ir.cfg.blocks, 1)),
                make_ircode(Any[ReturnNode(1), ReturnNode(2)])),
        "φ node 4 is not at the beginning of the basic block 3" =>
            make_ircode(Any[GotoIfNot(true, 3), GotoNode(3), tuple_call(),
                PhiNode(Int32[1, 2], Any[1, 2]), ReturnNode(SSAValue(4))]; verify=false),
        "Edge list φ node 3 in bb 3 not unique (double edge?)" =>
            make_ircode(Any[GotoIfNot(true, 3), GotoNode(3),
                PhiNode(Int32[1, 1], Any[1, 2]), ReturnNode(SSAValue(3))]; verify=false),
        "of φ node 3 not in predecessor list" =>
            modified(ir -> (ir.stmts.stmt[3] = PhiNode(Int32[1, 3], Any[1, 2])),
                make_ircode(Any[GotoIfNot(true, 3), GotoNode(3),
                    PhiNode(Int32[1, 2], Any[1, 2]), ReturnNode(SSAValue(3))])),
        # edge 0 is the function entry, not the predecessor 0 of a catch block
        "φ node 4 has an edge from the function entry, but is not in the first block" =>
            modified(ir -> (ir.stmts.stmt[4] = PhiNode(Int32[0], Any[2])),
                make_ircode(Any[EnterNode(4), Expr(:leave, SSAValue(1)), ReturnNode(1),
                    PhiNode(), ReturnNode(SSAValue(4))])),
        # a φ node of a catch block can't take a value from the `:enter`
        "φ node 4 takes a value over the exception edge from block 1" =>
            make_ircode(Any[EnterNode(4), Expr(:leave, SSAValue(1)), ReturnNode(1),
                PhiNode(Int32[1], Any[2]), ReturnNode(SSAValue(4))]; verify=false),
        "Block 4 has the PhiC node 4, but block 4 leads there without an exception" =>
            make_ircode(Any[EnterNode(4), Expr(:leave, SSAValue(1)), ReturnNode(1),
                PhiCNode(Any[]), GotoNode(4)]; verify=false),
        # a non-φ statement among the φ nodes is checked like an operand
        "Left over slot detected in converted IR" =>
            make_ircode(Any[GotoIfNot(true, 3), GotoNode(3), PhiNode(Int32[1, 2], Any[1, 2]),
                SlotNumber(2), PhiNode(Int32[1, 2], Any[1, 2]), tuple_call(),
                ReturnNode(SSAValue(3))]; verify=false),
        "Operand 1 of PhiC node 1 must be an SSA Value." =>
            make_ircode(Any[PhiCNode(Any[1]), ReturnNode(1)]; verify=false),
        "Operand 1 of PhiC node 2 must reference an Upsilon node." =>
            make_ircode(Any[tuple_call(), PhiCNode(Any[SSAValue(1)]), ReturnNode(1)]; verify=false),
        "Terminator 1 in bb 1 is not the last statement in the block" =>
            modified(ir -> (ir.stmts.stmt[1] = ReturnNode(2)),
                make_ircode(Any[tuple_call(), ReturnNode(1)])),
        "Explicit terminators (other than ReturnNode) must have `Any` type" =>
            modified(ir -> (ir.stmts.type[1] = Int), make_ircode(Any[GotoNode(2), ReturnNode(1)])),
        "Assignment should have been removed during SSA conversion" =>
            make_ircode(Any[Expr(:(=), SSAValue(1), 1), ReturnNode(1)]; verify=false),
        "malformed isdefined" =>
            make_ircode(Any[Expr(:isdefined, Argument(1), 1, 2), ReturnNode(1)]; verify=false),
        "malformed throw_undef_if_not" =>
            make_ircode(Any[Expr(:throw_undef_if_not, :x, true, 1, 2), ReturnNode(1)]; verify=false),
        "Malformed :leave - Expected `Nothing` or SSAValue" =>
            make_ircode(Any[Expr(:leave, 1), ReturnNode(1)]; verify=false),
        "Malformed :leave - argument ssavalue should point to `nothing` or :enter" =>
            make_ircode(Any[tuple_call(), Expr(:leave, SSAValue(1)), ReturnNode(1)]; verify=false),
        "Def (0) is invalid in final IR" =>
            make_ircode(Any[tuple_call(SSAValue(0)), ReturnNode(1)]; verify=false),
        "Def (-1) is invalid in final IR" =>
            make_ircode(Any[tuple_call(SSAValue(-1)), ReturnNode(1)]; verify=false),
        "Def (5) points to non-existent new node" =>
            make_ircode(Any[tuple_call(SSAValue(5)), ReturnNode(1)]; verify=false),
        "Def (2) does not dominate use (1) in same BB" =>
            make_ircode(Any[tuple_call(SSAValue(2)), tuple_call(), ReturnNode(1)]; verify=false),
        "Def (4) does not dominate use (1) in same BB" =>
            modified(make_ircode(Any[tuple_call(), tuple_call(), ReturnNode(1)])) do ir
                new = Compiler.insert_node!(ir, 2, Compiler.NewInstruction(tuple_call(), Any))
                ir.stmts.stmt[1] = tuple_call(new)
            end,
        "Basic Block 2 does not dominate block 3 (tried to use value %2 at %4)" =>
            make_ircode(Any[GotoIfNot(true, 4), tuple_call(), ReturnNode(1),
                tuple_call(SSAValue(2)), ReturnNode(1)]; verify=false),
        "At statement %2: Invalid use of value statement or terminator %1" =>
            make_ircode(Any[GotoNode(2), tuple_call(SSAValue(1)), ReturnNode(1)]; verify=false),
        "Basic Block 2 does not dominate block 3 (tried to use value %2 at %4)" =>
            make_ircode(Any[GotoIfNot(true, 4), tuple_call(), ReturnNode(1),
                ReturnNode(SSAValue(2))]; verify=false),
        "Basic Block 2 does not dominate block 3 (tried to use value %2 at %4)" =>
            make_ircode(Any[GotoIfNot(true, 4), tuple_call(), ReturnNode(1),
                GotoIfNot(SSAValue(2), 6), ReturnNode(1), ReturnNode(2)]; verify=false),
        "At statement %2: Invalid use of value statement or terminator %1" =>
            make_ircode(Any[GotoNode(2), ReturnNode(SSAValue(1))]; verify=false),
        "At statement %1: Left over SSA marker" =>
            make_ircode(Any[tuple_call(Compiler.OldSSAValue(1)), ReturnNode(1)]; verify=false),
        "At statement %1: Left over SSA marker" =>
            make_ircode(Any[tuple_call(NewSSAValue(1)), ReturnNode(1)]; verify=false),
    ]
    @testset "$msg" for (msg, ir) in cases
        err, out = verifier_output(() -> Compiler.verify_ir(ir))
        @test err isa ErrorException && startswith(err.msg, "IR verification failed.")
        @test occursin(msg, out)
    end
end
# Test that the error names the method instance, and that the IR is printed
let ir = modified(ir -> push!(ir.cfg.blocks[2].succs, 3)),
    mi = Base.method_instance(identity, (Int,))
    err, out = verifier_output() do
        Compiler.verify_ir(ir, true, false, Compiler.SimpleInferenceLattice.instance, mi)
    end
    @test occursin("Method instance: $mi", err.msg)
    @test occursin("goto #3 if not true", out)
end
# Test that nothing is printed when printing is turned off
let ir = modified(ir -> push!(ir.cfg.blocks[2].succs, 3))
    err, out = verifier_output(() -> Compiler.verify_ir(ir, false))
    @test err isa ErrorException
    @test isempty(out)
end
# Test that a debuginfo edge index with no matching edge is reported
let di = Compiler.DebugInfoStream(Int32[0, 0, 0, 0, 1, 0])
    @test verifier_output(() -> Compiler.verify_linetable(di, 2)) ==
        (nothing, "Malformed debuginfo index into edges\n")
end

# Test unusual IR that the verifier accepts
let cases = Compiler.IRCode[
        # a block ending in a call known to throw may have no successors
        modified(make_ircode(Any[GotoIfNot(true, 3), tuple_call(), ReturnNode(1)])) do ir
            empty!(ir.cfg.blocks[2].succs)
            filter!(!=(2), ir.cfg.blocks[3].preds)
            ir.stmts.type[2] = Union{}
        end,
        # a φ node with a value from the function entry
        modified(ir -> (ir.stmts.stmt[1] = PhiNode(Int32[0], Any[1])),
            make_ircode(Any[PhiNode(), ReturnNode(SSAValue(1))])),
        # a φ node with a value from the `:enter` at the start of the `try` block, and one
        # without a value from there at the start of the catch block
        make_ircode(Any[EnterNode(5), PhiNode(Int32[1], Any[1]), Expr(:leave, SSAValue(1)),
            ReturnNode(SSAValue(2)), PhiNode(Int32[1], Vector{Any}(undef, 1)), ReturnNode(2)]),
        # a φ edge from an unreachable block
        make_ircode(Any[GotoNode(3), GotoNode(3), PhiNode(Int32[1, 2], Any[1, 2]),
            ReturnNode(SSAValue(3))]; verify=false),
        # globals that are only tested for definedness, and a GC preserve token
        make_ircode(Any[Expr(:isdefined, GlobalRef(Main, :undefined_global_verify_ir)),
            Expr(:throw_undef_if_not, GlobalRef(Main, :undefined_global_verify_ir), SSAValue(1)),
            Expr(:gc_preserve_begin), Expr(:gc_preserve_end, SSAValue(3)), ReturnNode(1)];
            verify=false),
        # a constant of a top module, as lowering emits it
        make_ircode(Any[tuple_call(GlobalRef(Base, :pi)), ReturnNode(1)]),
        # a use of a node that is still pending insertion
        modified(make_ircode(Any[tuple_call(), tuple_call(), ReturnNode(1)])) do ir
            new = Compiler.insert_node!(ir, 2, Compiler.NewInstruction(tuple_call(), Any))
            ir.stmts.stmt[2] = tuple_call(new)
        end,
    ]
    for ir in cases
        @test Compiler.verify_ir(ir) === nothing
    end
end

# Issue #29107
let code = Any[
        # Block 1
        Compiler.GotoNode(6),
        # Block 2
        # The following phi node gets deleted because it only has one edge, so
        # the call to `something` is made to use the value of `something2()`,
        # even though this value is defined after it. We don't want this to
        # happen even though this block is dead because subsequent optimization
        # passes may look at all code, dead or not.
        Core.PhiNode(Int32[2], Any[Core.SSAValue(4)]),
        Expr(:call, :something, Core.SSAValue(2)),
        Expr(:call, :something2),
        Compiler.GotoNode(2),
        # Block 3
        Compiler.ReturnNode(1000)
    ]
    ir = make_ircode(code)
    ir = Compiler.compact!(ir, true)
    # Make sure that if there is a call to `something` (block 2 should be
    # removed entirely with working DCE), it doesn't use any SSA values that
    # come after it.
    for i in 1:length(ir.stmts)
        s = ir.stmts[i]
        if Meta.isexpr(s, :call) && s.args[1] === :something
            if isa(s.args[2], SSAValue)
                @test s.args[2].id <= i
            end
        end
    end
end

# Make sure dead blocks that are removed are not still referenced in live phi nodes
let code = Any[
        # Block 1
        Compiler.GotoNode(3),
        # Block 2 (no predecessors)
        Compiler.ReturnNode(3),
        # Block 3
        Core.PhiNode(Int32[1, 2], Any[100, 200]),
        Compiler.ReturnNode(Core.SSAValue(3))
    ]
    ir = make_ircode(code; verify=false)
    ir = Compiler.compact!(ir, true)
    @test Compiler.verify_ir(ir) === nothing
end

# The first block can be the header of a loop. Then its φ-nodes have an edge from the function
# entry (0), which has to stay.
let src = make_codeinfo(Any[
        PhiNode(Int32[0, 2], Any[1, 2]),
        GotoIfNot(Argument(2), 1),
        ReturnNode(SSAValue(1)),
    ]; ssavaluetypes=Any[Int, Any, Any], slottypes=Any[Tuple{}, Bool])
    @test occursin("φ (#0 => 1, #1 => 2)", sprint(Compiler.IRShow.show_ir, src))
    for pass in (ir -> Compiler.compact!(ir, true), Compiler.cfg_simplify!)
        ir = pass(Compiler.inflate_ir(src, src.slottypes))
        Compiler.verify_ir(ir)
        @test Core.OpaqueClosure(ir)(true) === 1
    end
end
# If the loop never repeats, only that edge is left. The inliner must not put such a φ-node into
# the middle of a block, also if a constant comes before it, as after semi-concrete evaluation.
let ir = make_ircode(Any[7, PhiNode(Int32[0], Any[false]), ReturnNode(SSAValue(2))])
    @test Compiler.needs_split_before(ir)
end
function gen_entry_phi(world::UInt, source, _, _)
    x = SlotNumber(3)
    ci = make_codeinfo(Any[
        Expr(:isdefined, x),
        Expr(:call, GlobalRef(@__MODULE__, :entry_phi_use), SSAValue(1)),
        Expr(:(=), x, 1),
        # only SROA finds out that this doesn't go back to the start
        Expr(:new, Base.RefValue{Bool}, true),
        Expr(:call, getfield, SSAValue(4), 1),
        GotoIfNot(SSAValue(5), 1),
        ReturnNode(nothing),
    ]; slottypes=Any[Any, Any, Any])
    ci.slotnames = Symbol[:var"#self#", :arg, :x]
    ci.nargs = 2
    ci.isva = false
    return ci
end
@eval function entry_phi(arg)
    $(Expr(:meta, :generated, gen_entry_phi))
    $(Expr(:meta, :generated_only))
    #= no body =#
end
Base.@assume_effects :nothrow :notaskstate @noinline entry_phi_use(x) = (Base.donotdelete(x); nothing)
entry_phi_call(c::Bool) = (entry_phi_use(c ? 1 : 2); entry_phi(3))
entry_phi_finalizer(c::Bool) = (entry_phi_use(c ? 1 : 2); finalizer(entry_phi, Ref(3)); nothing)
let ir = only(Base.code_ircode(entry_phi_call, (Bool,)))[1]
    @test !any(isinvoke(:entry_phi), ir.stmts.stmt)
    @test Compiler.verify_ir(ir) === nothing
end
let ir = only(Base.code_ircode(entry_phi_finalizer, (Bool,)))[1]
    @test Compiler.verify_ir(ir) === nothing
end

# issue #37919
let ci = only(code_lowered(()->@isdefined(_not_def_37919_), ()))
    ir = Compiler.inflate_ir(ci)
    @test Compiler.verify_ir(ir) === nothing
end

let code = Any[
        # block 1
        GotoIfNot(Argument(2), 4)
        # block 2
        Expr(:call, throw, "potential throw")
        ReturnNode() # unreachable
        # block 3
        ReturnNode(Argument(3))
    ]
    ir = make_ircode(code; slottypes=Any[Any,Bool,Int])
    visited = BitSet()
    @test !Compiler.visit_conditional_successors(ir, #=bb=#1) do succ::Int
        push!(visited, succ)
        return false
    end
    @test 2 ∈ visited
    @test 3 ∈ visited
    oc = Core.OpaqueClosure(ir)
    @test oc(false, 1) == 1
    @test_throws "potential throw" oc(true, 1)
end

let code = Any[
        # block 1
        GotoIfNot(Argument(2), 3)
        # block 2
        ReturnNode(Argument(3))
        # block 3
        Expr(:call, throw, "potential throw")
        ReturnNode() # unreachable
    ]
    ir = make_ircode(code; slottypes=Any[Any,Bool,Int])
    visited = BitSet()
    @test !Compiler.visit_conditional_successors(ir, #=bb=#1) do succ::Int
        push!(visited, succ)
        return false
    end
    @test 2 ∈ visited
    @test 3 ∈ visited
    oc = Core.OpaqueClosure(ir)
    @test oc(true, 1) == 1
    @test_throws "potential throw" oc(false, 1)
end

let code = Any[
        # block 1
        GotoIfNot(Argument(2), 5)
        # block 2
        GotoNode(3)
        # block 3
        Expr(:call, throw, "potential throw")
        ReturnNode()
        # block 4
        Expr(:call, Core.Intrinsics.add_int, Argument(3), Argument(4))
        GotoNode(7)
        # block 5
        ReturnNode(SSAValue(5))
    ]
    ir = make_ircode(code; slottypes=Any[Any,Bool,Int,Int])
    visited = BitSet()
    @test !Compiler.visit_conditional_successors(ir, #=bb=#1) do succ::Int
        push!(visited, succ)
        return false
    end
    @test 2 ∈ visited
    @test 3 ∈ visited
    @test 4 ∈ visited
    @test 5 ∈ visited
    oc = Core.OpaqueClosure(ir)
    @test oc(false, 1, 1) == 2
    @test_throws "potential throw" oc(true, 1, 1)

    let buf = IOBuffer()
        oc = Core.OpaqueClosure(ir; slotnames=Symbol[:ocfunc, :x, :y, :z])
        try
            oc(true, 1, 1)
        catch
            Base.show_backtrace(buf, catch_backtrace())
        end
        s = String(take!(buf))
        @test occursin("(x::Bool, y::$Int, z::$Int)", s)
    end
end

# Test dynamic update of domtree with edge insertions and deletions in the
# following CFG:
#
#     1,1
#     |  \
#     |   \
#     |    3,4 <
#     |    |    \
#     2,2  4,5   |
#     |    |    /
#     |    6,6 /
#     |   /
#     |  /
#     5,3
#
# Nodes indicate BB number, preorder number
# Edges point down, except the arrow that points up
let cfg = CFG(BasicBlock[
        make_bb([],     [3, 2]), # the order of the successors is deliberate
        make_bb([1],    [5]),    # and is to determine the preorder numbers
        make_bb([1, 6], [4]),
        make_bb([3],    [6]),
        make_bb([2, 6], []),
        make_bb([4],    [5, 3]),
    ], Int[])
    domtree = Compiler.construct_domtree(cfg)
    @test domtree.dfs_tree.to_pre == [1, 2, 4, 5, 3, 6]
    @test domtree.idoms_bb == Compiler.naive_idoms(cfg.blocks) == [0, 1, 1, 3, 1, 4]

    # Test removal of edge between a parent and child in the DFS tree, which
    # should trigger complete recomputation of domtree (first case in algorithm
    # for removing edge from domtree dynamically)
    Compiler.cfg_delete_edge!(cfg, 2, 5)
    Compiler.domtree_delete_edge!(domtree, cfg.blocks, 2, 5)
    @test domtree.idoms_bb == Compiler.naive_idoms(cfg.blocks) == [0, 1, 1, 3, 6, 4]
    # Add edge back (testing first case for insertion)
    Compiler.cfg_insert_edge!(cfg, 2, 5)
    Compiler.domtree_insert_edge!(domtree, cfg.blocks, 2, 5)
    @test domtree.idoms_bb == Compiler.naive_idoms(cfg.blocks) == [0, 1, 1, 3, 1, 4]

    # Test second case in algorithm for removing edges from domtree, in which
    # `from` is on a semidominator path from the semidominator of `to` to `to`
    Compiler.cfg_delete_edge!(cfg, 6, 5)
    Compiler.domtree_delete_edge!(domtree, cfg.blocks, 6, 5)
    @test domtree.idoms_bb == Compiler.naive_idoms(cfg.blocks) == [0, 1, 1, 3, 2, 4]
    # Add edge back (testing last case for insertion)
    Compiler.cfg_insert_edge!(cfg, 6, 5)
    Compiler.domtree_insert_edge!(domtree, cfg.blocks, 6, 5)
    @test domtree.idoms_bb == Compiler.naive_idoms(cfg.blocks) == [0, 1, 1, 3, 1, 4]

    # Test last case for removing edges, in which edge does not satisfy either
    # of the above conditions
    Compiler.cfg_delete_edge!(cfg, 6, 3)
    Compiler.domtree_delete_edge!(domtree, cfg.blocks, 6, 3)
    @test domtree.idoms_bb == Compiler.naive_idoms(cfg.blocks) == [0, 1, 1, 3, 1, 4]
    # Add edge back (testing second case for insertion)
    Compiler.cfg_insert_edge!(cfg, 6, 3)
    Compiler.domtree_insert_edge!(domtree, cfg.blocks, 6, 3)
    @test domtree.idoms_bb == Compiler.naive_idoms(cfg.blocks) == [0, 1, 1, 3, 1, 4]

    # Try removing all edges from root
    Compiler.cfg_delete_edge!(cfg, 1, 2)
    Compiler.domtree_delete_edge!(domtree, cfg.blocks, 1, 2)
    @test domtree.idoms_bb == Compiler.naive_idoms(cfg.blocks) == [0, 0, 1, 3, 6, 4]
    Compiler.cfg_delete_edge!(cfg, 1, 3)
    Compiler.domtree_delete_edge!(domtree, cfg.blocks, 1, 3)
    @test domtree.idoms_bb == Compiler.naive_idoms(cfg.blocks) == [0, 0, 0, 0, 0, 0]
    # Add edges back
    Compiler.cfg_insert_edge!(cfg, 1, 2)
    Compiler.domtree_insert_edge!(domtree, cfg.blocks, 1, 2)
    @test domtree.idoms_bb == Compiler.naive_idoms(cfg.blocks) == [0, 1, 0, 0, 2, 0]
    Compiler.cfg_insert_edge!(cfg, 1, 3)
    Compiler.domtree_insert_edge!(domtree, cfg.blocks, 1, 3)
    @test domtree.idoms_bb == Compiler.naive_idoms(cfg.blocks) == [0, 1, 1, 3, 1, 4]
end

# Issue #41975 - SSA conversion drops type check
f_if_typecheck() = (if nothing; end; unsafe_load(Ptr{Int}(0)))
@test_throws TypeError f_if_typecheck()

let # https://github.com/JuliaLang/julia/issues/42258
    code = """
        using Base: Compiler

        function foo()
            a = @noinline rand(rand(0:10))
            if isempty(a)
                err = BoundsError(a)
                throw(err)
                return nothing
            end
            return a
        end
        code_typed(foo; optimize=true)

        code_typed(Compiler.setindex!, (Compiler.UseRef,Compiler.NewSSAValue); optimize=true)
        """
    cmd = `$(Base.julia_cmd()) -g 2 -e $code`
    stderr = IOBuffer()
    @test success(pipeline(Cmd(cmd); stdout, stderr))
    @test readchomp(stderr) == ""
end

@testset "code_ircode" begin
    @test first(only(Base.code_ircode(+, (Float64, Float64)))) isa Compiler.IRCode
    @test first(only(Base.code_ircode(+, (Float64, Float64); optimize_until = 3))) isa
          Compiler.IRCode
    @test first(only(Base.code_ircode(+, (Float64, Float64); optimize_until = "CC: SROA"))) isa
          Compiler.IRCode

    function demo(f)
        f()
        f()
        f()
    end
    @test first(only(Base.code_ircode(demo))) isa Compiler.IRCode
    @test first(only(Base.code_ircode(demo; optimize_until = 3))) isa Compiler.IRCode
    @test first(only(Base.code_ircode(demo; optimize_until = "CC: SROA"))) isa Compiler.IRCode
end

# slots after SSA conversion
function f_with_slots(a, b)
    # `c` and `d` are local variables
    c = a + b
    d = c > 0
    return (c, d)
end
let # #self#, a, b, c, d
    unopt = code_typed1(f_with_slots, (Int,Int); optimize=false)
    @test length(unopt.slotnames) == length(unopt.slotflags) == length(unopt.slottypes) == 5
    ir_withslots = first(only(Base.code_ircode(f_with_slots, (Int,Int); optimize_until="CC: CONVERT")))
    @test length(ir_withslots.argtypes) == 5
    # #self#, a, b
    opt = code_typed1(f_with_slots, (Int,Int); optimize=true)
    @test length(opt.slotnames) == length(opt.slotflags) == length(opt.slottypes) == 3
    ir_ssa = first(only(Base.code_ircode(f_with_slots, (Int,Int); optimize_until="CC: SLOT2REG")))
    @test length(ir_ssa.argtypes) == 3
end

let
    function test_useref(stmt, v, op)
        if isa(stmt, Expr)
            @test stmt.args[op] === v
        elseif isa(stmt, GotoIfNot)
            @test stmt.cond === v
        elseif isa(stmt, ReturnNode) || isa(stmt, UpsilonNode)
            @test stmt.val === v
        elseif isa(stmt, SSAValue) || isa(stmt, NewSSAValue) || isa(stmt, Argument)
            @test stmt === v
        elseif isa(stmt, PiNode)
            @test stmt.val === v && stmt.typ === typeof(stmt)
        elseif isa(stmt, PhiNode) || isa(stmt, PhiCNode)
            @test stmt.values[op] === v
        end
    end

    function _test_userefs(@nospecialize stmt)
        ex = Expr(:call, :+, Core.SSAValue(3), 1)
        urs = Compiler.userefs(stmt)::Compiler.UseRefIterator
        it = Compiler.iterate(urs)
        while it !== nothing
            ur = getfield(it, 1)::Compiler.UseRef
            op = getfield(it, 2)::Int
            v1 = Compiler.getindex(ur)
            # set to dummy expression and then back to itself to test `_useref_setindex!`
            v2 = Compiler.setindex!(ur, ex)
            test_useref(v2, ex, op)
            Compiler.setindex!(ur, v1)
            @test Compiler.getindex(ur) === v1
            it = Compiler.iterate(urs, op)
        end
    end

    function test_userefs(body)
        for stmt in body
            _test_userefs(stmt)
        end
    end

    # this isn't valid code, we just care about looking at a variety of IR nodes
    body = Any[
        EnterNode(11),
        Expr(:call, :+, SSAValue(3), 1),
        Expr(:throw_undef_if_not, :expected, false),
        Expr(:leave, Core.SSAValue(1)),
        Expr(:(=), SSAValue(1), Expr(:call, :+, SSAValue(3), 1)),
        UpsilonNode(),
        UpsilonNode(SSAValue(2)),
        PhiCNode(Any[SSAValue(5), SSAValue(7), SSAValue(9)]),
        PhiCNode(Any[SSAValue(6)]),
        PhiNode(Int32[8], Any[SSAValue(7)]),
        PiNode(SSAValue(6), GotoNode),
        GotoIfNot(SSAValue(3), 10),
        GotoNode(5),
        SSAValue(7),
        NewSSAValue(9),
        Argument(1),
        ReturnNode(SSAValue(11)),
    ]

    test_userefs(body)
end

let ir = Base.code_ircode((Bool,Any)) do c, x
        println(x, 1) #1
        if c
            println(x, 2) #2
        else
            println(x, 3) #3
        end
        println(x, 4) #4
    end |> only |> first
    # IR legality check
    @test length(ir.cfg.blocks) == 4
    for i = 1:4
        @test any(ir.cfg.blocks[i].stmts) do j
            inst = ir.stmts[j][:stmt]
            iscall((ir, println), inst) &&
            inst.args[3] == i
        end
    end
    # domination analysis
    domtree = Compiler.construct_domtree(ir)
    @test Compiler.dominates(domtree, 1, 2)
    @test Compiler.dominates(domtree, 1, 3)
    @test Compiler.dominates(domtree, 1, 4)
    for i = 2:4
        for j = 1:4
            i == j && continue
            @test !Compiler.dominates(domtree, i, j)
        end
    end
    # post domination analysis
    post_domtree = Compiler.construct_postdomtree(ir)
    @test Compiler.postdominates(post_domtree, 4, 1)
    @test Compiler.postdominates(post_domtree, 4, 2)
    @test Compiler.postdominates(post_domtree, 4, 3)
    for i = 1:3
        for j = 1:4
            i == j && continue
            @test !Compiler.postdominates(post_domtree, i, j)
        end
    end
end

@testset "issue #46967: undef stmts introduced by compaction" begin
    # generate some IR
    function foo(i)
        j = i+42
        j == 1 ? 1 : 2
    end
    ir = only(Base.code_ircode(foo, (Int,)))[1]
    instructions = length(ir.stmts)

    # get the addition instruction
    add_stmt = ir.stmts[1]
    @test Meta.isexpr(add_stmt[:stmt], :call) && add_stmt[:stmt].args[3] == 42

    # replace the addition with a slightly different one
    inst = Compiler.NewInstruction(Expr(:call, add_stmt[:stmt].args[1], add_stmt[:stmt].args[2], 999), Int)
    node = Compiler.insert_node!(ir, 1, inst)
    Compiler.setindex!(add_stmt, node, :stmt)

    # perform compaction (not by calling compact! because with DCE the bug doesn't trigger)
    compact = Compiler.IncrementalCompact(ir)
    state = Compiler.iterate(compact)
    while state !== nothing
        state = Compiler.iterate(compact, state[2])
    end
    ir = Compiler.complete(compact)

    # test that the inserted node was compacted
    @test Compiler.length(ir.new_nodes) == 0

    # test that we performed copy propagation, but that the undef node was trimmed
    @test length(ir.stmts) == instructions

    @test show(devnull, ir) === nothing
end

# insert_node! operations
# =======================

import Core: SSAValue
import .Compiler: NewInstruction, insert_node!

# insert_node! for pending node
let ir = Base.code_ircode((Int,Int); optimize_until="CC: INLINING") do a, b
        a^b
    end |> only |> first
    ir = Compiler.compact!(ir)
    nstmts = length(ir.stmts)
    invoke_idx = findfirst(@nospecialize(stmt)->Meta.isexpr(stmt, :invoke), ir.stmts.stmt)
    @test invoke !== nothing

    invoke_ssa = SSAValue(invoke_idx)
    newssa = insert_node!(ir, invoke_ssa, NewInstruction(Expr(:call, println, invoke_ssa), Nothing), #=attach_after=#true)
    newssa = insert_node!(ir, newssa, NewInstruction(Expr(:call, println, newssa), Nothing), #=attach_after=#true)

    ir = Compiler.compact!(ir)
    @test length(ir.stmts) == nstmts + 2
    @test Meta.isexpr(ir.stmts[invoke_idx][:stmt], :invoke)
    call1 = ir.stmts[invoke_idx+1][:stmt]
    @test iscall((ir,println), call1)
    @test call1.args[2] === invoke_ssa
    call2 = ir.stmts[invoke_idx+2][:stmt]
    @test iscall((ir,println), call2)
    @test call2.args[2] === SSAValue(invoke_idx+1)
end

# The order of inserted nodes, also after a call that throws, if the block after it is dead or there is none
let call(x) = Expr(:call, throw, x)
    code = Any[
        # block 1
        #= %1: =# GotoIfNot(Argument(2), 4)
        # block 2
        #= %2: =# call(:stmt2)
        # block 3 (dead)
        #= %3: =# GotoNode(3)
        # block 4
        #= %4: =# call(:stmt4)
        #= %5: =# call(:stmt5)
    ]
    ir = make_ircode(code; ssavaluetypes=Any[Any, Union{}, Any, Any, Union{}], slottypes=Any[Any,Bool], verify=false)
    Compiler.kill_edge!(ir, 2, 3)
    insert(target, x, pos, attach_after) = insert_node!(target, SSAValue(pos), NewInstruction(call(x), Union{}), attach_after)
    insert(ir, 1, 5, false)
    compact = Compiler.IncrementalCompact(ir, #=allow_cfg_transforms=#true)
    foreach(x -> insert(compact, x, 2, true), 2:5)
    insert(compact, 6, 2, false)
    insert(compact, 7, 4, true)
    insert(compact, 8, 5, true)
    insert(compact, 9, 5, false)
    block2 = map(call, [6, :stmt2, 2, 3, 4, 5])
    block4 = map(call, [:stmt4, 7, 1, 9, :stmt5, 8])
    peeked = Any[]
    foreach(stmt -> push!(peeked, stmt), Compiler.CompactPeekIterator(compact, 2, 5))
    @test peeked == Any[block2; GotoNode(3); block4[1:5]]
    foreach(identity, compact)
    ir = Compiler.finish(compact)
    @test [ir.stmts.stmt[bb.stmts] for bb in ir.cfg.blocks[2:end]] == [block2, block4]
end

# Insert a node after a pending node that is already placed, dropped with a dead block, or renamed to a constant
for (cond, at, typ, printed) in ((true, 3, Nothing, [2, 3, 1]), (false, 3, Nothing, []), (true, 4, Core.Const(nothing), [2, 3, 1]))
    call(x) = Expr(:call, print, x)
    ir = make_ircode(Any[GotoIfNot(cond, 3), call(1), ReturnNode(nothing)])
    compact = Compiler.IncrementalCompact(ir, #=allow_cfg_transforms=#true)
    pending = insert_node!(compact, SSAValue(2), NewInstruction(call(2), typ)) # %4
    for ((old, _), _) in compact
        old == at && insert_node!(compact, pending, NewInstruction(call(3), Nothing), #=attach_after=#true)
    end
    ir = Compiler.compact!(Compiler.finish(compact))
    @test filter(iscall((ir, print)), ir.stmts.stmt) == map(call, printed)
end

# Issue #50379 - insert_node!(::IncrementalCompact, ...) at end of basic block
let code = Any[
        # block 1
        #= %1: =# Expr(:boundscheck),
        #= %2: =# Compiler.GotoIfNot(SSAValue(1), 4),
        # block 2
        #= %3: =# Expr(:call, println, Argument(1)),
        # block 3
        #= %4: =# Core.PhiNode(),
        #= %5: =# Compiler.ReturnNode(),
    ]
    ir = make_ircode(code)

    # Insert another call at end of "block 2"
    compact = Compiler.IncrementalCompact(ir)
    new_inst = NewInstruction(Expr(:call, println, Argument(1)), Nothing)
    insert_node!(compact, SSAValue(3), new_inst, #= attach_after =# true)

    # Complete iteration
    x = Compiler.iterate(compact)
    while x !== nothing
        x = Compiler.iterate(compact, x[2])
    end
    ir = Compiler.complete(compact)

    @test Compiler.verify_ir(ir) === nothing
end

# Nodes attached after the last statement of a dead block are deleted with it, whether they were
# inserted before or during the compaction
for during_compaction in (false, true)
    ir = make_ircode(Any[
        # block 1
        GotoIfNot(false, 3),
        # block 2 (dead)
        Expr(:call, println),
        # block 3
        ReturnNode(nothing),
    ])
    inst = NewInstruction(Expr(:call, print), Nothing)
    during_compaction || insert_node!(ir, SSAValue(2), inst, #=attach_after=#true)
    compact = Compiler.IncrementalCompact(ir, #=allow_cfg_transforms=#true)
    during_compaction && insert_node!(compact, SSAValue(2), inst, #=attach_after=#true)
    for _ in compact; end
    ir = Compiler.finish(compact)
    @test !any(iscall((ir, print)), ir.stmts.stmt)
end

# compact constant PiNode
let code = Any[
        PiNode(0.0, Const(0.0))
        ReturnNode(SSAValue(1))
    ]
    ir = make_ircode(code)
    ir = Compiler.compact!(ir)
    @test fully_eliminated(ir)
end

# A φ-node that uses a node attached after it
let ir = make_ircode(Any[
        nothing,
        PhiNode(Int32[1, 2], Any[0, 0]),
        GotoIfNot(Argument(1), 2),
        ReturnNode(SSAValue(2)),
    ])
    call = Expr(:call, +, SSAValue(2), 1)
    ir[SSAValue(2)][:stmt].values[2] =
        insert_node!(ir, SSAValue(2), NewInstruction(call, Int), #=attach_after=#true)
    ir = Compiler.compact!(ir)
    @test ir.stmts.stmt[2:3] == [PhiNode(Int32[1, 2], Any[0, SSAValue(3)]), call]
end

# insert_node! with new instruction with flag computed
let ir = Base.code_ircode((Int,Int); optimize_until="CC: INLINING") do a, b
        a^b
    end |> only |> first
    ir = Compiler.compact!(ir)
    invoke_idx = findfirst(@nospecialize(stmt)->Meta.isexpr(stmt, :invoke), ir.stmts.stmt)
    @test invoke_idx !== nothing
    invoke_expr = ir.stmts.stmt[invoke_idx]
    invoke_ssa = SSAValue(invoke_idx)

    # effect-ful node
    let compact = Compiler.IncrementalCompact(Compiler.copy(ir))
        insert_node!(compact, invoke_ssa, NewInstruction(Expr(:call, println, invoke_ssa), Nothing), #=attach_after=#true)
        state = Compiler.iterate(compact)
        while state !== nothing
            state = Compiler.iterate(compact, state[2])
        end
        ir = Compiler.finish(compact)
        new_invoke_idx = findfirst(@nospecialize(stmt)->stmt==invoke_expr, ir.stmts.stmt)
        @test new_invoke_idx !== nothing
        new_call_idx = findfirst(ir.stmts.stmt) do @nospecialize(stmt)
            iscall((ir,println), stmt) && stmt.args[2] === SSAValue(new_invoke_idx)
        end
        @test new_call_idx !== nothing
        @test new_call_idx == new_invoke_idx+1
    end

    # effect-free node
    let compact = Compiler.IncrementalCompact(Compiler.copy(ir))
        insert_node!(compact, invoke_ssa, NewInstruction(Expr(:call, GlobalRef(Base, :add_int), invoke_ssa, invoke_ssa), Int), #=attach_after=#true)
        state = Compiler.iterate(compact)
        while state !== nothing
            state = Compiler.iterate(compact, state[2])
        end
        ir = Compiler.finish(compact)

        ir = Compiler.finish(compact)
        new_invoke_idx = findfirst(@nospecialize(stmt)->stmt==invoke_expr, ir.stmts.stmt)
        @test new_invoke_idx !== nothing
        new_call_idx = findfirst(ir.stmts.stmt) do @nospecialize(x)
            iscall((ir,Base.add_int), x) && x.args[2] === SSAValue(new_invoke_idx)
        end
        @test new_call_idx === nothing # should be deleted during the compaction
    end
end

# Compaction drops the values of a `PhiCNode` that come from dead blocks, here from block 2. An inserted
# `UpsilonNode` is in the block that it was inserted into.
let ir = make_ircode(Any[
        # block 1
        GotoNode(4),
        # block 2
        nothing,
        ReturnNode(1),
        # block 3
        EnterNode(8),
        # block 4
        UpsilonNode(1),
        Expr(:leave, SSAValue(4)),
        # block 5
        ReturnNode(2),
        # block 6
        PhiCNode(Any[SSAValue(5)]),
        ReturnNode(SSAValue(8)),
    ])
    values = ir[SSAValue(8)][:stmt].values
    upsilon(i) = NewInstruction(UpsilonNode(i), Any)
    push!(values, insert_node!(ir, SSAValue(6), upsilon(2)))
    compact = Compiler.IncrementalCompact(ir, #=allow_cfg_transforms=#true)
    push!(values, insert_node!(compact, SSAValue(3), upsilon(3)))
    stored = []
    for ((_, idx), stmt) in compact
        if stmt === UpsilonNode(1)
            # `idx` is 3, the old number of a statement in block 2
            insert_node!(compact, SSAValue(8), NewInstruction(PhiCNode(Any[SSAValue(idx)]), Any))
        elseif isa(stmt, PhiCNode)
            push!(stored, [compact[value][:stmt].val for value in stmt.values])
        end
    end
    @test stored == [[1], [1, 2]]
end

# The order of the statements in a block, while it is compacted
let call(i) = Expr(:call, identity, i), inst(i) = NewInstruction(call(i), Any)
    ir = make_ircode(Any[call(1), call(7), ReturnNode(nothing)])
    node3, _, node5 = [insert_node!(ir, SSAValue(2), inst(i)) for i in 3:5]
    compact = Compiler.IncrementalCompact(ir)
    for (_, stmt) in compact
        stmt == call(4) && break # now 1, 3 and 4 are %1, %2 and %3
    end
    old(i) = Compiler.OldSSAValue(i)
    order = Any[
        SSAValue(1),
        insert_node!(compact, SSAValue(1), inst(2), #=attach_after=#true),
        old(node3.id),
        SSAValue(3),
        old(node5.id),
        insert_node!(compact, old(2), inst(6)),
        old(2),
        insert_node!(compact, old(2), inst(8), #=attach_after=#true),
        old(3),
    ]
    domtree = Compiler.construct_domtree(ir)
    @test [Compiler.dominates_ssa(compact, domtree, x, y) for x in order, y in order] ==
        [i < j for i in 1:9, j in 1:9]
end

@testset "GotoIfNot folding" begin
    # After IRCode conversion, following the targets of a GotoIfNot should never lead to
    # statically unreachable code.
    function f_with_maybe_nonbool_cond(a::Int, r::Bool)
        a = r ? true : a
        if a
            # The following conditional can be resolved statically, since `a === true`
            # This test checks that it becomes a static `goto` despite its wide slottype.
            x = a ? 1 : 2.
        else
            x = a ? 1 : 2.
        end
        return x
    end
    let
        # At least some statements should have been found to be statically unreachable and wrapped in Const(...)::Union{}
        unopt = code_typed1(f_with_maybe_nonbool_cond, (Int, Bool); optimize=false)
        @test any(j -> isa(unopt.code[j], Core.Const) && unopt.ssavaluetypes[j] == Union{}, 1:length(unopt.code))

        # Any GotoIfNot destinations after IRCode conversion should not be statically unreachable
        ircode = first(only(Base.code_ircode(f_with_maybe_nonbool_cond, (Int, Bool); optimize_until="CC: CONVERT")))
        for i = 1:length(ircode.stmts)
            expr = ircode.stmts[i][:stmt]
            if isa(expr, GotoIfNot)
                # If this statement is Core.Const(...)::Union{}, that means this code was not reached
                @test !(isa(ircode.stmts[i+1][:stmt], Core.Const) && (unopt.ssavaluetypes[i+1] === Union{}))
                @test !(isa(ircode.stmts[expr.dest][:stmt], Core.Const) && (unopt.ssavaluetypes[expr.dest] === Union{}))
            end
        end
    end
end

# Constants of the types that the optimizer uses as markers in the IR
struct MarkerBox
    x::Any
end
const marker_boxes = map(MarkerBox, (Compiler.OldSSAValue(1), NewSSAValue(1), NewSSAValue(-1),
    Compiler.Refined(1), Compiler.OOB_TOKEN, Compiler.UNDEF_TOKEN, Compiler.SKIP_TOKEN))
folded_marker(::Val{i}, x) where i = (s = string(x); (s, Ref{Any}(marker_boxes[i].x)))
@inline marker_or_arg(::Val{i}, b, s) where i = (t = b ? marker_boxes[i] : MarkerBox(s); t.x)
lifted_marker(v::Val, b, x) = marker_or_arg(v, b, string(x))
function optimized_closure(@nospecialize(f), @nospecialize(tt))
    ir = only(Base.code_ircode(f, tt))[1]
    ir.argtypes[1] = Tuple{}
    return Core.OpaqueClosure(ir)
end
@testset "constant $(marker_boxes[i].x)" for i in eachindex(marker_boxes)
    marker = marker_boxes[i].x
    let oc = optimized_closure(folded_marker, (Val{i}, Int))
        s, ref = oc(Val(i), 10)
        @test s == "10"
        @test ref[] === marker
    end
    let oc = optimized_closure(lifted_marker, (Val{i}, Bool, Int))
        @test oc(Val(i), true, 10) === marker
        @test oc(Val(i), false, 10) == "10"
    end
end

# Test that things don't break if one branch of the frontend PhiNode becomes unreachable
const global_error_switch_const1::Bool = false
function gen_unreachable_phinode_edge1(world::UInt, source, args...)
    ci = make_codeinfo(Any[
        # block 1
        GlobalRef(@__MODULE__, :global_error_switch_const1),
        GotoIfNot(SSAValue(1), 4),
        # block 2
        Expr(:call, identity, Argument(3)),
        # block 3
        PhiNode(Int32[2, 3], Any[Argument(2), SSAValue(3)]),
        ReturnNode(SSAValue(4))
    ]; slottypes=Any[Any,Int,Int])
    ci.slotnames = Symbol[:var"#self#", :x, :y]
    ci.nargs = 3
    ci.isva = false
    return ci
end
@eval function f_unreachable_phinode_edge1(x, y)
    $(Expr(:meta, :generated, gen_unreachable_phinode_edge1))
    $(Expr(:meta, :generated_only))
    #= no body =#
end
@test f_unreachable_phinode_edge1(1, 2) == 1

const global_error_switch_const2::Bool = true
function gen_unreachable_phinode_edge2(world::UInt, source, args...)
    ci = make_codeinfo(Any[
        # block 1
        GlobalRef(@__MODULE__, :global_error_switch_const2),
        GotoIfNot(SSAValue(1), 4),
        # block 2
        Expr(:call, identity, Argument(3)),
        # block 3
        PhiNode(Int32[2, 3], Any[Argument(2), SSAValue(3)]),
        ReturnNode(SSAValue(4))
    ]; slottypes=Any[Any,Int,Int])
    ci.slotnames = Symbol[:var"#self#", :x, :y]
    ci.nargs = 3
    ci.isva = false
    return ci
end
@eval function f_unreachable_phinode_edge2(x, y)
    $(Expr(:meta, :generated, gen_unreachable_phinode_edge2))
    $(Expr(:meta, :generated_only))
    #= no body =#
end
@test f_unreachable_phinode_edge2(1, 2) == 2

# Preserve an undefined incoming value when slot2ssa creates a PhiNode (#55388).
function undef_phinode55388(nextstate, loopcond, valuecond, returncond)
    nextstate && @goto state3
    while loopcond
        ct = valuecond ? [] : nothing
        if returncond
            return
            @label state3
        end
        Base.donotdelete(ct)
    end
    nothing
end
let src = code_typed1(undef_phinode55388, (Bool, Bool, Bool, Bool))
    @test any(src.code) do stmt
        isa(stmt, PhiNode) || return false
        return any(i -> !isassigned(stmt.values, i), eachindex(stmt.edges))
    end
end
@test_throws UndefVarError undef_phinode55388(true, true, true, false)
@test undef_phinode55388(false, false, false, false) === nothing

# ... and the same for a slot whose definitions live inside an exception region,
# which reaches the `PhiCNode`/`UpsilonNode` path instead (#55388).
@noinline maythrow55388(x) = x === nothing ? throw(ArgumentError("nothing")) : x
function undef_phicnode55388(nextstate, loopcond, valuecond)
    nextstate && @goto state3
    while loopcond
        local ct
        try
            ct = maythrow55388(valuecond ? [] : nothing)
        catch
            ct = nothing
        end
        @label state3
        Base.donotdelete(ct)
    end
    nothing
end
let src = code_typed1(undef_phicnode55388, (Bool, Bool, Bool))
    @test any(src.code) do stmt
        isa(stmt, PhiNode) || return false
        return any(i -> !isassigned(stmt.values, i), eachindex(stmt.edges))
    end
end
@test_throws UndefVarError undef_phicnode55388(true, true, true)
@test undef_phicnode55388(false, false, false) === nothing

# Compaction also deletes unused φ, φᶜ and ϒ nodes if they have no defined value (#53640)
let code = Any[
        # block 1
        Expr(:call, :opaque),
        GotoIfNot(SSAValue(1), 4),
        # block 2
        nothing,
        # block 3
        PhiNode(Int32[2, 3], Vector{Any}(undef, 2)),
        ReturnNode(nothing),
    ]
    ir = make_ircode(code; ssavaluetypes=Any[Any, Any, Nothing, Union{}, Any])
    ir[SSAValue(4)][:flag] |= Compiler.IR_FLAGS_REMOVABLE
    ir = Compiler.compact!(ir)
    Compiler.verify_ir(ir)
    @test !any(@nospecialize(x) -> isa(x, PhiNode), ir.stmts.stmt)
end
function undef_unused_phi53640(stop, x)
    while true
        local y
        try
            maythrow55388(x)
        catch
            maythrow55388(x)
        end
        stop && return y
    end
end
function undef_unused_upsilon53640(x)
    local y
    try
        maythrow55388(x)
        y = 1
        maythrow55388(x)
    catch
        return @isdefined(y) && y === nothing
    end
    return true
end
for (f, argt) in ((undef_unused_phi53640, (Bool, Union{Nothing,Int})),
                  (undef_unused_upsilon53640, (Union{Nothing,Int},)))
    ir = first(only(Base.code_ircode(f, argt)))
    @test any(@nospecialize(x) -> isa(x, UpsilonNode), ir.stmts.stmt)
    @test !any(ir.stmts) do inst
        isa(inst[:stmt], Union{PhiNode,PhiCNode,UpsilonNode}) && inst[:type] === Union{}
    end
end
@test_throws UndefVarError undef_unused_phi53640(true, 1)
@test !undef_unused_upsilon53640(nothing)

# a loop at the start of a catch block, so the catch block is also the loop header
function catch_loop_header(r)
    x = 0
    try
        x = 1
        error()
    catch
        while r[] < 3
            r[] += 1
            x += 1
        end
    end
    return x
end
function catch_loop_header_undef(n)
    local y
    try
        error()
    catch
        i = 0
        while i < n
            i += 1
            y = i
        end
    end
    return y
end
# a loop that never repeats
function catch_loop_header_dead(x)
    try
        error()
    catch
        while Ref(false)[]
            x += 1
        end
    end
    return x
end
for (f, argtypes) in ((catch_loop_header, (Base.RefValue{Int},)), (catch_loop_header_undef, (Int,)),
                      (catch_loop_header_dead, (Int,)))
    ir = first(only(Base.code_ircode(f, argtypes)))
    @test (Compiler.verify_ir(ir); true)
end
# only `x` changes in the loop, so `r` needs no `φ`
let ir = first(only(Base.code_ircode(catch_loop_header, (Base.RefValue{Int},))))
    @test count(stmt -> isa(stmt, PhiNode), ir.stmts.stmt) == 1
end
@test catch_loop_header(Ref(0)) == 4
@test catch_loop_header_undef(2) == 2
@test_throws UndefVarError catch_loop_header_undef(0)

# A `@with` whose body can't throw has an `enter` without a catch block (`catch_dest == 0`),
# so there is nothing to pass values to
const nothrow_scope = Base.ScopedValues.ScopedValue(0)
function nothrow_scope_after_loop(x, r)
    while r[]
        try
            r[] && return x
        finally
            r[]
        end
        break
    end
    Base.ScopedValues.@with nothrow_scope => 1 begin end
    return nothing
end
let ir = first(only(Base.code_ircode(nothrow_scope_after_loop, (Float64, Base.RefValue{Bool}))))
    @test any(stmt -> isa(stmt, Core.EnterNode) && stmt.catch_dest == 0, ir.stmts.stmt)
    @test Compiler.verify_ir(ir) === nothing
end
# an enclosing `try` still gets the values assigned in such a `@with`
function nothrow_scope_in_try(x)
    try
        Base.ScopedValues.@with nothrow_scope => 1 (x = 2)
        error()
    catch
    end
    return x
end
@test nothrow_scope_in_try(1) === 2

global global_error_switch::Bool = true
function gen_must_throw_phinode_edge(world::UInt, source, _)
    ci = make_codeinfo(Any[
        # block 1
        GlobalRef(@__MODULE__, :global_error_switch),
        GotoIfNot(SSAValue(1), 4),
        # block 2
        Expr(:call, error, "This error is expected"),
        # block 3
        PhiNode(Int32[2, 3], Any[1, 2]),
        ReturnNode(SSAValue(4))
    ]; slottypes=Any[Any])
    ci.slotnames = Symbol[:var"#self#"]
    ci.nargs = 1
    ci.isva = false
    return ci
end
@eval function f_must_throw_phinode_edge()
    $(Expr(:meta, :generated, gen_must_throw_phinode_edge))
    $(Expr(:meta, :generated_only))
    #= no body =#
end
let ir = first(only(Base.code_ircode(f_must_throw_phinode_edge)))
    @test !any(@nospecialize(x)->isa(x,PhiNode), ir.stmts.stmt)
end
@test_throws ErrorException f_must_throw_phinode_edge()
global global_error_switch = false
@test f_must_throw_phinode_edge() == 1

# A `NewvarNode` in a `try` also resets the variable for the `catch` block
function gen_newvar_in_try(world::UInt, source, _)
    x = SlotNumber(2)
    ci = make_codeinfo(Any[
        # block 1
        Expr(:(=), x, 1),
        # block 2
        EnterNode(6),
        # block 3
        NewvarNode(x),
        Expr(:call, error, "This error is expected"),
        ReturnNode(),
        # block 4
        Expr(:isdefined, x),
        ReturnNode(SSAValue(6))
    ]; slottypes=Any[Any, Any])
    ci.slotnames = Symbol[:var"#self#", :x]
    ci.nargs = 1
    ci.isva = false
    return ci
end
@eval function f_newvar_in_try()
    $(Expr(:meta, :generated, gen_newvar_in_try))
    $(Expr(:meta, :generated_only))
    #= no body =#
end
@test !f_newvar_in_try()

# In code that isn't inferred, codegen resets the variable, which a `catch` has to see too
@eval module UninferredNewvar
    Base.Experimental.@compiler_options infer=false
    function f_newvar_in_try()
        $(Expr(:meta, :generated, gen_newvar_in_try))
        $(Expr(:meta, :generated_only))
        #= no body =#
    end
end
@test !UninferredNewvar.f_newvar_in_try()

# Test that IRShow debuginfo printing works with IRCode owned by the active Compiler module.
function irshow_debuginfo_smoke(x)
    y = x + 1
    return y
end
let ir = first(only(Base.code_ircode(irshow_debuginfo_smoke, (Int,))))
    output = sprint(Compiler.IRShow.show_ir, ir,
                    Compiler.IRShow.default_config(ir; debuginfo=:source_inline))
    @test occursin("return", output)
end

let mi = Base.method_instance(sin, (Float64,))
    mi_info = Compiler.Timings.InferenceFrameInfo(mi, Compiler.VarState[], Any[Core.Const(sin), Float64], 2)
    @test sprint(show, mi_info) == "InferenceFrameInfo for sin(::Float64)"
end

# For a top-level thunk, this shows the location of its code
let src = Meta.lower(@__MODULE__, :(for i in 1:2; end)).args[1]::Core.CodeInfo
    file, line = Compiler.IRShow.debuginfo_firstline(src.debuginfo)
    shown(mi) = sprint(show, Compiler.Timings.InferenceFrameInfo(mi, Compiler.VarState[], Any[], 0))
    prefix = "Toplevel InferenceFrameInfo thunk from $(@__MODULE__) starting at "

    # the first cache entry holds the lowered code, and has no `debuginfo`
    mi = @ccall jl_method_instance_for_thunk(src::Any, (@__MODULE__)::Any)::Ref{Core.MethodInstance}
    @test mi.cache.owner === :uninferred && !isdefined(mi.cache, :debuginfo)
    @test shown(mi) == "$prefix$file:$line"

    # no cache
    mi = @ccall jl_new_method_instance_uninit()::Ref{Core.MethodInstance}
    mi.specTypes = Tuple{}
    mi.def = @__MODULE__
    @test !isdefined(mi, :cache)
    @test shown(mi) == "$prefix<unknown>"

    # the first cache entry has `debuginfo`, but no code
    @atomic mi.cache = Core.CodeInstance(mi, #=owner=#nothing, Any, Any, nothing, #=inferred=#nothing,
        Int32(0), UInt(1), typemax(UInt), UInt32(0), nothing, src.debuginfo, Core.svec())
    @test shown(mi) == "$prefix$file:$line"
end

function roundtrip_di(codelocs, firstline, nstmts)
    str = ccall(:jl_compress_codelocs,
                Any, (Int32, Any, Int), firstline, codelocs, nstmts)::String;
    di = Core.DebugInfo(:foo, nothing, Core.svec(), str)
    return ccall(:jl_uncompress_codelocs, Any, (Any, Int), di, nstmts)
end

# Test roundtrip of debuginfo compression
let cl = Int32[32, 1, 1, 1000, 240, 230, 0, 0, 0]
    @test roundtrip_di(cl, -1, 3) == cl
    @test roundtrip_di(cl, 0, 3) == cl
    @test roundtrip_di(cl, 1, 3) == cl
    @test roundtrip_di(cl, 32, 3) == cl
    @test roundtrip_di(cl, 33, 3) == cl
end
let cl = Int32[0,0,0,255,0,0,256,0,0,257,0,0]
    @test roundtrip_di(cl, -1, 4) == cl
    @test roundtrip_di(cl, 0, 4) == cl
    @test roundtrip_di(cl, 1, 4) == cl
    @test roundtrip_di(cl, 32, 4) == cl
    @test roundtrip_di(cl, 33, 4) == cl
end

# Test line comparisons with byte-precise debuginfo.
let sbt = String(UInt8[
        1, 0, 0, 0, # byte offset
        1, 0, 0, 0, # line offset
        2, 0, 0, 0, # number of locations
        1, 1,       # byte and span encoding lengths
        0, 1, 2, 1, # byte spans
        0, 2,       # line starts
    ])
    codelocs = Int32[1, 0, 0, 2, 0, 0]
    str = ccall(:jl_compress_codelocs,
                Any, (Int32, Any, Int), Int32(-1), codelocs, 2)::String
    di = Core.DebugInfo(:foo, sbt, Core.svec(), str)
    @test !Compiler.changed_lineinfo(di, 1, 1)
    @test Compiler.changed_lineinfo(di, 2, 1)
    @test !Compiler._should_instrument(di, true)
end

@test_throws ErrorException Base.code_ircode(+, (Float64, Float64); optimize_until = "nonexisting pass name")
@test_throws ErrorException Base.code_ircode(+, (Float64, Float64); optimize_until = typemax(Int))

#57153 check that the CFG has a #0 block predecessor and that we don't fail to compile code that observes that
function _worker_task57153()
    while true
        r = let
        try
            if @noinline rand(Bool)
                return nothing
            end
            q, m
        finally
            missing
        end
        end
        r[1]::Bool
    end
end
let ir = Base.code_ircode(_worker_task57153, (), optimize_until="CC: COMPACT_2")[1].first
    @test findfirst(x->x==0, ir.cfg.blocks[1].preds) !== nothing
end

# Tests that CFG edge cleanup during compaction doesn't corrupt iteration codegen.
Trips_60660 = let
    Ts = (Float64, Float32)
    [(Ta, Tb, Tc) for Ta in Ts for Tb in Ts for Tc in Ts]
end
@test Trips_60660 == [
    (Float64, Float64, Float64),
    (Float64, Float64, Float32),
    (Float64, Float32, Float64),
    (Float64, Float32, Float32),
    (Float32, Float64, Float64),
    (Float32, Float64, Float32),
    (Float32, Float32, Float64),
    (Float32, Float32, Float32),
]

# Tests that phi-edge cleanup during compaction terminates when the phi block
# begins with a `nothing` statement rather than a PhiNode (#62818).
function f62818(c)
    r = Ref(false)
    while true
        if c !== nothing
            r[] = true
        end
        if r[]
            continue
        else
            break
        end
    end
end
@test only(Base.return_types(f62818, Tuple{Nothing})) === Nothing
@test f62818(nothing) === nothing

# A block that is only entered by falling through starts after the edge of its φ-node, which can
# be before the φ-node: there may be constants in between, or deleted statements (see below)
let code = Any[
        # block 1
        GotoIfNot(Argument(2), 3)
        # block 2
        ReturnNode(0)
        # block 3
        nothing
        # block 4
        42
        PhiNode(Int32[3], Any[1])
        ReturnNode(SSAValue(5))
    ]
    ssavaluetypes = Any[Any, Any, Nothing, Int, Int, Any]
    ir = make_ircode(code; ssavaluetypes, slottypes=Any[Any,Bool])
    @test [first(bb.stmts) for bb in ir.cfg.blocks] == [1, 2, 3, 4]
    oc = Core.OpaqueClosure(ir)
    @test oc(true) == 0
    @test oc(false) == 1
end
# the optimizer deletes the φ-node of `a`, which comes before the one of `b`
function deleted_phi_before_phi()
    a = 1
    b = 1
    t = 0
    while true
        t = 10
        while true
            done = Ref(true)
            done[] && break
            t = a
        end
        a += 1
        b += 1
        done = Ref(true)
        done[] && break
    end
    return b + t
end
@test deleted_phi_before_phi() == 12

# A φ-node that loses all its edges, but is still an operand of another φ-node
@noinline lost_phi_edges_load(r) = r[]
function lost_phi_edges(x, reset, other, r)
    extra = lost_phi_edges_load(r)
    reset && (extra = nothing)
    other && (extra = 7)
    return extra === nothing ? x : extra
end
Base.@constprop :none lost_phi_edges2(x, reset, other, r) = lost_phi_edges(x, reset, other, r)
call_lost_phi_edges(x, other, r) = lost_phi_edges2(x, true, other, r)
@test call_lost_phi_edges(5, false, Ref{Union{Int,String}}("a")) == 5

# The CFG has to cover a `nothing` at the end of the code too, which can be a jump target (#65625)
let code = Any[
        # block 1
        ReturnNode(Argument(2))
        # block 2
        GotoNode(3)
        # block 3
        nothing
        nothing
    ]
    ir = make_ircode(code; slottypes=Any[Any,Int])
    @test [(first(bb.stmts), last(bb.stmts)) for bb in ir.cfg.blocks] == [(1, 1), (2, 2), (3, 4)]
    oc = Core.OpaqueClosure(ir)
    @test oc(42) == 42
end
# inference and the optimizer get such code from generated functions
const dead_code_at_end = (Any[nothing], Any[GotoNode(3), nothing], Any[Expr(:meta, :inline)])
function gen_dead_code_at_end(world::UInt, source, _, _, v)
    code = Any[ReturnNode(Core.SlotNumber(2)); dead_code_at_end[v.parameters[1]]]
    ci = make_codeinfo(code; slottypes=Any[Any, Any, Any])
    ci.slotnames = Symbol[:var"#self#", :x, :v]
    ci.nargs = 3
    ci.isva = false
    return ci
end
@eval function f_dead_code_at_end(x, v)
    $(Expr(:meta, :generated, gen_dead_code_at_end))
    $(Expr(:meta, :generated_only))
    #= no body =#
end
for i in eachindex(dead_code_at_end)
    ir = first(only(Base.code_ircode(f_dead_code_at_end, (Int, Val{i}))))
    @test only(ir.stmts.stmt) === ReturnNode(Argument(2))
    @test f_dead_code_at_end(42, Val(i)) == 42
end

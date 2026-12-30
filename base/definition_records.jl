# This file is a part of Julia. License is MIT: https://julialang.org/license

# Records of the source statements evaluated by `include` for use by tooling
# like Revise

"""
    Base.DefinitionRecord

Describes the evaluation of one top-level statement of a source file, or of one statement in
the body of a module. See [`Base.definition_records`](@ref).

- `mod::Module`: the module in which the statement was evaluated.
- `file::String`: the absolute path of the file.
- `line::Int32`: the line at which the statement starts.
- `bytes::UnitRange{Int}`: the bytes of the statement in the text of the file, possibly with
  whitespace around it. This is empty if the file was included with a `mapexpr`, or if a macro
  put the statement in the body of a module.
- `hash::Union{UInt64, Nothing}`: the [`Base.syntax_hash`](@ref) of the statement, after
  applying any `mapexpr`.
- `includes::Vector{Tuple{Module, String}}`: the files that evaluating the statement included,
  each with the module it was evaluated in.

!!! warning
    This type is experimental and may change in any release.
"""
struct DefinitionRecord
    mod::Module
    file::String
    line::Int32
    bytes::UnitRange{Int}
    hash::Union{UInt64, Nothing}
    includes::Vector{Tuple{Module, String}}
end

mutable struct DefinitionRecorder
    @atomic enabled::Bool
    # Protects `files`, the vectors in it, and the vectors in their records
    const lock::ReentrantLock
    const files::Dict{String, Vector{DefinitionRecord}}
end

# `OncePerProcess` keeps the records out of system and package images
const definition_recorder = OncePerProcess{DefinitionRecorder}() do
    DefinitionRecorder(JLOptions().cache_definitions == 1, ReentrantLock(),
                       Dict{String, Vector{DefinitionRecord}}())
end

"""
    Base.record_definitions(enable::Bool) -> Bool

Start or stop recording the statements of files that `include` evaluates in this process, and
return whether they were being recorded before. The initial setting is given by the
command-line option `--cache-definitions`. This function does not affect the processes that
precompile packages.

See also [`Base.definition_records`](@ref).

!!! warning
    This function is experimental and may change in any release.
"""
function record_definitions(enable::Bool)
    enable && check_definition_recording()
    return @atomicswap definition_recorder().enabled = enable
end

# The flisp evaluator does not report the statements in the body of a module.
function check_definition_recording()
    evaluator = Core._toplevel_eval
    (evaluator === nothing || evaluator === fl_toplevel_eval) &&
        error("recording definitions requires JuliaLowering, but flisp lowering is active")
    return nothing
end

"""
    Base.definition_records(file::AbstractString) -> Union{Nothing, Vector{DefinitionRecord}}

Retrieve the [`Base.DefinitionRecord`](@ref)s associated with `file`, or
`nothing` if no records exist. Recording must have been enabled while `include`
evaluated `file` in this process. Recording is enabled by the command-line
option `--cache-definitions=yes` or by [`Base.record_definitions`](@ref).

!!! warning
    This function is experimental and may change in any release.

# Extended help

The current recording rules are:

- A module definition has a record of its own, followed by one record for each
  statement in its body. This also holds for a module with a docstring, or one
  passed to any other macro.
- A macro may add statements to the body of a module. These are not in the file,
  so the `bytes` of their records are empty.
- Code that a statement evaluates by other means, such as `@eval`, belongs to
  the statement.
- A statement that throws an error has a record.
- If a file is evaluated several times, the records of each evaluation follow
  those of the previous one.

Code that is not evaluated by `include`, such as input to the REPL, is not
recorded, nor are packages that are loaded from a cache file.
"""
function definition_records(file::AbstractString)
    recorder = definition_recorder()
    @lock recorder.lock begin
        records = get(recorder.files, abspath(file), nothing)
        return records === nothing ? nothing : copy(records)
    end
end

# A module body that is being evaluated
mutable struct RecordedModule
    const record::DefinitionRecord # of the statement that defines the module
    const statement::Union{Nothing, Syntax} # that statement as parsed, if it is in the file
    # The statements in the body as parsed, and their hashes. Both are empty if the statements
    # that are evaluated refer to the source text themselves.
    const parsed::Vector{Syntax}
    const hashes::Vector{Union{UInt64, Nothing}}
    next::Int # index of the first element of `parsed` that has not been evaluated
end

# Creates the records for one evaluation of a file
mutable struct StatementRecorder
    const file::String
    const filename::Symbol # `file`, in the form that `Syntax` uses
    const records::Vector{DefinitionRecord}
    const modules::Vector{RecordedModule}
    statement::Union{Nothing, Syntax} # the current statement as parsed, if it is in the file
end

# Called by `include` on starting to evaluate `file`. Returns `nothing` if not recording.
function record_include(mod::Module, file::String)
    recorder = definition_recorder()
    (@atomic recorder.enabled) || return nothing
    check_definition_recording()
    parent = current_task().definition_record
    @lock recorder.lock begin
        parent isa DefinitionRecord && push!(parent.includes, (mod, file))
        records = get!(Vector{DefinitionRecord}, recorder.files, file)
        return StatementRecorder(file, Symbol(file), records, RecordedModule[], nothing)
    end
end

# Make a record of `st`, which is about to be evaluated in `mod`, the current one.
function record_statement!(r::StatementRecorder, mod::Module, st::Syntax)
    hash = syntax_hash(st)
    r.statement = parsed_statement!(r, st, hash)
    src = sourceref(something(r.statement, st))
    # The body of a macro may be in another file. The source is then the macro call.
    _source_file(src) === r.filename || (src = unexpanded_sourceref(st))
    line = Int32(0)
    bytes = 1:0
    if _source_file(src) === r.filename
        line = Int32(first_linenode(src).line)
        src isa SourceRef && (bytes = Int(src.first_byte):Int(src.last_byte))
    elseif !isempty(r.modules)
        line = last(r.modules).record.line
    end
    record = DefinitionRecord(mod, r.file, line, bytes, hash, Tuple{Module, String}[])
    @lock definition_recorder().lock push!(r.records, record)
    current_task().definition_record = record
    return record
end
_source_file(src::SourceRef) = src.code.filename
_source_file(src::LineNumberNode) = src.file

# If a module is the argument of a macro that takes `Expr`s, such as `@doc`, the statements in
# its body have lost their positions in the text. They keep their hashes and their order.
function parsed_statement!(r::StatementRecorder, st::Syntax, hash::Union{UInt64, Nothing})
    isempty(r.modules) && return st
    m = last(r.modules)
    isempty(m.parsed) && return st
    i = hash === nothing ? nothing : findnext(==(hash), m.hashes, m.next)
    i === nothing && return nothing
    m.next = i + 1
    return m.parsed[i]
end

# The body of the module `st`, which the current statement defines, is about to be evaluated.
function record_module_begin!(r::StatementRecorder, st::Syntax)
    parsed = NO_CHILDREN
    statement = r.statement
    if sourceref(st) isa LineNumberNode && statement !== nothing
        original = find_module(statement, st[2].value)
        original === nothing || (parsed = children(original[3]))
    end
    record = current_task().definition_record::DefinitionRecord
    push!(r.modules, RecordedModule(record, statement, parsed, map(syntax_hash, parsed), 1))
    return nothing
end

function find_module(st::Syntax, @nospecialize(name))
    h = head(st)
    h === :module && return st[2].value == name ? st : nothing
    h === :macrocall || h === :toplevel || h === :block || return nothing
    for c in children(st)
        found = find_module(c, name)
        found === nothing || return found
    end
    return nothing
end

function record_module_end!(r::StatementRecorder)
    m = pop!(r.modules)
    # The statement may go on to define another module
    r.statement = m.statement
    current_task().definition_record = m.record
    return nothing
end

# A `StatementRecorder` reaches the function that uses it through the task-local storage, since
# there are calls in between that cannot take another argument. The recipient removes it, so
# that code evaluated later does not find it.
function pass_statement_recorder!(recipient, r::StatementRecorder)
    task_local_storage()[:STATEMENT_RECORDER] = (recipient, r)
    return nothing
end

function take_statement_recorder!(recipient)
    storage = current_task().storage
    storage === nothing && return nothing
    entry = get(storage::IdDict{Any, Any}, :STATEMENT_RECORDER, nothing)
    entry === nothing && return nothing
    intended, r = entry::Tuple{Any, StatementRecorder}
    intended === recipient || return nothing
    delete!(storage::IdDict{Any, Any}, :STATEMENT_RECORDER)
    return r
end

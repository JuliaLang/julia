# This file is a part of Julia. License is MIT: https://julialang.org/license

## client.jl - frontend handling command line options, environment setup,
##             and REPL

have_color = nothing
have_truecolor = nothing
const default_color_warn = :yellow
const default_color_error = :light_red
const default_color_info = :cyan
const default_color_debug = :blue
const default_color_input = :normal
const default_color_answer = :normal
const color_normal = text_colors[:normal]

function repl_color(key, default)
    env_str = get(ENV, key, "")
    c = tryparse(Int, env_str)
    c_conv = something(c, Symbol(env_str))
    haskey(text_colors, c_conv) ? c_conv : default
end

error_color() = repl_color("JULIA_ERROR_COLOR", default_color_error)
warn_color()  = repl_color("JULIA_WARN_COLOR" , default_color_warn)
info_color()  = repl_color("JULIA_INFO_COLOR" , default_color_info)
debug_color()  = repl_color("JULIA_DEBUG_COLOR" , default_color_debug)

input_color()  = text_colors[repl_color("JULIA_INPUT_COLOR", default_color_input)]
answer_color() = text_colors[repl_color("JULIA_ANSWER_COLOR", default_color_answer)]

stackframe_lineinfo_color() = repl_color("JULIA_STACKFRAME_LINEINFO_COLOR", :bold)
stackframe_function_color() = repl_color("JULIA_STACKFRAME_FUNCTION_COLOR", :bold)

# Run a command typed in REPL shell mode and return whether it succeeded. Commands run
# directly, never through a system shell. `cd`, `export` and `unset` are handled here, since
# they change the state of the Julia process, and `cd` prints the new directory to `out`. An
# error running a command is displayed rather than thrown, but other errors, such as one from
# `cd`, are thrown.
function _repl_cmd(cmd::AbstractCmd, out)
    if cmd isa Cmd
        isempty(cmd.exec) && throw(ArgumentError("no cmd to execute"))
        name = cmd.exec[1]
        name == "cd" && return _repl_cd(cmd, out)
        name == "export" && return _repl_export(cmd, out)
        name == "unset" && return _repl_unset(cmd)
    end
    try
        return _succeeded(run(ignorestatus(cmd)))
    catch
        # Julia throws an exception if it can't find the program, but the stack trace isn't useful
        _display_repl_cmd_error()
    end
    return false
end

function _repl_cd(cmd::Cmd, out)
    if length(cmd.exec) > 2
        throw(ArgumentError("cd method only takes one argument"))
    elseif length(cmd.exec) == 2
        dir = cmd.exec[2]
        if dir == "-"
            if !haskey(ENV, "OLDPWD")
                error("cd: OLDPWD not set")
            end
            dir = ENV["OLDPWD"]
        end
    else
        dir = homedir()
    end
    try
        ENV["OLDPWD"] = pwd()
    catch ex
        ex isa IOError || rethrow()
        # if current dir has been deleted, then pwd() will throw an IOError: pwd(): no such file or directory (ENOENT)
        delete!(ENV, "OLDPWD")
    end
    cd(dir)
    println(out, pwd())
    return true
end

# Whether `s` is a valid environment variable name for `export` and `unset`, as in sh.
_is_env_name(s::AbstractString) =
    !isempty(s) && !isdigit(s[1]) && all(c -> isascii(c) && (isletter(c) || isdigit(c) || c == '_'), s)

# `export NAME=value ...` sets environment variables, which every later command inherits;
# `export NAME` does nothing, since all of Julia's environment variables are exported; and
# `export` alone lists the environment.
function _repl_export(cmd::Cmd, out)
    if length(cmd.exec) == 1
        for (name, value) in sort!(collect(ENV), by=first)
            println(out, name, '=', value)
        end
        return true
    end
    for arg in cmd.exec[2:end]
        i = findfirst('=', arg)
        name = i === nothing ? arg : arg[1:prevind(arg, i)]
        _is_env_name(name) || error("export: `$arg` is not a valid environment variable name")
        i === nothing || (ENV[name] = arg[nextind(arg, i):end])
    end
    return true
end

# `unset NAME ...` removes environment variables.
function _repl_unset(cmd::Cmd)
    for name in cmd.exec[2:end]
        _is_env_name(name) || error("unset: `$name` is not a valid environment variable name")
        delete!(ENV, name)
    end
    return true
end

_repl_cmd(@nospecialize(cmd), out) =
    throw(ArgumentError("repl_cmd: expected an `AbstractCmd`, got $(typeof(cmd))"))

# Whether a process, or the last process of a pipeline, exited successfully, as in a shell.
_succeeded(p::Process) = success(p)
_succeeded(p::ProcessChain) = success(p.processes[end])

# Whether the scope that the command runs in has been cancelled, usually by ^C.
function _repl_cmd_cancelled()
    tok = default_cancel_token()
    return tok !== nothing && iscancelled(tok)
end

# Display the current exception without its backtrace, which is not useful to the user.
function _display_repl_cmd_error()
    lasterr = current_exceptions()
    lasterr = ExceptionStack(NamedTuple[(exception = e[1], backtrace = [] ) for e in lasterr])
    if _repl_cmd_cancelled()
        # shield the display, which the cancelled scope would cancel as well
        ScopedValues.@with(CANCEL_TOKEN => nothing, invokelatest(display_error, lasterr))
    else
        invokelatest(display_error, lasterr)
    end
    return nothing
end

repl_cmd(cmd, out) = (_repl_cmd(cmd, out); nothing)

# Build the command that `f` returns and run it as `_repl_cmd` does, for a command in a
# sequence typed in REPL shell mode. Returns whether it succeeded; any error, including one
# building the command, is displayed and counts as a failure. After a ^C, the rest of the
# sequence does not run.
function _repl_cmd_step(f, out)
    _repl_cmd_cancelled() && return false
    try
        return _repl_cmd(f(), out)
    catch
        _display_repl_cmd_error()
        return false
    end
end

# The expression that REPL shell mode evaluates for the line `line`, writing the output of
# `cd` to `out`. Commands joined by `&&`, `||` and `;` run as in a shell: `a && b` runs `b`
# only if `a` succeeds, `a || b` only if it fails, and `a; b` in any case, where `&&` and `||`
# have equal precedence and group to the left. Each command is built just before it runs, so
# it sees the effects of the commands before it, such as a `cd`.
function shell_mode_expr(line::AbstractString, out)
    commands = shell_parse_sequence(line)
    built(ex) = Meta.isexpr(ex, :tuple) ? Expr(:call, GlobalRef(Base, :cmd_gen), ex) : ex
    if length(commands) == 1
        return Expr(:call, GlobalRef(Base, :repl_cmd), built(commands[1].second), out)
    end
    ok = gensym(:ok)
    body = Any[]
    for (op, ex) in commands
        step = Expr(:call, GlobalRef(Base, :_repl_cmd_step), Expr(:->, Expr(:tuple), built(ex)), out)
        push!(body, op === :and ? :($ok = $ok && $step) :
                    op === :or  ? :($ok = $ok || $step) : :($ok = $step))
    end
    return Expr(:let, Expr(:block), Expr(:block, body..., nothing))
end

# deprecated function--preserved for DocTests.jl
function ip_matches_func(ip, func::Symbol)
    for fr in StackTraces.lookup(ip)
        if fr === StackTraces.UNKNOWN || fr.from_c
            return false
        end
        fr.func === func && return true
    end
    return false
end

# In a backtrace, functions starting with `__repl_entry` or `__script_entry` mark where Julia's
# own code runs user code, and those starting with `__script_exit` where user code calls Julia's
# evaluation code. The frames in between are hidden, and if one of the pair is missing, frames
# of the user are hidden as well. So evaluation code has to run user code through an entry, and
# the markers must not be inlined: without debug info, which the system image may lack,
# backtraces do not have the frames of inlined functions.
@noinline __script_entry_include(mod::Module, path::String) = _include(identity, mod, path)
@noinline __script_entry_include_string(mod::Module, code::String, filename::String) =
    include_string(mod, code, filename)
@noinline __script_entry_eval(mod::Module, @nospecialize(ex)) = Core.eval(mod, ex)

is_driver_entry(frame) = !frame.from_c &&
    (startswith(String(frame.func), "__repl_entry") ||
     startswith(String(frame.func), "__script_entry"))

is_driver_exit(frame) = !frame.from_c && startswith(String(frame.func), "__script_exit")

function remove_driver_spans!(bt::Vector{StackFrame}, unpaired::Bool)
    while (exit_ind = findlast(is_driver_exit, bt)) !== nothing
        entry_ind = findprev(is_driver_entry, bt, exit_ind)
        if entry_ind === nothing
            unpaired && deleteat!(bt, 1:exit_ind)
            break
        end
        deleteat!(bt, entry_ind:exit_ind)
    end
    return bt
end

# `eval`/`include` machinery a driver entry runs user code through; directly
# above the cut these frames cannot belong to user code
function is_driver_machinery(frame)
    frame.from_c && return false
    mod = parentmodule(frame)
    (mod === Base || mod === Core || mod === nothing) || return false
    return frame.func in (:eval, :include_string, :_include, :include, :fl_toplevel_eval)
end

# What `_include` calls to find and read a file, before any code from it can run
function is_include_file_access(frame)
    frame.from_c && return false
    mod = parentmodule(frame)
    (mod === Base || mod === nothing) || return false
    return frame.func in (:_include_dependency, :_include_dependency!, :read)
end

function scrub_repl_backtrace(bt)
    if bt !== nothing && !(bt isa Vector{Any}) # ignore our sentinel value types
        bt = bt isa Vector{StackFrame} ? copy(bt) : stacktrace(bt)
        remove_driver_spans!(bt, true)
        # remove REPL/driver frames from interactive printing
        eval_ind = findlast(is_driver_entry, bt)
        if eval_ind !== nothing
            while eval_ind > 1 && bt[eval_ind-1].inlined &&
                    bt[eval_ind-1].func === Symbol("macro expansion") &&
                    bt[eval_ind-1].pointer == bt[eval_ind].pointer
                eval_ind -= 1
            end
            deleteat!(bt, eval_ind:length(bt))
            while !isempty(bt) && is_driver_machinery(bt[end])
                frame = pop!(bt)
                if frame.func === :_include && !isempty(bt) && is_include_file_access(bt[end])
                    empty!(bt) # the file could not be read, so no user code has run
                end
            end
        end
    end
    return bt
end
scrub_repl_backtrace(stack::ExceptionStack) =
    ExceptionStack(NamedTuple[(;x.exception, backtrace = scrub_repl_backtrace(x.backtrace)) for x in stack])

istrivialerror(stack::ExceptionStack) =
    length(stack) == 1 && length(stack[1].backtrace) ≤ 1 && !isa(stack[1].exception, MethodError)
    # frame 1 = top level; assumes already went through scrub_repl_backtrace; MethodError see #50803

function display_error(io::IO, stack::ExceptionStack)
    printstyled(io, "ERROR: "; bold=true, color=Base.error_color())
    show_exception_stack(IOContext(io, :limit => true), stack)
    println(io)
end
display_error(stack::ExceptionStack) = display_error(stderr, stack)

# these forms are depended on by packages outside Julia
function display_error(io::IO, er, bt)
    printstyled(io, "ERROR: "; bold=true, color=Base.error_color())
    showerror(IOContext(io, :limit => true), er, bt, backtrace = bt!==nothing)
    println(io)
end
display_error(er, bt=nothing) = display_error(stderr, er, bt)

# N.B.: Any functions starting with __repl_entry cut off backtraces when printing in the REPL.
@noinline __repl_entry_client_eval(mod::Module, @nospecialize(ast)) = Core.eval(mod, ast)

# Call `f(args...)`, which runs user code, in a fresh ^C epoch (an evaluation source, so
# leftovers stay session-sweepable). A ^C then cancels the call, but not the scope of the
# caller, which goes on after it. Leaves no epoch installed.
function call_in_evaluation_epoch(@nospecialize(f), @nospecialize(args...))
    try
        return ScopedValues.@with(CANCEL_TOKEN => sigint_new_episode!(new_evaluation_cancel_source!()),
                                  invokelatest(f, args...))
    finally
        sigint_close_episode!()
    end
end

function eval_user_input(errio, @nospecialize(ast), show_value::Bool)
    errcount = 0
    lasterr = nothing
    have_color = get(stdout, :color, false)::Bool
    while true
        try
            if have_color
                print(color_normal)
            end
            if lasterr !== nothing
                lasterr = scrub_repl_backtrace(lasterr)
                istrivialerror(lasterr) || setglobal!(Base.MainInclude, :err, lasterr)
                call_in_evaluation_epoch(display_error, errio, lasterr)
            else
                value = call_in_evaluation_epoch(__repl_entry_client_eval, Main, ast)
                setglobal!(Base.MainInclude, :ans, value)
                if !(value === nothing) && show_value
                    if have_color
                        print(answer_color())
                    end
                    try
                        call_in_evaluation_epoch(display, value)
                    catch
                        @error "Evaluation succeeded, but an error occurred while displaying the value" typeof(value)
                        rethrow()
                    end
                end
            end
            break
        catch
            if errcount > 0
                @error "SYSTEM: display_error(errio, lasterr) caused an error"
            end
            errcount += 1
            lasterr = scrub_repl_backtrace(current_exceptions())
            setglobal!(Base.MainInclude, :err, lasterr)
            if errcount > 2
                @error "It is likely that something important is broken, and Julia will not be able to continue normally" errcount
                break
            end
        end
    end
    isa(stdin, TTY) && println()
    nothing
end

function _parse_input_line_core(s::String, filename::String, mod::Union{Module, Nothing}, type)
    ex = Meta.parseall(s; filename, mod, type)
    if ex isa Syntax && head(ex) === :toplevel && numchildren(ex) > 0
        last = ex[end]
        if (head(last) === :error || head(last) === :incomplete)
            # if a parse error happens in the middle of a multi-line input
            # return only the error, so that none of the input is evaluated.
            return last
        end
    elseif ex isa Expr && ex.head === :toplevel && length(ex.args) > 0
        last = ex.args[end]
        if last isa Expr && (last.head === :error || last.head === :incomplete)
            return last
        end
    end
    return ex
end

function parse_input_line(s::String; filename::String="none", depwarn=true, mod::Union{Module, Nothing}=nothing, type=Expr)
    # For now, assume all parser warnings are depwarns
    ex = if depwarn
        _parse_input_line_core(s, filename, mod, type)
    else
        with_logger(NullLogger()) do
            _parse_input_line_core(s, filename, mod, type)
        end
    end
    return ex
end
parse_input_line(s::AbstractString; kwargs...) = parse_input_line(String(s); kwargs...)

# Display the current exception, from a startup file or the program, in a fresh ^C epoch: the
# one that the failed code ran in may be cancelled, which would cancel the display as well.
# Leaves no epoch installed.
function display_toplevel_error()
    errs = scrub_repl_backtrace(current_exceptions())
    try
        ScopedValues.@with(CANCEL_TOKEN => sigint_new_episode!(),
                           invokelatest(display_error, errs))
    finally
        sigint_close_episode!()
    end
    nothing
end

function exec_options(opts)
    startup               = (opts.startupfile != 2)
    global have_color     = colored_text(opts)
    global is_interactive = (opts.isinteractive != 0)

    # Enable verbose debugging options when requested by other frameworks
    debug_env_vars = (
        "RUNNER_DEBUG",   # github actions when UI "debug logging" is enabled
        "CI_DEBUG_TRACE", # gitlab CI when UI "debug" toggle is enabled
        "SYSTEM_DEBUG",   # azure pipelines when UI "System diagnostics" is enabled
    )
    for v in debug_env_vars
        if get_bool_env(v, false) === true
            Base.TRACE_EVAL = Base.TRACE_EVAL === :full ? :full : :loc # Enable --trace-eval (location only)
            ENV["JULIA_TEST_VERBOSE"] = "true" # Set JULIA_TEST_VERBOSE for this session
            break
        end
    end

    # pre-process command line argument list
    arg_is_program = !isempty(ARGS)
    repl = !arg_is_program
    cmds = unsafe_load_commands(opts.commands)
    for (cmd, arg) in cmds
        if cmd_suppresses_program(cmd)
            arg_is_program = false
            repl = false
        elseif cmd == 'L' || cmd == 'm'
            # nothing
        elseif cmd == 'B' # --bug-report
            # If we're doing a bug report, don't load anything else. We will
            # spawn a child in which to execute these options.
            let InteractiveUtils = load_InteractiveUtils()
                invokelatest(InteractiveUtils.report_bug, arg)
            end
            return false
        else
            @warn "Unexpected command -$cmd'$arg'"
        end
    end

    # remove filename from ARGS
    global PROGRAM_FILE = arg_is_program ? popfirst!(ARGS) : ""

    # Load Distributed module only if any of the Distributed options have been specified.
    distributed_mode = (opts.worker == 1) || (opts.nprocs > 0) || (opts.machine_file != C_NULL)
    if distributed_mode
        let Distributed = require(PkgId(UUID((0x8ba89e20_285c_5b6f, 0x9357_94700520ee1b)), "Distributed"))
            MainInclude.Distributed = Distributed
            Core.eval(Main, :(using Base.MainInclude.Distributed))
            @invokelatest Distributed.process_opts(opts)
        end
    end

    interactiveinput = (repl || is_interactive::Bool) && isa(stdin, TTY)
    is_interactive::Bool |= interactiveinput

    # load ~/.julia/config/startup.jl file
    if startup
        # The startup files are a ^C epoch of their own. An interactive session goes on after
        # an error in them, so a ^C here must not cancel the scope that the rest runs in.
        tok = CANCEL_TOKEN[]
        try
            ScopedValues.@with(CANCEL_TOKEN => sigint_new_episode!(), load_julia_startup())
        catch
            display_toplevel_error()
            if !(repl || is_interactive::Bool)
                wait_for_exiting_task()
                exit(1)
            end
        end
        tok === nothing || sigint_new_episode!(tok.source)
    end

    # process cmds list
    for (cmd, arg) in cmds
        if cmd == 'e'
            __script_entry_eval(Main, parse_input_line(arg; mod=Main, type=Syntax))
        elseif cmd == 'E'
            invokelatest(show, __script_entry_eval(Main, parse_input_line(arg; mod=Main, type=Syntax)))
            println()
        elseif cmd == 'm'
            entrypoint = push!(split(arg, "."), "main")
            __script_entry_eval(Main, Expr(:import, Expr(:., Symbol.(entrypoint)...)))
            if !invokelatest(should_use_main_entrypoint)
                error("`main` in `$arg` not declared as entry point (use `@main` to do so)")
            end
            return false
        elseif cmd == 'L'
            # load file immediately on all processors
            if !distributed_mode
                __script_entry_include(Main, arg)
            else
                # TODO: Move this logic to Distributed and use a callback
                @sync for p in @invokelatest Main.procs()
                    @async @invokelatest Main.remotecall_wait(include, p, Main, arg)
                end
            end
        end
    end

    # load file
    if arg_is_program
        # program
        if !is_interactive::Bool
            exit_on_sigint(true)
        end
        try
            if PROGRAM_FILE == "-"
                __script_entry_include_string(Main, read(stdin, String), "stdin")
            else
                __script_entry_include(Main, PROGRAM_FILE)
            end
        catch
            display_toplevel_error()
            if !is_interactive::Bool
                wait_for_exiting_task()
                exit(1)
            end
        end
    end

    return repl
end

function uninit_exec_options()
    global PROGRAM_FILE = ""
    global have_color = nothing
    global have_truecolor = nothing
    global is_interactive = false
    nothing
end

function _global_julia_startup_file()
    # If the user built us with a specific Base.SYSCONFDIR, check that location first for a startup.jl file
    # If it is not found, then continue on to the relative path based on Sys.BINDIR
    BINDIR = Sys.BINDIR
    SYSCONFDIR = Base.SYSCONFDIR
    p1 = nothing
    if !isempty(SYSCONFDIR)
        p1 = abspath(BINDIR, SYSCONFDIR, "julia", "startup.jl")
        isfile(p1) && return p1
    end
    p2 = abspath(BINDIR, "..", "etc", "julia", "startup.jl")
    p1 == p2 && return nothing # don't check the same path twice
    isfile(p2) && return p2
    return nothing
end

function _local_julia_startup_file()
    if !isempty(DEPOT_PATH)
        path = abspath(DEPOT_PATH[1], "config", "startup.jl")
        isfile(path) && return path
    end
    return nothing
end

function load_julia_startup()
    global_file = _global_julia_startup_file()
    (global_file !== nothing) && __script_entry_include(Main, global_file)
    local_file = _local_julia_startup_file()
    (local_file !== nothing) && __script_entry_include(Main, local_file)
    return nothing
end

const repl_hooks = []

"""
    atreplinit(f)

Register a one-argument function to be called before the REPL interface is initialized in
interactive sessions; this is useful to customize the interface. The argument of `f` is the
REPL object. This function should be called from within the `.julia/config/startup.jl`
initialization file.
"""
atreplinit(f::Function) = (pushfirst!(repl_hooks, f); nothing)

function __atreplinit(repl)
    for f in repl_hooks
        # Each hook is a ^C epoch of its own, so that a ^C does not cancel the scope that the
        # REPL starts in. The source is a standalone root, as for other work outside of
        # evaluations: a session sweep must not cancel the tasks of a hook. The error is
        # displayed outside of the epoch, where further presses of ^C do not reach it.
        try
            ScopedValues.@with(CANCEL_TOKEN => sigint_new_episode!(), f(repl))
        catch err
            showerror(stderr, err)
            println(stderr)
        end
    end
    # nothing to cancel until the first evaluation
    sigint_close_episode!()
end
_atreplinit(repl) = invokelatest(__atreplinit, repl)

function load_InteractiveUtils(mod::Module=Main)
    # load interactive-only libraries
    if !isdefined(MainInclude, :InteractiveUtils)
        try
            # TODO: we have to use require_stdlib here because it is a dependency of REPL, but we would sort of prefer not to
            let InteractiveUtils = require_stdlib(PkgId(UUID(0xb77e0a4c_d291_57a0_90e8_8db25a27a240), "InteractiveUtils"))
                MainInclude.InteractiveUtils = InteractiveUtils
            end
        catch ex
            @warn "Failed to import InteractiveUtils into module $mod" exception=(ex, catch_backtrace())
            return nothing
        end
    end
    return Core.eval(mod, :(using Base.MainInclude.InteractiveUtils; Base.MainInclude.InteractiveUtils))
end

function load_REPL()
    # load interactive-only libraries
    try
        return Base.require_stdlib(PkgId(UUID(0x3fa0cd96_eef1_5676_8a61_b3b8758bbffb), "REPL"))
    catch ex
        @warn "Failed to import REPL" exception=(ex, catch_backtrace())
    end
    return nothing
end

global active_repl::Any
global active_repl_backend = nothing

# Whether the top-level statement `stmt` ends in `;`, which asks not to show its value. The
# parser puts such a statement in a `toplevel` node, and the source of that has the `;`.
function ends_with_semicolon(stmt::Syntax)
    source = prov_end(stmt)
    return head(source) === :toplevel && numchildren(source) > 0 && head(source[end]) === :var";"
end

function run_fallback_repl(interactive::Bool)
    let input = stdin
        if isa(input, File) || isa(input, IOStream)
            # for files, we can slurp in the whole thing at once
            ex = parse_input_line(read(input, String); mod=Main, type=Syntax)
            if head(ex) === :toplevel
                # if we get back a list of statements, eval them sequentially
                # as if we had parsed them sequentially
                for stmt in children(ex)
                    eval_user_input(stderr, stmt, !ends_with_semicolon(stmt))
                end
            else
                eval_user_input(stderr, ex, true)
            end
        else
            while true
                if interactive
                    print("julia> ")
                    flush(stdout)
                end
                eof(input) && break
                try
                    line = ""
                    ex = nothing
                    while !eof(input)
                        line *= readline(input, keep=true)
                        ex = parse_input_line(line; mod=Main, type=Syntax)
                        if !(isa(ex, Syntax) && head(ex) === :incomplete)
                            break
                        end
                    end
                    show_value = !(isa(ex, Syntax) && numchildren(ex) > 0 &&
                                   ends_with_semicolon(ex[end]))
                    eval_user_input(stderr, ex, show_value)
                catch err
                    isa(err, InterruptException) ? print("\n\n") : rethrow()
                end
            end
        end
    end
    nothing
end

function repl_banner(io::IO = stdout; short = false)
    if GIT_VERSION_INFO.tagged_commit
        commit_string = TAGGED_RELEASE_BANNER
    elseif isempty(GIT_VERSION_INFO.commit)
        commit_string = ""
    else
        days = Int(floor((ccall(:jl_clock_now, Float64, ()) - GIT_VERSION_INFO.fork_master_timestamp) / (60 * 60 * 24)))
        days = max(0, days)
        unit = days == 1 ? "day" : "days"
        distance = GIT_VERSION_INFO.fork_master_distance
        commit = GIT_VERSION_INFO.commit_short

        if distance == 0
            commit_string = "Commit $(commit) ($(days) $(unit) old master)"
        else
            branch = GIT_VERSION_INFO.branch
            commit_string = "$(branch)/$(commit) (fork: $(distance) commits, $(days) $(unit))"
        end
    end

    version = version_with_build_variant()
    commit_date = isempty(GIT_VERSION_INFO.date_string) ? "" : " ($(split(GIT_VERSION_INFO.date_string)[1]))"

    if get(io, :color, false)::Bool
        c = text_colors
        tx = c[:normal] # text
        jl = c[:normal] # julia
        d1 = c[:bold] * c[:blue]    # first dot
        d2 = c[:bold] * c[:red]     # second dot
        d3 = c[:bold] * c[:green]   # third dot
        d4 = c[:bold] * c[:magenta] # fourth dot

        if short
            print(io,"""
              $(d3)o$(tx)  | Version $(version)$(commit_date)
             $(d2)o$(tx) $(d4)o$(tx) | $(commit_string)
            """)
        else
            print(io,"""               $(d3)_$(tx)
               $(d1)_$(tx)       $(jl)_$(tx) $(d2)_$(d3)(_)$(d4)_$(tx)     |  Documentation: https://docs.julialang.org
              $(d1)(_)$(jl)     | $(d2)(_)$(tx) $(d4)(_)$(tx)    |
               $(jl)_ _   _| |_  __ _$(tx)   |  Type \"?\" for help, \"]?\" for Pkg help.
              $(jl)| | | | | | |/ _` |$(tx)  |
              $(jl)| | |_| | | | (_| |$(tx)  |  Version $(version)$(commit_date)
             $(jl)_/ |\\__'_|_|_|\\__'_|$(tx)  |  $(commit_string)
            $(jl)|__/$(tx)                   |

            """)
        end
    else
        if short
            print(io,"""
              o  |  Version $(version)$(commit_date)
             o o |  $(commit_string)
            """)
        else
            print(io,"""
                           _
               _       _ _(_)_     |  Documentation: https://docs.julialang.org
              (_)     | (_) (_)    |
               _ _   _| |_  __ _   |  Type \"?\" for help, \"]?\" for Pkg help.
              | | | | | | |/ _` |  |
              | | |_| | | | (_| |  |  Version $(version)$(commit_date)
             _/ |\\__'_|_|_|\\__'_|  |  $(commit_string)
            |__/                   |

            """)
        end
    end
    objcache_notice(io)
    return nothing
end

# Warn about conditions (that the user can potentially do something about)
# which forced the compiled-code cache off for this session.
function objcache_notice(io::IO)
    notice = ccall(:jl_objcache_disabled_notice, Ptr{UInt8}, ())
    notice == C_NULL && return nothing
    msg = "Note: The compiled-code cache is disabled: $(unsafe_string(notice)).\n\n"
    if get(io, :color, false)::Bool
        printstyled(io, msg; color=warn_color())
    else
        print(io, msg)
    end
    return nothing
end

# set when a placeholder prompt was drawn before the REPL stdlib loaded
global early_prompt_shown::Bool = false

# Show the banner and prompt before the REPL stdlib loads, so the session looks ready sooner.
# Raw mode stops the terminal echoing keys typed meanwhile. The REPL reads them once it starts.
function show_early_prompt(banner::Symbol)
    Sys.iswindows() && return false
    stdin isa TTY && stdout isa TTY || return false
    get(ENV, "TERM", "dumb") == "dumb" && return false
    # hooks registered by a startup file may change the prompt
    isempty(repl_hooks) || return false
    ccall(:jl_tty_set_mode, Int32, (Ptr{Cvoid}, Int32), stdin.handle, 1) == 0 || return false
    color = get(stdout, :color, false)::Bool
    banner == :no || repl_banner(stdout; short=banner==:short)
    print(stdout, color ? text_colors[:green] * text_colors[:bold] * "julia> " * text_colors[:normal] : "julia> ")
    global early_prompt_shown = true
    return true
end

function undo_early_prompt()
    early_prompt_shown || return
    print(stdout, "\r\e[K")
    ccall(:jl_tty_set_mode, Int32, (Ptr{Cvoid}, Int32), stdin.handle, 0)
    global early_prompt_shown = false
    nothing
end

function run_std_repl(REPL::Module, quiet::Bool, banner::Symbol, history_file::Bool)
    term_env = get(ENV, "TERM", @static Sys.iswindows() ? "" : "dumb")
    term = REPL.Terminals.TTYTerminal(term_env, stdin, stdout, stderr)
    banner == :no || REPL.banner(term, short=banner==:short)
    if term.term_type == "dumb"
        repl = REPL.BasicREPL(term)
        quiet || @warn "Terminal not fully functional"
    else
        repl = REPL.LineEditREPL(term, get(stdout, :color, false), true)
        repl.history_file = history_file
    end
    # Make sure any displays pushed in .julia/config/startup.jl end up above the
    # REPLDisplay
    d = REPL.REPLDisplay(repl)
    last_active_repl = @isdefined(active_repl) ? active_repl : nothing
    last_active_repl_backend = active_repl_backend
    global active_repl = repl
    pushdisplay(d)
    try
        global active_repl = repl
        _atreplinit(repl)
        REPL.run_repl(repl, backend->(global active_repl_backend = backend))
    finally
        popdisplay(d)
        active_repl = last_active_repl
        global active_repl_backend = last_active_repl_backend
    end
    nothing
end

# run the requested sort of evaluation loop on stdio
function run_main_repl(interactive::Bool, quiet::Bool, banner::Symbol, history_file::Bool)
    fallback_repl = parse(Bool, get(ENV, "JULIA_FALLBACK_REPL", "false"))
    early_banner = false
    if !fallback_repl && interactive
        early_banner = REPL_MODULE_REF[] === Base && show_early_prompt(banner)
        load_InteractiveUtils()
        REPL = REPL_MODULE_REF[]
        if REPL === Base
            load_REPL()
        end
    end
    REPL = REPL_MODULE_REF[]
    if !fallback_repl && interactive && REPL !== Base
        invokelatest(run_std_repl, REPL, quiet, early_banner ? :no : banner, history_file)
    else
        undo_early_prompt()
        if !fallback_repl && interactive && !quiet
            @warn "REPL provider not available: using basic fallback" LOAD_PATH=join(Base.LOAD_PATH, Filesystem.path_list_separator)
        end
        run_fallback_repl(interactive)
    end
    nothing
end

# MainInclude exists to weakly add certain identifiers to Main
baremodule MainInclude
using ..Base

"""
    ans

A variable referring to the last computed value, automatically imported to the interactive prompt.
"""
global ans = nothing

"""
    err

A variable referring to the last thrown errors, automatically imported to the interactive prompt.
The thrown errors are collected in a stack of exceptions.
"""
global err = nothing

# Used for memoizing require_stdlib of these modules
global InteractiveUtils::Module
global Distributed::Module

# weakly exposes ans and err variables to Main
export ans, err
end

function should_use_main_entrypoint()
    isdefined(Main, :main) || return false
    M_binding_owner = Base.binding_module(Main, :main)
    M_binding_owner === nothing && return false
    (isdefined(M_binding_owner, Symbol("#__main_is_entrypoint__#")) && M_binding_owner.var"#__main_is_entrypoint__#") || return false
    return true
end


## The interactive session's two-level cancellation-source tree
#
# An interactive driver (the REPL backend) runs every evaluation under its
# own cancellation source, each a child of one long-lived *session* source:
# cancelling an evaluation's source stops exactly that evaluation (and
# everything it spawned), while cancelling the session source sweeps every
# still-running piece of work any evaluation has started - the runaway
# `@async` from three prompts ago included. Cancellation is monotonic, so a
# swept session source is retired and the next evaluation starts a fresh
# session epoch: "everything so far" always means "since the last sweep".

const _session_cancel_source = Ref{Union{Nothing, CancellationTokenSource}}(nothing)
const _session_cancel_lock = ReentrantLock()

# The current session source, created on first use (and after each sweep).
function session_cancel_source!()
    lock(_session_cancel_lock; cancel=nothing)
    try
        ses = _session_cancel_source[]
        if ses === nothing
            ses = CancellationTokenSource()
            _session_cancel_source[] = ses
        end
        return ses
    finally
        unlock(_session_cancel_lock)
    end
end

# A fresh source governing one interactive evaluation, linked under the
# session source.
new_evaluation_cancel_source!() =
    CancellationTokenSource(CancellationToken(session_cancel_source!()))

"""
    Base.cancel_session_work!() -> Bool

Cancel every still-running piece of work started under the current
interactive session's evaluations (see the session-source tree above) and
start a fresh session epoch. Return whether there was a session to sweep.
The REPL binds this to a repeated `^C` at an empty prompt.
"""
function cancel_session_work!()
    lock(_session_cancel_lock; cancel=nothing)
    ses = try
        s = _session_cancel_source[]
        _session_cancel_source[] = nothing
        s
    finally
        unlock(_session_cancel_lock)
    end
    ses === nothing && return false
    cancel!(ses)
    return true
end

function init_frontend()
    JuliaSyntax.enable_in_core!(true; freeze_world_age=true)
    if get_bool_env("JULIA_USE_FLISP_LOWERING", false) === true
        JuliaLowering.activate!(false)
    else
        JuliaLowering.activate!(true; freeze_world_age=true)
    end
end

function uninit_frontend()
    JuliaSyntax.enable_in_core!(true; freeze_world_age=false)
    JuliaLowering.activate!(false; freeze_world_age=false)
    nothing
end

function _start()
    empty!(ARGS)
    append!(ARGS, Core.ARGS)
    # clear any postoutput hooks that were saved in the sysimage
    empty!(Base.postoutput_hooks)
    if generating_output(false)
        # `__init__` does not run when writing a system image, so set up enough to run user
        # code here, and undo it before the image is written (see `__finish_build`)
        __init_build()
    end
    local ret = 0
    # `--project` has been processed, so use its edition if specified
    Core.set_edition(Main, edition_for_active_project(LATEST_EDITION))
    # The whole foreground execution runs as a ^C episode: a SIGINT (with
    # exit-on-sigint disabled) cancels the episode token's scope. An
    # interactive session installs its own per-evaluation episodes later
    # (see REPL.repl_backend_loop), superseding this one. Deliberately a
    # standalone root, not a session child - see the `sigint_new_episode!`
    # docstring.
    sigint_tok = sigint_new_episode!()
    @Base.ScopedValues.with CANCEL_TOKEN=>sigint_tok try
        repl_was_requested = exec_options(JLOptions())
        if invokelatest(should_use_main_entrypoint) && !is_interactive
            main = invokelatest(getglobal, Main, :main)
            if Base.generating_output()
                precompile(main, (typeof(ARGS),))
            else
                ret = invokelatest(main, ARGS)
            end
        elseif (repl_was_requested || is_interactive)
            # Run the Base `main`, which will either load the REPL stdlib
            # or run the fallback REPL. A ^C may have cancelled the program
            # that ran before it, so this needs a ^C epoch of its own.
            ret = ScopedValues.@with(CANCEL_TOKEN => sigint_new_episode!(), repl_main(ARGS))
        end
        ret === nothing && (ret = 0)
        ret = try
            Cint(ret)
        catch
            @error "The return value of `main` should be `nothing` or convertible to `Cint`"
            Cint(1)
        end
    catch
        ret = Cint(1)
        # report the error in a fresh ^C epoch (the script's epoch may be
        # the very cancellation being reported; level-triggered checks in
        # the printing path would re-throw it mid-report)
        local errs = scrub_repl_backtrace(current_exceptions())
        try
            ScopedValues.@with(CANCEL_TOKEN => sigint_new_episode!(),
                               invokelatest(display_error, errs))
        catch
            # The report itself failed - e.g. a further ^C cancelled the
            # display epoch, or a user-defined `show` method errored. The
            # exit code already reflects the original failure; leave a bare
            # note rather than dying with an unhandled exception.
            Core.print(Core.stderr, "\nSYSTEM: displaying the error report failed\n")
        finally
            sigint_close_episode!()
        end
    end
    if is_interactive && get(stdout, :color, false)
        try
            print(color_normal)
        catch e
            # the terminal may be gone by now (that may be why the session ended)
            e isa IOError || rethrow()
        end
    end
    wait_for_exiting_task()
    return ret
end

function repl_main(_)
    opts = Base.JLOptions()
    interactiveinput = isa(stdin, Base.TTY)
    b = opts.banner
    auto = b == -1
    banner = b == 0 || (auto && !interactiveinput) ? :no  :
             b == 1 || (auto && interactiveinput)  ? :yes :
             :short # b == 2

    quiet                 = (opts.quiet != 0)
    history_file          = (opts.historyfile != 0)
    return run_main_repl(interactiveinput, quiet, banner, history_file)
end

"""
    @main

This macro is used to mark that the binding `main` in the current module is considered an
entrypoint. The precise semantics of the entrypoint depend on the CLI driver.

In the `julia` driver, if `Main.main` is marked as an entrypoint, it will be automatically called upon
the completion of script execution.

The `@main` macro may be used standalone or as part of the function definition.
The following are equivalent:

```
function @main(args)
    println("Hello World")
end
```

```
function main(args)
end
@main
```

## Detailed semantics

The entrypoint semantics attach to the owner of the binding owner. In particular, if a marked entrypoint is
imported into `Main`, it will be treated as an entrypoint in `Main`:

```
module MyApp
    export main
    @main(args) = println("Hello World")
end
using .MyApp
# `julia` Will execute MyApp.main at the conclusion of script execution
```

Note that in particular, the semantics do not attach to the method
or the name:
```
module MyApp
    @main(args) = println("Hello World")
end
const main = MyApp.main
# `julia` Will *NOT* execute MyApp.main unless there is a separate `@main` annotation in `Main`
```

!!! compat "Julia 1.11"
    This macro is new in Julia 1.11. At present, the precise semantics of `@main` are still subject to change.
"""
macro main(args...)
    if isdefined(__module__, :main)
        if Base.binding_module(__module__, :main) !== __module__
            error("Symbol `main` is already a resolved import in module $(__module__). `@main` must be used in the defining module.")
        end
    end
    Core.eval(__module__, quote
        # Force the binding to resolve to this module
        global main
        global var"#__main_is_entrypoint__#"::Bool = true
    end)
    if !isempty(args)
        Expr(:call, esc(:main), map(esc, args)...)
    else
        esc(:main)
    end
end

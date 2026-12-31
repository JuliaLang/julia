# This file is a part of Julia. License is MIT: https://julialang.org/license

abstract type AbstractCmd end

# libuv process option flags
const UV_PROCESS_WINDOWS_VERBATIM_ARGUMENTS = UInt32(1 << 2)
const UV_PROCESS_DETACHED = UInt32(1 << 3)
const UV_PROCESS_WINDOWS_HIDE = UInt32(1 << 4)
const UV_PROCESS_SETUID = UInt32(1 << 5)
const UV_PROCESS_SETGID = UInt32(1 << 6)
const UV_PROCESS_WINDOWS_DISABLE_EXACT_NAME = UInt32(1 << 7)

# The default of the `env` keyword of `Cmd`, which keeps the environment of the command.
struct _KeepEnv end
const _KEEP_ENV = _KeepEnv()

struct Cmd <: AbstractCmd
    exec::Vector{String}
    ignorestatus::Bool
    flags::UInt32 # libuv process flags
    env::Union{Vector{String},Nothing}
    dir::String
    cpus::Union{Nothing,Vector{UInt16}}
    uid::Union{Nothing,UInt32}
    gid::Union{Nothing,UInt32}
    # How many leading words of `exec` are environment assignments, which apply on top of the
    # environment when the command is run, in order: `NAME=value` sets `NAME`, and a bare `NAME`
    # unsets it. They come from an unquoted `NAME=` before the program name in a command
    # literal, or from `addenv`; a command interpolated as a whole word keeps its own.
    nassign::Int
    # Whether the assignments were added through `addenv`. They are then the command's
    # environment rather than words of it, so the command can't be interpolated as arguments.
    assign_env::Bool
    Cmd(exec::Vector{<:AbstractString}) =
        new(exec, false, 0x00, nothing, "", nothing, nothing, nothing, 0, false)
    Cmd(cmd::Cmd, ignorestatus, flags, env, dir, cpus = nothing, uid = nothing, gid = nothing,
        nassign::Int = cmd.nassign, assign_env::Bool = cmd.assign_env) =
        new(cmd.exec, ignorestatus, flags, env,
            dir === cmd.dir ? dir : cstr(dir), cpus, uid, gid, nassign, assign_env)
    function Cmd(cmd::Cmd; ignorestatus::Bool=cmd.ignorestatus, env=_KEEP_ENV, dir::AbstractString=cmd.dir,
                 cpus::Union{Nothing,Vector{UInt16}} = cmd.cpus,
                 uid::Union{Nothing,UInt32} = cmd.uid,
                 gid::Union{Nothing,UInt32} = cmd.gid,
                 detach::Bool = 0 != cmd.flags & UV_PROCESS_DETACHED,
                 windows_verbatim::Bool = 0 != cmd.flags & UV_PROCESS_WINDOWS_VERBATIM_ARGUMENTS,
                 windows_hide::Bool = 0 != cmd.flags & UV_PROCESS_WINDOWS_HIDE)
        flags = detach * UV_PROCESS_DETACHED |
                windows_verbatim * UV_PROCESS_WINDOWS_VERBATIM_ARGUMENTS |
                windows_hide * UV_PROCESS_WINDOWS_HIDE
        # A new environment replaces the assignments too, which are part of the old one.
        (env === _KEEP_ENV || env === cmd.env) &&
            return new(cmd.exec, ignorestatus, flags, cmd.env,
                       dir === cmd.dir ? dir : cstr(dir), cpus, uid, gid, cmd.nassign, cmd.assign_env)
        new(cmd.exec[cmd.nassign+1:end], ignorestatus, flags, byteenv(env),
            dir === cmd.dir ? dir : cstr(dir), cpus, uid, gid, 0, false)
    end
end

has_nondefault_cmd_flags(c::Cmd) =
    c.assign_env ||
    c.ignorestatus ||
    c.flags != 0x00 ||
    c.env !== nothing ||
    c.dir !== "" ||
    c.cpus !== nothing ||
    c.uid !== nothing ||
    c.gid !== nothing

"""
    Cmd(cmd::Cmd; ignorestatus, detach, windows_verbatim, windows_hide, env, dir, uid, gid)
    Cmd(exec::Vector{String})

Construct a new `Cmd` object, representing an external program and arguments, from `cmd`,
while changing the settings of the optional keyword arguments:

* `ignorestatus::Bool`: If `true` (defaults to `false`), then the `Cmd` will not throw an
  error if the return code is nonzero.
* `detach::Bool`: If `true` (defaults to `false`), then the `Cmd` will be run in a new
  process group, allowing it to outlive the `julia` process and not have Ctrl-C passed to
  it.
* `windows_verbatim::Bool`: If `true` (defaults to `false`), then on Windows the `Cmd` will
  send a command-line string to the process with no quoting or escaping of arguments, even
  arguments containing spaces. (On Windows, arguments are sent to a program as a single
  "command-line" string, and programs are responsible for parsing it into arguments. By
  default, empty arguments and arguments with spaces or tabs are quoted with double quotes
  `"` in the command line, and `\\` or `"` are preceded by backslashes.
  `windows_verbatim=true` is useful for launching programs that parse their command line in
  nonstandard ways.) Has no effect on non-Windows systems.
* `windows_hide::Bool`: If `true` (defaults to `false`), then on Windows no new console
  window is displayed when the `Cmd` is executed. This has no effect if a console is
  already open or on non-Windows systems.
* `env`: Set environment variables to use when running the `Cmd`. `env` is either a
  dictionary mapping strings to strings, an array of strings of the form `"var=val"`, an
  array or tuple of `"var"=>val` pairs. In order to modify (rather than replace) the
  existing environment, initialize `env` with `copy(ENV)` and then set `env["var"]=val` as
  desired.  To add to an environment block within a `Cmd` object without replacing all
  elements, use [`addenv()`](@ref) which will return a `Cmd` object with the updated environment.
* `dir::AbstractString`: Specify a working directory for the command (instead
  of the current directory).
* `uid::Union{Nothing,UInt32}`: Set the user ID for the process (Unix only).
* `gid::Union{Nothing,UInt32}`: Set the group ID for the process (Unix only).

For any keywords that are not specified, the current settings from `cmd` are used.

Note that the `Cmd(exec)` constructor does not create a copy of `exec`. Any subsequent changes to `exec` will be reflected in the `Cmd` object.

The most common way to construct a `Cmd` object is with command literals (backticks), e.g.

    `ls -l`

This can then be passed to the `Cmd` constructor to modify its settings, e.g.

    Cmd(`echo "Hello world"`, ignorestatus=true, detach=false)
"""
Cmd

hash(x::Cmd, h::UInt) = hash(x.exec, hash(x.env, hash(x.ignorestatus, hash(x.dir, hash(x.flags, hash(x.cpus, hash(x.uid, hash(x.gid, hash(x.nassign, hash(x.assign_env, h))))))))))
==(x::Cmd, y::Cmd) = x.exec == y.exec && x.env == y.env && x.ignorestatus == y.ignorestatus &&
                     x.dir == y.dir && isequal(x.flags, y.flags) && x.cpus == y.cpus && x.uid == y.uid && x.gid == y.gid &&
                     x.nassign == y.nassign && x.assign_env == y.assign_env

struct OrCmds <: AbstractCmd
    a::AbstractCmd
    b::AbstractCmd
    OrCmds(a::AbstractCmd, b::AbstractCmd) = new(a, b)
end

struct ErrOrCmds <: AbstractCmd
    a::AbstractCmd
    b::AbstractCmd
    ErrOrCmds(a::AbstractCmd, b::AbstractCmd) = new(a, b)
end

struct AndCmds <: AbstractCmd
    a::AbstractCmd
    b::AbstractCmd
    AndCmds(a::AbstractCmd, b::AbstractCmd) = new(a, b)
end

hash(x::OrCmds, h::UInt) = hash(x.a, hash(x.b, hash(OrCmds, h)))
==(x::OrCmds, y::OrCmds) = x.a == y.a && x.b == y.b
hash(x::ErrOrCmds, h::UInt) = hash(x.a, hash(x.b, hash(ErrOrCmds, h)))
==(x::ErrOrCmds, y::ErrOrCmds) = x.a == y.a && x.b == y.b
hash(x::AndCmds, h::UInt) = hash(x.a, hash(x.b, h))
==(x::AndCmds, y::AndCmds) = x.a == y.a && x.b == y.b

shell_escape(cmd::Cmd; special::AbstractString="") =
    shell_escape(cmd.exec..., special=special)
shell_escape_posixly(cmd::Cmd) =
    shell_escape_posixly(cmd.exec...)
shell_escape_csh(cmd::Cmd) =
    shell_escape_csh(cmd.exec...)
escape_microsoft_c_args(cmd::Cmd) =
    escape_microsoft_c_args(cmd.exec...)
escape_microsoft_c_args(io::IO, cmd::Cmd) =
    escape_microsoft_c_args(io::IO, cmd.exec...)

# Patterns that indicate a sensitive environment variable name.
# Matched as whole components after splitting on non-alphanumeric characters,
# so e.g. "PAT" matches "GITHUB_PAT" but not "PATH".
const SENSITIVE_ENV_PATTERNS = ("KEY", "TOKEN", "SECRET", "JWT", "PAT",
                                "PASSWORD", "PASSWD", "PASS", "PWD", "PW",
                                "CREDENTIAL", "CRED", "AUTH", "PRIVATE", "PRIV")

function is_sensitive_env_name(name::AbstractString)
    uname = uppercase(name)
    parts = eachsplit(uname, r"[^A-Za-z0-9]+")
    return any(part -> part in SENSITIVE_ENV_PATTERNS, parts)
end

function get_show_env_mode(io::IO)
    val = get(io, :show_env, :_unset)
    if val !== :_unset
        return val::Symbol
    end
    envval = get(ENV, "JULIA_SHOW_ENV", nothing)
    envval === nothing && return :redact
    envval = lowercase(envval)
    envval == "all" && return :all
    envval == "none" && return :none
    envval == "keys" && return :keys
    return :redact
end

function show_env(io::IO, env::Vector{String})
    mode = get_show_env_mode(io)
    print(io, "[")
    for (i, e) in enumerate(env)
        i > 1 && print(io, ", ")
        eqidx = isempty(e) ? nothing : findnext('=', e, nextind(e, 1))
        if eqidx === nothing || mode === :all
            show(io, e)
        elseif mode === :keys
            key = e[1:prevind(e, eqidx)]
            show(io, key)
        else  # :redact
            key = e[1:prevind(e, eqidx)]
            if is_sensitive_env_name(key)
                show(io, key)
            else
                show(io, e)
            end
        end
    end
    print(io, "]")
end

function show(io::IO, cmd::Cmd)
    env = cmd.env
    if env !== nothing && get_show_env_mode(io) === :none
        env = nothing
    end
    print_env = env !== nothing
    print_dir = !isempty(cmd.dir)
    print_uid = cmd.uid !== nothing
    print_gid = cmd.gid !== nothing
    print_cpus = cmd.cpus !== nothing
    opts = (ignorestatus = cmd.ignorestatus,
            detach = cmd.flags & UV_PROCESS_DETACHED != 0,
            windows_verbatim = cmd.flags & UV_PROCESS_WINDOWS_VERBATIM_ARGUMENTS != 0,
            windows_hide = cmd.flags & UV_PROCESS_WINDOWS_HIDE != 0)
    print_opts = any(opts)
    print_addenv = cmd.assign_env && get_show_env_mode(io) !== :none

    print_addenv && print(io, "addenv(")
    (print_env || print_dir) && print(io, "setenv(")
    print_cpus && print(io, "setcpuaffinity(")
    print_gid && print(io, "setgid(")
    print_uid && print(io, "setuid(")
    print_opts && print(io, "Cmd(")

    print(io, '`')
    _show_cmd_words(io, cmd)
    print(io, '`')

    if print_opts
        print(io, "; ")
        join(io, ("$k=true" for (k, v) in pairs(opts) if v), ", ")
        print(io, ")")
    end

    print_uid && (print(io, ", "); show(io, Int64(cmd.uid)); print(io, ")"))
    print_gid && (print(io, ", "); show(io, Int64(cmd.gid)); print(io, ")"))
    if print_cpus
        print(io, ", ")
        show(io, collect(Int, something(cmd.cpus)))
        print(io, ")")
    end
    if print_env || print_dir
        env === nothing || (print(io, ","); show_env(io, env))
        print_dir && (print(io, "; dir="); show(io, cmd.dir))
        print(io, ")")
    end
    if print_addenv
        mode = get_show_env_mode(io)
        for w in view(cmd.exec, 1:cmd.nassign)
            print(io, ", ")
            j = findfirst('=', w)
            if j === nothing
                show(io, w)
                print(io, " => nothing")
            elseif mode === :all || mode === :redact && !is_sensitive_env_name(w[1:prevind(w, j)])
                show(io, w[1:prevind(w, j)])
                print(io, " => ")
                show(io, w[nextind(w, j):end])
            else
                show(io, w[1:prevind(w, j)])
            end
        end
        print(io, ")")
    end
    nothing
end

function show(io::IO, cmds::Union{OrCmds,ErrOrCmds})
    _show_as_backticks(io, cmds) && return
    print(io, "pipeline(")
    show(io, cmds.a)
    print(io, ", ")
    print(io, isa(cmds, ErrOrCmds) ? "stderr=" : "stdout=")
    show(io, cmds.b)
    print(io, ")")
end

function show(io::IO, cmds::AndCmds)
    show(io, cmds.a)
    print(io, " & ")
    show(io, cmds.b)
end

const STDIN_NO  = 0
const STDOUT_NO = 1
const STDERR_NO = 2

struct FileRedirect
    filename::String
    append::Bool
    FileRedirect(filename::AbstractString, append::Bool) = FileRedirect(convert(String, filename), append)
    function FileRedirect(filename::String, append::Bool)
        if lowercase(filename) == (@static Sys.iswindows() ? "nul" : "/dev/null")
            @warn "For portability use devnull instead of a file redirect" maxlog=1
        end
        return new(filename, append)
    end
end

# setup_stdio ≈ cconvert
# rawhandle ≈ unsafe_convert
rawhandle(::DevNull) = C_NULL
rawhandle(x::OS_HANDLE) = x
if OS_HANDLE !== RawFD
    rawhandle(x::RawFD) = Libc._get_osfhandle(x)
end
setup_stdio(stdio::Union{DevNull,OS_HANDLE,RawFD}, ::Bool) = (stdio, false)

const Redirectable = Union{IO, IOServer, FileRedirect, RawFD, OS_HANDLE}
const StdIOSet = NTuple{3, Redirectable}

# The redirect target of `N>&M` in a command literal: the command's own stream `fd` as it is
# at that point, like a shell's `dup2`.
struct DupRedirect
    fd::Int
end

struct CmdRedirect <: AbstractCmd
    cmd::AbstractCmd
    handle::Union{Redirectable,DupRedirect}
    stream_no::Int
    readable::Bool
end
CmdRedirect(cmd, handle, stream_no) = CmdRedirect(cmd, handle, stream_no, stream_no == STDIN_NO)
hash(x::CmdRedirect, h::UInt) = hash(x.cmd, hash(x.handle, hash(x.stream_no, hash(x.readable, h))))
==(x::CmdRedirect, y::CmdRedirect) = x.cmd == y.cmd && x.handle == y.handle &&
                                     x.stream_no == y.stream_no && x.readable == y.readable

function show(io::IO, cr::CmdRedirect)
    _show_as_backticks(io, cr) && return
    print(io, "pipeline(")
    show(io, cr.cmd)
    print(io, ", ")
    if cr.stream_no == STDOUT_NO
        print(io, "stdout")
    elseif cr.stream_no == STDERR_NO
        print(io, "stderr")
    elseif cr.stream_no == STDIN_NO
        print(io, "stdin")
    else
        print(io, cr.stream_no)
    end
    print(io, cr.readable ? "<" : ">")
    show(io, cr.handle)
    print(io, ")")
end

## showing commands in backtick syntax ##

# Print `word` as it would appear in a backtick literal.
function _show_cmd_word(io::IO, word::AbstractString, underline::Bool, extra_special::AbstractString="")
    # A leading `~` would be expanded when the command is parsed back.
    special = string(_shell_display_special, extra_special, startswith(word, '~') ? "~" : "")
    s = sprint(context=io) do io
        if underline
            with_output_color(print_shell_word, :underline, io, word, special)
        else
            print_shell_word(io, word, special)
        end
    end
    print(io, replace(s, '`' => "\\`"))
end

# Print the words of `cmd` as they would appear in a backtick literal. An environment
# assignment keeps its `NAME=` unquoted, and the program name is quoted if it would otherwise
# be read as an assignment.
function _show_cmd_words(io::IO, cmd::Cmd)
    # Assignments added by `addenv` are shown as its arguments instead.
    first = cmd.assign_env ? cmd.nassign + 1 : 1
    for i in first:length(cmd.exec)
        word = cmd.exec[i]
        i > first && print(io, ' ')
        if i <= cmd.nassign
            j = findfirst('=', word)::Int
            value = SubString(word, nextind(word, j))
            s = sprint(context=io) do io
                print(io, SubString(word, 1, j))
                isempty(value) || _show_cmd_word(io, value, false)
            end
            with_output_color(print, :underline, io, s)
        else
            special = i == cmd.nassign + 1 && _is_assignment_word(word) ? "=" : ""
            _show_cmd_word(io, word, true, special)
        end
    end
end

# Whether `word` has the form of an environment assignment, `NAME=value`.
function _is_assignment_word(word::AbstractString)
    j = findfirst('=', word)
    (j === nothing || j == firstindex(word) || isdigit(word[1])) && return false
    return all(c -> isascii(c) && (isletter(c) || isdigit(c) || c == '_'), SubString(word, 1, prevind(word, j)))
end

# Print `cmd` as one backtick literal if it can be written that way, returning whether it was.
function _show_as_backticks(io::IO, cmd::AbstractCmd)
    buf = IOBuffer()
    _show_backtick_body(IOContext(buf, io), cmd, ()) || return false
    print(io, '`')
    write(io, take!(buf))
    print(io, '`')
    return true
end

# Print the body of a backtick literal for `cmd`, given the enclosing file, `devnull` and
# copy `CmdRedirect`s that apply to it, outermost first, which is the order they are applied
# in. Returns `false` if `cmd` has no backtick form, in which case the output is meaningless.
_show_backtick_body(::IO, ::AbstractCmd, redirects) = false

function _show_backtick_body(io::IO, cmd::Cmd, redirects)
    # Anything that `show` wraps around the backticks, like `setenv(...)`, has no shell syntax.
    (cmd.env === nothing || get_show_env_mode(io) === :none) && isempty(cmd.dir) &&
        cmd.uid === nothing && cmd.gid === nothing && cmd.cpus === nothing &&
        !cmd.ignorestatus && cmd.flags == 0x00 && !cmd.assign_env || return false
    # A stream can be redirected only once in backticks.
    allunique(r -> r.stream_no, redirects) || return false
    _show_cmd_words(io, cmd)
    for r in redirects
        handle, n = r.handle, r.stream_no
        if handle isa DupRedirect
            print(io, ' ', n == (r.readable ? STDIN_NO : STDOUT_NO) ? "" : n,
                  r.readable ? "<&" : ">&", handle.fd)
        else
            op = n == STDIN_NO ? "<" : n == STDOUT_NO ? ">" : "2>"
            print(io, ' ', op, handle !== devnull && op != "<" && handle.append ? ">" : "", ' ')
            handle === devnull ? print(io, "/dev/null") : _show_cmd_word(io, handle.filename, false)
        end
    end
    return true
end

function _show_backtick_body(io::IO, cmds::OrCmds, redirects)
    # A pipeline's stdin is the first command's and its stdout the last one's, but its
    # stderr goes to every command, which `cmd 2> file` cannot express, and `>&` around a
    # pipeline names its streams outside of it, but a command's inside it.
    all(r -> r.stream_no != STDERR_NO && !(r.handle isa DupRedirect), redirects) || return false
    _show_backtick_body(io, cmds.a, filter(r -> r.stream_no == STDIN_NO, redirects)) || return false
    print(io, " | ")
    return _show_backtick_body(io, cmds.b, filter(r -> r.stream_no == STDOUT_NO, redirects))
end

function _show_backtick_body(io::IO, cr::CmdRedirect, redirects)
    handle = cr.handle
    if handle isa DupRedirect
        cr.stream_no in (STDIN_NO, STDOUT_NO, STDERR_NO) &&
            handle.fd in (STDIN_NO, STDOUT_NO, STDERR_NO) || return false
    else
        # A file named `/dev/null` has no backtick form: there, `/dev/null` means `devnull`.
        (handle === devnull || handle isa FileRedirect && !isempty(handle.filename) &&
            handle.filename != "/dev/null") &&
            cr.stream_no in (STDIN_NO, STDOUT_NO, STDERR_NO) &&
            cr.readable == (cr.stream_no == STDIN_NO) || return false
    end
    return _show_backtick_body(io, cr.cmd, (redirects..., cr))
end

"""
    ignorestatus(command)

Mark a command object so that running it will not throw an error if the result code is non-zero.
"""
ignorestatus(cmd::Cmd) = Cmd(cmd, ignorestatus=true)
ignorestatus(cmd::Union{OrCmds,AndCmds}) =
    typeof(cmd)(ignorestatus(cmd.a), ignorestatus(cmd.b))
ignorestatus(cmd::CmdRedirect) =
    CmdRedirect(ignorestatus(cmd.cmd), cmd.handle, cmd.stream_no, cmd.readable)

"""
    detach(command)

Mark a command object so that it will be run in a new process group, allowing it to outlive the julia process, and not have Ctrl-C interrupts passed to it.
"""
detach(cmd::Cmd) = Cmd(cmd; detach=true)

# like String(s), but throw an error if s contains NUL, since
# libuv requires NUL-terminated strings
function cstr(s)
    if Base.containsnul(s)
        throw(ArgumentError("strings containing NUL cannot be passed to spawned processes"))
    end
    return String(s)::String
end

# convert various env representations into an array of "key=val" strings
byteenv(env::AbstractArray{<:AbstractString}) =
    String[cstr(x) for x in env]
byteenv(env::AbstractDict) =
    String[cstr(string(k)*"="*string(v)) for (k,v) in env]
byteenv(env::Nothing) = nothing
byteenv(env::Union{AbstractVector{<:Pair{<:AbstractString}}, Tuple{Vararg{Pair{<:AbstractString}}}}) =
    String[cstr(k*"="*string(v)) for (k,v) in env]

"""
    setenv(command::Cmd, env; dir)

Set environment variables to use when running the given `command`. `env` is either a
dictionary mapping strings to strings, an array of strings of the form `"var=val"`, or
zero or more `"var"=>val` pair arguments. In order to modify (rather than replace) the
existing environment, create `env` through `copy(ENV)` and then setting `env["var"]=val`
as desired, or use [`addenv`](@ref). The new environment also replaces any environment
assignments of `command`, such as `FOO=bar` in ``` `FOO=bar cmd` ```.

The `dir` keyword argument can be used to specify a working directory for the command.
`dir` defaults to the currently set `dir` for `command` (which is the current working
directory if not specified already).

!!! warning
    The display redaction behavior (including the `:show_env` IOContext key
    and `JULIA_SHOW_ENV` environment variable) is experimental and may change
    in a non-breaking release of Julia.

When displaying a `Cmd`, environment variables whose names match sensitive patterns
(e.g. containing "KEY", "TOKEN", "SECRET", "PASSWORD", "AUTH", "JWT", "PAT") have
their values hidden. The display mode can be controlled via the `JULIA_SHOW_ENV`
environment variable or the `:show_env` IOContext key (which takes precedence),
with values `:none`, `:keys`, `:redact` (default), or `:all`.

See also [`Cmd`](@ref), [`addenv`](@ref), [`ENV`](@ref), [`pwd`](@ref).
"""
setenv(cmd::Cmd, env; dir=cmd.dir) = Cmd(cmd; env=byteenv(env), dir=dir)
setenv(cmd::Cmd, env::Pair{<:AbstractString}...; dir=cmd.dir) =
    setenv(cmd, env; dir=dir)
setenv(cmd::Cmd; dir=cmd.dir) = Cmd(cmd; dir=dir)

# split environment entry string into before and after first `=` (key and value)
function splitenv(e::String)
    i = isempty(e) ? nothing : findnext('=', e, nextind(e, 1))
    if i === nothing
        throw(ArgumentError("malformed environment entry"))
    end
    e[1:prevind(e, i)], e[nextind(e, i):end]
end

"""
    addenv(command::Cmd, env...; inherit::Bool = true)

Merge new environment mappings into the given [`Cmd`](@ref) object, returning a new `Cmd` object.
Duplicate keys are replaced, and keys with value `nothing` are deleted from the environment.

If `command` has no environment set with [`setenv`](@ref) and `inherit` is `true`, the
mappings are added to the environment that `command` inherits when it is run, as with an
environment assignment: ``addenv(`cmd`, "FOO" => "bar")`` runs like ``` `FOO=bar cmd` ```.
Unlike an assignment written in a command literal, they are not words of the command, so it
can't be interpolated into another command after the program name. If `inherit` is `false`,
the mappings are added to an empty environment instead.

See also [`Cmd`](@ref), [`setenv`](@ref), [`ENV`](@ref).

!!! compat "Julia 1.6"
    This function requires Julia 1.6 or later.

!!! compat "Julia 1.15"
    Before Julia 1.15, the mappings were added to a copy of the environment of the Julia
    process made when `addenv` was called.
"""
function addenv(cmd::Cmd, env::Dict; inherit::Bool = true)
    if cmd.env === nothing && inherit
        # Add the mappings as assignments, which apply on top of the environment the command
        # inherits when it is run, in the order of their names so that it doesn't depend on
        # the order of `env`.
        words = String[v === nothing ? cstr(string(k)) : cstr(string(k, '=', v))
                       for (k, v) in sort!([string(k)::String => v for (k, v) in env]; by=first)]
        exec = [view(cmd.exec, 1:cmd.nassign); words; view(cmd.exec, cmd.nassign+1:length(cmd.exec))]
        return Cmd(Cmd(exec), cmd.ignorestatus, cmd.flags, cmd.env, cmd.dir, cmd.cpus, cmd.uid,
                   cmd.gid, cmd.nassign + length(words), cmd.assign_env || !isempty(words))
    end
    new_env = Dict{String,String}()
    if cmd.env !== nothing
        for (k, v) in splitenv.(cmd.env)
            new_env[string(k)::String] = string(v)::String
        end
    end
    _apply_assignments!(new_env, cmd)
    for (k, v) in env
        if v === nothing
            delete!(new_env, string(k)::String)
        else
            new_env[string(k)::String] = string(v)::String
        end
    end
    return setenv(cmd, new_env)
end

# Apply the environment assignments of `cmd` to the dictionary `env`.
function _apply_assignments!(env::Dict{String,String}, cmd::Cmd)
    for w in view(cmd.exec, 1:cmd.nassign)
        j = findfirst('=', w)
        if j === nothing
            delete!(env, w)
        else
            env[w[1:prevind(w, j)]] = w[nextind(w, j):end]
        end
    end
    return env
end

# The environment `cmd` is run with, as `"NAME=value"` strings.
function _run_env(cmd::Cmd)
    cmd.nassign == 0 && return cmd.env
    env = cmd.env === nothing ? Dict{String,String}(ENV) :
        Dict{String,String}(splitenv(e) for e in cmd.env)
    return byteenv(_apply_assignments!(env, cmd))
end

function addenv(cmd::Cmd, pairs::Pair{<:AbstractString}...; inherit::Bool = true)
    return addenv(cmd, Dict(k => v for (k, v) in pairs); inherit)
end

function addenv(cmd::Cmd, env::Vector{<:AbstractString}; inherit::Bool = true)
    return addenv(cmd, Dict(k => v for (k, v) in splitenv.(env)); inherit)
end

"""
    setcpuaffinity(original_command::Cmd, cpus) -> command::Cmd

Set the CPU affinity of the `command` by a list of CPU IDs (1-based) `cpus`.  Passing
`cpus = nothing` means to unset the CPU affinity if the `original_command` has any.

This function is supported only in Linux and Windows.  It is not supported in macOS because
libuv does not support affinity setting.

!!! compat "Julia 1.8"
    This function requires at least Julia 1.8.

# Examples

In Linux, the `taskset` command line program can be used to see how `setcpuaffinity` works.

```julia-repl
julia> run(setcpuaffinity(`sh -c 'taskset -p \$\$'`, [1, 2, 5]));
pid 2273's current affinity mask: 13
```

Note that the mask value `13` reflects that the first, second, and the fifth bits (counting
from the least significant position) are turned on:

```julia-repl
julia> 0b010011
0x13
```
"""
function setcpuaffinity end
setcpuaffinity(cmd::Cmd, ::Nothing) = Cmd(cmd; cpus = nothing)
setcpuaffinity(cmd::Cmd, cpus) = Cmd(cmd; cpus = collect(UInt16, cpus))

"""
    setuid(original_command::Cmd, uid) -> command::Cmd

Set the user ID (UID) of the `command`. On Unix systems, this allows
the command to run as a different user. Passing `uid = nothing` removes
any previously set UID.

This function is only supported on Unix-based systems (Linux, macOS, etc.).
Requires appropriate permissions to set UID.

!!! compat "Julia 1.13"
    This function requires at least Julia 1.13.

# Examples

```julia-repl
julia> run(setuid(`id -u`, 1000));
1000
```
"""
function setuid end
setuid(cmd::Cmd, ::Nothing) = Cmd(cmd; uid = nothing)
setuid(cmd::Cmd, uid::Integer) = Cmd(cmd; uid = UInt32(uid))

"""
    setgid(original_command::Cmd, gid) -> command::Cmd

Set the group ID (GID) of the `command`. On Unix systems, this allows
the command to run as a different group. Passing `gid = nothing` removes
any previously set GID.

This function is only supported on Unix-based systems (Linux, macOS, etc.).
Requires appropriate permissions to set GID.

!!! compat "Julia 1.13"
    This function requires at least Julia 1.13.

# Examples

```julia-repl
julia> run(setgid(`id -g`, 1000));
1000
```
"""
function setgid end
setgid(cmd::Cmd, ::Nothing) = Cmd(cmd; gid = nothing)
setgid(cmd::Cmd, gid::Integer) = Cmd(cmd; gid = UInt32(gid))

(&)(left::AbstractCmd, right::AbstractCmd) = AndCmds(left, right)
redir_out(src::AbstractCmd, dest::AbstractCmd) = OrCmds(src, dest)
redir_err(src::AbstractCmd, dest::AbstractCmd) = ErrOrCmds(src, dest)

# Stream Redirects
redir_out(dest::Redirectable, src::AbstractCmd) = CmdRedirect(src, dest, STDIN_NO)
redir_out(src::AbstractCmd, dest::Redirectable) = CmdRedirect(src, dest, STDOUT_NO)
redir_err(src::AbstractCmd, dest::Redirectable) = CmdRedirect(src, dest, STDERR_NO)

# File redirects
redir_out(src::AbstractCmd, dest::AbstractString) = CmdRedirect(src, FileRedirect(dest, false), STDOUT_NO)
redir_out(src::AbstractString, dest::AbstractCmd) = CmdRedirect(dest, FileRedirect(src, false), STDIN_NO)
redir_err(src::AbstractCmd, dest::AbstractString) = CmdRedirect(src, FileRedirect(dest, false), STDERR_NO)
redir_out_append(src::AbstractCmd, dest::AbstractString) = CmdRedirect(src, FileRedirect(dest, true), STDOUT_NO)
redir_err_append(src::AbstractCmd, dest::AbstractString) = CmdRedirect(src, FileRedirect(dest, true), STDERR_NO)

"""
    pipeline(command; stdin, stdout, stderr, append=false)

Redirect I/O to or from the given `command`. Keyword arguments specify which of the
command's streams should be redirected. `append` controls whether file output appends to the
file. This is a more general version of the 2-argument `pipeline` function.
`pipeline(from, to)` is equivalent to `pipeline(from, stdout=to)` when `from` is a command,
and to `pipeline(to, stdin=from)` when `from` is another kind of data source.
The redirects are applied in the order `stdin`, `stdout`, `stderr`, and any redirects of
`command` itself are applied after them. So ```pipeline(`cmd 2>&1`, stdout="log")``` sends both
streams of `cmd` to `log`: stdout goes to `log`, and then `2>&1` makes stderr a copy of it. If
`stderr` is the same object as `stdout`, or the same path string, it is opened once and shared
by both streams, as in ``` `cmd >log 2>&1` ```.

**Examples**:

```julia
run(pipeline(`dothings`, stdout="out.txt", stderr="errs.txt"))
run(pipeline(`update`, stdout="log.txt", append=true))
```
"""
function pipeline(cmd::AbstractCmd; stdin=nothing, stdout=nothing, stderr=nothing, append::Bool=false)
    if append && stdout === nothing && stderr === nothing
        throw(ArgumentError("append set to true, but no output redirections specified"))
    end
    # The outermost redirect is applied first, so this is `cmd <stdin >stdout 2>stderr`.
    if stderr !== nothing && (stderr === stdout || stderr isa AbstractString && isequal(stderr, stdout))
        # Open the target once and share it, as in `cmd >stdout 2>&1`.
        cmd = CmdRedirect(cmd, DupRedirect(STDOUT_NO), STDERR_NO, false)
    elseif stderr !== nothing
        cmd = append ? redir_err_append(cmd, stderr) : redir_err(cmd, stderr)
    end
    if stdout !== nothing
        cmd = append ? redir_out_append(cmd, stdout) : redir_out(cmd, stdout)
    end
    if stdin !== nothing
        cmd = redir_out(stdin, cmd)
    end
    return cmd
end

pipeline(cmd::AbstractCmd, dest::Union{AbstractCmd, AbstractString, Redirectable}) = pipeline(cmd, stdout=dest)
pipeline(src::Union{Redirectable,AbstractString}, cmd::AbstractCmd) = pipeline(cmd, stdin=src)

"""
    pipeline(command, redir::Pair{<:Integer, <:Redirectable})

Redirect fd number `redir.first` of `command` to or from the given `redir.second`, which can be
an I/O stream, a filename, or a file descriptor. This method is primarily used to pass additional
fds beyond the standard ios that are not supported by the keyword argument interface.

!!! compat "Julia 1.13"
    This method requires Julia 1.13 or later.
"""
pipeline(cmd::AbstractCmd, redir::Pair{<:Integer, <:Redirectable}) = CmdRedirect(cmd, redir.second, Int(redir.first))

"""
    pipeline(from, to, ...)

Create a pipeline from a data source to a destination. The source and destination can be
commands, I/O streams, strings, or results of other `pipeline` calls. At least one argument
must be a command. Strings refer to filenames. When called with more than two arguments,
they are chained together from left to right. For example, `pipeline(a,b,c)` is equivalent to
`pipeline(pipeline(a,b),c)`. This provides a more concise way to specify multi-stage
pipelines.

**Examples**:

```julia
run(pipeline(`ls`, `grep xyz`))
run(pipeline(`ls`, "out.txt"))
run(pipeline("out.txt", `grep xyz`))
```
"""
pipeline(a, b, c, d...) = pipeline(pipeline(a, b), c, d...)


## implementation of `cmd` syntax ##

cmd_interpolate(xs...) = cstr(string(map(cmd_interpolate1, xs)...))
cmd_interpolate1(x) = x
cmd_interpolate1(::Nothing) = throw(ArgumentError("`nothing` can not be interpolated into commands (`Cmd`)"))

cmd_redirect_target(x::Redirectable) = x
cmd_redirect_target(x) = cmd_interpolate(x)

arg_gen() = String[]
arg_gen(x::AbstractString) = String[cstr(x)]
function arg_gen(cmd::Cmd)
    if has_nondefault_cmd_flags(cmd)
        throw(ArgumentError("Non-default environment behavior is only permitted for the first interpolant."))
    end
    cmd.exec
end

function arg_gen(head)
    if isiterable(typeof(head))
        vals = String[]
        for x in head
            push!(vals, cmd_interpolate(x))
        end
        return vals
    else
        return String[cmd_interpolate(head)]
    end
end

function arg_gen(head, tail...)
    head = arg_gen(head)
    tail = arg_gen(tail...)
    vals = String[]
    for h = head, t = tail
        push!(vals, cmd_interpolate(h,t))
    end
    return vals
end

# Escape the characters that a glob would treat as special, so that the text is matched
# literally: `*`, `?` and `[`, and on Unix, where it is the escape character, `\`. Bracket
# expressions such as `[*]` are used instead of backslashes, which are path separators on
# Windows.
function glob_escape(s::AbstractString)
    any(c -> c in "*?[\\", s) || return String(s)
    io = IOBuffer()
    for c in s
        if c in "*?[" || (c == '\\' && !Sys.iswindows())
            print(io, '[', c, ']')
        else
            print(io, c)
        end
    end
    return String(take!(io))
end

# The arguments an interpolated value adds to a glob word, as `_GlobArg`s: its text both as
# it is and escaped, so that a pattern matches it literally.
cmd_glob_args(x) = _GlobArg[(s, glob_escape(s), false) for s in arg_gen(x)]

# The arguments a glob word produces, from those of its parts, in the order `arg_gen` gives.
function cmd_glob_product(parts::Vector{_GlobArg}...)
    args = _GlobArg[("", "", false)]
    for part in parts
        args = _GlobArg[(a * b, ap * bp, ag | bg) for (a, ap, ag) in args for (b, bp, bg) in part]
    end
    return args
end

# Expand the arguments a glob word in a command produces. Each one with a glob character is a
# pattern, which is expanded by calling the `glob` function visible in the module `mod` where
# the command appears, and must match at least one path; the others are used as they are.
function cmd_glob_expand(mod::Module, words::Vector{_GlobArg})
    if any(last, words) && !isdefined(mod, :glob)
        error("an unquoted `*`, `?` or `[` in a command is a glob, ",
              "which needs a `glob` function, such as the one the Glob package provides with ",
              "`using Glob`; quote the character to use it literally")
    end
    args = String[]
    for (literal, pattern, isglob) in words
        if !isglob
            push!(args, cstr(literal))
            continue
        end
        paths = getglobal(mod, :glob)(pattern)
        isempty(paths) && error("no files match the glob `$pattern` in a command")
        for path in paths
            push!(args, cmd_interpolate(path))
        end
    end
    return args
end

# An environment assignment in a command literal, `NAME=value`.
struct CmdAssignment
    word::String
end
cmd_assignment(name::String, value) = CmdAssignment(cstr(string(name, '=', value)))

function cmd_gen(parsed)
    args = String[]
    # The leading words that are environment assignments: those written as assignments, and
    # those of each command interpolated as a whole word while every word before it is one.
    nassign = 0
    leading = true
    # The first command interpolated as a whole word while every word before it is an
    # assignment passes on its settings, such as its environment.
    head = nothing
    for arg in parsed
        if arg isa Tuple{CmdAssignment}
            push!(args, arg[1].word)
            nassign += leading
            continue
        end
        words = if leading && head === nothing && arg isa Tuple{Cmd}
            head = arg[1]
            head.exec
        elseif head !== nothing
            Base.invokelatest(arg_gen, arg...)::Vector{String}
        else
            arg_gen(arg...)::Vector{String}
        end
        append!(args, words)
        if leading
            n = arg isa Tuple{Cmd} ? arg[1].nassign : 0
            nassign += n
            leading = n == length(words)
        end
    end
    head === nothing && return Cmd(Cmd(args), false, 0x00, nothing, "", nothing, nothing, nothing, nassign, false)
    return Cmd(Cmd(args), head.ignorestatus, head.flags, head.env, head.dir, head.cpus, head.uid, head.gid,
               nassign, head.assign_env)
end

@assume_effects :foldable !:consistent function cmd_gen(
    parsed::Tuple{Vararg{Tuple{Vararg{Union{String, SubString{String}}}}}}
)
    return @invoke cmd_gen(parsed::Any)
end

"""
    @cmd str

Similar to ``` `str` ```, generate a `Cmd` from the `str` string which represents the shell command(s) to be executed.
The [`Cmd`](@ref) object can be run as a process and can outlive the spawning julia process (see `Cmd` for more).

# Examples
```jldoctest
julia> cm = @cmd " echo 1 "
`echo 1`

julia> run(cm)
1
Process(`echo 1`, ProcessExited(0))
```
"""
macro cmd(str::String)
    cmd_ex = shell_parse(str, special=shell_special, filename=String(__source__.file))[1]
    if Meta.isexpr(cmd_ex, :tuple)
        return :(cmd_gen($(esc(cmd_ex))))
    else
        # Pipeline/redirect expression: GlobalRefs inside are already resolved to Base.
        # esc() ensures $interpolations inside are evaluated in the caller's scope.
        return esc(cmd_ex)
    end
end

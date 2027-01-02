# This file is a part of Julia. License is MIT: https://julialang.org/license

"""
    REPL_DATE_FORMAT

The `DateFormat` used to parse and format timestamps in the REPL history file.
"""
const REPL_DATE_FORMAT = dateformat"yyyy-mm-dd HH:MM:SS"

const HIST_OPEN_FLAGS =
    Base.Filesystem.JL_O_APPEND |
    Base.Filesystem.JL_O_RDWR |
    Base.Filesystem.JL_O_CREAT |
    Base.Filesystem.JL_O_CLOEXEC

struct HistEntry
    mode::Symbol
    date::DateTime
    # cwd::String
    content::String
    # resulttype::String
    # session::UInt64
    index::UInt32
    # sindex::UInt16
    # error::Bool
end

"""
    HistoryFile(path::String) -> HistoryFile

Create a handle to the history file at `path`, and store the `HistEntry` records.

See also: `update!(::HistoryFile)`.
"""
struct HistoryFile <: AbstractVector{HistEntry}
    path::String
    file::Base.Filesystem.File
    lock::ReentrantLock
    records::Vector{HistEntry}
end

HistoryFile(path::String) = HistoryFile(
    path, Base.Filesystem.open(path, HIST_OPEN_FLAGS, 0o640), ReentrantLock(), [])

function HistoryFile()
    nofile = Base.Filesystem.File(Base.Filesystem.INVALID_OS_HANDLE)
    nofile.open = false
    HistoryFile("", nofile, ReentrantLock(), [])
end

Base.lock(hist::HistoryFile) = lock(hist.lock)
Base.trylock(hist::HistoryFile) = trylock(hist.lock)
Base.unlock(hist::HistoryFile) = unlock(hist.lock)

Base.size(hist::HistoryFile) = @lock hist (length(hist.records),)
Base.getindex(hist::HistoryFile, i::Int) = hist.records[i]

function ensureopen(hist::HistoryFile)
    isopen(hist.file) && return true
    isempty(hist.path) && return false
    try
        lock(hist)
        newfile = Base.Filesystem.open(hist.path, HIST_OPEN_FLAGS, 0o640)
        newfile.open || return false
        hist.file.handle = newfile.handle
        hist.file.open = true
    finally
        unlock(hist)
    end
end

Base.close(hist::HistoryFile) = close(hist.file)

"""
    update!(hist::HistoryFile) -> HistoryFile

Read any new entries from the history file and record them as `HistEntry`s.

Malformed entries are skipped, and if the last entry is incomplete the IO
position will be reset to the start of the entry.
"""
function update!(hist::HistoryFile)
    (; file, records) = hist
    ensureopen(hist) || return hist
    offset = position(file)
    offset == filesize(file) && return hist
    try
        lock(hist)
        bytes = read(file)
        # Byte right before the unread region, or '\n' at the start of the file.
        prevbyte = UInt8('\n')
        if offset > 0
            seek(file, offset - 1)
            prevbyte = read(file, UInt8)
            seekend(file)
        end
        function findnext(data::Vector{UInt8}, index::Int, byte::UInt8, limit::Int = length(data))
            for i in index:limit
                data[i] == byte && return i
            end
            limit
        end
        function isstrmatch(data::Vector{UInt8}, at::Int, str::String)
            at + ncodeunits(str) <= length(data) || return false
            for (i, byte) in enumerate(codeunits(str))
                data[at + i - 1] == byte || return false
            end
            true
        end
        histindex = if isempty(hist.records)
            0
        else
            hist.records[end].index
        end
        pos = firstindex(bytes)
        while true
            pos >= length(bytes) && break
            entrystart = pos
            if bytes[pos] == UInt8('\n') && (pos > 1 ? bytes[pos-1] : prevbyte) != UInt8('\n')
                # A newline that terminates a line which was previously read
                # without its trailing newline (e.g. added by `push!` before
                # appending a new entry) is not a blank line.
                pos += 1
                continue
            end
            if bytes[pos] != UInt8('#')
                @warn S"Malformed history entry: expected meta-line starting with {success:'#'} at byte {emphasis:$(offset + pos - 1)} in \
                       {(underline=grey),link=$(Base.Filesystem.uripath(hist.path)):$(contractuser(hist.path))}, but found \
                       {error:$(sprint(show, Char(bytes[pos])))} instead" _id=:invalid_history_entry maxlog=3 _file=nothing _line=nothing
                pos = findnext(bytes, pos, UInt8('\n')) + 1
                continue
            end
            time, mode = zero(DateTime), :julia
            while pos < length(bytes) && bytes[pos] == UInt8('#')
                pos += 1
                while pos < length(bytes) && bytes[pos] == UInt8(' ')
                    pos += 1
                end
                metastart = pos
                lineend = findnext(bytes, pos, UInt8('\n'))
                metaend = findnext(bytes, pos, UInt8(':'), lineend)
                if bytes[metaend] != UInt8(':')
                    pos = lineend + 1
                    continue
                end
                pos = metaend + 1
                while pos < lineend && bytes[pos] == UInt8(' ')
                    pos += 1
                end
                valstart = pos
                valstop = lineend - 1
                if valstop >= valstart && bytes[valstop] == UInt8('\r')
                    valstop -= 1
                end
                pos = lineend + 1
                if isstrmatch(bytes, metastart, "mode:")
                    mode = if isstrmatch(bytes, valstart, "julia") && valstop == valstart + ncodeunits("julia") - 1
                        :julia
                    elseif isstrmatch(bytes, valstart, "help") && valstop == valstart + ncodeunits("help") - 1
                        :help
                    elseif all(>(0x5a), view(bytes, valstart:valstop))
                        Symbol(bytes[valstart:valstop])
                    else
                        Symbol(lowercase(String(bytes[valstart:valstop])))
                    end
                elseif isstrmatch(bytes, metastart, "time:")
                    timeend = min(valstop + 1, valstart + ncodeunits("0000-00-00 00:00:00"))
                    timestr = String(bytes[valstart:timeend-1]) # It would be nice to avoid the string, but oh well
                    timeval = tryparse(DateTime, timestr, REPL_DATE_FORMAT)
                    if !isnothing(timeval)
                        time = timeval
                    end
                end
            end
            if pos >= length(bytes)
                # Potentially incomplete entry; roll back to start
                pos = entrystart
                break
            elseif bytes[pos] == UInt8(' ')
                @warn S"Malformed history content: expected line to start with {success:'\\t'} at byte {emphasis:$(offset + pos - 1)} in \
                        {(underline=grey),link=$(Base.Filesystem.uripath(hist.path)):$(contractuser(hist.path))}, but found \
                        space ({error:' '}) instead. A text editor may have converted tabs to spaces in the \
                        history file." _id=:invalid_history_content_spc maxlog=1 _file=nothing _line=nothing
                continue
            elseif bytes[pos] != UInt8('\t')
                @warn S"Malformed history content: expected line to start with {success:'\\t'} at byte {emphasis:$(offset + pos - 1)} in \
                        {(underline=grey),link=$(Base.Filesystem.uripath(hist.path)):$(contractuser(hist.path))}, but found \
                        {error:$(sprint(show, Char(bytes[pos])))} instead" _id=:invalid_history_content maxlog=3 _file=nothing _line=nothing
                continue
            end
            contentstart = pos
            nlines = 0
            while true
                pos = findnext(bytes, pos, UInt8('\n'))
                nlines += 1
                if pos < length(bytes) && bytes[pos+1] == UInt8('\t')
                    pos += 1
                else
                    break
                end
            end
            contentend, pos = pos, contentstart
            has_trailing_nl = bytes[contentend] == UInt8('\n')
            content = Vector{UInt8}(undef, contentend - contentstart - nlines + !has_trailing_nl)
            bytescopied = 0
            while pos < contentend
                lineend = findnext(bytes, pos, UInt8('\n'))
                line_nl = bytes[lineend] == UInt8('\n')
                stop = lineend - line_nl
                # Drop the '\r' of a CRLF line ending, as `chomp` did in the
                # earlier line-based history reader.
                if line_nl && stop > pos && bytes[stop] == UInt8('\r')
                    stop -= 1
                end
                nbytes = stop - pos
                copyto!(content, bytescopied + 1, bytes, pos + 1, nbytes)
                bytescopied += nbytes
                if line_nl && lineend < contentend
                    # Newline between the lines of a multiline entry
                    bytescopied += 1
                    content[bytescopied] = UInt8('\n')
                end
                pos = lineend + 1
            end
            resize!(content, bytescopied)
            pos = contentend + 1
            entry = HistEntry(mode, time, String(content), histindex += 1)
            push!(records, entry)
        end
        seek(file, offset + pos - 1)
    finally
        unlock(hist)
    end
    hist
end

function Base.push!(hist::HistoryFile, entry::HistEntry)
    try
        lock(hist)
        update!(hist)
        entry = HistEntry(
            if all(islowercase, String(entry.mode))
                entry.mode
            else
                Symbol(lowercase(String(entry.mode)))
            end,
            round(entry.date, Dates.Second),
            entry.content,
            length(hist.records) + 1)
        push!(hist.records, entry)
        isopen(hist.file) || return hist
        content = IOBuffer()
        # If the file ends with an unterminated line (e.g. an entry that was cut
        # off), terminate that line first so the new entry starts on its own line.
        fsize = filesize(hist.file)
        if fsize > 0
            savedpos = position(hist.file)
            seek(hist.file, fsize - 1)
            lastbyte = read(hist.file, UInt8)
            seek(hist.file, savedpos)
            lastbyte == UInt8('\n') || write(content, '\n')
        end
        write(content, "# time: ",
              Dates.format(entry.date, REPL_DATE_FORMAT), "Z\n",
              "# mode: ", String(entry.mode), '\n')
        replace(content, entry.content, r"^"ms => "\t")
        write(content, '\n')
        # Short version:
        #
        # Libuv supports opening files with an atomic append flag,
        # and so if we pass the entire new entry to `uv_fs_write`
        # with an offset of `-1`, the OS will ensure that the write
        # is atomic. There are some caveats around this, but there's
        # no silver bullet.
        #
        # Long version:
        #
        # Normally, we would need to make sure we've got unique access to the file,
        # however because we opened it with `O_APPEND` the OS (as of POSIX.1-2017, and on:
        # Linux/FreeBSD/Darwin/Windows) guarantees that concurrent writes will not tear.
        #
        # This requires that a single `write` call be used to write the entire new entry.
        # This is not obvious, but if you look at `base/filesystem.jl` we can see that
        # the `unsafe_write` call below is turned into a `uv_fs_write` call.
        # Following this to `src/jl_uv.c` we can see this quickly turns into a `uv_fs_write`
        # call, which will produce a `uv__fs_write_all` call, and then calls `uv__fs_write`
        # in a loop until everything is written.
        #
        # This loop seems like it might allow writes to be interleaved, but since
        # we know that `nbufs = 1` and `off = -1` (from the parameters set in `unsafe_write`
        # and `jl_uv_write`), we can see that `uv__fs_write` will call the `write`
        # syscall directly, and so we get the `O_APPEND` semantics guaranteed by the OS.
        #
        # POSIX does mention that `write` may write less bytes than it is asked to,
        # but only when either:
        # 1. There is insufficient space on the device, or
        # 2. The size of the write exceeds `RLIMIT_FSIZE`, or
        # 3. The call is interrupted by a signal handler.
        #
        # Any of these would cause issues regardless.
        #
        # Over in Windows-land, `FILE_APPEND_DATA` has been around for a while (and is used
        # by libuv), and from reading `win/fs.c` we can see that a similar approach is taken
        # using `WriteFile` calls. Before Windows 10 (on NTFS), v10.0.14393 update atomicity
        # could be as small as 1 byte, but after that testing indicates that writes through
        # to 1MB are written in a single operation. Given that this is not an upper limit,
        # and it would be quite an extraordinary REPL entry, this seem safe enough.
        #
        # While in theory a split write may occur, in practice this seems exceptionally rare
        # (near non-existent), and the previous pidfile locking approach is no silver bullet
        # either, with its own set of "reasonable assumptions" like:
        # 1. PIDs not being rapidly recycled
        # 2. No process being able to delete and write a file faster than another
        #    process can do the same
        # 3. The PID number itself being written in one shot (see the above lack of
        #    formal guarantees around `write`, which also applies here)
        #
        # All in all, relying on kernel inode locking with `O_APPEND` and whole writes
        # seems like the sanest approach overall. Mutual exclusion isn't the priority
        # here, safe appending is.
        unsafe_write(hist.file, pointer(content.data), position(content) % UInt, Int64(-1))
    finally
        unlock(hist)
    end
    hist
end

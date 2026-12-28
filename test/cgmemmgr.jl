# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test

# Fill at least one cgmemmgr block
src = raw"""
for i in 1:100
    s = Symbol("f$i")
    f = eval(:($s(x) = @inline(cos(x + $i))))
    invokelatest(f, 1.0)
end
"""

# /proc/self/mem must be accessible so we can test SelfMemMapper
map_types = Sys.islinux() ? ["dual", "selfmem", "fallback"] : ["dual", "fallback"]
block_sizes = [s for s in [14, 16, 22] if s > log2(Sys.PAGESIZE)]

for block_size in block_sizes
    for map_type in map_types
        cmd = addenv(`$(Base.julia_cmd()) -e $src`,
                     "JULIA_CGMEMMGR_BLOCK_SIZE" => string(block_size),
                     "JULIA_CGMEMMGR_MAP_TYPE" => map_type)
        @test success(cmd)
    end
end

# If /proc/self/mem can no longer be written, the JIT must abort and not retry forever (#65798)
if Sys.islinux()
    unwritable = [
        # pwrite fails with EBADF
        raw"""open("/dev/null")""",
        # pwrite returns 0, because the process is gone (as in a forked child without its parent)
        raw"""let p = open(`cat`, "r+")
            # A new process still shares our memory until `exec` is done, so wait for its output
            println(p, "ready")
            readline(p)
            io = open("/proc/$(getpid(p))/mem", "r+")
            close(p)
            wait(p)
            io
        end"""
    ]
    for file in unwritable
        script = """
        ccall(:setrlimit, Cint, (Cint, Ref{NTuple{2, Culong}}), 4, (0, 0)) # RLIMIT_CORE
        file = $file
        """ * raw"""
        for name in readdir("/proc/self/fd")
            path = "/proc/self/fd/" * name
            if islink(path) && readlink(path) == "/proc/$(getpid())/mem"
                println("found")
                ccall(:dup2, Cint, (Cint, Cint), fd(file), parse(Cint, name))
            end
        end
        @eval f(x) = x + 1
        f(1.0)
        println("compiled")
        """
        cmd = addenv(`$(Base.julia_cmd()) --startup-file=no --compile=yes -e $script`,
                     "JULIA_CGMEMMGR_MAP_TYPE" => "selfmem")
        out, err = PipeBuffer(), PipeBuffer()
        p = run(pipeline(ignorestatus(cmd); stdout=out, stderr=err); wait=false)
        watchdog = Timer(_ -> kill(p, Base.SIGKILL), 120)
        wait(p)
        close(watchdog)
        @test p.termsignal == 6 # SIGABRT
        @test read(out, String) == "found\n"
        @test contains(read(err, String), "write_self_mem: ")
    end
end

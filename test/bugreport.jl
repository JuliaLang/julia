# This file is a part of Julia. License is MIT: https://julialang.org/license

# Smoke test for `--bug-report`. This is not part of `cmdlineargs`, as it installs the
# BugReporting package if that is not in the environment, which requires Internet access.
if Sys.islinux() && Sys.ARCH in (:i686, :x86_64) # rr is only available on these platforms
    mktempdir() do temp_trace_dir
        cmd = addenv(`$(Base.julia_cmd()) --bug-report=rr-local -e 'exit()'`,
                     "JULIA_RR_RECORD_ARGS" => "-n --nested=ignore",
                     "_RR_TRACE_DIR" => temp_trace_dir)
        out, err = IOBuffer(), IOBuffer()
        succeeded = success(pipeline(cmd; stdin=devnull, stdout=out, stderr=err))
        out, err = String(take!(out)), String(take!(err))
        # rr cannot read perf counters if running in containers or if the host's
        # perf_event_paranoid setting is too restrictive, allow it to fail in these cases
        allowed_failure = occursin("Unable to open performance counter", err) ||
                            occursin("perf_event_paranoid", err)
        @testset let cmd=cmd, stdout=out, stderr=err
            @test succeeded || allowed_failure
        end
    end
end

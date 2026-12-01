# Custom build: the default one, but keeping what the compiler prints (so
# without `--quiet`, which drops that if the build succeeds). It warns about
# the runtime-free callbacks that it refuses, as the executable has no compiler
# to say why when their `@cfunction` expressions are evaluated.
#
# Included in-process by `test/trim.jl`, so `JULIAC_PROJECT` and `depot_env`
# (defined there) are in scope. `ARGS[1]` is the output/bundle directory.
outdir = ARGS[1]
log = tempname()
cmd = `$(Base.julia_cmd()) --startup-file=no --history-file=no --project=$JULIAC_PROJECT -m JuliaC
       --output-exe runtimefreecallback --trim=safe --experimental $(@__DIR__) --bundle $outdir`
if !success(pipeline(addenv(cmd, "JULIA_DEPOT_PATH" => depot_env()); stdout=log, stderr=log))
    print(read(log, String))
    error("failed to build RuntimeFreeCallback")
end
mv(log, joinpath(outdir, "build.log"))

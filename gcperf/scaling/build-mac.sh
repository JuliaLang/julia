#!/bin/sh
# Build the Go and V8 versions of kernel.jl: goattr, k2.wasm and julia.mjs. Needs go, node and juliaup's 1.13.
set -eu
here=$(cd "$(dirname "$0")" && pwd)
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
cp "$here/kernel.go" "$tmp/main.go"
printf 'module kernel\n\ngo 1.26\n' > "$tmp/go.mod"
(cd "$tmp" && go build -o "$here/goattr" .)
git clone -q https://github.com/JuliaWASM/WasmCodegen.jl "$tmp/w"
git -C "$tmp/w" checkout -q 11757379da926406c22a9fe5c6b78c2e097b9190
JULIA_DEPOT_PATH="$tmp/depot" julia +1.13 --startup-file=no --project="$tmp/env" -e '
    using Pkg; Pkg.develop(path=ARGS[1])
    using WasmCodegen; include(joinpath(ARGS[2], "kernel.jl"))
    write(joinpath(ARGS[2], "k2.wasm"), WasmCodegen.compile([(setup, (Int, Int)), (op, ())]).bytes)
    cp(WasmCodegen.JS_HOST, joinpath(ARGS[2], "julia.mjs"); force=true)' "$tmp/w" "$here"

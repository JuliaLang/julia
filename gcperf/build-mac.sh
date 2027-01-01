#!/bin/bash
# Build the three runtimes on an Apple Silicon Mac, in worktrees beside each other.   usage: build-mac.sh
#
# GCPERF_TREES is the common prefix (default ~/repos/claude/gcperf-). About 8 GB and 15 minutes. Needs Xcode,
# rustup and network access to GitHub. The MMTk trees start as copies that share stock's disk blocks.
set -e
HERE=$(cd "$(dirname "$0")" && pwd); T=${GCPERF_TREES:-$HOME/repos/claude/gcperf-}; J=${JOBS:-8}
export LIBCLANG_PATH=$(xcode-select -p)/Toolchains/XcodeDefault.xctoolchain/usr/lib
export BINDGEN_EXTRA_CLANG_ARGS="-isysroot $(xcrun --show-sdk-path)"

if [ ! -d "${T}mmtk-core" ]; then
    git clone -q --filter=blob:none --no-checkout https://github.com/mmtk/mmtk-core.git "${T}mmtk-core"
    (cd "${T}mmtk-core" && git checkout -q 5025c5c6677ccfe6f15be58dab96032e7e78316b && git apply "$HERE/mmtk-core-trace.patch")
fi
for n in stock sticky cimmix; do
    [ -d "$T$n" ] && continue
    git -C "$HERE" worktree add -q --detach "$T$n" 18e63d1b21
    cd "$T$n" && git apply "$HERE/gc-trace.patch"
    echo "JULIA_PRECOMPILE=0" > Make.user
    if [ $n != stock ]; then
        [ $n = sticky ] && plan=StickyImmix || plan=ConcurrentImmix
        sed -i '' "s#^mmtk = { git = .*#mmtk = { path = \"${T}mmtk-core\" }#" src/gc-mmtk/mmtk_julia/Cargo.toml
        printf 'WITH_THIRD_PARTY_GC=mmtk\nMMTK_PLAN=%s\nMMTK_MOVING=0\nMMTK_BUILD=release\nUSE_BINARYBUILDER_MMTK_JULIA=0\n' $plan >> Make.user
        # dependencies and generated files, but nothing compiled for the other collector
        git -C "${T}stock" ls-files -o -i --exclude-standard --directory | grep -v '^src/\|^usr-staging\|^Make.user' | while read -r f; do
            f=${f%/}; mkdir -p "$(dirname "$f")"; [ -e "$f" ] || cp -cpR "${T}stock/$f" "$f"
        done
        rm -f usr/lib/julia/*.dylib usr/lib/julia/*.a
    fi
done
for n in stock sticky cimmix; do (cd "$T$n" && make -j"$J" > "$T$n-build.log" 2>&1) || { echo "$n failed: see $T$n-build.log"; exit 1; }; done
cd "$HERE"
clang -O2 -Wall -dynamiclib -o libprobe.dylib probe.c
clang -O2 -Wall -o loadgen loadgen.c
[ -d .venv ] || { python3 -m venv .venv && .venv/bin/pip -q install numpy; }
.venv/bin/python test_mmu.py | tail -1

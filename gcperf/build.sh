#!/bin/bash
# Finish the benchmark trees once `make` has completed in each of them.
# usage: build.sh [stock]   (CPUS and JOBS override the CPU pin and make parallelism)
#
# Applies gc-trace.patch where it is not applied yet, rebuilds only the runtime, and makes the
# stock-pre arm: a hard-linked copy of stock's usr/ with one library built without
# JuliaLang/julia#65852. Both stock arms therefore share one system image.
set -e
export TMPDIR=$HOME/tmpbuild LIBCLANG_PATH=/usr/lib/llvm-18/lib
HERE=$(cd "$(dirname "$0")" && pwd); T=$HOME/repos/julia/gcperf
RUN="nice -n 10 numactl --physcpubind=${CPUS:-32-39} --membind=1"
[ "$1" = stock ] || for n in sticky cimmix; do (
    cd $T-$n
    git checkout -q -- src && git apply $HERE/gc-trace.patch
    # instrumented mmtk-core: 5025c5c with mmtk-core-trace.patch
    sed -i "s#^mmtk = { git = .*#mmtk = { path = \"$T-mmtk-core\" }#" src/gc-mmtk/mmtk_julia/Cargo.toml
    touch src/gc-mmtk/mmtk_julia/src/lib.rs
    $RUN make -j${JOBS:-4} -C src/gc-mmtk compile-mmtk_julia > $T-$n-src.log 2>&1
    $RUN make -j${JOBS:-4} release -C src >> $T-$n-src.log 2>&1
) & done; wait
cd $T-stock
git checkout -q -- src && git apply $HERE/gc-trace.patch
$RUN make -j${JOBS:-4} release -C src > $T-stock-src.log 2>&1
rm -rf usr-post usr-pre65852
cp -al usr usr-pre65852
cp src/gc-stock.c gc-stock.c.keep
python3 -I - <<'PY'
new = """        uint64_t max_target_allocs = freed_diff +
            overallocation(before_free_heap_size, before_free_heap_size, user_max);
"""
old = """        uint64_t max_target_allocs = overallocation(before_free_heap_size, heap_size, user_max);
"""
s = open("src/gc-stock.c").read()
assert s.count(new) == 1
open("src/gc-stock.c", "w").write(s.replace(new, old))
PY
$RUN make -j${JOBS:-4} release -C src >> $T-stock-src.log 2>&1
for l in usr/lib/libjulia-internal.so*; do [ -L $l ] || { rm -f usr-pre65852/lib/$(basename $l); cp -p $l usr-pre65852/lib/; }; done
mv gc-stock.c.keep src/gc-stock.c
touch src/gc-stock.c
$RUN make -j${JOBS:-4} release -C src >> $T-stock-src.log 2>&1
md5sum usr/lib/libjulia-internal.so.*.*.* usr-pre65852/lib/libjulia-internal.so.*.*.*

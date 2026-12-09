# LoongArch64 (Linux)

Julia has experimental support for 64-bit LoongArch (LoongArch64) processors
running Linux. This file provides general guidelines for compilation.

A list of [known issues](https://github.com/JuliaLang/julia/labels/system:loongarch)
for LoongArch is available. If you encounter difficulties, please create an issue
including the output from `cat /proc/cpuinfo`.

## Compiling Julia

By default, Julia builds with `MARCH=loongarch64` and `MTUNE=loongarch64` on
LoongArch64. You can override `MARCH` or `MTUNE` (for example, `la464`, `la664`,
or `native`) and `JULIA_CPU_TARGET` in `Make.user` to target a specific
microarchitecture.

To build Julia from source without BinaryBuilder prebuilt dependencies:
```
make USE_BINARYBUILDER=0 -j$(nproc)
```

#!/bin/sh
# This file is a part of Julia. License is MIT: https://julialang.org/license

# Download a Rust toolchain (rustc, cargo and the standard library) on Linux or macOS, for
# dependencies built from source with cargo, and point CARGO and RUSTC at it in Make.user.
# The version is the one that MMTk pins in src/gc-mmtk/mmtk_julia/rust-toolchain.
set -e # stop on failure
mkdir -p "$(dirname "$0")"/../deps/scratch
cd "$(dirname "$0")"/../deps/scratch

RUST_VERSION=1.92.0

# listed at https://static.rust-lang.org/dist/<component>-$RUST_VERSION-<target>.tar.xz.sha256
PLATFORM="$(uname)-$(uname -m)"
case $PLATFORM in
  Darwin-arm64)
    TARGET=aarch64-apple-darwin
    SHA256_RUSTC=15dee753c9217dff4cf45d734b29dc13ce6017d8a55fe34eed75022b39a63ff0
    SHA256_CARGO=bce6e7def37240c5a63115828017a9fc0ebcb31e64115382f5943b62b71aa34a
    SHA256_STD=ea619984fcb8e24b05dbd568d599b8e10d904435ab458dfba6469e03e0fd69aa;;
  Darwin-x86_64)
    TARGET=x86_64-apple-darwin
    SHA256_RUSTC=0facbd5d2742c8e97c53d59c9b5b81db6088cfc285d9ecb99523a50d6765fc5c
    SHA256_CARGO=b033a7c33aba8af947c9d0ab2785f9696347cded228ffe731897f1c627466262
    SHA256_STD=6ce143bf9e83c71e200f4180e8774ab22c8c8c2351c88484b13ff13be82c8d57;;
  Linux-x86_64)
    TARGET=x86_64-unknown-linux-gnu
    SHA256_RUSTC=78b2dd9c6b1fcd2621fa81c611cf5e2d6950690775038b585c64f364422886e0
    SHA256_CARGO=e5e12be2c7126a7036c8adf573078a28b92611f5767cc9bd0a6f7c83081df103
    SHA256_STD=5f106805ed86ebf8df287039e53a45cf974391ef4d088c2760776b05b8e48b5d;;
  Linux-aarch64)
    TARGET=aarch64-unknown-linux-gnu
    SHA256_RUSTC=7c8706fad4c038b5eacab0092e15db54d2b365d5f3323ca046fe987f814e7826
    SHA256_CARGO=cb2ce6be6411b986e25c71ad8a813f9dfbe3461738136fd684e3644f8dd75df4
    SHA256_STD=ce2ab42c09d633b0a8b4b65a297c700ae0fad47aae890f75894782f95be7e36d;;
  *)
    echo "This script only supports Mac and Linux, both for x86_64 and aarch64." >&2
    echo "For other platforms, get Rust from https://rustup.rs or your package manager." >&2
    exit 1;;
esac

case $(uname) in
  Darwin) SHA256SUM="shasum -a 256";;
  *) SHA256SUM=sha256sum;;
esac

PREFIX=$PWD/rust-$RUST_VERSION-$TARGET
rm -rf "$PREFIX"
for c in rustc:$SHA256_RUSTC cargo:$SHA256_CARGO rust-std:$SHA256_STD; do
    FULLNAME=${c%%:*}-$RUST_VERSION-$TARGET
    ../tools/jldownload https://static.rust-lang.org/dist/$FULLNAME.tar.xz
    echo "${c#*:}  $FULLNAME.tar.xz" | $SHA256SUM -c -
    rm -rf $FULLNAME
    tar -xJf $FULLNAME.tar.xz
    ./$FULLNAME/install.sh --prefix="$PREFIX" --disable-ldconfig > /dev/null
    rm -rf $FULLNAME
done

echo "CARGO = $PREFIX/bin/cargo" >> ../../Make.user
echo "RUSTC = $PREFIX/bin/rustc" >> ../../Make.user

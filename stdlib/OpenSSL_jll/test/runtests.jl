# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test, Libdl, OpenSSL_jll

@testset "OpenSSL_jll" begin
    major = ccall((:OPENSSL_version_major, libcrypto), Cuint, ())
    minor = ccall((:OPENSSL_version_minor, libcrypto), Cuint, ())
    patch = ccall((:OPENSSL_version_patch, libcrypto), Cuint, ())
    @test VersionNumber(major, minor, patch) == v"3.5.10"

    # Preserve the JLLWrappers path compatibility accessors used by packages.
    @test OpenSSL_jll.get_libcrypto_path() == OpenSSL_jll.libcrypto_path
    @test OpenSSL_jll.get_libssl_path() == OpenSSL_jll.libssl_path
end

# This file is a part of Julia. License is MIT: https://julialang.org/license

# Documenter's pages load stylesheets, scripts and fonts from cdnjs.cloudflare.com. The manual that
# comes with Julia should not need a network (JuliaLang/julia#19354), so put these files into it.
# Remove this once Documenter has an option for that (JuliaDocs/Documenter.jl#2159).
module CDNJS

using Downloads: Downloads
using SHA: sha512

const URL = "https://cdnjs.cloudflare.com/ajax/libs/"
const CACHE = joinpath(@__DIR__, "..", "deps", "srccache", "cdnjs")
const LICENSES = joinpath(@__DIR__, "cdnjs-LICENSE.txt")
# The files with their checksums, written by `make -C doc html cdnjs=fix`
const LIST = joinpath(@__DIR__, "..", "deps", "checksums", "cdnjs")

# The themes name "Lato Medium", but not "Lato". Each weight of JuliaMono has 1 MB, so keep only
# Regular and Bold, which browsers then use for the others too.
const OMITTED_FONTS = r"font-family:Lato;|font-family:JuliaMono;font-weight:(?!400|700)"

slashes(path) = replace(path, '\\' => '/')

checksum(file) = bytes2hex(open(sha512, file))
checksums() = Dict(rsplit(line, "/sha512/"; limit = 2) for line in eachline(LIST))

function cached(path)
    file = joinpath(CACHE, path)
    if !isfile(file)
        mkpath(dirname(file))
        retry(Downloads.download; delays = (1, 5, 15))(URL * path, file)
    end
    if get(checksums(), path, nothing) ∉ (nothing, checksum(file))
        error("Wrong checksum, delete $(normpath(file)) to download it again")
    end
    return file
end

# Without the omitted fonts, and without the fallbacks for browsers that do not know WOFF2
function stylesheet(path)
    css = replace(read(cached(path), String),
        r"@font-face\{[^}]*\}" => rule -> occursin(OMITTED_FONTS, rule) ? "" : rule)
    return replace(css, r",url\([^)]*\) format\(\"(?:woff|truetype)\"\)" => "")
end

files_below(dir, extension) = [joinpath(root, file) for (root, _, files) in walkdir(dir)
                                                    for file in files if endswith(file, extension)]

# What a browser gets from the network to show the manual, unlike the links that a reader follows
function remote_references(html)
    assets = joinpath(html, "assets")
    refs = Set{String}()
    scan(files, regex) = for file in files, m in eachmatch(regex, read(file, String))
        push!(refs, m[1])
    end
    scan(files_below(html, ".html"),
        r"<(?!a\s|link rel=\"canonical\")[^<>]*\s(?:src|href)=\"((?:https?:)?//[^\"]+)")
    scan(filter(endswith(".js"), readdir(assets; join = true)),
        r"[\"'`]((?:https?:)?//[^\"'`\s]+)[\"'`]")
    scan(files_below(assets, ".css"),
        r"(?:url\(|@import)\s*[\"']?((?:https?:)?//[^\"')]+)")
    return refs
end

check_none(refs) = isempty(refs) || error("""
    The manual that comes with Julia would load these files from the network:
      $(join(refs, "\n  "))
    After an update of Documenter, `make -C doc html cdnjs=fix` updates deps/checksums/cdnjs,
    the list of files from cdnjs.cloudflare.com that the manual contains.""")

# With `deploy`, only check that the list is up to date. The manual that is deployed stays as it is,
# but pull requests do not build the other one.
function bundle(html; deploy, fix)
    refs = remote_references(html)
    deploy && filter!(!startswith("https://www.googletagmanager.com/"), refs)
    check_none(filter(!startswith(URL), refs))
    # The configuration of require.js has paths without an extension
    files = Set(endswith(ref, r"\.(?:css|js)") ? ref : ref * ".js" for ref in chopprefix.(refs, URL))
    if fix
        for css in filter(endswith(".css"), files), m in eachmatch(r"url\(\"?([^)\"]+)", stylesheet(css))
            push!(files, slashes(normpath(dirname(css), m[1])))
        end
        write(LIST, join(sort!(["$file/sha512/$(checksum(cached(file)))\n" for file in files])))
    end
    list = keys(checksums())
    check_none(setdiff(files, list))
    for library in unique(first.(split.(list, '/')))
        occursin(library, read(LICENSES, String)) || error("doc/cdnjs-LICENSE.txt does not mention $library")
    end
    deploy && return

    target = mkpath(joinpath(html, "assets", "cdnjs"))
    write(joinpath(target, "LICENSE.txt"), read(LICENSES))
    for file in list
        mkpath(dirname(joinpath(target, file)))
        write(joinpath(target, file), endswith(file, ".css") ? stylesheet(file) : read(cached(file)))
    end
    for page in files_below(html, ".html")
        prefix = slashes(relpath(target, dirname(page)))
        write(page, replace(read(page, String), "\"$URL" => "\"$prefix/"))
    end
    # The script of the search worker has no address to which a path could be relative, so insert the
    # library that it loads. The paths of require.js are relative to the directory of documenter.js.
    js = joinpath(html, "assets", "documenter.js")
    str = replace(read(js, String), r"importScripts\(\s*\"https://cdnjs[^\"]*\",?\s*\);" =>
        call -> read(cached(match(r"/libs/([^\"]*)", call)[1]), String))
    write(js, replace(str, "'$URL" => "'cdnjs/"))
    check_none(remote_references(html))
end

end

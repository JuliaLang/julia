// This file is a part of Julia. License is MIT: https://julialang.org/license

// This file defines an RPATH-style relative path loader for all platforms
#include "loader.h"

#ifdef __cplusplus
extern "C" {
#endif

/* Bring in definitions of symbols exported from libjulia. */
#include "jl_exports.h"

/* Bring in helper functions for windows without libgcc. */
#ifdef _OS_WINDOWS_
#include "loader_win_utils.c"

#include <fileapi.h>
static int win_file_exists(wchar_t* wpath) {
  return GetFileAttributesW(wpath) == INVALID_FILE_ATTRIBUTES ? 0 : 1;
}
#endif

// Save DEP_LIBS to a variable that is explicitly sized for expansion
static char dep_libs[1024] = "\0" DEP_LIBS;

JL_DLLEXPORT void jl_loader_print_stderr(const char * msg)
{
    fputs(msg, stderr);
}
// I use three arguments a lot.
void jl_loader_print_stderr3(const char * msg1, const char * msg2, const char * msg3)
{
    jl_loader_print_stderr(msg1);
    jl_loader_print_stderr(msg2);
    jl_loader_print_stderr(msg3);
}

/* Wrapper around dlopen(), with extra relative pathing thrown in*/
/* If err, then loads the library successfully or panics.
 * If !err, then loads the library or returns null if the file does not exist,
 * or panics if opening failed for any other reason. */
/* Currently the only use of this function with !err is in opening libjulia-codegen,
 * which the user can delete to save space if generating new code is not necessary.
 * However, if it exists and cannot be loaded, that's a problem. So, we alert the user
 * and abort the process. */
/* If allow_basename, then any library already loaded with the same basename is treated
 * as a duplicate and a handle to the loaded library is returned. Otherwise already-loaded
 * libraries are detected by full filepath / inode. */
/* If own_symbols, the library prefers its own symbol definitions over the process's
 * (RTLD_DEEPBIND): such a plugin may carry private copies of runtime components, up to
 * and including a complete second julia runtime in the case of a standalone frontend
 * library. The sanitizer runtimes reject RTLD_DEEPBIND, so it is not used under them:
 * when the loader is built with one, or the process has one (a host program that embeds
 * julia), as the runtime decides for dlopen (jl_use_rtld_deepbind, with
 * JULIA_USE_RTLD_DEEPBIND and JULIA_ASAN_COMPAT). */
#if !defined(_OS_WINDOWS_)
static int own_symbols_dlopen_flags(void)
{
#if defined(RTLD_DEEPBIND) && !defined(_COMPILER_ASAN_ENABLED_) && !defined(_COMPILER_TSAN_ENABLED_) && !defined(_COMPILER_MSAN_ENABLED_)
    const char *env = getenv("JULIA_USE_RTLD_DEEPBIND");
    if (env != NULL && env[0] != '\0')
        return strcmp(env, "0") != 0 ? RTLD_DEEPBIND : 0;
    env = getenv("JULIA_ASAN_COMPAT");
    if (env != NULL && env[0] != '\0')
        return strcmp(env, "0") != 0 ? 0 : RTLD_DEEPBIND;
    return dlsym(RTLD_DEFAULT, "__asan_init") != NULL ? 0 : RTLD_DEEPBIND;
#else
    return 0;
#endif
}
#endif
static void *load_library(const char * rel_path, const char * src_dir, int allow_basename, int err, int own_symbols) {
    void * handle = NULL;
    if (allow_basename) {
        // See if a handle is already open to the basename
        const char *basename = rel_path + strlen(rel_path);
        while (basename-- > rel_path)
            if (*basename == PATHSEPSTRING[0] || *basename == '/')
                break;
        basename++;
#if defined(_OS_WINDOWS_)
        if ((handle = GetModuleHandleA(basename)))
            return handle;
        SetLastError(0);
#else
        // if err == 0 the library is optional, so don't allow global lookups to see it
        if ((handle = dlopen(basename, RTLD_NOLOAD | RTLD_NOW | (err ? RTLD_GLOBAL : RTLD_LOCAL) |
                             (own_symbols ? own_symbols_dlopen_flags() : 0))))
            return handle;
        (void) dlerror();
#endif
    }

    char path[2*JL_PATH_MAX + 1] = {0};
    strncat(path, src_dir, sizeof(path) - 1);
    strncat(path, PATHSEPSTRING, sizeof(path) - 1);
    strncat(path, rel_path, sizeof(path) - 1);

#if defined(_OS_WINDOWS_)
#define PATH_EXISTS() win_file_exists(wpath)
    wchar_t *wpath = utf8_to_wchar(path);
    if (!wpath) {
        jl_loader_print_stderr3("ERROR: Unable to convert path ", path, " to wide string!\n");
        exit(1);
    }
    handle = (void *)LoadLibraryExW(wpath, NULL, LOAD_WITH_ALTERED_SEARCH_PATH);
#else
#define PATH_EXISTS() !access(path, F_OK)
    handle = dlopen(path, RTLD_NOW | (err ? RTLD_GLOBAL : RTLD_LOCAL) | (own_symbols ? own_symbols_dlopen_flags() : 0));
#endif
    if (handle != NULL) {
#if defined(_OS_WINDOWS_)
        free(wpath);
#endif
    }
    else {
        if (!err && !PATH_EXISTS()) {
#if defined(_OS_WINDOWS_)
            SetLastError(0);
            free(wpath);
#else
            (void) dlerror();
#endif
            return NULL;
        }
#if defined(_OS_WINDOWS_)
        free(wpath);
#endif
#undef PATH_EXISTS
        jl_loader_print_stderr3("ERROR: Unable to load dependent library ", path, "\n");
#if defined(_OS_WINDOWS_)
        LPWSTR wmsg = TEXT("");
        FormatMessageW(FORMAT_MESSAGE_ALLOCATE_BUFFER |
                       FORMAT_MESSAGE_FROM_SYSTEM |
                       FORMAT_MESSAGE_IGNORE_INSERTS |
                       FORMAT_MESSAGE_MAX_WIDTH_MASK,
                       NULL, GetLastError(),
                       MAKELANGID(LANG_ENGLISH, SUBLANG_ENGLISH_US),
                       (LPWSTR)&wmsg, 0, NULL);
        char *errmsg = wchar_to_utf8(wmsg);
        jl_loader_print_stderr3("Message:", errmsg, "\n");
        free(errmsg);
#else
        char *dlerr = dlerror();
        if (dlerr != NULL) {
            jl_loader_print_stderr3("Message:", dlerr, "\n");
        }
#endif
        exit(1);
    }
    return handle;
}

// case-insensitive strcmp
static int istrcmp(const char *val, const char *token) {
    for (; *token; val++, token++) {
        char c = *val;
        if (c >= 'A' && c <= 'Z')
            c += 'a' - 'A';
        if (c != *token)
            return 0;
    }
    return *val == '\0';
}

// intended to match Base.get_bool_env
static int env_var_bool(const char *name, int *value) {
#if defined(_OS_WINDOWS_)
    char val[8];
    DWORD val_len = GetEnvironmentVariableA(name, val, sizeof(val));
    if (val_len == 0 || val_len >= sizeof(val)) /* unset, or too long to be a token */
        return 0;
#else
    const char *val = getenv(name);
    if (val == NULL)
        return 0;
#endif
    if (istrcmp(val, "t") || istrcmp(val, "true") || istrcmp(val, "y") || istrcmp(val, "yes") || istrcmp(val, "1")) {
        *value = 1;
        return 1;
    }
    if (istrcmp(val, "f") || istrcmp(val, "false") || istrcmp(val, "n") || istrcmp(val, "no") || istrcmp(val, "0")) {
        *value = 0;
        return 1;
    }
    return 0;
}

static void * lookup_symbol(const void * lib_handle, const char * symbol_name) {
#ifdef _OS_WINDOWS_
    void *sym = GetProcAddress((HMODULE) lib_handle, symbol_name);
    SetLastError(0); // clear error, if any
    return sym;
#else
    void *sym = dlsym((void *)lib_handle, symbol_name);
    if (sym == NULL)
        (void) dlerror(); // clear dlerror
    return sym;
#endif
}

#if defined(_OS_WINDOWS_)
static char *win32_formatmessage(DWORD code) {
    const DWORD flags = FORMAT_MESSAGE_ALLOCATE_BUFFER |
                        FORMAT_MESSAGE_FROM_SYSTEM |
                        FORMAT_MESSAGE_IGNORE_INSERTS |
                        FORMAT_MESSAGE_MAX_WIDTH_MASK;
    LPWSTR errmsg = NULL;
    // Prefer the English message, but fall back to the default language
    // search order if that is not available (see src/dlload.c).
    DWORD res = FormatMessageW(flags, NULL, code,
                               MAKELANGID(LANG_ENGLISH, SUBLANG_ENGLISH_US),
                               (LPWSTR)&errmsg, 0, NULL);
    if (!res)
        res = FormatMessageW(flags, NULL, code, 0, (LPWSTR)&errmsg, 0, NULL);
    if (!res) {
        // No message is available: report the numeric code instead
        // (there is no snprintf in the loader, so let FormatMessage format it).
        DWORD_PTR args[] = { code };
        res = FormatMessageW(FORMAT_MESSAGE_ALLOCATE_BUFFER |
                             FORMAT_MESSAGE_FROM_STRING |
                             FORMAT_MESSAGE_ARGUMENT_ARRAY,
                             L"Windows error code %1!lu!", 0, 0,
                             (LPWSTR)&errmsg, 0, (va_list*)args);
    }
    char *utf8msg = wchar_to_utf8(res ? errmsg : L"unknown error");
    LocalFree(errmsg);
    return utf8msg;
}
#endif

// Find the location of libjulia.
char *lib_dir = NULL;
JL_DLLEXPORT const char * jl_get_libdir()
{
    // Reuse the path if this is not the first call.
    if (lib_dir) {
        return lib_dir;
    }
#if defined(_OS_WINDOWS_)
    // On Windows, we use GetModuleFileNameW
    HMODULE libjulia = NULL;

    // Get a handle to libjulia
    if (!GetModuleHandleExW(GET_MODULE_HANDLE_EX_FLAG_FROM_ADDRESS | GET_MODULE_HANDLE_EX_FLAG_UNCHANGED_REFCOUNT,
                            (LPCWSTR)jl_get_libdir, &libjulia)) {
        DWORD err = GetLastError();
        jl_loader_print_stderr3("ERROR: could not locate library \"", LIBJULIA_NAME, "\"\n");

        char *msg = win32_formatmessage(err);
        jl_loader_print_stderr(msg);
        free(msg);
        exit(1);
    }

    wchar_t *libjulia_path = (wchar_t*)malloc(32768 * sizeof(wchar_t)); // max long path length
    if (!GetModuleFileNameW(libjulia, libjulia_path, 32768)) {
        jl_loader_print_stderr("ERROR: GetModuleFileName() failed\n");
        exit(1);
    }
    lib_dir = wchar_to_utf8(libjulia_path);
    if (!lib_dir) {
        jl_loader_print_stderr("ERROR: Unable to convert julia path to UTF-8\n");
        exit(1);
    }
    free(libjulia_path);
#else
    // On all other platforms, use dladdr()
    Dl_info info;
    if (!dladdr(&jl_get_libdir, &info)) {
        jl_loader_print_stderr("ERROR: Unable to dladdr(&jl_get_libdir)!\n");
        char *dlerr = dlerror();
        if (dlerr != NULL) {
            jl_loader_print_stderr3("Message:", dlerr, "\n");
        }
        exit(1);
    }
    lib_dir = strdup(info.dli_fname);
#endif
    // Finally, convert to dirname
    const char * new_dir = dirname(lib_dir);
    if (new_dir != lib_dir) {
        // On some platforms, dirname() mutates.  On others, it does not.
        memcpy(lib_dir, new_dir, strlen(new_dir)+1);
    }
    return lib_dir;
}

// On Linux, it can happen that the system has a newer libstdc++ than the one we ship,
// which can break loading of some system libraries: <https://github.com/JuliaLang/julia/issues/34276>.
// As a fix, on linux we probe the system libstdc++ to see if it is newer, and then load it if it is.
// Otherwise, we load the bundled one. This improves compatibility with third party dynamic libs that
// may depend on symbols exported by the system libstdc++.
#ifdef _OS_LINUX_
#ifndef GLIBCXX_LEAST_VERSION_SYMBOL
#warning GLIBCXX_LEAST_VERSION_SYMBOL should always be defined in the makefile.
#define GLIBCXX_LEAST_VERSION_SYMBOL "GLIBCXX_a.b.c" /* Appease the linter */
#endif

#include <link.h>
#include <sys/wait.h>

// Return the path to the libstdcxx to load.
// If the path is found, return it.
// Otherwise, return NULL.
// The path returned must be freed.
static const char *libstdcxxprobe(void)
{
    void *handle = dlopen("libstdc++.so.6\0*", RTLD_LAZY | RTLD_LOCAL | RTLD_NOLOAD);
    if (handle != NULL)
        return NULL; // libstdc++ already loaded - nothing we can do

    return jl_loader_probe_system_library("libstdc++.so.6", GLIBCXX_LEAST_VERSION_SYMBOL);
}
#endif

void *libjulia_internal = NULL;
void *libjulia_codegen = NULL;
void *libjulia_frontend = NULL;
__attribute__((constructor)) void jl_load_libjulia_internal(void) {
#if defined(_OS_LINUX_)
    // Julia uses `sigwait()` to handle signals, and all threads are required
    // to mask the corresponding handlers so that the signals can be waited on.
    // Here, we setup that masking early, so that it is inherited by any threads
    // spawned (e.g. by constructors) when loading deps of libjulia-internal.

    sigset_t all_signals, prev_mask;
    sigfillset(&all_signals);
    pthread_sigmask(SIG_BLOCK, &all_signals, &prev_mask);
#endif

    // Only initialize this once
    if (libjulia_internal != NULL) {
        return;
    }

    // Introspect to find our own path
    const char *lib_dir = jl_get_libdir();

    // Pre-load libraries that libjulia-internal needs.
    char *curr_dep = &dep_libs[1];

    // We keep track of "special" libraries names (ones whose name is prefixed with `@`)
    // which are libraries that we want to load in some special, custom way.
    // The current list is:
    //   libstdc++
    //   libjulia-internal
    //   libjulia-codegen
    //   libjulia-frontend
    const int NUM_SPECIAL_LIBRARIES = 4;
    int special_idx = 0;
    while (1) {
        // try to find next colon character; if we can't, break out
        char * colon = strchr(curr_dep, ':');
        if (colon == NULL)
            break;

        // If this library name starts with `@`, don't open it here (but mark it as special)
        if (curr_dep[0] == '@') {
            special_idx += 1;
            if (special_idx > NUM_SPECIAL_LIBRARIES) {
                jl_loader_print_stderr("ERROR: Too many special library names specified, check LOADER_BUILD_DEP_LIBS and friends!\n");
                exit(1);
            }
        }

        // Skip to next dep
        curr_dep = colon + 1;
    }

    // Assert that we have exactly the right number of special library names
    if (special_idx != NUM_SPECIAL_LIBRARIES) {
        jl_loader_print_stderr("ERROR: Too few special library names specified, check LOADER_BUILD_DEP_LIBS and friends!\n");
        exit(1);
    }

    // Now that we've asserted that we have the right number of special
    // libraries, actually run a loop over the deps loading them in-order.
    // If it's a special library, we do slightly different things, especially
    // for libstdc++, where we actually probe for a system libstdc++ and
    // load that if it's newer.
    special_idx = 0;
    curr_dep = &dep_libs[1];
    while (1) {
        // try to find next colon character; if we can't, break out
        char * colon = strchr(curr_dep, ':');
        if (colon == NULL)
            break;

        // Chop the string at the colon so it's a valid-ending-string
        *colon = '\0';

        // If this library name starts with `@`, it's a special library
        // and requires special handling:
        if (curr_dep[0] == '@') {
            // Skip the `@` for future function calls.
            curr_dep += 1;

            // First special library to be loaded is `libstdc++`; perform probing here.
            if (special_idx == 0) {
#if defined(_OS_LINUX_)
                int do_probe = 1;
                int probe_successful = 0;

                // Check to see if the user has disabled libstdc++ probing
                env_var_bool("JULIA_PROBE_LIBSTDCXX", &do_probe);
                if (do_probe) {
                    const char *cxxpath = libstdcxxprobe();
                    if (cxxpath) {
                        void *cxx_handle = dlopen(cxxpath, RTLD_LAZY);
                        if (cxx_handle == NULL) {
                            const char *dlr = dlerror();
                            // The probed library turned out not to be loadable
                            // after all; fall back to our bundled libstdc++.
                            jl_loader_print_stderr("WARNING: Unable to load probed system libstdc++:\n");
                            jl_loader_print_stderr3("Message: ", dlr ? dlr : "unknown error", "\n");
                        }
                        else {
                            probe_successful = 1;
                        }
                        free((void *)cxxpath);
                    }
                }
                // If the probe rejected the system libstdc++ (or didn't find one!)
                // just load our bundled libstdc++ as identified by curr_dep;
                if (!probe_successful) {
# ifdef RT_STATIC_LIBSTDCXX
                    // If we have a statically-linked libstdc++, it is ok for
                    // this to fail.
                    load_library(curr_dep, lib_dir, /* allow_basename */ 1, /* err */ 0, /* own_symbols */ 0);
# else
                    load_library(curr_dep, lib_dir, /* allow_basename */ 1, /* err */ 1, /* own_symbols */ 0);
# endif
                }
#endif
            } else if (special_idx == 1) {
                // This special library is `libjulia-internal`
                libjulia_internal = load_library(curr_dep, lib_dir, /* allow_basename */ 0, /* err */ 1, /* own_symbols */ 0);
            } else if (special_idx == 2) {
                // This special library is `libjulia-codegen`
                int load_codegen = 1;
                env_var_bool("JULIA_LOAD_CODEGEN_LIB", &load_codegen);
                if (load_codegen)
                    libjulia_codegen = load_library(curr_dep, lib_dir, /* allow_basename */ 0, /* err */ 0, /* own_symbols */ 0);
            } else if (special_idx == 3) {
                // This special library is `libjulia-frontend`
                libjulia_frontend = load_library(curr_dep, lib_dir, /* allow_basename */ 0, /* err */ 0, /* own_symbols */ 1);
            }
            special_idx++;
        } else {
            // Otherwise, just load it as "normal"
            load_library(curr_dep, lib_dir, /* allow_basename */ 1, /* err */ 1, /* own_symbols */ 0);
        }

        // Skip ahead to next dependency
        curr_dep = colon + 1;
    }

    const char * const * codegen_func_names;
    const char *codegen_liberr;
    if (libjulia_codegen == NULL) {
        // if codegen is not available, use fallback implementation in libjulia-internal
        libjulia_codegen = libjulia_internal;
        codegen_func_names = jl_codegen_fallback_func_names;
        codegen_liberr = " from libjulia-internal\n";
    }
    else {
        codegen_func_names = jl_codegen_exported_func_names;
        codegen_liberr = " from libjulia-codegen\n";
    }

    const char * const * frontend_func_names;
    const char *frontend_liberr;
    if (libjulia_frontend == NULL) {
        // if the frontend is not available, use fallback implementation in libjulia-internal
        libjulia_frontend = libjulia_internal;
        frontend_func_names = jl_frontend_fallback_func_names;
        frontend_liberr = " from libjulia-internal\n";
    }
    else {
        frontend_func_names = jl_frontend_exported_func_names;
        frontend_liberr = " from libjulia-frontend\n";
    }

    // Once we have libjulia-internal loaded, re-export its symbols:
    for (unsigned int symbol_idx=0; jl_runtime_exported_func_names[symbol_idx] != NULL; ++symbol_idx) {
        void *addr = lookup_symbol(libjulia_internal, jl_runtime_exported_func_names[symbol_idx]);
        if (addr == NULL) {
            jl_loader_print_stderr3("ERROR: Unable to load ", jl_runtime_exported_func_names[symbol_idx], " from libjulia-internal\n");
            exit(1);
        }
        (*jl_runtime_exported_func_addrs[symbol_idx]) = addr;
    }
    // jl_options must be initialized very early, in case an embedder sets some
    // values there before calling jl_init
    ((void (*)(void))jl_init_options_addr)();

    for (unsigned int symbol_idx=0; codegen_func_names[symbol_idx] != NULL; ++symbol_idx) {
        void *addr = lookup_symbol(libjulia_codegen, codegen_func_names[symbol_idx]);
        if (addr == NULL) {
            jl_loader_print_stderr3("ERROR: Unable to load ", codegen_func_names[symbol_idx], codegen_liberr);
            exit(1);
        }
        (*jl_codegen_exported_func_addrs[symbol_idx]) = addr;
    }
    unsigned int frontend_func_count = 0;
    while (frontend_func_names[frontend_func_count] != NULL)
        frontend_func_count++;
    for (unsigned int symbol_idx=0; frontend_func_names[symbol_idx] != NULL; ++symbol_idx) {
        void *addr = lookup_symbol(libjulia_frontend, frontend_func_names[symbol_idx]);
        if (addr == NULL && symbol_idx >= frontend_func_count - jl_frontend_optional_func_count) {
            // an optional entry point that this frontend does not provide
            addr = lookup_symbol(libjulia_internal, jl_frontend_fallback_func_names[symbol_idx]);
        }
        if (addr == NULL) {
            jl_loader_print_stderr3("ERROR: Unable to load ", frontend_func_names[symbol_idx], frontend_liberr);
            exit(1);
        }
        (*jl_frontend_exported_func_addrs[symbol_idx]) = addr;
    }
    // Next, if we're on Linux/FreeBSD, set up fast TLS.
#if !defined(_OS_WINDOWS_) && !defined(_OS_DARWIN_) && !defined(_OS_OPENBSD_)
    void (*jl_pgcstack_setkey)(void*, void*(*)(void)) = lookup_symbol(libjulia_internal, "jl_pgcstack_setkey");
    if (jl_pgcstack_setkey == NULL) {
        jl_loader_print_stderr("ERROR: Cannot find jl_pgcstack_setkey() function within libjulia-internal!\n");
        exit(1);
    }
    void *fptr = lookup_symbol(RTLD_DEFAULT, "jl_get_pgcstack_static");
    void *(*key)(void) = lookup_symbol(RTLD_DEFAULT, "jl_pgcstack_addr_static");
    _Atomic(char) *semaphore = lookup_symbol(RTLD_DEFAULT, "jl_pgcstack_static_semaphore");
    if (fptr != NULL && key != NULL && semaphore != NULL) {
        char already_used = 0;
        atomic_compare_exchange_strong(semaphore, &already_used, 1);
        if (already_used == 0) // RMW succeeded - we have exclusive access
            jl_pgcstack_setkey(fptr, key);
    }
#endif

    // jl_options must be initialized very early, in case an embedder sets some
    // values there before calling jl_init
    ((void (*)(void))jl_init_options_addr)();

#if defined(_OS_LINUX_)
    // Restore the original signal mask. `jl_init()` will later setup blocking
    // for the specific set of signals we `sigwait()` on, and any threads spawned
    // during loading above will still retain their inherited signal mask.
    pthread_sigmask(SIG_SETMASK, &prev_mask, NULL);
#endif
}

// Load libjulia and run the REPL with the given arguments (in UTF-8 format)
JL_DLLEXPORT int jl_load_repl(int argc, char * argv[]) {
    // Some compilers/platforms are known to have `__attribute__((constructor))` issues,
    // so we have a fallback call of `jl_load_libjulia_internal()` here.
    if (libjulia_internal == NULL) {
        jl_load_libjulia_internal();
        if (libjulia_internal == NULL) {
            jl_loader_print_stderr("ERROR: libjulia-internal could not be loaded!\n");
            exit(1);
        }
    }
    // Load the repl entrypoint symbol and jump into it!
    int (*entrypoint)(int, char **) = (int (*)(int, char **))lookup_symbol(libjulia_internal, "jl_repl_entrypoint");
    if (entrypoint == NULL) {
        jl_loader_print_stderr("ERROR: Unable to find `jl_repl_entrypoint()` within libjulia-internal!\n");
        exit(1);
    }
    return entrypoint(argc, (char **)argv);
}

#ifdef _OS_WINDOWS_
int __stdcall DllMainCRTStartup(void *instance, unsigned reason, void *reserved) {
    setup_stdio();

    // Because we override DllMainCRTStartup, we have to manually call our constructor methods
    jl_load_libjulia_internal();
    return 1;
}
#endif

#ifdef __cplusplus
} // extern "C"
#endif

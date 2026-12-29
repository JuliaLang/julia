// This file is a part of Julia. License is MIT: https://julialang.org/license

#include <string.h>
#include <stdio.h>

#include "julia.h"
#include "julia_internal.h"
#include "processor.h"
#include "julia_assert.h"

#ifndef _OS_WINDOWS_
#include <sys/mman.h>
#if defined(_OS_DARWIN_) && !defined(MAP_ANONYMOUS)
#define MAP_ANONYMOUS MAP_ANON
#endif
#endif

#include "support/ios.h"
#include "support/strhash.h"

// --- library symbol lookup ---
jl_value_t *jl_libdl_dlopen_func JL_GLOBALLY_ROOTED;

// map from user-specified lib names to handles
static htable_t libMap;
static jl_mutex_t libmap_lock;

void *jl_get_library_(const char *f_lib, int throw_err) JL_CANSAFEPOINT
{
    if (f_lib == NULL)
        return jl_RTLD_DEFAULT_handle;
    if (f_lib == JL_EXE_LIBNAME)
        return jl_exe_handle;
    if (f_lib == JL_LIBJULIA_INTERNAL_DL_LIBNAME)
        return jl_libjulia_internal_handle;
    if (f_lib == JL_LIBJULIA_DL_LIBNAME)
        return jl_libjulia_handle;
    JL_LOCK(&libmap_lock);
    // This is the only operation we do on the map, which doesn't invalidate
    // any references or iterators.
    void **map_slot = strhash_bp(&libMap, (void*)f_lib);
    void *hnd = *map_slot;
    if (hnd == HT_NOTFOUND) {
        hnd = jl_load_dynamic_library(f_lib, JL_RTLD_DEFAULT, throw_err);
        if (hnd != NULL)
            *map_slot = hnd;
    }
    JL_UNLOCK(&libmap_lock);
    return hnd;
}

// Called by the lazy PLT stubs, which `gc_safe=true` ccalls also call from their gc-safe region.
JL_DLLEXPORT
void *jl_load_and_lookup(const char *f_lib, const char *f_name, _Atomic(void*) *hnd)
{
    jl_ptls_t ptls = jl_current_task->ptls;
    int8_t gc_state = jl_gc_unsafe_enter(ptls);
    void *handle = jl_atomic_load_acquire(hnd);
    if (!handle)
        jl_atomic_store_release(hnd, (handle = jl_get_library(f_lib)));
    void * ptr;
    jl_dlsym(handle, f_name, &ptr, 1, 1);
    jl_gc_unsafe_leave(ptls, gc_state);
    return ptr;
}

// jl_load_and_lookup, but with library computed at run time on first call. `native` is the
// symbol's address if the system linker resolved it, or NULL to look it up by name.
JL_DLLEXPORT
void *jl_lazy_load_and_lookup(jl_value_t *lib_val, jl_value_t *f_name, void *native)
{
    void *lib_ptr;
    const char *fname_str;

    if (jl_is_symbol(f_name))
        fname_str = jl_symbol_name((jl_sym_t*)f_name);
    else if (jl_is_string(f_name))
        fname_str = jl_string_data(f_name);
    else
        jl_type_error("cglobal/ccall function name", (jl_value_t*)jl_symbol_type, f_name);

    if (lib_val) {
        if (jl_is_symbol(lib_val))
            lib_ptr = jl_get_library(jl_symbol_name((jl_sym_t*)lib_val));
        else if (jl_is_string(lib_val))
            lib_ptr = jl_get_library(jl_string_data(lib_val));
        else if (jl_libdl_dlopen_func != NULL) {
            jl_value_t *handle = jl_apply_generic(jl_libdl_dlopen_func, &lib_val, 1);
            if (jl_typeof(handle) != (jl_value_t*)jl_voidpointer_type)
                jl_type_error("dlopen", (jl_value_t*)jl_voidpointer_type, handle);
            lib_ptr = jl_unbox_voidpointer(handle);
            if (native != NULL)
                return native;
            if (lib_ptr == NULL)
                jl_errorf("could not look up symbol \"%s\": opening its library returned no handle",
                          fname_str);
        } else
            jl_type_error("cglobal/ccall", (jl_value_t*)jl_symbol_type, lib_val);
    }
    else {
        // If the user didn't supply a library name, try to find it now from the runtime value of f_name
        lib_ptr = jl_get_library(jl_dlfind(fname_str));
    }

    void *ptr;
    jl_dlsym(lib_ptr, fname_str, &ptr, 1, 1);
    return ptr;
}

// miscellany

JL_DLLEXPORT
jl_value_t *jl_get_JIT(void) JL_CANSAFEPOINT
{
    const char *JITName = "ORCJIT";
    return jl_pchar_to_string(JITName, strlen(JITName));
}

#ifndef MAXHOSTNAMELEN
# define MAXHOSTNAMELEN 256
#endif

// Form a file name from a pattern made by replacing tokens,
// similar to many of those provided by ssh_config TOKENS:
//
//           %%    A literal `%'.
//           %p    The process PID
//           %d    Local user's home directory.
//           %i    The local user ID.
//           %L    The local hostname.
//           %l    The local hostname, including the domain name.
//           %u    The local username.
JL_DLLEXPORT char *jl_format_filename(const char *output_pattern) JL_NOTSAFEPOINT
{
    ios_t buf;
    ios_mem(&buf, 128);
    int special = 0;
    char hostname[MAXHOSTNAMELEN + 1];
    uv_passwd_t pwd;
    int got_pwd = 0;
    for (const char *p = output_pattern; *p; p++) {
        char c = *p;
        if (special) {
            if (!got_pwd && (c == 'i' || c == 'd' || c == 'u')) {
                int r = uv_os_get_passwd(&pwd);
                if (r == 0)
                    got_pwd = 1;
            }
            switch (c) {
            case 'p':
                ios_printf(&buf, "%d", (int)uv_os_getpid());
                break;
            case 'd':
                if (got_pwd)
                    ios_puts(pwd.homedir, &buf);
                break;
            case 'i':
                if (got_pwd)
                    ios_printf(&buf, "%ld", (long)pwd.uid);
                break;
            case 'l':
            case 'L':
                if (gethostname(hostname, sizeof(hostname)) == 0) {
                    hostname[sizeof(hostname) - 1] = '\0'; /* Null terminate, just to be safe. */
                    ios_puts(hostname, &buf);
                }
#ifndef _OS_WINDOWS_
                if (c == 'l' && getdomainname(hostname, sizeof(hostname)) == 0) {
                    hostname[sizeof(hostname) - 1] = '\0'; /* Null terminate, just to be safe. */
                    ios_puts(hostname, &buf);
                }
#endif
                break;
            case 'u':
                if (got_pwd)
                    ios_puts(pwd.username, &buf);
                break;
            default:
                ios_putc(c, &buf);
                break;
            }
            special = 0;
        }
        else if (c == '%') {
            special = 1;
        }
        else {
            ios_putc(c, &buf);
        }
    }
    if (got_pwd)
        uv_os_free_passwd(&pwd);
    size_t len;
    // ios_take_buffer nul-terminates and transfers ownership to caller
    return ios_take_buffer(&buf, &len);
}


static uv_mutex_t trampoline_lock; // for accesses to the cache and freelist

static void *trampoline_freelist;

static void *trampoline_alloc(void) JL_NOTSAFEPOINT // lock taken by caller
{
    const int sz = 64; // oversized for most platforms. todo: use precise value?
    if (!trampoline_freelist) {
        int last_errno = errno;
#ifdef _OS_WINDOWS_
        DWORD last_error = GetLastError();
        void *mem = VirtualAlloc(NULL, jl_page_size,
                MEM_RESERVE | MEM_COMMIT, PAGE_EXECUTE_READWRITE);
        if (mem == NULL)
            jl_throw(jl_memory_exception);
        SetLastError(last_error);
#else
        void *mem = mmap(0, jl_page_size, PROT_READ | PROT_WRITE | PROT_EXEC,
                MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
        errno = last_errno;
        if (mem == MAP_FAILED)
            jl_throw(jl_memory_exception);
#endif
        errno = last_errno;
        void *next = NULL;
        assert(sz < jl_page_size);
        for (size_t i = 0; i + sz <= jl_page_size; i += sz) {
            void **curr = (void**)((char*)mem + i);
            *curr = next;
            next = (void*)curr;
        }
        trampoline_freelist = next;
    }
    void *tramp = trampoline_freelist;
    trampoline_freelist = *(void**)tramp;
    return tramp;
}

static void trampoline_free(void *tramp) JL_NOTSAFEPOINT    // lock taken by caller
{
    *(void**)tramp = trampoline_freelist;
    trampoline_freelist = tramp;
}

static void trampoline_deleter(void **f) JL_NOTSAFEPOINT
{
    void *tramp = f[0];
    void *fobj = f[1];
    void *cache = f[2];
    void *nval = f[3];
    f[0] = NULL;
    f[2] = NULL;
    f[3] = NULL;
    uv_mutex_lock(&trampoline_lock);
    if (tramp)
        trampoline_free(tramp);
    if (fobj && cache)
        ptrhash_remove((htable_t*)cache, fobj);
    if (nval)
        free(nval);
    uv_mutex_unlock(&trampoline_lock);
}

typedef void *(*init_trampoline_t)(void *tramp, void **nval) JL_NOTSAFEPOINT;

// `ty` still has free type variables after instantiation, so it uses a static parameter with no value
static void JL_NORETURN cfunction_sparam_error(jl_value_t *ty, jl_unionall_t *env, jl_value_t **vals)
{
    for (size_t i = 0; jl_is_unionall(env); i++, env = (jl_unionall_t*)env->body) {
        if (jl_sparam_defined_value(vals[i]) == NULL && jl_has_typevar(ty, env->var))
            jl_undefined_var_error(env->var->name, (jl_value_t*)jl_static_parameter_sym);
    }
    jl_error("cfunction: could not resolve the static parameters of a callback argument type");
}

// Use of `cache` is not clobbered in JL_TRY
JL_GCC_IGNORE_START("-Wclobbered")
JL_DLLEXPORT
jl_value_t *jl_get_cfunction_trampoline(
    // dynamic inputs:
    jl_value_t *fobj,
    jl_datatype_t *result_type,
    // call-site constants:
    htable_t *cache, // weakref htable indexed by (fobj, vals)
    jl_svec_t *fill,
    init_trampoline_t init_trampoline,
    jl_unionall_t *env,
    jl_value_t **vals)
{
    // lookup (fobj, vals) in cache
    uv_mutex_lock(&trampoline_lock);
    if (!cache->table)
        htable_new(cache, 1);
    if (fill != jl_emptysvec) {
        htable_t **cache2 = (htable_t**)ptrhash_bp(cache, (void*)vals);
        cache = *cache2;
        if ((void*)cache == HT_NOTFOUND) {
            cache = htable_new((htable_t*)malloc_s(sizeof(htable_t)), 1);
            *cache2 = cache;
        }
    }
    void *tramp = ptrhash_get(cache, (void*)fobj);
    uv_mutex_unlock(&trampoline_lock);
    if (tramp != HT_NOTFOUND) {
        assert((jl_datatype_t*)jl_typeof(tramp) == result_type);
        return (jl_value_t*)tramp;
    }

    // not found, allocate a new one
    size_t n = jl_svec_len(fill);
    size_t nenv = n > 0 ? jl_subtype_env_size((jl_value_t*)env) : 0;
    jl_value_t **defvals;
    JL_GC_PUSHARGS(defvals, nenv);
    // read pinned markers as their representative, like `jl_sparam_slot_value`
    for (size_t i = 0; i < nenv; i++) {
        jl_value_t *v = jl_sparam_defined_value(vals[i]);
        defvals[i] = v ? v : vals[i];
    }
    void **nval = (void**)malloc_s(sizeof(void*) * (n + 1));
    nval[0] = (void*)fobj;
    jl_value_t *result;
    JL_TRY {
        for (size_t i = 0; i < n; i++) {
            jl_value_t *fill_type = jl_svecref(fill, i);
            jl_value_t *sparam_val = jl_instantiate_type_in_env(fill_type, env, defvals);
            if (jl_has_free_typevars(sparam_val))
                cfunction_sparam_error(fill_type, env, vals);
            if (sparam_val != (jl_value_t*)jl_any_type)
                if (!jl_is_concrete_type(sparam_val) || !jl_is_immutable(sparam_val))
                    sparam_val = NULL;
            nval[i + 1] = (void*)sparam_val;
        }
        int permanent =
            (result_type == jl_voidpointer_type) ||
            jl_is_concrete_type(fobj) ||
            (((jl_datatype_t*)jl_typeof(fobj))->instance == fobj);
        if (jl_is_unionall(fobj)) {
            jl_value_t *uw = jl_unwrap_unionall(fobj);
            if (jl_is_datatype(uw) && ((jl_datatype_t*)uw)->name->wrapper == fobj)
                permanent = 1;
        }
        if (permanent) {
            jl_task_t *ct = jl_current_task;
            result = jl_gc_permobj(ct->ptls, sizeof(jl_taggedvalue_t) + jl_datatype_size(result_type), result_type, 0);
            memset(result, 0, jl_datatype_size(result_type));
        }
        else {
            result = jl_new_struct_uninit(result_type);
        }
        if (result_type != jl_voidpointer_type) {
            assert(jl_datatype_size(result_type) == sizeof(void*) * 4);
            ((void**)result)[1] = (void*)fobj;
        }
        if (!permanent) {
            jl_task_t *ct = jl_current_task;
            jl_gc_add_ptr_finalizer(ct->ptls, result, (void*)(uintptr_t)&trampoline_deleter);
            ((void**)result)[2] = (void*)cache;
            ((void**)result)[3] = (void*)nval;
        }
    }
    JL_CATCH {
        free(nval);
        jl_rethrow();
    }
    uv_mutex_lock(&trampoline_lock);
    tramp = trampoline_alloc();
    ((void**)result)[0] = tramp;
    init_trampoline(tramp, nval);
    ptrhash_put(cache, (void*)fobj, result);
    uv_mutex_unlock(&trampoline_lock);
    JL_GC_POP();
    return result;
}
JL_GCC_IGNORE_STOP

static inline const char *name_from_method_instance(jl_method_instance_t *mi) JL_NOTSAFEPOINT
{
    assert(jl_is_method_instance(mi));
    return jl_is_method(mi->def.method) ? jl_symbol_name(mi->def.method->name) : "top-level scope";
}

static jl_mutex_t dispatch_trampoline_lock;

static jl_code_instance_t *invokee_ci(jl_value_t *last_invokee) JL_NOTSAFEPOINT
{
    if (last_invokee == NULL)
        return NULL;
    if (jl_is_abi_adapter(last_invokee))
        return ((jl_abi_adapter_t*)last_invokee)->ci;
    return (jl_code_instance_t*)last_invokee; // a bare CodeInstance (declared ABI matched its specptr)
}

// (jl_update_dispatch_trampoline / method table mutating thread)
// release jl_world_counter
// release tr->fptr
// release tr->last_world
//
// (dispatch site)
// acquire tr->last_world
// acquire tr->fptr
// read jl_world_counter
//
// The above ordering requirements are intended to guarantee that if the
// dispatch site observes last_world == jl_world_counter then the loaded
// fptr is consistent with both of them, meaning it was published for
// exactly that world. fptr must never be reset to NULL after it is
// published as valid.
//
// Refresh a dispatch trampoline for dispatch in the current latest world.
JL_DLLEXPORT
void *jl_update_dispatch_trampoline(jl_task_t *ct, jl_dispatch_trampoline_t *tr) JL_CANSAFEPOINT
{
    jl_value_t *sigt = tr->sigt;
    JL_GC_PROMISE_ROOTED(sigt);
    jl_value_t *rt = tr->caller_abi->rt;
    JL_GC_PROMISE_ROOTED(rt);
    jl_value_t *mi;
    jl_code_instance_t *codeinst;
    size_t world;
    JL_LOCK(&dispatch_trampoline_lock);
    do {
        size_t last_world_v = jl_atomic_load_relaxed(&tr->last_world);
        void *f = jl_atomic_load_relaxed(&tr->fptr);
        world = jl_atomic_load_acquire(&jl_world_counter);
        ct->world_age = world;
        if (world == last_world_v) {
            assert(f != NULL); // `last_world` is only ever published after `fptr`
            JL_UNLOCK(&dispatch_trampoline_lock);
            return f;
        }
        mi = jl_get_specialization1((jl_tupletype_t*)sigt, world);
        // A match that only partially covers `sigt` must keep dispatching at call
        // time: wiring it directly would bypass the MethodError for uncovered calls.
        if (mi != jl_nothing && !jl_subtype(sigt, ((jl_method_instance_t*)mi)->def.method->sig))
            mi = jl_nothing;
        // Reuse `fptr` if its target remains valid.
        if (f != NULL) {
            jl_value_t *last_invokee = tr->last_invokee;
            JL_GC_PROMISE_ROOTED(last_invokee); // rooted by `tr`
            assert(last_invokee != NULL); // published together with `fptr` (see below)
            jl_code_instance_t *last_ci = invokee_ci(last_invokee);
            int still_valid;
            if (last_ci == NULL) // dynamic-dispatch adapter: correct while there is no single target
                still_valid = mi == jl_nothing;
            else
                still_valid = (jl_value_t*)jl_get_ci_mi(last_ci) == mi &&
                              jl_atomic_load_relaxed(&last_ci->max_world) >= world;
            if (still_valid) {
                jl_atomic_store_release(&tr->last_world, world);
                JL_UNLOCK(&dispatch_trampoline_lock);
                return f;
            }
        }
        // Prefer an already-compiled target: no inference / JIT required.
        codeinst = mi != jl_nothing ? jl_method_compiled((jl_method_instance_t*)mi, world) : NULL;
        assert(codeinst == NULL || codeinst->def == mi); // native CIs implement `mi`
        if (mi != jl_nothing && codeinst == NULL) {
            JL_UNLOCK(&dispatch_trampoline_lock);
            // infer and compile the target outside the lock (slow)
            codeinst = jl_type_infer((jl_method_instance_t*)mi, world, SOURCE_MODE_ABI);
            if (codeinst != NULL)
                jl_compile_codeinst(codeinst);
            JL_LOCK(&dispatch_trampoline_lock);
        }
    } while (jl_atomic_load_acquire(&jl_world_counter) != world); // restart if the world moved under us
    // double-check another thread didn't already install for this world
    size_t lwv = jl_atomic_load_relaxed(&tr->last_world);
    void *f = jl_atomic_load_relaxed(&tr->fptr);
    if (world == lwv) {
        assert(f != NULL); // `last_world` is only ever published after `fptr`
        JL_UNLOCK(&dispatch_trampoline_lock);
        return f;
    }
    // If the world advanced but the dispatch target is unchanged from the one `fptr` was
    // built for, the existing adapter is still correct -- reuse it (no re-JIT).
    if (f != NULL && codeinst == invokee_ci(tr->last_invokee)) {
        jl_atomic_store_release(&tr->last_world, world);
        JL_UNLOCK(&dispatch_trampoline_lock);
        return f;
    }
    // @cfunction warns when the declared C return type cannot match the resolved target's
    // rettype (skip must-not-return targets, occasionally required by the C API for error
    // callbacks even though memory errors are then likely).
    if (codeinst != NULL) {
        jl_value_t *astrt = codeinst->rettype;
        if (astrt != (jl_value_t*)jl_bottom_type &&
            jl_type_intersection(astrt, rt) == jl_bottom_type)
            jl_printf(JL_STDERR, "WARNING: cfunction: return type of %s does not match\n",
                      name_from_method_instance((jl_method_instance_t*)mi));
    }
    // Fall back to dynamic dispatch if the target could not be compiled (e.g. codegen
    // is unavailable or failed).
    if (codeinst != NULL && !jl_is_compiled_codeinst(codeinst))
        codeinst = NULL;
    // Keep the CodeInstance or ABIAdapter used to derive fptr.
    jl_value_t *new_invokee = NULL;
    f = jl_jit_abi_converter(ct, tr->caller_abi, codeinst, &new_invokee);
    // Published fptrs always have an invokee for later validation.
    assert(new_invokee != NULL);
    jl_gc_write(tr, tr->last_invokee, jl_value_t, new_invokee);
    jl_atomic_store_release(&tr->fptr, f);
    jl_atomic_store_release(&tr->last_world, world);
    JL_UNLOCK(&dispatch_trampoline_lock);
    return f;
}

void jl_init_runtime_ccall(void)
{
    JL_MUTEX_INIT(&libmap_lock, "libmap_lock");
    strhash_new(&libMap, 16);
    uv_mutex_init(&trampoline_lock);
}

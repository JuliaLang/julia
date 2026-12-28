// This file is a part of Julia. License is MIT: https://julialang.org/license

#include <julia.h>
#include <stdio.h>
#include <math.h>
#include <pthread.h>

JULIA_DEFINE_FAST_TLS // only define this once, in an executable

#ifdef _OS_WINDOWS_
__declspec(dllexport) __cdecl
#endif
double my_c_sqrt(double x)
{
    return sqrt(x);
}

#ifdef _OS_WINDOWS_
__declspec(dllexport) __cdecl
#endif
int pgcstack_agrees(void)
{
    return jl_get_pgcstack_inline() == jl_get_pgcstack();
}

void *call_from_foreign_thread(void *arg)
{
    jl_adopt_thread();
    jl_value_t *ret = jl_eval_string("GC.gc(); Threads.threadpool() === :foreign ? sqrt(2.0) : 0.0");
    *(double*)arg = jl_exception_occurred() ? NAN : jl_unbox_float64(ret);
    return NULL;
}

jl_value_t *checked_eval_string(const char* code)
{
    jl_value_t *result = jl_eval_string(code);
    if (jl_exception_occurred()) {
        // none of these allocate, so a gc-root (JL_GC_PUSH) is not necessary
        jl_call2(jl_get_function(jl_base_module, "showerror"),
                 jl_stderr_obj(),
                 jl_exception_occurred());
        jl_printf(jl_stderr_stream(), "\n");
        jl_atexit_hook(1);
        exit(1);
    }
    assert(result && "Missing return value but no exception occurred!");
    return result;
}

// Act like another user of the libLLVM that Julia uses, such as a second Julia runtime:
// register libraries with it that Julia will also register (#65778).
void register_with_llvm(const char *libllvm_path, int nlibs, char *libs[])
{
    int (*load_permanently)(const char *filename) = NULL;
    jl_libhandle libllvm = jl_dlopen(libllvm_path, JL_RTLD_NOW);
    if (!libllvm || !jl_dlsym(libllvm, "LLVMLoadLibraryPermanently", (void**)&load_permanently, 0, 0)) {
        fprintf(stderr, "could not use %s\n", libllvm_path);
        exit(1);
    }
    for (int i = 0; i < nlibs; i++) {
        if (load_permanently(libs[i])) {
            fprintf(stderr, "LLVM could not load %s\n", libs[i]);
            exit(1);
        }
    }
}

int main(int argc, char *argv[])
{
    // check that setting options works
    jl_options.opt_level = 1;

    // optional arguments: the path of libLLVM, and libraries to register with it
    if (argc > 1)
        register_with_llvm(argv[1], argc - 2, argv + 2);

    jl_init();

    {
        // Simple running of Julia code

        checked_eval_string("println(sqrt(2.0))");
    }

    if (jl_options.opt_level != 1) {
        jl_printf(jl_stderr_stream(), "setting jl_options didn't work\n");
        jl_atexit_hook(1);
        exit(1);
    }

    // the inline frame-stack lookup behind JL_GC_PUSH*, here and in another task
    if (!pgcstack_agrees() ||
        !jl_unbox_bool(checked_eval_string("fetch(Threads.@spawn ccall(:pgcstack_agrees, Cint, ()) != 0)"))) {
        jl_printf(jl_stderr_stream(), "jl_get_pgcstack_inline() disagrees with jl_get_pgcstack()\n");
        jl_atexit_hook(1);
        exit(1);
    }

    {
        // Accessing the return value

        jl_value_t *ret = checked_eval_string("sqrt(2.0)");
        double retDouble = jl_unbox_float64(ret);
        printf("sqrt(2.0) in C: %e\n", retDouble);
        fflush(stdout);
    }

    {
        // Same as above but with function handle (more flexible)

        jl_value_t *func = jl_get_function(jl_base_module, "sqrt");
        jl_value_t* argument = jl_box_float64(2.0);
        jl_value_t* ret = jl_call1(func, argument);
        double retDouble = jl_unbox_float64(ret);
        printf("sqrt(2.0) in C: %e\n", retDouble);
        fflush(stdout);
    }

    {
        // Same as above but using `@cfunction`
        double (*sqrt_jl)(double) = jl_unbox_voidpointer(jl_eval_string("@cfunction(sqrt, Float64, (Float64,))"));
        double retDouble = sqrt_jl(2.0);
        printf("sqrt(2.0) in C: %e\n", retDouble);
        fflush(stdout);
    }

    {
        // 1D arrays

        jl_value_t* array_type = jl_apply_array_type((jl_value_t*)jl_float64_type, 1);
        jl_array_t* x          = jl_alloc_array_1d(array_type, 10);
        // JL_GC_PUSH* is required here to ensure that `x` is not deleted before
        // (aka, is gc-rooted until) the program reaches the corresponding JL_GC_POP()
        JL_GC_PUSH1(&x);

        double* xData = jl_array_data(x, double);

        size_t i;
        for (i = 0; i < jl_array_nrows(x); i++)
            xData[i] = i;

        jl_value_t *func  = jl_get_function(jl_base_module, "reverse!");
        jl_call1(func, (jl_value_t*) x);

        printf("x = [");
        for (i = 0; i < jl_array_nrows(x); i++)
            printf("%e ", xData[i]);
        printf("]\n");
        fflush(stdout);

        JL_GC_POP();
    }

    {
        // Defining a Julia function and calling it

        checked_eval_string("my_func(x) = 2 * x");

        jl_value_t *func = jl_get_function(jl_main_module, "my_func");
        jl_value_t* arg = jl_box_float64(5.0);
        double ret = jl_unbox_float64(jl_call1(func, arg));

        printf("my_func(5.0) = %f\n", ret);
        fflush(stdout);
    }

    {
        // Calling a C function from Julia (from C)

        // in a shared library (exported, by name)
        checked_eval_string("println( ccall(:my_c_sqrt, Float64, (Float64,), 2.0) )");

        // or via a pointer
        jl_value_t *call_by_ptr = checked_eval_string(
                "my_c_sqrt -> println( ccall(my_c_sqrt, Float64, (Float64,), 2.0) )");
        jl_call1(call_by_ptr, jl_box_voidpointer(my_c_sqrt));
    }

    {
        // Handling exceptions gracefully

        jl_value_t *f = checked_eval_string("function this_function_has_no_methods end");
        jl_call0(f);

        if (jl_exception_occurred()) {
            jl_call2(jl_get_function(jl_base_module, "showerror"),
                     jl_stderr_obj(),
                     jl_exception_occurred());
            jl_printf(jl_stderr_stream(), "\n");
        }

    }

    {
        // Creating and using a native C function handle
        // to a Julia function signature

        checked_eval_string(
        "function bar()\n"
        "    println(\"called bar\")\n"
        "    random_return_value = 42\n"
        "end"
        );

        checked_eval_string(
        "function bar_from_c()\n"
        "    bar()\n"
        "    nothing\n"
        "end"
        );

        typedef void (*Func_VOID__VOID)(void);
        jl_value_t *pbar = jl_eval_string("@cfunction(bar_from_c, Cvoid, ())");
        Func_VOID__VOID bar = (Func_VOID__VOID)jl_unbox_voidpointer(pbar);
        bar();
        checked_eval_string("bar() = println(\"calling new bar\")");
        bar();
    }

    {
        // Calling Julia from a thread that it did not start

        pthread_t thread;
        double retDouble = NAN;
        pthread_create(&thread, NULL, call_from_foreign_thread, &retDouble);
        // the other thread collects garbage, which must not wait for this one
        int8_t gc_state = jl_gc_safe_enter(jl_current_task->ptls);
        pthread_join(thread, NULL);
        jl_gc_safe_leave(jl_current_task->ptls, gc_state);
        printf("sqrt(2.0) on a foreign thread: %e\n", retDouble);
        fflush(stdout);
    }

    {
        // Importing a Julia package

        checked_eval_string(
        "let dir = dirname(unsafe_string(Base.JLOptions().julia_bin))\n"
        // disable the package manager
        "    ENV[\"JULIA_PKGDIR\"] = joinpath(dir, \"disabled\")\n"
        // locate files relative to the "embedding" executable
        "    stdlib = filter(env -> startswith(Base.find_package(\"Distributed\"), env), Base.load_path())[end]\n"
        "    push!(empty!(LOAD_PATH), dir, stdlib)\n"
        "end"
        );
        checked_eval_string("import LocalModule");
        checked_eval_string("LocalModule.myapp()");
    }

    {
        // Main.include and Main.eval exist (#28825)
        checked_eval_string("include(\"include_and_eval.jl\")");
        checked_eval_string("f28825()");
    }

    {
        // jl_typeof works (#50714)
        jl_value_t *v = checked_eval_string("sqrt(2.0)");
        jl_value_t *t = jl_typeof(v);
    }

    JL_TRY {
        jl_error("exception thrown");
    }
    JL_CATCH {
        jl_printf(jl_stderr_stream(), "exception caught from C\n");
    }

    int ret = 0;
    jl_atexit_hook(ret);
    return ret;
}

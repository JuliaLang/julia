// This file is a part of Julia. License is MIT: https://julialang.org/license

#include <limits.h>
#include <errno.h>

#include "julia.h"
#include "julia_internal.h"

#include <unistd.h>
#include <getopt.h>

#include "julia_assert.h"

#ifdef _OS_WINDOWS_
char *shlib_ext = ".dll";
#elif defined(_OS_DARWIN_)
char *shlib_ext = ".dylib";
#else
char *shlib_ext = ".so";
#endif

/* This simple hand-crafted tolower exists to avoid locale-dependent effects in
 * behaviors (and utf8proc_tolower wasn't linking properly on all platforms) */
static char ascii_tolower(char c) JL_NOTSAFEPOINT
{
    if ('A' <= c && c <= 'Z')
        return c - 'A' + 'a';
    return c;
}

static const char system_image_path[256] = "\0" JL_SYSTEM_IMAGE_PATH;
JL_DLLEXPORT const char *jl_get_default_sysimg_path(void)
{
    return &system_image_path[1];
}

/* This function is also used by gc-stock.c to parse the
 * JULIA_HEAP_SIZE_HINT environment variable. */
uint64_t parse_heap_size_option(const char *optarg, const char *option_name, int allow_pct)
{
    long double value = 0.0;
    char unit[4] = {0};
    int nparsed = sscanf(optarg, "%Lf%3s", &value, unit);
    if (nparsed == 0 || strlen(unit) > 2 || (strlen(unit) == 2 && ascii_tolower(unit[1]) != 'b')) {
        jl_errorf("julia: invalid argument to %s (%s)", option_name, optarg);
    }
    uint64_t multiplier = 1ull;
    switch (ascii_tolower(unit[0])) {
        case '\0':
        case 'b':
            break;
        case 'k':
            multiplier <<= 10;
            break;
        case 'm':
            multiplier <<= 20;
            break;
        case 'g':
            multiplier <<= 30;
            break;
        case 't':
            multiplier <<= 40;
            break;
        case '%':
            if (allow_pct) {
                if (value > 100)
                    jl_errorf("julia: invalid percentage specified in %s", option_name);
                uint64_t mem = uv_get_total_memory();
                uint64_t cmem = uv_get_constrained_memory();
                if (cmem > 0 && cmem < mem)
                    mem = cmem;
                multiplier = mem/100;
                break;
            }
        default:
            jl_errorf("julia: invalid argument to %s (%s)", option_name, optarg);
            break;
    }
    long double sz = value * multiplier;
    if (isnan(sz) || sz < 0) {
        jl_errorf("julia: invalid argument to %s (%s)", option_name, optarg);
    }
    const long double limit = ldexpl(1.0, 64); // UINT64_MAX + 1
    return sz < limit ? (uint64_t)sz : UINT64_MAX;
}

static int jl_options_initialized = 0;

JL_DLLEXPORT void jl_init_options(void) JL_NOTSAFEPOINT
{
    if (jl_options_initialized)
        return;
    jl_options =
        (jl_options_t){ 0,    // quiet
                        -1,   // banner
                        NULL, // julia_bindir
                        NULL, // julia_bin
                        NULL, // cmds
                        NULL, // image_file (will be filled in below)
                        NULL, // cpu_target ("native", "core2", etc...)
                        0,    // nthreadpools
                        0,    // nthreads
                        0,    // nmarkthreads
                        0,    // nsweepthreads
                        NULL, // nthreads_per_pool
                        0,    // nprocs
                        NULL, // machine_file
                        NULL, // project
                        NULL, // program_file
                        0,    // isinteractive
                        0,    // color
                        JL_OPTIONS_HISTORYFILE_ON, // history file
                        0,    // startup file
                        JL_OPTIONS_COMPILE_DEFAULT, // compile_enabled
                        0,    // code_coverage
                        JL_COVERAGE_MODE_HIT, // code_coverage_mode
                        0,    // malloc_log
                        NULL, // tracked_path
                        2,    // opt_level
                        0,    // opt_level_min
#ifdef JL_DEBUG_BUILD
                        2,    // debug_level [debug build]
#else
                        1,    // debug_level [release build]
#endif
                        JL_OPTIONS_CHECK_BOUNDS_DEFAULT, // check_bounds
                        JL_OPTIONS_DEPWARN_OFF,    // deprecation warning
                        0,    // method overwrite warning
                        1,    // can_inline
                        JL_OPTIONS_POLLY_ON, // polly
                        NULL, // trace_compile
                        NULL, // trace_dispatch
                        JL_OPTIONS_FAST_MATH_DEFAULT,
                        0,    // worker
                        NULL, // cookie
                        JL_OPTIONS_HANDLE_SIGNALS_ON,
                        JL_OPTIONS_USE_EXPERIMENTAL_FEATURES_NO,
                        JL_OPTIONS_USE_SYSIMAGE_NATIVE_CODE_YES,
                        JL_OPTIONS_USE_COMPILED_MODULES_YES,
                        JL_OPTIONS_USE_PKGIMAGES_YES,
                        NULL, // bind-to
                        NULL, // output-bc
                        NULL, // output-unopt-bc
                        NULL, // output-o
                        NULL, // output-asm
                        NULL, // output-ji
                        NULL, // output-code_coverage
                        0, // incremental
                        0, // image_file_specified
                        JL_OPTIONS_WARN_SCOPE_ON,  // ambiguous scope warning
                        0, // image-codegen
                        0, // rr-detach
                        0, // strip-metadata
                        0, // strip-ir
                        0, // permalloc_pkgimg
                        0, // heap-size-hint
                        0, // hard-heap-limit
                        0, // heap-target-increment
                        0, // trace_compile_timing
                        JL_TRIM_NO, // trim
                        0, // trace-eval
                        0, // task_metrics
                        -1, // timeout_for_safepoint_straggler_s
                        0, // gc_sweep_always_full
                        0, // compress_sysimage
                        0, // alert_on_critical_error
                        0, // target_sanitize_memory
                        0, // target_sanitize_thread
                        0, // target_sanitize_address
                        NULL, // coverage_exclude
                        -1, // script_cache
    };
    jl_options_initialized = 1;
}

static const char usage[] = "\n    julia [switches] -- [programfile] [args...]\n\n";
static const char opts[]  =
    "Switches (a '*' marks the default value, if applicable; settings marked '($)' may trigger package\n"
    "precompilation):\n\n"
    " Option                                        Description\n"
    " ---------------------------------------------------------------------------------------------------\n"
    " -v, --version                                 Display version information\n"
    " -h, --help                                    Print command-line options (this message)\n"
    " --help-hidden                                 Print uncommon options not shown by `-h`\n\n"

    // startup options
    " -P, --project[={<dir>|@temp|@.|@script[<rel>]}]  Set <dir> as the active project/environment.\n"
    "                                               Or, create a temporary environment with `@temp`\n"
    "                                               If no value is given, @. is used, which searches\n"
    "                                               through parent directories until a Project.toml or\n"
    "                                               JuliaProject.toml file is found. @script is similar,\n"
    "                                               but searches up from the programfile or a path\n"
    "                                               relative to programfile.\n"
    " -J, --sysimage <file>                         Start up with the given system image file\n"
    " -H, --home <dir>                              Set location of `julia` executable\n"
    " --startup-file={yes*|no}                      Load `JULIA_DEPOT_PATH/config/startup.jl`; \n"
    "                                               if `JULIA_DEPOT_PATH` environment variable is unset,\n"
    "                                               load `~/.julia/config/startup.jl`\n"
    " --handle-signals={yes*|no}                    Enable or disable Julia's default signal handlers\n"
    " --sysimage-native-code={yes*|no}              Use native code from system image if available\n"
    " --compiled-modules={yes*|no|existing|strict}  Enable or disable incremental precompilation of\n"
    "                                               modules. The `existing` option allows use of existing\n"
    "                                               compiled modules that were previously precompiled,\n"
    "                                               but disallows creation of new precompile files.\n"
    "                                               The `strict` option is similar, but will error if no\n"
    "                                               precompile file is found.\n"
    " --pkgimages={yes*|no|existing}                Enable or disable usage of native code caching in the\n"
    "                                               form of pkgimages. The `existing` option allows use\n"
    "                                               of existing pkgimages but disallows creation of new\n"
    "                                               ones ($)\n"
    " --cache[={yes*|no}]                           Save the package and Base code a script compiles\n"
    "                                               on its first run, and load it on later runs of\n"
    "                                               the same script\n\n"

    // actions
    " -e, --eval <expr>                             Evaluate <expr>\n"
    " -E, --print <expr>                            Evaluate <expr> and display the result\n"
    " -m, --module <Package> [args]                 Run entry point of `Package` (`@main` function) with\n"
    "                                               `args'.\n"
    " -L, --load <file>                             Load <file> immediately on all processors\n\n"

    // parallel options
    " -t, --threads {auto|N[,auto|M]}               Enable N[+M] threads; N threads are assigned to the\n"
    "                                               `default` threadpool, and if M is specified, M\n"
    "                                               threads are assigned to the `interactive`\n"
    "                                               threadpool; `auto` tries to infer a useful\n"
    "                                               default number of threads to use but the exact\n"
    "                                               behavior might change in the future. Currently sets\n"
    "                                               N to the number of CPUs assigned to this Julia\n"
    "                                               process based on the OS-specific affinity assignment\n"
    "                                               interface if supported (Linux and Windows) or to the\n"
    "                                               number of CPU threads if not supported (MacOS) or if\n"
    "                                               process affinity is not configured, and sets M to 1.\n"
#if defined(WITH_THIRD_PARTY_HEAP) && WITH_THIRD_PARTY_HEAP == 1 // MMTk
    " --gcthreads=N[,M]                             Use N threads for the mark phase of GC and M\n"
    "                                               (0 <= M <= N) threads for concurrent GC work.\n"
    "                                               N is set to the number of compute threads and\n"
    "                                               M is set to 0 if unspecified.\n"
#else
    " --gcthreads=N[,M]                             Use N threads for the mark phase of GC and M (0 or 1)\n"
    "                                               threads for the concurrent sweeping phase of GC.\n"
    "                                               N is set to the number of compute threads and\n"
    "                                               M is set to 0 if unspecified.\n"
#endif
    " -p, --procs {N|auto}                          Integer value N launches N additional local worker\n"
    "                                               processes `auto` launches as many workers as the\n"
    "                                               number of local CPU threads (logical cores).\n"
    " --machine-file <file>                         Run processes on hosts listed in <file>\n\n"

    // interactive options
    " -i, --interactive                             Interactive mode; REPL runs and\n"
    "                                               `isinteractive()` is true.\n"
    " -q, --quiet                                   Quiet startup: no banner, suppress REPL warnings,\n"
    "                                               and no report of precompilation that loading a\n"
    "                                               package triggers outside the REPL\n"
    " --banner={yes|no|short|auto*}                 Enable or disable startup banner\n"
    " --color={yes|no|auto*}                        Enable or disable color text\n"
    " --history-file={yes*|no}                      Load or save history\n\n"

    // error and warning options
    " --depwarn={yes|no*|error}                     Enable or disable syntax and method deprecation\n"
    "                                               warnings (`error` turns warnings into errors)\n"
    " --warn-overwrite={yes|no*}                    Enable or disable method overwrite warnings\n"
    " --warn-scope={yes*|no}                        Enable or disable warning for ambiguous top-level\n"
    "                                               scope\n\n"

    // code generation options
    " -C, --cpu-target <target>                     Limit usage of CPU features up to <target>; set to\n"
    "                                               `help` to see the available options\n"
    " -O, --optimize={0|1|2*|3}                     Set the optimization level (level 3 if `-O` is used\n"
    "                                               without a level) ($)\n"
    " --min-optlevel={0*|1|2|3}                     Set a lower bound on the optimization level\n"
#ifdef JL_DEBUG_BUILD
    " -g, --debug-info=[{0|1|2*}]                   Set the level of debug info generation in the\n"
    "                                               julia-debug build ($)\n"
#else
    " -g, --debug-info=[{0|1*|2}]                   Set the level of debug info generation (level 2 if\n"
    "                                               `-g` is used without a level) ($)\n"
#endif
    " --inline={yes*|no}                            Control whether inlining is permitted, including\n"
    "                                               overriding @inline declarations\n"
    " --check-bounds={yes|no|auto*}                 Emit bounds checks always, never, or respect\n"
    "                                               @inbounds declarations ($)\n"
    " --math-mode={ieee|user*}                      Always follow `ieee` floating point semantics or\n"
    "                                               respect `@fastmath` declarations\n\n"
#ifdef USE_POLLY
    " --polly={yes*|no}                             Enable or disable the polyhedral optimizer Polly\n"
    "                                               (overrides @polly declaration)\n"
#endif

    // instrumentation options
    " --code-coverage[={none*|user|all}]            Record coverage for source lines (omitting setting is\n"
    "                                               equivalent to `user`)\n"
    " --code-coverage=@<paths>                      Record coverage only for files that fall under the\n"
    "                                               given files/directories, separated by `:` (`;` on\n"
    "                                               Windows). The `@` prefix is required to select this\n"
    "                                               option. A `@` with no path will track the current\n"
    "                                               directory.\n"

    " --code-coverage=-<paths>                      Record no coverage for files under these paths,\n"
    "                                               separated by `:` (`;` on Windows). Without another\n"
    "                                               setting, coverage is recorded for all other files.\n"
    " --code-coverage=tracefile.info                Append coverage information to the LCOV tracefile\n"
    "                                               (filename supports format tokens)\n"
    " --code-coverage-mode={hit*|count}             Record whether each line ran (`hit`, the default)\n"
    "                                               or collect execution counts (`count`, which may be\n"
    "                                               approximate when code runs on multiple threads)\n"
// TODO: These TOKENS are defined in `runtime_ccall.cpp`. A more verbose `--help` should include that list here.
    " --track-allocation[={none*|user|all}]         Count bytes allocated by each source line (omitting\n"
    "                                               setting is equivalent to `user`)\n"
    " --track-allocation=@<paths>                   Count bytes but only in files that fall under the\n"
    "                                               given files/directories, separated by `:` (`;` on\n"
    "                                               Windows). The `@` prefix is required\n"
    "                                               to select this option. A `@` with no path will track\n"
    "                                               the current directory.\n"
    " --bug-report=KIND                             Launch a bug report session. It can be used to start\n"
    "                                               a REPL, run a script, or evaluate expressions. It\n"
    "                                               first tries to use BugReporting.jl installed in\n"
    "                                               current environment and falls back to the latest\n"
    "                                               compatible BugReporting.jl if not. For more\n"
    "                                               information, see --bug-report=help.\n\n"
    " --heap-size-hint=<size>[<unit>]               Forces garbage collection if memory usage is higher\n"
    "                                               than the given value. The value may be specified as a\n"
    "                                               number of bytes, optionally in units of: B,\n"
    "                                               K (kibibytes), M (mebibytes), G (gibibytes),\n"
    "                                               T (tebibytes), or % (percentage of physical memory,\n"
    "                                               or of the cgroup memory limit if lower).\n\n"
;

static const char opts_hidden[] =
    "Switches (a '*' marks the default value, if applicable):\n\n"
    " Option                                        Description\n"
    " ---------------------------------------------------------------------------------------------------\n"
    // code generation options
    " --compile={yes*|no|all|min}                   Enable or disable JIT compiler, or request exhaustive\n"
    "                                               or minimal compilation\n\n"

    // compiler output options
    " --output-o <name>                             Generate an object file (including system image data)\n"
    " --output-ji <name>                            Generate a system image data file (.ji)\n"
    " --strip-metadata                              Remove docstrings and source location info from\n"
    "                                               system image\n"
    " --strip-ir                                    Remove IR (intermediate representation) of compiled\n"
    "                                               functions\n"
    " --compress-sysimage={yes|no*}                 Compress the sys/pkgimage heap at the expense of\n"
    "                                               slightly increased load time.\n"
    "\n"

    // compiler debugging and experimental (see the devdocs for tips on using these options)
    " --experimental                                Enable the use of experimental (alpha) features\n"
    " --output-unopt-bc <name>                      Generate unoptimized LLVM bitcode (.bc)\n"
    " --output-bc <name>                            Generate LLVM bitcode (.bc)\n"
    " --output-asm <name>                           Generate an assembly file (.s)\n"
    " --output-incremental={yes|no*}                Generate an incremental output file (rather than\n"
    "                                               complete)\n"
    " --timeout-for-safepoint-straggler <seconds>   If this value is set, then we will dump the backtrace\n"
    "                                               for a thread that fails to reach a safepoint within\n"
    "                                               the specified time\n"
    " --trace-compile={stderr|name}                 Print precompile statements for methods compiled\n"
    "                                               during execution or save to stderr or a path. Methods\n"
    "                                               that were recompiled are printed in yellow or with\n"
    "                                               a trailing comment if color is not supported\n"
    " --trace-compile-timing                        If --trace-compile is enabled show how long each took\n"
    "                                               to compile in ms\n"
    " --task-metrics={yes|no*}                      Enable collection of per-task timing data.\n"
    " --image-codegen                               Force generate code in imaging mode\n"
    " --permalloc-pkgimg={yes|no*}                  Copy the data section of package images into memory\n\n"

    " --trim={no*|safe|unsafe|unsafe-warn}          Build a sysimage including only code provably\n"
    "                                               reachable from methods marked by calling\n"
    "                                               `entrypoint`. In unsafe mode, the resulting binary\n"
    "                                               might be missing needed code and can throw errors.\n"
    "                                               With unsafe-warn warnings will be printed for\n"
    "                                               dynamic call sites that might lead to such errors.\n"
    "                                               In safe mode compile-time errors are given instead.\n"
    " --trace-eval={loc|full|no*}                   Show the expression being evaluated before eval.\n"
    " --hard-heap-limit=<size>[<unit>]              Set a hard limit on the heap size: if we ever\n"
    "                                               go above this limit, we will abort. The value\n"
    "                                               may be specified as a number of bytes,\n"
    "                                               optionally in units of: B, K (kibibytes),\n"
    "                                               M (mebibytes), G (gibibytes) or T (tebibytes).\n"
    " --heap-target-increment=<size>[<unit>]        Set an upper bound on how much the heap\n"
    "                                               target can increase between consecutive\n"
    "                                               collections. The value may be specified as\n"
    "                                               a number of bytes, optionally in units of:\n"
    "                                               B, K (kibibytes), M (mebibytes), G (gibibytes)\n"
    "                                               or T (tebibytes).\n"
    " --gc-sweep-always-full                        Makes the GC always do a full sweep of the heap\n"
    " --target-sanitize=memory                      Instrument generated code for MemorySanitizer.\n"
    " --target-sanitize=thread                      Instrument generated code for ThreadSanitizer.\n"
    " --target-sanitize=address                     Instrument generated code for AddressSanitizer.\n"
    "                                               The above options control the instrumentation of\n"
    "                                               code generated by --output-* only. JITed code is\n"
    "                                               instrumented if Julia itself is built with\n"
    "                                               sanitizers.\n"
;

JL_DLLEXPORT void jl_parse_opts(int *argcp, char ***argvp)
{
    // ensure the defaults are in place before parsing over them; a no-op when
    // the loader (or a previous call) already initialized the options, but a
    // static build may parse options (e.g. from a constructor) before any
    // other runtime entry point has run
    jl_init_options();
    enum { opt_machinefile = 300,
           opt_color,
           opt_history_file,
           opt_startup_file,
           opt_compile,
           opt_code_coverage,
           opt_code_coverage_mode,
           opt_track_allocation,
           opt_check_bounds,
           opt_output_unopt_bc,
           opt_output_bc,
           opt_depwarn,
           opt_warn_overwrite,
           opt_warn_scope,
           opt_inline,
           opt_polly,
           opt_timeout_for_safepoint_straggler,
           opt_trace_compile,
           opt_trace_compile_timing,
           opt_trace_dispatch,
           opt_task_metrics,
           opt_math_mode,
           opt_worker,
           opt_bind_to,
           opt_handle_signals,
           opt_optlevel_min,
           opt_output_o,
           opt_output_asm,
           opt_output_ji,
           opt_use_precompiled,
           opt_use_compilecache,
           opt_incremental,
           opt_help_hidden,
           opt_banner,
           opt_sysimage_native_code,
           opt_compiled_modules,
           opt_pkgimages,
           opt_machine_file,
           opt_bug_report,
           opt_image_codegen,
           opt_rr_detach,
           opt_strip_metadata,
           opt_strip_ir,
           opt_heap_size_hint,
           opt_hard_heap_limit,
           opt_heap_target_increment,
           opt_gc_sweep_always_full,
           opt_gc_threads,
           opt_permalloc_pkgimg,
           opt_trim,
           opt_trace_eval,
           opt_script_cache,
           opt_experimental_features,
           opt_compress_sysimage,
           opt_target_sanitize,
    };
    static const char* const shortopts = "+vhqH:e:E:L:J:C:it:p:O:g:m:P:";
    static const struct option longopts[] = {
        // exposed command line options
        // NOTE: This set of required arguments need to be kept in sync
        // with the required arguments defined in base/options.jl `struct JLOptions`
        { "version",         no_argument,       0, 'v' },
        { "help",            no_argument,       0, 'h' },
        { "help-hidden",     no_argument,       0, opt_help_hidden },
        { "interactive",     no_argument,       0, 'i' },
        { "quiet",           no_argument,       0, 'q' },
        { "banner",          required_argument, 0, opt_banner },
        { "home",            required_argument, 0, 'H' },
        { "eval",            required_argument, 0, 'e' },
        { "module",          required_argument, 0, 'm' },
        { "print",           required_argument, 0, 'E' },
        { "load",            required_argument, 0, 'L' },
        { "bug-report",      required_argument, 0, opt_bug_report },
        { "sysimage",        required_argument, 0, 'J' },
        { "sysimage-native-code", required_argument, 0, opt_sysimage_native_code },
        { "compiled-modules",required_argument, 0, opt_compiled_modules },
        { "pkgimages",       required_argument, 0, opt_pkgimages },
        { "cpu-target",      required_argument, 0, 'C' },
        { "procs",           required_argument, 0, 'p' },
        { "threads",         required_argument, 0, 't' },
        { "gcthreads",       required_argument, 0, opt_gc_threads },
        { "machine-file",    required_argument, 0, opt_machine_file },
        { "project",         optional_argument, 0, 'P' },
        { "color",           required_argument, 0, opt_color },
        { "history-file",    required_argument, 0, opt_history_file },
        { "startup-file",    required_argument, 0, opt_startup_file },
        { "compile",         required_argument, 0, opt_compile },
        { "code-coverage",   optional_argument, 0, opt_code_coverage },
        { "code-coverage-mode", required_argument, 0, opt_code_coverage_mode },
        { "track-allocation",optional_argument, 0, opt_track_allocation },
        { "optimize",        optional_argument, 0, 'O' },
        { "min-optlevel",    optional_argument, 0, opt_optlevel_min },
        { "debug-info",      optional_argument, 0, 'g' },
        { "check-bounds",    required_argument, 0, opt_check_bounds },
        { "output-bc",       required_argument, 0, opt_output_bc },
        { "output-unopt-bc", required_argument, 0, opt_output_unopt_bc },
        { "output-o",        required_argument, 0, opt_output_o },
        { "output-asm",      required_argument, 0, opt_output_asm },
        { "output-ji",       required_argument, 0, opt_output_ji },
        { "output-incremental",required_argument, 0, opt_incremental },
        { "depwarn",         required_argument, 0, opt_depwarn },
        { "warn-overwrite",  required_argument, 0, opt_warn_overwrite },
        { "warn-scope",      required_argument, 0, opt_warn_scope },
        { "inline",          required_argument, 0, opt_inline },
        { "polly",           required_argument, 0, opt_polly },
        { "timeout-for-safepoint-straggler", required_argument, 0, opt_timeout_for_safepoint_straggler },
        { "trace-compile",   required_argument, 0, opt_trace_compile },
        { "trace-compile-timing",  no_argument, 0, opt_trace_compile_timing },
        { "trace-dispatch",  required_argument, 0, opt_trace_dispatch },
        { "task-metrics",    required_argument, 0, opt_task_metrics },
        { "math-mode",       required_argument, 0, opt_math_mode },
        { "handle-signals",  required_argument, 0, opt_handle_signals },
        // hidden command line options
        { "experimental",    no_argument,       0, opt_experimental_features },
        { "worker",          optional_argument, 0, opt_worker },
        { "bind-to",         required_argument, 0, opt_bind_to },
        { "lisp",            no_argument,       0, 1 },
        { "image-codegen",   no_argument,       0, opt_image_codegen },
        { "rr-detach",       no_argument,       0, opt_rr_detach },
        { "strip-metadata",  no_argument,       0, opt_strip_metadata },
        { "strip-ir",        no_argument,       0, opt_strip_ir },
        { "permalloc-pkgimg",required_argument, 0, opt_permalloc_pkgimg },
        { "heap-size-hint",  required_argument, 0, opt_heap_size_hint },
        { "hard-heap-limit", required_argument, 0, opt_hard_heap_limit },
        { "heap-target-increment", required_argument, 0, opt_heap_target_increment },
        { "gc-sweep-always-full", no_argument, 0, opt_gc_sweep_always_full },
        { "trim",  optional_argument, 0, opt_trim },
        { "compress-sysimage", required_argument, 0, opt_compress_sysimage },
        { "trace-eval",       optional_argument, 0, opt_trace_eval },
        { "cache",            optional_argument, 0, opt_script_cache },
        { "target-sanitize", required_argument, 0, opt_target_sanitize },
        { 0, 0, 0, 0 }
    };

    // If CPUID specific binaries are enabled, this varies between runs, so initialize
    // it here, rather than as part of the static initialization above.
    jl_options.image_file = jl_get_default_sysimg_path();
    jl_options.cmds = NULL;

    int ncmds = 0;
    const char **cmds = NULL;
    int codecov = JL_LOG_NONE;
    int malloclog = JL_LOG_NONE;
    int argc = *argcp;
    char **argv = *argvp;
    char *endptr;
    opterr = 0; // suppress getopt warning messages
    while (1) {
        int lastind = optind;
        int c = getopt_long(argc, argv, shortopts, longopts, 0);
        if (c == -1) break;
restart_switch:
        switch (c) {
        case 0:
            break;
        case 1:
            jl_errorf("--lisp must be specified as the first argument");
            break;
        case '?':
        case ':':
            if (optopt) {
                if (optopt == 'g') {
                    c = 'g';
                    goto restart_switch;
                }
                for (const struct option *o = longopts; o->val; o++) {
                    if (optopt == o->val) {
                        if (o->has_arg == optional_argument) {
                            c = o->val;
                            goto restart_switch;
                        }
                        else {
                            const char *problem = o->has_arg ? "is missing an argument" : "does not accept an argument";
                            if (o->val <= 0xff && strchr(shortopts, o->val)) {
                                jl_errorf("option `-%c/--%s` %s", o->val, o->name, problem);
                            }
                            else {
                                jl_errorf("option `--%s` %s", o->name, problem);
                            }
                        }
                    }
                }
                jl_errorf("unknown option `-%c`", optopt);
            }
            else {
                jl_errorf("unknown option `%s`", argv[lastind]);
            }
            break;
        case 'v': // version
            jl_safe_fprintf(ios_stdout, "julia version %s\n", JULIA_VERSION_STRING);
            exit(0);
        case 'h': // help
            ios_puts(usage, ios_stdout);
            ios_puts(opts, ios_stdout);
            ios_flush(ios_stdout);
            exit(0);
        case opt_help_hidden:
            ios_puts(usage, ios_stdout);
            ios_puts(opts_hidden, ios_stdout);
            ios_flush(ios_stdout);
            exit(0);
        case 'g': // debug info
            if (optarg != NULL) {
                if (!strcmp(optarg,"0"))
                    jl_options.debug_level = 0;
                else if (!strcmp(optarg,"1"))
                    jl_options.debug_level = 1;
                else if (!strcmp(optarg,"2"))
                    jl_options.debug_level = 2;
                else
                    jl_errorf("julia: invalid argument to -g (%s)", optarg);
                break;
            }
            else {
                jl_options.debug_level = 2;
            }
            break;
        case 'H': // home
            jl_options.julia_bindir = strdup(optarg);
            if (!jl_options.julia_bindir)
                jl_errorf("fatal error: failed to allocate memory: %s", strerror(errno));
            break;
        case 'e': // eval
        case 'E': // print
        case 'L': // load
        case 'm': // module
        case opt_bug_report: // bug
        {
            size_t sz = strlen(optarg) + 1;
            char *arg = (char*)malloc_s(sz + 1);
            const char **newcmds;
            arg[0] = c == opt_bug_report ? 'B' : c;
            memcpy(arg + 1, optarg, sz);
            newcmds = (const char**)realloc_s(cmds, (ncmds + 2) * sizeof(char*));
            cmds = newcmds;
            cmds[ncmds] = arg;
            ncmds++;
            cmds[ncmds] = 0;
            jl_options.cmds = cmds;
            if (c == 'm') {
                optind -= 1;
                goto parsing_args_done;
            }
            break;
        }
        case 'J': // sysimage
            jl_options.image_file = strdup(optarg);
            if (!jl_options.image_file)
                jl_errorf("fatal error: failed to allocate memory: %s", strerror(errno));
            jl_options.image_file_specified = 1;
            break;
        case 'q': // quiet
            jl_options.quiet = 1;
            if (jl_options.banner < 0)
                jl_options.banner = 0;
            break;
        case opt_banner: // banner
            if (!strcmp(optarg, "yes"))
                jl_options.banner = 1;
            else if (!strcmp(optarg, "no"))
                jl_options.banner = 0;
            else if (!strcmp(optarg, "auto"))
                jl_options.banner = -1;
            else if (!strcmp(optarg, "short"))
                jl_options.banner = 2;
            else
                jl_errorf("julia: invalid argument to --banner={yes|no|auto|short} (%s)", optarg);
            break;
        case opt_experimental_features:
            jl_options.use_experimental_features = JL_OPTIONS_USE_EXPERIMENTAL_FEATURES_YES;
            break;
        case opt_sysimage_native_code:
            if (!strcmp(optarg,"yes")) {
                jl_options.use_sysimage_native_code = JL_OPTIONS_USE_SYSIMAGE_NATIVE_CODE_YES;
            }
            else if (!strcmp(optarg,"no")) {
                jl_options.use_sysimage_native_code = JL_OPTIONS_USE_SYSIMAGE_NATIVE_CODE_NO;
                if (jl_options.depwarn == JL_OPTIONS_DEPWARN_ERROR)
                    jl_errorf("julia: --sysimage-native-code=no is deprecated");
                else if (jl_options.depwarn == JL_OPTIONS_DEPWARN_ON)
                    jl_safe_printf("WARNING: --sysimage-native-code=no is deprecated\n");
            }
            else {
                jl_errorf("julia: invalid argument to --sysimage-native-code={yes|no} (%s)", optarg);
            }
            break;
        case opt_compiled_modules:
            if (!strcmp(optarg,"yes"))
                jl_options.use_compiled_modules = JL_OPTIONS_USE_COMPILED_MODULES_YES;
            else if (!strcmp(optarg,"no"))
                jl_options.use_compiled_modules = JL_OPTIONS_USE_COMPILED_MODULES_NO;
            else if (!strcmp(optarg,"existing"))
                jl_options.use_compiled_modules = JL_OPTIONS_USE_COMPILED_MODULES_EXISTING;
            else if (!strcmp(optarg,"strict"))
                jl_options.use_compiled_modules = JL_OPTIONS_USE_COMPILED_MODULES_STRICT;
            else
                jl_errorf("julia: invalid argument to --compiled-modules={yes|no|existing|strict} (%s)", optarg);
            break;
        case opt_pkgimages:
            if (!strcmp(optarg,"yes"))
                jl_options.use_pkgimages = JL_OPTIONS_USE_PKGIMAGES_YES;
            else if (!strcmp(optarg,"no"))
                jl_options.use_pkgimages = JL_OPTIONS_USE_PKGIMAGES_NO;
            else if (!strcmp(optarg,"existing"))
                jl_options.use_pkgimages = JL_OPTIONS_USE_PKGIMAGES_EXISTING;
            else
                jl_errorf("julia: invalid argument to --pkgimages={yes|no|existing} (%s)", optarg);
            break;
        case 'C': // cpu-target
            jl_options.cpu_target = strdup(optarg);
            if (!jl_options.cpu_target)
                jl_error("julia: failed to allocate memory");
            break;
        case 't': // threads
        {
            errno = 0;
            jl_options.nthreadpools = 2;
            // By default:
            // default threads = -1 (== "auto")
            long nthreads = -1;
            // interactive threads = 1, or 0 if generating output
            long nthreadsi = jl_generating_output() ? 0 : 1;

            if (!strncmp(optarg, "auto", 4)) {
                jl_options.nthreads = -1;
                if (optarg[4] == ',') {
                    if (!strncmp(&optarg[5], "auto", 4))
                        nthreadsi = 1;
                    else {
                        errno = 0;
                        nthreadsi = strtol(&optarg[5], &endptr, 10);
                        if (errno != 0 || endptr == &optarg[5] || *endptr != 0 || nthreadsi < 0 || nthreadsi >= INT16_MAX)
                            jl_errorf("julia: -t,--threads=auto,<m>; m must be an integer >= 0");
                    }
                }
            }
            else {
                nthreads = strtol(optarg, &endptr, 10);
                if (errno != 0 || optarg == endptr || nthreads < 1 || nthreads >= INT16_MAX)
                    jl_errorf("julia: -t,--threads=<n>[,auto|<m>]; n must be an integer >= 1");
                if (*endptr == ',') {
                    if (!strncmp(&endptr[1], "auto", 4))
                        nthreadsi = 1;
                    else {
                        errno = 0;
                        char *endptri;
                        nthreadsi = strtol(&endptr[1], &endptri, 10);
                        // Allow 0 for interactive
                        if (errno != 0 || endptri == &endptr[1] || *endptri != 0 || nthreadsi < 0 || nthreadsi >= INT16_MAX)
                            jl_errorf("julia: -t,--threads=<n>,<m>; m must be an integer >= 0");
                        if (nthreadsi == 0)
                            jl_options.nthreadpools = 1;
                    }
                } else if (nthreads == 1) { // User asked for 1 thread so don't add an interactive one
                    jl_options.nthreadpools = 1;
                    nthreadsi = 0;
                }
                jl_options.nthreads = nthreads + nthreadsi;
            }
            assert(jl_options.nthreadpools == 1 || jl_options.nthreadpools == 2);
            int16_t *ntpp = (int16_t *)malloc_s(jl_options.nthreadpools * sizeof(int16_t));
            ntpp[0] = (int16_t)nthreads;
            if (jl_options.nthreadpools == 2)
                ntpp[1] = (int16_t)nthreadsi;
            jl_options.nthreads_per_pool = ntpp;
            break;
        }
        case 'p': // procs
            errno = 0;
            if (!strcmp(optarg,"auto")) {
                jl_options.nprocs = jl_effective_threads();
            }
            else {
                long nprocs = strtol(optarg, &endptr, 10);
                if (errno != 0 || optarg == endptr || *endptr != 0 || nprocs < 1 || nprocs >= INT16_MAX)
                    jl_errorf("julia: -p,--procs=<n> must be an integer >= 1");
                jl_options.nprocs = (int)nprocs;
            }
            break;
        case opt_machine_file:
            jl_options.machine_file = strdup(optarg);
            if (!jl_options.machine_file)
                jl_error("julia: failed to allocate memory");
            break;
        case 'P':
            jl_options.project = optarg ? strdup(optarg) : "@.";
            break;
        case opt_color:
            if (!strcmp(optarg, "yes"))
                jl_options.color = JL_OPTIONS_COLOR_ON;
            else if (!strcmp(optarg, "no"))
                jl_options.color = JL_OPTIONS_COLOR_OFF;
            else if (!strcmp(optarg, "auto"))
                jl_options.color = JL_OPTIONS_COLOR_AUTO;
            else
                jl_errorf("julia: invalid argument to --color={yes|no|auto} (%s)", optarg);
            break;
        case opt_history_file:
            if (!strcmp(optarg,"yes"))
                jl_options.historyfile = JL_OPTIONS_HISTORYFILE_ON;
            else if (!strcmp(optarg,"no"))
                jl_options.historyfile = JL_OPTIONS_HISTORYFILE_OFF;
            else
                jl_errorf("julia: invalid argument to --history-file={yes|no} (%s)", optarg);
            break;
        case opt_startup_file:
            if (!strcmp(optarg,"yes"))
                jl_options.startupfile = JL_OPTIONS_STARTUPFILE_ON;
            else if (!strcmp(optarg,"no"))
                jl_options.startupfile = JL_OPTIONS_STARTUPFILE_OFF;
            else
                jl_errorf("julia: invalid argument to --startup-file={yes|no} (%s)", optarg);
            break;
        case opt_compile:
            if (!strcmp(optarg,"yes"))
                jl_options.compile_enabled = JL_OPTIONS_COMPILE_ON;
            else if (!strcmp(optarg,"no"))
                jl_options.compile_enabled = JL_OPTIONS_COMPILE_OFF;
            else if (!strcmp(optarg,"all"))
                jl_options.compile_enabled = JL_OPTIONS_COMPILE_ALL;
            else if (!strcmp(optarg,"min"))
                jl_options.compile_enabled = JL_OPTIONS_COMPILE_MIN;
            else
                jl_errorf("julia: invalid argument to --compile (%s)", optarg);
            break;
        case opt_code_coverage:
            if (optarg != NULL) {
                size_t endof = strlen(optarg);
                if (!strcmp(optarg, "user"))
                    codecov = JL_LOG_USER;
                else if (!strcmp(optarg, "all"))
                    codecov = JL_LOG_ALL;
                else if (!strcmp(optarg, "none"))
                    codecov = JL_LOG_NONE;
                else if (optarg[0] == '-' && optarg[1] != '\0') {
                    if (codecov == JL_LOG_NONE)
                        codecov = JL_LOG_ALL;
                    jl_options.coverage_exclude = optarg + 1; // skip `-`
                }
                else if (endof > 5 && !strcmp(optarg + endof - 5, ".info")) {
                    if (codecov == JL_LOG_NONE)
                        codecov = JL_LOG_ALL;
                    jl_options.output_code_coverage = optarg;
                }
                else if (!strncmp(optarg, "@", 1)) {
                    codecov = JL_LOG_PATH;
                    jl_options.tracked_path = optarg + 1; // skip `@`
                }
                else
                    jl_errorf("julia: invalid argument to --code-coverage (%s)", optarg);
                break;
            }
            else {
                codecov = JL_LOG_USER;
            }
            break;
        case opt_code_coverage_mode:
            if (!strcmp(optarg, "hit"))
                jl_options.code_coverage_mode = JL_COVERAGE_MODE_HIT;
            else if (!strcmp(optarg, "count"))
                jl_options.code_coverage_mode = JL_COVERAGE_MODE_COUNT;
            else
                jl_errorf("julia: invalid argument to --code-coverage-mode (%s)", optarg);
            break;
        case opt_track_allocation:
            if (optarg != NULL) {
                if (!strcmp(optarg,"user"))
                    malloclog = JL_LOG_USER;
                else if (!strcmp(optarg,"all"))
                    malloclog = JL_LOG_ALL;
                else if (!strcmp(optarg,"none"))
                    malloclog = JL_LOG_NONE;
                else if (!strncmp(optarg, "@", 1)) {
                    malloclog = JL_LOG_PATH;
                    jl_options.tracked_path = optarg + 1; // skip `@`
                }
                else
                    jl_errorf("julia: invalid argument to --track-allocation (%s)", optarg);
                break;
            }
            else {
                malloclog = JL_LOG_USER;
            }
            break;
        case 'O': // optimize
            if (optarg != NULL) {
                if (!strcmp(optarg,"0"))
                    jl_options.opt_level = 0;
                else if (!strcmp(optarg,"1"))
                    jl_options.opt_level = 1;
                else if (!strcmp(optarg,"2"))
                    jl_options.opt_level = 2;
                else if (!strcmp(optarg,"3"))
                    jl_options.opt_level = 3;
                else
                    jl_errorf("julia: invalid argument to -O (%s)", optarg);
                break;
            }
            else {
                jl_options.opt_level = 3;
            }
            break;
        case opt_optlevel_min: // minimum module optimize level
            if (optarg != NULL) {
                if (!strcmp(optarg,"0"))
                    jl_options.opt_level_min = 0;
                else if (!strcmp(optarg,"1"))
                    jl_options.opt_level_min = 1;
                else if (!strcmp(optarg,"2"))
                    jl_options.opt_level_min = 2;
                else if (!strcmp(optarg,"3"))
                    jl_options.opt_level_min = 3;
                else
                    jl_errorf("julia: invalid argument to --min-optlevel (%s)", optarg);
                break;
            }
            else {
                jl_options.opt_level_min = 0;
            }
            break;
        case 'i': // isinteractive
            jl_options.isinteractive = 1;
            break;
        case opt_check_bounds:
            if (!strcmp(optarg,"yes"))
                jl_options.check_bounds = JL_OPTIONS_CHECK_BOUNDS_ON;
            else if (!strcmp(optarg,"no"))
                jl_options.check_bounds = JL_OPTIONS_CHECK_BOUNDS_OFF;
            else if (!strcmp(optarg,"auto"))
                jl_options.check_bounds = JL_OPTIONS_CHECK_BOUNDS_DEFAULT;
            else
                jl_errorf("julia: invalid argument to --check-bounds={yes|no|auto} (%s)", optarg);
            break;
        case opt_output_bc:
            jl_options.outputbc = optarg;
            if (!jl_options.image_file_specified) jl_options.image_file = NULL;
            break;
        case opt_output_unopt_bc:
            jl_options.outputunoptbc = optarg;
            if (!jl_options.image_file_specified) jl_options.image_file = NULL;
            break;
        case opt_output_o:
            jl_options.outputo = optarg;
            if (!jl_options.image_file_specified) jl_options.image_file = NULL;
            break;
        case opt_output_asm:
            jl_options.outputasm = optarg;
            if (!jl_options.image_file_specified) jl_options.image_file = NULL;
            break;
        case opt_output_ji:
            jl_options.outputji = optarg;
            if (!jl_options.image_file_specified) jl_options.image_file = NULL;
            break;
        case opt_incremental:
            if (!strcmp(optarg,"yes"))
                jl_options.incremental = 1;
            else if (!strcmp(optarg,"no"))
                jl_options.incremental = 0;
            else
                jl_errorf("julia: invalid argument to --output-incremental={yes|no} (%s)", optarg);
            break;
        case opt_depwarn:
            if (!strcmp(optarg,"yes"))
                jl_options.depwarn = JL_OPTIONS_DEPWARN_ON;
            else if (!strcmp(optarg,"no"))
                jl_options.depwarn = JL_OPTIONS_DEPWARN_OFF;
            else if (!strcmp(optarg,"error"))
                jl_options.depwarn = JL_OPTIONS_DEPWARN_ERROR;
            else
                jl_errorf("julia: invalid argument to --depwarn={yes|no|error} (%s)", optarg);
            break;
        case opt_warn_overwrite:
            if (!strcmp(optarg,"yes"))
                jl_options.warn_overwrite = JL_OPTIONS_WARN_OVERWRITE_ON;
            else if (!strcmp(optarg,"no"))
                jl_options.warn_overwrite = JL_OPTIONS_WARN_OVERWRITE_OFF;
            else
                jl_errorf("julia: invalid argument to --warn-overwrite={yes|no} (%s)", optarg);
            break;
        case opt_warn_scope:
            if (!strcmp(optarg,"yes"))
                jl_options.warn_scope = JL_OPTIONS_WARN_SCOPE_ON;
            else if (!strcmp(optarg,"no"))
                jl_options.warn_scope = JL_OPTIONS_WARN_SCOPE_OFF;
            else
                jl_errorf("julia: invalid argument to --warn-scope={yes|no} (%s)", optarg);
            break;
        case opt_inline:
            if (!strcmp(optarg,"yes"))
                jl_options.can_inline = 1;
            else if (!strcmp(optarg,"no"))
                jl_options.can_inline = 0;
            else {
                jl_errorf("julia: invalid argument to --inline (%s)", optarg);
            }
            break;
        case opt_polly:
            if (!strcmp(optarg,"yes"))
                jl_options.polly = JL_OPTIONS_POLLY_ON;
            else if (!strcmp(optarg,"no"))
                jl_options.polly = JL_OPTIONS_POLLY_OFF;
            else {
                jl_errorf("julia: invalid argument to --polly (%s)", optarg);
            }
            break;
        case opt_trace_compile:
            jl_options.trace_compile = strdup(optarg);
            if (!jl_options.trace_compile)
                jl_errorf("fatal error: failed to allocate memory: %s", strerror(errno));
            break;
        case opt_trace_compile_timing:
            jl_options.trace_compile_timing = 1;
            break;
         case opt_trace_dispatch:
            jl_options.trace_dispatch = strdup(optarg);
            if (!jl_options.trace_dispatch)
                jl_errorf("fatal error: failed to allocate memory: %s", strerror(errno));
            break;
        case opt_math_mode:
            if (!strcmp(optarg,"ieee"))
                jl_options.fast_math = JL_OPTIONS_FAST_MATH_OFF;
            else if (!strcmp(optarg,"fast"))
                jl_options.fast_math = JL_OPTIONS_FAST_MATH_DEFAULT;
            else if (!strcmp(optarg,"user"))
                jl_options.fast_math = JL_OPTIONS_FAST_MATH_DEFAULT;
            else
                jl_errorf("julia: invalid argument to --math-mode={ieee|user} (%s)", optarg);
            break;
        case opt_worker:
            jl_options.worker = 1;
            if (optarg != NULL) {
                jl_options.cookie = strdup(optarg);
                if (!jl_options.cookie)
                    jl_error("julia: failed to allocate memory");
            }
            break;
        case opt_bind_to:
            jl_options.bindto = strdup(optarg);
            if (!jl_options.bindto)
                jl_error("julia: failed to allocate memory");
            break;
        case opt_handle_signals:
            if (!strcmp(optarg,"yes"))
                jl_options.handle_signals = JL_OPTIONS_HANDLE_SIGNALS_ON;
            else if (!strcmp(optarg,"no"))
                jl_options.handle_signals = JL_OPTIONS_HANDLE_SIGNALS_OFF;
            else
                jl_errorf("julia: invalid argument to --handle-signals (%s)", optarg);
            break;
        case opt_image_codegen:
            jl_options.image_codegen = 1;
            break;
        case opt_rr_detach:
            jl_options.rr_detach = 1;
            break;
        case opt_strip_metadata:
            jl_options.strip_metadata = 1;
            break;
        case opt_strip_ir:
            jl_options.strip_ir = 1;
            break;
        case opt_heap_size_hint:
            if (optarg != NULL)
                jl_options.heap_size_hint = parse_heap_size_option(optarg, "--heap-size-hint=<size>[<unit>]", 1);
            if (jl_options.heap_size_hint == 0)
                jl_errorf("julia: invalid memory size specified in --heap-size-hint=<size>[<unit>]");

            break;
        case opt_hard_heap_limit:
            if (optarg != NULL)
                jl_options.hard_heap_limit = parse_heap_size_option(optarg, "--hard-heap-limit=<size>[<unit>]", 0);
            if (jl_options.hard_heap_limit == 0)
                jl_errorf("julia: invalid memory size specified in --hard-heap-limit=<size>[<unit>]");
            break;
        case opt_heap_target_increment:
            if (optarg != NULL)
                jl_options.heap_target_increment = parse_heap_size_option(optarg, "--heap-target-increment=<size>[<unit>]", 0);
            if (jl_options.heap_target_increment == 0)
                jl_errorf("julia: invalid memory size specified in --heap-target-increment=<size>[<unit>]");
            break;
        case opt_gc_threads:
        {
            errno = 0;
            long nmarkthreads = strtol(optarg, &endptr, 10);
            if (errno != 0 || optarg == endptr || nmarkthreads < 1 || nmarkthreads >= INT16_MAX) {
                jl_errorf("julia: --gcthreads=<n>[,<m>]; n must be an integer >= 1");
            }
            jl_options.nmarkthreads = (int16_t)nmarkthreads;
            if (*endptr == ',') {
                errno = 0;
                char *endptri;
                long nsweepthreads = strtol(&endptr[1], &endptri, 10);
#if defined(WITH_THIRD_PARTY_HEAP) && WITH_THIRD_PARTY_HEAP == 1 // MMTk
                // MMTk uses `m` as the number of concurrent GC threads, which may be any
                // count up to the number of mark (GC) threads.
                if (errno != 0 || endptri == &endptr[1] || *endptri != 0 || nsweepthreads < 0 ||
                    nsweepthreads > nmarkthreads || nsweepthreads > INT8_MAX)
                    jl_errorf("julia: --gcthreads=<n>,<m>; m must be an integer with 0 <= m <= n");
#else
                if (errno != 0 || endptri == &endptr[1] || *endptri != 0 || nsweepthreads < 0 || nsweepthreads > 1)
                    jl_errorf("julia: --gcthreads=<n>,<m>; m must be 0 or 1");
#endif
                jl_options.nsweepthreads = (int8_t)nsweepthreads;
            }
        }
            break;
        case opt_permalloc_pkgimg:
            if (!strcmp(optarg,"yes"))
                jl_options.permalloc_pkgimg = 1;
            else if (!strcmp(optarg,"no"))
                jl_options.permalloc_pkgimg = 0;
            else
                jl_errorf("julia: invalid argument to --permalloc-pkgimg={yes|no} (%s)", optarg);
            break;
        case opt_timeout_for_safepoint_straggler:
        {
            errno = 0;
            long timeout = strtol(optarg, &endptr, 10);
            if (errno != 0 || optarg == endptr || timeout < 1 || timeout > INT16_MAX)
                jl_errorf("julia: --timeout-for-safepoint-straggler=<seconds>; seconds must be an integer between 1 and %d", INT16_MAX);
            jl_options.timeout_for_safepoint_straggler_s = (int16_t)timeout;
            break;
        }
        case opt_gc_sweep_always_full:
            jl_options.gc_sweep_always_full = 1;
            break;
        case opt_trim:
            if (optarg == NULL || !strcmp(optarg,"safe"))
                jl_options.trim = JL_TRIM_SAFE;
            else if (!strcmp(optarg,"no"))
                jl_options.trim = JL_TRIM_NO;
            else if (!strcmp(optarg,"unsafe"))
                jl_options.trim = JL_TRIM_UNSAFE;
            else if (!strcmp(optarg,"unsafe-warn"))
                jl_options.trim = JL_TRIM_UNSAFE_WARN;
            else
                jl_errorf("julia: invalid argument to --trim={safe|no|unsafe|unsafe-warn} (%s)", optarg);
            break;
        case opt_trace_eval:
            if (optarg == NULL || !strcmp(optarg,"loc"))
                jl_options.trace_eval = 1;
            else if (!strcmp(optarg,"full"))
                jl_options.trace_eval = 2;
            else if (!strcmp(optarg,"no"))
                jl_options.trace_eval = 0;
            else
                jl_errorf("julia: invalid argument to --trace-eval={yes|no} (%s)", optarg);
            break;
        case opt_script_cache:
            if (optarg == NULL || !strcmp(optarg, "yes"))
                jl_options.script_cache = 1;
            else if (!strcmp(optarg, "no"))
                jl_options.script_cache = 0;
            else
                jl_errorf("julia: invalid argument to --cache={yes|no} (%s)", optarg);
            break;
        case opt_task_metrics:
            if (!strcmp(optarg, "no"))
                jl_options.task_metrics = JL_OPTIONS_TASK_METRICS_OFF;
            else if (!strcmp(optarg, "yes"))
                jl_options.task_metrics = JL_OPTIONS_TASK_METRICS_ON;
            else
                jl_errorf("julia: invalid argument to --task-metrics={yes|no} (%s)", optarg);
            break;
        case opt_compress_sysimage:
            if (!strcmp(optarg,"yes"))
                jl_options.compress_sysimage = 1;
            else if (!strcmp(optarg,"no"))
                jl_options.compress_sysimage = 0;
            break;
        case opt_target_sanitize:
            if (!strcmp(optarg, "memory"))
                jl_options.target_sanitize_memory = 1;
            else if (!strcmp(optarg, "thread"))
                jl_options.target_sanitize_thread = 1;
            else if (!strcmp(optarg, "address"))
                jl_options.target_sanitize_address = 1;
            else
                jl_errorf("julia: invalid argument to --target-sanitize={memory|thread|address} (%s)", optarg);
            break;
        default:
            jl_errorf("julia: unhandled option -- %c\n"
                      "This is a bug, please report it.", c);
        }
    }
    jl_options.program_file = optind < argc ? strdup(argv[optind]) : "";
    parsing_args_done:
    if (!jl_options.use_experimental_features) {
        if (jl_options.trim != JL_TRIM_NO)
            jl_errorf("julia: --trim is an experimental feature, you must enable it with --experimental");
    }
    jl_options.code_coverage = codecov;
    jl_options.malloc_log = malloclog;
    bool_t emit_native = jl_options.outputo || jl_options.outputbc ||
                         jl_options.outputunoptbc || jl_options.outputasm;
    if (jl_options.compress_sysimage && !emit_native && jl_options.outputji) {
        jl_safe_printf(
            "WARNING: --compress-sysimage=yes is unsupported when emitting non-split .ji; disabling.\n");
        jl_options.compress_sysimage = 0;
    }
    int proc_args = *argcp < optind ? *argcp : optind;
    *argvp += proc_args;
    *argcp -= proc_args;
}

JL_DLLEXPORT ssize_t jl_sizeof_jl_options(void)
{
    return sizeof(jl_options_t);
}

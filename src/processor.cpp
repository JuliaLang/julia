// This file is a part of Julia. License is MIT: https://julialang.org/license

// Processor feature detection and dispatch using the cpufeatures library.
// CPU/feature tables are generated from LLVM's TableGen data and committed
// to https://github.com/JuliaLang/cpufeatures
//
// On LLVM version bump:
//   1. cd cpufeatures && make -f Makefile.generate LLVM_VER=<new>
//   2. Review and commit regenerated generated/ headers
//   3. Update Julia's deps/cpufeatures.version with the new commit hash
//   4. The static_assert below will catch major version mismatches

#include "processor.h"

#include "julia.h"
#include "julia_internal.h"

#include <algorithm>
#include <climits>
#include <vector>
#include <string>

#include "julia_assert.h"

#ifndef _OS_WINDOWS_
#include <dlfcn.h>
#endif


// Forward declarations for sysimage CPU target storage
static std::string sysimage_cpu_target;
void jl_set_sysimage_cpu_target(const char *cpu_target);

namespace {

// Load sysimg/pkgimg, use the callback for dispatch and perform all relocations
template<typename F>
static inline jl_image_t load_sysimg_target(jl_image_buf_t image, F &&callback, void *ctx, bool is_sysimg)
{
    JL_TIMING(LOAD_IMAGE, LOAD_Processor);
    jl_image_t res{};
    res.coverage = image.coverage;

    if (image.kind != JL_IMAGE_KIND_SO)
        return res;

    const jl_image_pointers_t *pointers = (const jl_image_pointers_t *)image.pointers;
    const void *ids = pointers->target_data;

    // Set the sysimage CPU target from the stored string
    if (is_sysimg && pointers->cpu_target_string) {
        jl_set_sysimage_cpu_target(pointers->cpu_target_string);
    }

    jl_value_t* rejection_reason = nullptr;
    JL_GC_PUSH1(&rejection_reason);
    uint32_t target_idx = callback(ctx, ids, &rejection_reason);
    if (target_idx == UINT32_MAX) {
        jl_error(jl_string_ptr(rejection_reason));
    }
    JL_GC_POP();

    if (pointers->header->version != 1) {
        jl_error("Image file is not compatible with this version of Julia");
    }

    std::vector<void*> fvars(pointers->header->nfvars);
    std::vector<const char*> gvars(pointers->header->ngvars);

    std::vector<std::pair<uint32_t, void*>> clones;

    for (unsigned i = 0; i < pointers->header->nshards; i++) {
        auto shard = pointers->shards[i];

        void **fvar_shard = shard.fvar_ptrs;
        uintptr_t nfunc = *shard.fvar_count;
        assert(nfunc <= pointers->header->nfvars);
        const int32_t *reloc_slots = shard.clone_slots;
        const uint32_t nreloc = reloc_slots[0];
        reloc_slots++;
        const uint32_t *clone_idxs = shard.clone_idxs;
        void **clone_ptrs = shard.clone_ptrs;
        uint32_t tag_len = clone_idxs[0];
        clone_idxs++;

        assert(tag_len & jl_sysimg_tag_mask);
        std::vector<void**> base_ptrs(0);
        base_ptrs.push_back(fvar_shard);
        // Find target
        for (uint32_t i = 0; i < target_idx; i++) {
            uint32_t len = jl_sysimg_val_mask & tag_len;
            if (jl_sysimg_tag_mask & tag_len) {
                clone_idxs += len + 1;
                if (i != 0)
                    clone_ptrs += nfunc;
            }
            else {
                clone_ptrs += len;
                clone_idxs += len + 2;
            }
            tag_len = clone_idxs[-1];
            base_ptrs.push_back(tag_len & jl_sysimg_tag_mask ? clone_ptrs : nullptr);
        }

        bool clone_all = (tag_len & jl_sysimg_tag_mask) != 0;
        // Fill in return value
        if (clone_all) {
            // clone_all
            if (target_idx != 0) {
                fvar_shard = clone_ptrs;
            }
        }
        else {
            uint32_t base_idx = clone_idxs[0];
            assert(base_idx < target_idx);
            if (target_idx != 0) {
                fvar_shard = base_ptrs[base_idx];
                assert(fvar_shard);
            }
            clone_idxs++;
            unsigned start = clones.size();
            clones.resize(start + tag_len);
            auto idxs = shard.fvar_idxs;
            for (unsigned i = 0; i < tag_len; i++) {
                clones[start + i] = {(clone_idxs[i] & ~jl_sysimg_val_mask) | idxs[clone_idxs[i] & jl_sysimg_val_mask], clone_ptrs[i]};
            }
        }
        // Do relocation
        uint32_t reloc_i = 0;
        uint32_t len = jl_sysimg_val_mask & tag_len;
        for (uint32_t i = 0; i < len; i++) {
            uint32_t idx = clone_idxs[i];
            void *fptr;
            if (clone_all) {
                fptr = fvar_shard[idx];
            }
            else if (idx & jl_sysimg_tag_mask) {
                idx = idx & jl_sysimg_val_mask;
                fptr = clone_ptrs[i];
            }
            else {
                continue;
            }
            bool found = false;
            for (; reloc_i < nreloc; reloc_i++) {
                auto reloc_idx = ((const uint32_t*)reloc_slots)[reloc_i * 2];
                if (reloc_idx == idx) {
                    found = true;
                    const char *data_base = (const char*)shard.clone_slots;
                    auto slot = (const void**)(data_base + reloc_slots[reloc_i * 2 + 1]);
                    assert(slot);
                    *slot = fptr;
                }
                else if (reloc_idx > idx) {
                    break;
                }
            }
            assert(found && "Cannot find GOT entry for cloned function.");
            (void)found;
        }

        auto fidxs = shard.fvar_idxs;
        for (uint32_t i = 0; i < nfunc; i++) {
            fvars[fidxs[i]] = fvar_shard[i];
        }

        // .data base
        auto gidxs = shard.gvar_idxs;
        unsigned ngvars = shard.gvar_offsets[0];
        assert(ngvars <= pointers->header->ngvars);
        char *data_base = (char*)shard.gvar_offsets;
        for (uint32_t i = 0; i < ngvars; i++) {
            gvars[gidxs[i]] = data_base + shard.gvar_offsets[i+1];
        }
    }

    if (!fvars.empty()) {
        auto ptrs = (void**) malloc(sizeof(void*) * fvars.size());
        for (size_t i = 0; i < fvars.size(); i++) {
            assert(fvars[i] && "Missing function pointer!");
            ptrs[i] = fvars[i];
        }
        res.fptrs.ptrs = ptrs;
        res.fptrs.nptrs = fvars.size();
    }

    if (!gvars.empty()) {
        auto offsets = (int32_t*)malloc(sizeof(int32_t) * gvars.size());
        res.gvars_base = (const char*)pointers->header;
        for (size_t i = 0; i < gvars.size(); i++) {
            assert(gvars[i] && "Missing global variable pointer!");
            offsets[i] = gvars[i] - res.gvars_base;
        }
        res.gvars_offsets = offsets;
        res.ngvars = gvars.size();
    }

    if (!clones.empty()) {
        assert(!fvars.empty());
        std::sort(clones.begin(), clones.end(),
            [](const std::pair<uint32_t, const void*> &a, const std::pair<uint32_t, const void*> &b) {
                return (a.first & jl_sysimg_val_mask) < (b.first & jl_sysimg_val_mask);
        });
        auto clone_ptrs = (void**) malloc(sizeof(void*) * clones.size());
        auto clone_idxs = (uint32_t *) malloc(sizeof(uint32_t) * clones.size());
        for (size_t i = 0; i < clones.size(); i++) {
            clone_idxs[i] = clones[i].first;
            clone_ptrs[i] = clones[i].second;
        }
        res.fptrs.clone_idxs = clone_idxs;
        res.fptrs.clone_ptrs = clone_ptrs;
        res.fptrs.nclones = clones.size();
    }

    res.base = image.base;

    {
        void *pgcstack_func_slot = pointers->ptls->pgcstack_func_slot;
        void *pgcstack_key_slot = pointers->ptls->pgcstack_key_slot;
        jl_pgcstack_getkey((jl_get_pgcstack_func_t*)pgcstack_func_slot, (jl_pgcstack_key_t*)pgcstack_key_slot);

        size_t *tls_offset_idx = pointers->ptls->tls_offset;
        *tls_offset_idx = (uintptr_t)jl_tls_offset;
    }

    res.jl_small_typeof = pointers->jl_small_typeof;

    return res;
}

} // namespace

// Unified processor detection and dispatch using the cpufeatures library.
// Replaces processor_x86.cpp, processor_arm.cpp, and processor_fallback.cpp.
// No hand-maintained CPU/feature tables — all data comes from LLVM TableGen
// via generated headers committed to the cpufeatures repository.

// Include cpufeatures generated tables (defines FeatureBits, feature_table, etc.)
#if defined(_CPU_X86_64_) || defined(_CPU_X86_)
#include <cpufeatures/target_tables_x86_64.h>
#elif defined(_CPU_AARCH64_)
#include <cpufeatures/target_tables_aarch64.h>
#elif defined(__riscv) && __riscv_xlen == 64
#include <cpufeatures/target_tables_riscv64.h>
#else
#include <cpufeatures/target_tables_fallback.h>
#endif

#include <cpufeatures/target_parsing.h>
#include <cpufeatures/cross_arch.h>

// Verify the cpufeatures tables were generated from a compatible LLVM version.
#if defined(TARGET_TABLES_LLVM_VERSION_MAJOR) && defined(LLVM_VERSION_MAJOR)
static_assert(TARGET_TABLES_LLVM_VERSION_MAJOR <= LLVM_VERSION_MAJOR,
    "cpufeatures tables were generated with a newer LLVM major version than Julia uses");
#endif

// ============================================================================
// Debug output
// ============================================================================

static bool cpufeatures_debug_enabled() JL_NOTSAFEPOINT {
    static int enabled = -1;
    if (enabled == -1) {
        const char *debug_env = getenv("JULIA_DEBUG");
        enabled = debug_env && (strstr(debug_env, "cpufeatures") || strstr(debug_env, "all"));
    }
    return enabled;
}

#define CF_DEBUG(...) do { if (cpufeatures_debug_enabled()) jl_safe_printf(__VA_ARGS__); } while (0)

// ============================================================================
// Convert feature bits to a comma-separated string of feature names.
// Called from Julia's loading.jl to display ImageTarget features.
JL_DLLEXPORT jl_value_t *jl_feature_bits_to_string(const uint8_t *bits, int32_t nwords)
{
    tp::FeatureBits fb{};
    int copy_words = nwords < TARGET_FEATURE_WORDS ? nwords : TARGET_FEATURE_WORDS;
    memcpy(fb.bits, bits, copy_words * sizeof(uint64_t));
    auto str = tp::build_feature_string(fb);
    return jl_pchar_to_string(str.data(), str.size());
}

// ============================================================================
// Host CPU detection — thin wrappers around cpufeatures library
// ============================================================================

static inline const std::string &host_cpu_name()
{
    return tp::get_host_cpu_name();
}

static std::string get_host_feature_string()
{
    auto fb = tp::get_host_features();
    return tp::build_feature_string(fb);
}

// ============================================================================
// JIT target management
// ============================================================================

static std::vector<tp::LLVMTargetSpec> jit_targets;
// The sysimage clone selected at load time (unset until a sysimage is loaded).
static int32_t sysimage_matched_target_index = -1;
// Largest width in bits of each piece of a vector argument or return value (see
// `specsig_abi_type` in codegen.cpp). Set to the vector register width of the selected
// sysimage target when the JIT target has wider registers. 0 leaves vectors whole.
static int specsig_vector_bits = 0;
// The target of the processes that build package images for this session, when
// `JULIA_CPU_TARGET` sets one. A build process loads the caches of its dependencies, so
// the session only reuses a cache that this target can load.
static tp::LLVMTargetSpec pkgimage_build_target;
static bool has_pkgimage_build_target = false;
// A package image stores this width in bytes in bits 16-23 of the flags of its first
// target. It applies to all targets of the image.
static const uint32_t TF_SPECSIG_VECTOR_SHIFT = 16;

// Each target after target 0 must name an earlier target as its base.
// A partial target uses its base's copy of each function it skips.
// Only target 0 and `clone_all` targets have a complete set of functions.
static bool valid_target_bases(const std::vector<tp::LLVMTargetSpec> &specs, bool report) JL_NOTSAFEPOINT
{
    for (size_t i = 1; i < specs.size(); i++) {
        int base = specs[i].base;
        bool clone_all = (specs[i].flags & tp::TF_CLONE_ALL) != 0;
        if (base < 0 || (size_t)base >= i ||
            (!clone_all && base > 0 && !(specs[base].flags & tp::TF_CLONE_ALL))) {
            if (report)
                jl_safe_printf("Invalid base for cpu target %d (\"%s\"): it has to be %s\n",
                          (int)i, specs[i].cpu_name.c_str(),
                          clone_all ? "an earlier target" : "target 0 or an earlier `clone_all` target");
            return false;
        }
    }
    return true;
}

static void check_target_bases(const std::vector<tp::LLVMTargetSpec> &specs) JL_NOTSAFEPOINT
{
    if (!valid_target_bases(specs, true))
        exit(1);
}

#if defined(_CPU_X86_64_) || defined(_CPU_X86_)
// A copy of `spec` without the features that need vector registers wider than `bits`
// bits, to match image targets against.
static tp::LLVMTargetSpec narrow_vector_target(tp::LLVMTargetSpec spec, int bits) JL_NOTSAFEPOINT
{
    static const char *avx512[] = {
        "avx512f", "avx512dq", "avx512ifma", "avx512cd",
        "avx512bw", "avx512vl", "avx512vbmi", "avx512vpopcntdq",
        "avx512vbmi2", "avx512vnni", "avx512bitalg",
        "avx512vp2intersect", "avx512bf16", "avx512fp16", nullptr
    };
    static const char *avx[] = {
        "avx", "avx2", "fma", "f16c", "fma4", "xop",
        "vaes", "vpclmulqdq", nullptr
    };
    tp::FeatureBits to_disable{};
    for (const char **f = avx512; bits < 512 && *f; f++) {
        const tp::FeatureEntry *fe = tp::find_feature(*f);
        if (fe) tp::feature_set(&to_disable, fe->bit);
    }
    for (const char **f = avx; bits < 256 && *f; f++) {
        const tp::FeatureEntry *fe = tp::find_feature(*f);
        if (fe) tp::feature_set(&to_disable, fe->bit);
    }
    // This also disables the features that depend on these, such as avxvnni on avx2.
    tp::apply_feature_delta(&spec.en_features, tp::FeatureBits{}, to_disable);
    for (int w = 0; w < TARGET_FEATURE_WORDS; w++)
        spec.dis_features.bits[w] = tp::llvm_feature_mask.bits[w] & ~spec.en_features.bits[w];
    return spec;
}
#endif

#if defined(_CPU_X86_64_) || defined(_CPU_X86_)
// Index of a target of a package image that passes vectors in pieces of `session_bits`
// bits, or -1 if there is none.
//
// A target passes vectors in pieces of its own register width, or of `recorded_bits` bits
// if the image records a smaller width (0 means it records none).
//
// The target that fits the CPU best is tried first, then the one that fits best without
// the features that need registers wider than `session_bits` bits.
static int pkgimg_target_for_width(const std::vector<tp::LLVMTargetSpec> &image_targets, int recorded_bits,
                                   const tp::LLVMTargetSpec &target, int session_bits) JL_NOTSAFEPOINT
{
    auto matches = [&](const tp::TargetMatch &match) JL_NOTSAFEPOINT {
        if (match.best_idx < 0)
            return false;
        int bits = match.vreg_size * 8;
        if (recorded_bits && recorded_bits < bits)
            bits = recorded_bits;
        return bits == session_bits;
    };
    auto best = tp::match_targets(image_targets, target);
    if (matches(best))
        return best.best_idx;
    auto narrow = tp::match_targets(image_targets, narrow_vector_target(target, session_bits));
    return matches(narrow) ? narrow.best_idx : -1;
}
#endif

// If cpu_target starts with "sysimage", replace it with the target string
// stored in the loaded sysimage. Otherwise return as-is.
static std::string expand_sysimage_keyword(const char *cpu_target) JL_NOTSAFEPOINT
{
    if (!cpu_target || !*cpu_target)
        return "";
    std::string option(cpu_target);
    if (option.substr(0, 8) == "sysimage" && (option.size() == 8 || option[8] == ';')) {
        if (!sysimage_cpu_target.empty()) {
            std::string expanded = sysimage_cpu_target;
            if (option.size() > 8)
                expanded += option.substr(8);
            CF_DEBUG("[cpufeatures] expanded 'sysimage' -> '%s'\n", expanded.c_str());
            return expanded;
        }
        CF_DEBUG("[cpufeatures] WARNING: 'sysimage' keyword but no stored target, using 'native'\n");
        return "native";
    }
    return option;
}

extern "C" char *jl_expand_sysimage_keyword(const char *cpu_target)
{
    return strdup(expand_sysimage_keyword(cpu_target).c_str());
}

#if defined(_CPU_X86_64_) || defined(_CPU_X86_)
// LLVM selects vcvtneps2bf16 for f32-to-bf16 conversions despite the
// instruction unconditionally flushing subnormal inputs. Until LLVM provides
// a narrower workaround (llvm/llvm-project#221052), disable the feature groups
// that enable this instruction. This also disables other native x86 BF16
// operations, and the features that imply them (AVX10), which LLVM would
// disable anyway; listing them keeps the string's entries equal to what LLVM
// enables. Keep the feature bits intact because image matching uses them;
// only these strings control code generation. Explicit negatives are needed
// because the CPU name otherwise enables the features again.
static void disable_native_bf16_codegen(std::string &features) JL_NOTSAFEPOINT
{
    static const std::vector<const char*> names = []() JL_NOTSAFEPOINT {
        tp::FeatureBits to_disable{};
        for (const char *name : {"avx512bf16", "avxneconvert"}) {
            const tp::FeatureEntry *fe = tp::find_feature(name);
            assert(fe);
            tp::feature_set(&to_disable, fe->bit);
        }
        const tp::FeatureBits &mask = tp::get_llvm_feature_mask();
        tp::FeatureBits kept = mask;
        tp::apply_feature_delta(&kept, tp::FeatureBits{}, to_disable);
        std::vector<const char*> names;
        for (uint32_t i = 0; i < tp::num_features; i++) {
            const auto &feature = tp::feature_table[i];
            if (tp::feature_test(&mask, feature.bit) && !tp::feature_test(&kept, feature.bit))
                names.push_back(feature.name);
        }
        return names;
    }();
    std::string out;
    size_t pos = 0;
    do {
        size_t end = features.find(',', pos);
        if (end == std::string::npos)
            end = features.size();
        std::string tok = features.substr(pos, end - pos);
        bool skip = tok.size() < 2;
        for (auto name : names)
            if (!skip && tok.compare(1, std::string::npos, name) == 0)
                skip = true;
        if (!skip) {
            if (!out.empty())
                out += ',';
            out += tok;
        }
        pos = end + 1;
    } while (pos <= features.size());
    for (auto name : names) {
        if (!out.empty())
            out += ',';
        out += '-';
        out += name;
    }
    features = std::move(out);
}
#else
static void disable_native_bf16_codegen(std::string &) JL_NOTSAFEPOINT {}
#endif

#if defined(_CPU_RISCV64_)
// Generated code must follow the runtime's float ABI (see
// `createTargetMachine`). For a target without the extensions it needs, LLVM
// falls back to the soft-float ABI with only a warning, so always enable them
// (and `zicsr`, which F implies).
static void enable_float_abi_features(std::string &features) JL_NOTSAFEPOINT
{
#if defined(__riscv_float_abi_double)
    const char *abi_features = "+zicsr,+f,+d";
#elif defined(__riscv_float_abi_single)
    const char *abi_features = "+zicsr,+f";
#else
    const char *abi_features = "";
#endif
    if (*abi_features && !features.empty())
        features += ',';
    features += abi_features;
}
#else
static void enable_float_abi_features(std::string &) JL_NOTSAFEPOINT {}
#endif

// Apply Julia's adjustments to the LLVM feature string of a resolved target.
// Every target whose features reach code generation (the JIT, multiversioning
// clones, `@cpu_supports` CPU models) goes through this.
static void finalize_codegen_target(tp::LLVMTargetSpec &spec) JL_NOTSAFEPOINT
{
    disable_native_bf16_codegen(spec.cpu_features);
    enable_float_abi_features(spec.cpu_features);
}

static std::vector<tp::LLVMTargetSpec> resolve_codegen_targets(const std::string &targets) JL_NOTSAFEPOINT
{
    auto specs = tp::resolve_targets_for_llvm(targets);
    for (auto &spec : specs)
        finalize_codegen_target(spec);
    return specs;
}

static void init_jit_targets(const char *cpu_target, bool imaging) JL_NOTSAFEPOINT
{

    if (!jit_targets.empty())
        return;

    auto target_str = expand_sysimage_keyword(cpu_target);
    CF_DEBUG("[cpufeatures] init_jit_targets: '%s' imaging=%d\n",
             target_str.c_str(), imaging);

    if (target_str.empty())
        jl_error("Invalid target option: empty CPU name");

    auto specs = resolve_codegen_targets(target_str);

    if (specs.empty())
        jl_error("No targets specified");

    for (auto &s : specs) {
        CF_DEBUG("[cpufeatures]   target: name='%s' base=%d features=%s\n",
                 s.cpu_name.c_str(), s.base, s.cpu_features.c_str());
        jit_targets.push_back(std::move(s));
    }
}

// ============================================================================
// Sysimage / pkgimage target matching
// ============================================================================

// Name the image's targets and the features that `target` lacks for the
// closest one, using the same conflict test as `tp::match_targets`.
static std::string incompatible_target_msg(const std::vector<tp::LLVMTargetSpec> &image_targets,
                                           const tp::LLVMTargetSpec &target, bool is_sysimg)
{
    std::string msg = "Unable to find compatible target in cached code image.";
    if (image_targets.empty())
        return msg;
    std::string names;
    tp::FeatureBits closest_missing{};
    unsigned closest_n = UINT_MAX;
    size_t closest = 0;
    for (size_t i = 0; i < image_targets.size(); i++) {
        names += (i == 0 ? "" : ", ") + image_targets[i].cpu_name;
        tp::FeatureBits missing;
        tp::feature_and_out(&missing, &image_targets[i].en_features, &target.dis_features);
        tp::feature_andnot(&missing, &missing, &tp::uarch_feature_mask);
        unsigned n = tp::feature_popcount(&missing);
        if (n < closest_n) {
            closest_n = n;
            closest = i;
            closest_missing = missing;
        }
    }
    msg += " It was compiled for " + names + ".";
    if (closest_n > 0) {
        // "+avx,+xsave" -> "avx, xsave"
        std::string features;
        for (char c : tp::build_feature_string(closest_missing)) {
            if (c == '+')
                continue;
            features += c;
            if (c == ',')
                features += ' ';
        }
        msg += " The closest, " + image_targets[closest].cpu_name +
               ", requires features that this CPU (" + target.cpu_name + ") lacks: " +
               features + ".";
    }
    if (is_sysimg)
        msg += " Please read https://docs.julialang.org/en/v1/devdocs/sysimg/ for more.";
    return msg;
}

// Shared: deserialize image targets, match against a resolved target.
// Returns {target_index, vreg_size} or {UINT32_MAX, 0} on failure.
static std::pair<uint32_t, int> match_image_targets(
        const void *id, const tp::LLVMTargetSpec &target, jl_value_t **rejection_reason,
        bool is_sysimg) JL_CANSAFEPOINT
{
    auto image_targets = tp::deserialize_targets((const uint8_t *)id);
    CF_DEBUG("[cpufeatures]   image has %zu target(s)\n", image_targets.size());

    auto match = tp::match_targets(image_targets, target);
    if (match.best_idx < 0) {
        CF_DEBUG("[cpufeatures]   NO compatible target found!\n");
        if (rejection_reason) {
            std::string msg = incompatible_target_msg(image_targets, target, is_sysimg);
            *rejection_reason = jl_pchar_to_string(msg.data(), msg.size());
        }
        return {UINT32_MAX, 0};
    }

    CF_DEBUG("[cpufeatures]   selected target %d '%s' (vreg_size=%d)\n",
             match.best_idx, image_targets[match.best_idx].cpu_name.c_str(), match.vreg_size);
    return {(uint32_t)match.best_idx, match.vreg_size};
}

static uint32_t match_sysimg_target(void *ctx, const void *id, jl_value_t **rejection_reason) JL_CANSAFEPOINT
{
    const char *cpu_target = (const char *)ctx;
    CF_DEBUG("[cpufeatures] match_sysimg_target: cpu_target='%s'\n",
             cpu_target ? cpu_target : "(null)");

    // For multi-target strings (sysimage building), use only the first
    // target for matching against the image being loaded.
    auto target_str = expand_sysimage_keyword(cpu_target);
    auto semi = target_str.find(';');
    auto first = semi != std::string::npos ? target_str.substr(0, semi) : target_str;
    auto host_specs = tp::resolve_targets_for_llvm(first);
    if (host_specs.empty())
        jl_error("No targets specified");

    auto &target = host_specs[0];
    CF_DEBUG("[cpufeatures]   JIT target: name='%s'\n", target.cpu_name.c_str());

#if defined(_CPU_X86_64_)
    // CX16 check: only error if sysimage requires it and host doesn't have it
    {
        auto sysimg_peek = tp::deserialize_targets((const uint8_t *)id);
        bool sysimg_allows_no_cx16 = false;
        for (auto &t : sysimg_peek)
            sysimg_allows_no_cx16 |= !tp::has_feature(t.en_features, "cx16");
        if (!sysimg_allows_no_cx16 && !tp::has_feature(target.en_features, "cx16")) {
            jl_error("Your CPU does not support the CX16 instruction, which is required "
                     "by this version of Julia!  This is often due to running inside of a "
                     "virtualized environment.  Please read "
                     "https://docs.julialang.org/en/v1/devdocs/sysimg/ for more.");
        }
    }
#endif

    // Match against image targets
    auto match_result = match_image_targets(id, target, rejection_reason, true);
    if (match_result.first == UINT32_MAX)
        return UINT32_MAX;

    // Remember which sysimage clone was selected so Base can report it.
    sysimage_matched_target_index = match_result.first;

    // The package images of this session are built for the targets in `JULIA_CPU_TARGET`.
    // A session that uses no native code from package images has nothing to agree with.
    bool uses_pkgimages = !jl_options.incremental && jl_options.use_pkgimages &&
                          jl_options.use_compiled_modules;
    // A session that only loads existing caches starts no process to build one.
    bool builds_pkgimages = uses_pkgimages &&
                            jl_options.use_pkgimages == JL_OPTIONS_USE_PKGIMAGES_YES &&
                            jl_options.use_compiled_modules == JL_OPTIONS_USE_COMPILED_MODULES_YES;
    const char *pkg_target = uses_pkgimages ? getenv("JULIA_CPU_TARGET") : nullptr;
    std::vector<tp::LLVMTargetSpec> pkg_specs;
    if (pkg_target && *pkg_target && *pkg_target != ';')
        pkg_specs = resolve_codegen_targets(expand_sysimage_keyword(pkg_target));
    bool valid = !pkg_specs.empty() && valid_target_bases(pkg_specs, false);
    for (auto &spec : pkg_specs)
        valid &= !(spec.flags & tp::TF_UNKNOWN_NAME);
    if (valid && builds_pkgimages) {
        // The process that builds a package image may then use CPU features that this
        // session does not, so the two can disagree on which images are usable.
        tp::FeatureBits missing;
        tp::feature_and_out(&missing, &pkg_specs[0].en_features, &target.dis_features);
        tp::feature_andnot(&missing, &missing, &tp::uarch_feature_mask);
        if (tp::feature_popcount(&missing) > 0) {
            std::string build = expand_sysimage_keyword(pkg_target);
            build = build.substr(0, build.find(';'));
            jl_safe_printf("WARNING: the first target of `JULIA_CPU_TARGET` (%s) needs CPU features that "
                           "the target of this session (%s) lacks. Package images are built for that "
                           "target and may not load in this session.\n",
                           build.c_str(), first.c_str());
        }
    }
    // The process that builds a package image runs with the first of these targets.
    // It cannot start if the sysimage has no code for that target.
    if (valid && builds_pkgimages && tp::match_targets(tp::deserialize_targets((const uint8_t *)id), pkg_specs[0]).best_idx >= 0) {
        pkgimage_build_target = pkg_specs[0];
        has_pkgimage_build_target = true;
    }

#if defined(_CPU_X86_64_) || defined(_CPU_X86_)
    {
        // Check that the session can load the package images it builds: try sysimage
        // targets from the vector width matched above down to 128 bits, and use the first
        // one for which those package images have a usable target. Keep the match above
        // if there is none.
        if (valid) {
            auto sysimg_targets = tp::deserialize_targets((const uint8_t *)id);
            // The width a package image built by this session will record. The process
            // that builds it uses the first target of the list for its JIT and selects
            // a sysimage target for that. It records a width only if that sysimage target
            // has narrower registers.
            int build_bits = 0;
            auto build_match = tp::match_targets(sysimg_targets, pkg_specs[0]);
            if (build_match.best_idx >= 0 &&
                build_match.vreg_size < tp::max_vector_size(pkg_specs[0].en_features))
                build_bits = build_match.vreg_size * 8;
            for (int bits = match_result.second * 8; bits >= 128; bits /= 2) {
                auto narrow = tp::match_targets(sysimg_targets, narrow_vector_target(target, bits));
                if (narrow.best_idx < 0 || narrow.vreg_size * 8 != bits)
                    continue;
                if (pkgimg_target_for_width(pkg_specs, build_bits, target, bits) < 0)
                    continue;
                match_result = {(uint32_t)narrow.best_idx, narrow.vreg_size};
                sysimage_matched_target_index = match_result.first;
                break;
            }
        }
        if (match_result.second < tp::max_vector_size(target.en_features))
            specsig_vector_bits = match_result.second * 8;
    }
#endif

    finalize_codegen_target(target);
    jit_targets.push_back(std::move(target));
    return match_result.first;
}

static uint32_t match_pkgimg_target(void *ctx, const void *id, jl_value_t **rejection_reason) JL_CANSAFEPOINT
{
    auto &target = jit_targets.front();
    auto result = match_image_targets(id, target, rejection_reason, false);
#if defined(_CPU_X86_64_) || defined(_CPU_X86_)
    if (result.first == UINT32_MAX)
        return UINT32_MAX;
    auto image_targets = tp::deserialize_targets((const uint8_t *)id);
    int recorded = ((image_targets[0].flags >> TF_SPECSIG_VECTOR_SHIFT) & 0xff) * 8;
    int session_bits = specsig_vector_bits ? specsig_vector_bits : tp::max_vector_size(target.en_features) * 8;
    int idx = pkgimg_target_for_width(image_targets, recorded, target, session_bits);
    if (idx < 0 && rejection_reason) {
        int image_bits = tp::max_vector_size(image_targets[result.first].en_features) * 8;
        if (recorded && recorded < image_bits)
            image_bits = recorded;
        std::string msg = "the package image passes vector arguments in pieces of up to " +
            std::to_string(image_bits) + " bits but this session uses " +
            std::to_string(session_bits) + " bits";
        *rejection_reason = jl_pchar_to_string(msg.data(), msg.size());
    }
    return idx < 0 ? UINT32_MAX : (uint32_t)idx;
#else
    return result.first;
#endif
}

// ============================================================================
// Exported functions
// ============================================================================

#if defined(_CPU_X86_64_) || defined(_CPU_X86_)

extern "C" JL_DLLEXPORT void jl_cpuid(int32_t CPUInfo[4], int32_t InfoType)
{
    asm volatile (
#if defined(__i386__) && defined(__PIC__)
        "xchg %%ebx, %%esi;"
        "cpuid;"
        "xchg %%esi, %%ebx;" :
        "=S" (CPUInfo[1]),
#else
        "cpuid" :
        "=b" (CPUInfo[1]),
#endif
        "=a" (CPUInfo[0]),
        "=c" (CPUInfo[2]),
        "=d" (CPUInfo[3]) :
        "a" (InfoType)
    );
}

extern "C" JL_DLLEXPORT void jl_cpuidex(int32_t CPUInfo[4], int32_t InfoType, int32_t subInfoType)
{
    asm volatile (
#if defined(__i386__) && defined(__PIC__)
        "xchg %%ebx, %%esi;"
        "cpuid;"
        "xchg %%esi, %%ebx;" :
        "=S" (CPUInfo[1]),
#else
        "cpuid" :
        "=b" (CPUInfo[1]),
#endif
        "=a" (CPUInfo[0]),
        "=c" (CPUInfo[2]),
        "=d" (CPUInfo[3]) :
        "a" (InfoType),
        "c" (subInfoType)
    );
}

#endif // x86

JL_DLLEXPORT void jl_dump_host_cpu(void)
{

    jl_safe_printf("CPU: %s\n", host_cpu_name().c_str());
    jl_safe_printf("Features:");
    auto host_feats = tp::get_host_features();
    bool first = true;
    for (uint32_t i = 0; i < tp::num_features; i++) {
        if (feature_test(&host_feats, tp::feature_table[i].bit)) {
            if (first) {
                jl_safe_printf(" %s", tp::feature_table[i].name);
                first = false;
            } else {
                jl_safe_printf(", %s", tp::feature_table[i].name);
            }
        }
    }
    jl_safe_printf("\n");
}

// Whether this session can use a package image with the serialized targets `data`, as
// `nothing` or the reason it cannot. An image without native code (`native_code == 0`)
// only has to match the CPU: it has no code that passes vectors. With `JULIA_CPU_TARGET`
// set, the image must also be usable by the processes that build package images.
JL_DLLEXPORT jl_value_t *jl_check_pkgimage_clones(char *data, int native_code)
{
    jl_value_t *rejection_reason = NULL;
    JL_GC_PUSH1(&rejection_reason);
    uint32_t match_idx = native_code ? match_pkgimg_target(NULL, data, &rejection_reason) :
        match_image_targets(data, jit_targets.front(), &rejection_reason, false).first;
    if (match_idx != UINT32_MAX && has_pkgimage_build_target)
        match_idx = match_image_targets(data, pkgimage_build_target, &rejection_reason, false).first;
    JL_GC_POP();
    if (match_idx == UINT32_MAX)
        return rejection_reason;
    return jl_nothing;
}

jl_value_t *jl_cpu_has_fma(int bits)
{
#if defined(_CPU_X86_64_) || defined(_CPU_X86_)
    if ((bits == 32 || bits == 64) && !jit_targets.empty()) {
        const auto &feats = jit_targets.front().en_features;
        if (tp::has_feature(feats, "fma") || tp::has_feature(feats, "fma4"))
            return jl_true;
    }
    if (bits == 16 && !jit_targets.empty() &&
        tp::has_feature(jit_targets.front().en_features, "avx512fp16"))
        return jl_true;
#elif defined(_CPU_AARCH64_)
    if (bits == 32 || bits == 64)
        return jl_true;
    if (bits == 16 && !jit_targets.empty() &&
        tp::has_feature(jit_targets.front().en_features, "fullfp16"))
        return jl_true;
#elif defined(_CPU_RISCV64_)
    if (!jit_targets.empty()) {
        const auto &feats = jit_targets.front().en_features;
        if (bits == 64 && tp::has_feature(feats, "d"))
            return jl_true;
        if (bits == 32 && tp::has_feature(feats, "f"))
            return jl_true;
        if (bits == 16 && tp::has_feature(feats, "zfh"))
            return jl_true;
    }
#endif
    return jl_false;
}

// Validate cpu_target string before any processing.
// Called from init.c early in startup.
extern "C" void jl_check_cpu_target(const char *cpu_target, int imaging)
{

    if (!cpu_target || !*cpu_target)
        return; // NULL/empty handled elsewhere

    auto target_str = expand_sysimage_keyword(cpu_target);
    if (target_str.empty())
        return;

    // Handle "help": print available CPU targets and exit
    if (target_str == "help" || target_str.find(",help") != std::string::npos) {
        tp::print_cpu_targets();
        exit(0);
    }

    auto specs = tp::resolve_targets_for_llvm(target_str);

    for (auto &s : specs) {
        if (s.flags & tp::TF_UNKNOWN_NAME) {
            jl_safe_printf("Unknown cpu target: \"%s\"\n", s.cpu_name.c_str());
            exit(1);
        }
    }

    check_target_bases(specs);

    if (!imaging) {
        if (specs.size() > 1) {
            jl_safe_printf("More than one command line CPU targets specified "
                      "without a `--output-` flag specified");
            exit(1);
        }
        if (!specs.empty() && (specs[0].flags & tp::TF_CLONE_ALL)) {
            jl_safe_printf("\"clone_all\" feature specified "
                      "without a `--output-` flag specified");
            exit(1);
        }
    }
}

jl_image_t jl_load_sysimg(jl_image_buf_t image, const char *cpu_target)
{

    if (!jit_targets.empty())
        jl_error("JIT targets already initialized");
    return load_sysimg_target(image, match_sysimg_target, (void *)cpu_target, true);
}

jl_image_t jl_load_pkgimg(jl_image_buf_t image)
{
    if (jit_targets.empty())
        jl_error("JIT targets not initialized");
    if (jit_targets.size() > 1)
        jl_error("Expected only one JIT target");
    return load_sysimg_target(image, match_pkgimg_target, NULL, false);
}

jl_llvm_target_t jl_get_llvm_target(const char *cpu_target, bool imaging)
{
    init_jit_targets(cpu_target, imaging);
    auto &spec = jit_targets[0];
    CF_DEBUG("[cpufeatures] jl_get_llvm_target: cpu='%s' features='%s'\n",
             spec.cpu_name.c_str(), spec.cpu_features.c_str());
    return {spec.cpu_name.c_str(), spec.cpu_features.c_str()};
}

jl_llvm_target_t jl_get_llvm_disasm_target(void)
{
    // Use generic CPU with all features enabled so the disassembler
    // can decode any instruction (including sysimage clones compiled
    // for targets beyond the current JIT target).
    static const std::string features = []() JL_NOTSAFEPOINT {
        std::string features;
        for (uint32_t i = 0; i < tp::num_features; i++) {
            if (tp::feature_table[i].is_hw) {
                if (!features.empty()) features += ',';
                features += '+';
                features += tp::feature_table[i].name;
            }
        }
        return features;
    }();
    return {"generic", features.c_str()};
}

extern "C" int jl_specsig_vector_bits(void)
{
    return specsig_vector_bits;
}

jl_clone_targets_t jl_get_llvm_clone_targets(const char *cpu_target)
{
    auto target_str = expand_sysimage_keyword(cpu_target);
    auto specs = resolve_codegen_targets(target_str);

    if (specs.empty())
        jl_error("No targets specified");
    // Recheck the bases after expanding `sysimage`.
    // The startup check may have seen only `native`.
    check_target_bases(specs);

    if (jl_options.incremental)
        specs[0].flags |= (uint32_t)(specsig_vector_bits / 8) << TF_SPECSIG_VECTOR_SHIFT;

    jl_clone_targets_t result;

    // Serialized blob for sysimage embedding
    auto blob = tp::serialize_targets(specs);
    result.data_size = blob.size();
    result.data = (uint8_t*)malloc(blob.size());
    memcpy(result.data, blob.data(), blob.size());

    // LLVM specs for codegen
    result.nspecs = specs.size();
    result.specs = (jl_target_spec_t*)calloc(specs.size(), sizeof(jl_target_spec_t));
    for (size_t i = 0; i < specs.size(); i++) {
        auto &s = specs[i];
        jl_target_spec_t &ele = result.specs[i];
        ele.cpu_name = strdup(s.cpu_name.c_str());
#if defined(_CPU_RISCV64_)
        // Image code is linked by lld, which shrinks calls and jumps (`auipc`+`jalr` to
        // `jal`) when the object marks them relaxable. The JIT keeps its target unchanged.
        s.cpu_features += ",+relax";
#endif
        ele.cpu_features = strdup(s.cpu_features.c_str());
        ele.base = s.base;
        ele.clone_all = (s.flags & tp::TF_CLONE_ALL) != 0;
        ele.opt_size = (s.flags & tp::TF_OPTSIZE) != 0;
        ele.min_size = (s.flags & tp::TF_MINSIZE) != 0;
        ele.en_features_nwords = TARGET_FEATURE_WORDS;
        ele.en_features = (uint64_t*)malloc(sizeof(s.en_features.bits));
        memcpy(ele.en_features, s.en_features.bits, sizeof(s.en_features.bits));
    }
    return result;
}

extern "C" void jl_free_clone_targets(jl_clone_targets_t *targets)
{
    for (size_t i = 0; i < targets->nspecs; i++) {
        free(targets->specs[i].cpu_name);
        free(targets->specs[i].cpu_features);
        free(targets->specs[i].en_features);
    }
    free(targets->specs);
    free(targets->data);
    memset(targets, 0, sizeof(*targets));
}

extern "C" int jl_test_cpu_feature(jl_cpu_feature_t feature)
{
    auto host_feats = tp::get_host_features();
    if (feature >= TARGET_FEATURE_WORDS * 64)
        return 0;
    return feature_test(&host_feats, feature);
}

// Whether `name` is last set to "+" in the LLVM feature string `features`
static bool feature_string_enables(const std::string &features, const char *name, size_t len) JL_NOTSAFEPOINT
{
    bool enabled = false;
    for (size_t pos = 0; pos < features.size();) {
        size_t end = features.find(',', pos);
        if (end == std::string::npos)
            end = features.size();
        if (end - pos == len + 1 && features.compare(pos + 1, len, name, len) == 0)
            enabled = features[pos] == '+';
        pos = end + 1;
    }
    return enabled;
}

extern "C" JL_DLLEXPORT int jl_cpu_has_features(const char *features)
{
    if (jit_targets.empty() || !*features)
        return 0;
    const std::string &codegen_features = jit_targets.front().cpu_features;
    for (const char *name = features;;) {
        const char *end = strchr(name, ',');
        size_t len = end ? end - name : strlen(name);
        if (!feature_string_enables(codegen_features, name, len))
            return 0;
        if (!end)
            return 1;
        name = end + 1;
    }
}

// Hardware features usable outside the kernel, the names `@cpu_supports` accepts
static bool is_queryable_feature(const tp::FeatureEntry &feature) JL_NOTSAFEPOINT
{
    return feature.is_hw && !feature.is_privileged;
}

extern "C" JL_DLLEXPORT jl_value_t *jl_cpu_codegen_features(void)
{
    std::string names;
    for (uint32_t i = 0; i < tp::num_features; i++) {
        const auto &feature = tp::feature_table[i];
        if (!is_queryable_feature(feature))
            continue;
        if (!names.empty())
            names += ',';
        names += feature.name;
    }
    return jl_pchar_to_string(names.data(), names.size());
}

// ============================================================================
// Cross-architecture CPU/feature queries
// ============================================================================

extern "C" JL_DLLEXPORT size_t jl_cpufeatures_nbytes(void)
{
    return sizeof(tp::FeatureBits);
}

extern "C" JL_DLLEXPORT int jl_cpufeatures_lookup(const char *cpu_name,
                                                    uint8_t *features_out,
                                                    size_t bufsize)
{
    if (bufsize < sizeof(tp::FeatureBits))
        return -1;
    const tp::CPUEntry *entry = tp::find_cpu(cpu_name);
    if (!entry)
        return -1;
    tp::FeatureBits hw;
    for (int i = 0; i < TARGET_FEATURE_WORDS; i++)
        hw.bits[i] = entry->features.bits[i] & tp::llvm_feature_mask.bits[i];
    memcpy(features_out, &hw, sizeof(tp::FeatureBits));
    return 0;
}

extern "C" JL_DLLEXPORT jl_value_t *jl_cpu_target_features(const char *cpu_name)
{
    if (!tp::find_cpu(cpu_name))
        return jl_nothing;
    auto specs = resolve_codegen_targets(cpu_name);
    if (specs.empty() || (specs[0].flags & tp::TF_UNKNOWN_NAME))
        return jl_nothing;
    // Report what a clone for this CPU is compiled with, not its feature bits,
    // leaving out entries that are not queryable (e.g. aarch64's v8.1a)
    const std::string &features = specs[0].cpu_features;
    std::string names;
    for (size_t pos = 0; pos < features.size();) {
        size_t end = features.find(',', pos);
        if (end == std::string::npos)
            end = features.size();
        if (features[pos] == '+') {
            std::string name = features.substr(pos + 1, end - pos - 1);
            const tp::FeatureEntry *fe = tp::find_feature(name.c_str());
            if (fe && is_queryable_feature(*fe)) {
                if (!names.empty())
                    names += ',';
                names += name;
            }
        }
        pos = end + 1;
    }
    return jl_pchar_to_string(names.data(), names.size());
}

extern "C" JL_DLLEXPORT void jl_cpufeatures_host(uint8_t *features_out, size_t bufsize)
{
    if (bufsize < sizeof(tp::FeatureBits))
        return;
    auto fb = tp::get_host_features();
    for (int i = 0; i < TARGET_FEATURE_WORDS; i++)
        fb.bits[i] &= tp::llvm_feature_mask.bits[i];
    memcpy(features_out, &fb, sizeof(tp::FeatureBits));
}

extern "C" JL_DLLEXPORT size_t jl_cpufeatures_cross_lookup(
        const char *arch, const char *cpu_name,
        uint8_t *features_out, size_t bufsize)
{
    tp::CrossFeatureBits fb;
    if (!tp::cross_lookup_cpu(arch, cpu_name, fb))
        return 0;
    size_t nbytes = fb.num_words * sizeof(uint64_t);
    if (bufsize < nbytes)
        return 0;
    memcpy(features_out, fb.bits, nbytes);
    return nbytes;
}

extern "C" JL_DLLEXPORT size_t jl_cpufeatures_cross_nbytes(const char *arch)
{
    return tp::cross_feature_words(arch) * sizeof(uint64_t);
}

extern "C" JL_DLLEXPORT unsigned jl_cpufeatures_cross_num_features(const char *arch)
{
    return tp::cross_num_features(arch);
}

extern "C" JL_DLLEXPORT unsigned jl_cpufeatures_cross_num_cpus(const char *arch)
{
    return tp::cross_num_cpus(arch);
}

extern "C" JL_DLLEXPORT const char *jl_cpufeatures_cross_feature_name(const char *arch, unsigned idx)
{
    return tp::cross_feature_name(arch, idx);
}

extern "C" JL_DLLEXPORT int jl_cpufeatures_cross_feature_bit(const char *arch, unsigned idx)
{
    return tp::cross_feature_bit_at(arch, idx);
}

extern "C" JL_DLLEXPORT const char *jl_cpufeatures_cross_cpu_name(const char *arch, unsigned idx)
{
    return tp::cross_cpu_name(arch, idx);
}

// ============================================================================
// FPU control
// ============================================================================

#if defined(_CPU_X86_64_) || defined(_CPU_X86_)

#include <xmmintrin.h>

static uint32_t subnormal_flags = [] {
    int32_t info[4];
    jl_cpuid(info, 0);
    if (info[0] >= 1) {
        jl_cpuid(info, 1);
        if (info[3] & (1 << 26)) {
            return 0x00008040u;
        }
        else if (info[3] & (1 << 25)) {
            return 0x00008000u;
        }
    }
    return 0u;
}();

extern "C" JL_DLLEXPORT int32_t jl_get_zero_subnormals(void)
{
    return _mm_getcsr() & subnormal_flags;
}

extern "C" JL_DLLEXPORT int32_t jl_set_zero_subnormals(int8_t isZero)
{
    uint32_t flags = subnormal_flags;
    if (flags) {
        uint32_t state = _mm_getcsr();
        if (isZero) state |= flags;
        else state &= ~flags;
        _mm_setcsr(state);
        return 0;
    }
    return isZero;
}

extern "C" JL_DLLEXPORT int32_t jl_get_default_nans(void) { return 0; }
extern "C" JL_DLLEXPORT int32_t jl_set_default_nans(int8_t isDefault) { return isDefault; }

#elif defined(_CPU_AARCH64_)

extern "C" JL_DLLEXPORT int32_t jl_get_zero_subnormals(void)
{
    uint64_t fpcr;
    asm volatile ("mrs %0, fpcr" : "=r"(fpcr));
    return (fpcr & (1 << 24)) != 0;
}

extern "C" JL_DLLEXPORT int32_t jl_set_zero_subnormals(int8_t isZero)
{
    uint64_t fpcr;
    asm volatile ("mrs %0, fpcr" : "=r"(fpcr));
    if (isZero) fpcr |= (1 << 24);
    else fpcr &= ~(uint64_t)(1 << 24);
    asm volatile ("msr fpcr, %0" :: "r"(fpcr));
    return 0;
}

extern "C" JL_DLLEXPORT int32_t jl_get_default_nans(void)
{
    uint64_t fpcr;
    asm volatile ("mrs %0, fpcr" : "=r"(fpcr));
    return (fpcr & (1 << 25)) != 0;
}

extern "C" JL_DLLEXPORT int32_t jl_set_default_nans(int8_t isDefault)
{
    uint64_t fpcr;
    asm volatile ("mrs %0, fpcr" : "=r"(fpcr));
    if (isDefault) fpcr |= (1 << 25);
    else fpcr &= ~(uint64_t)(1 << 25);
    asm volatile ("msr fpcr, %0" :: "r"(fpcr));
    return 0;
}

#else

extern "C" JL_DLLEXPORT int32_t jl_get_zero_subnormals(void) { return 0; }
extern "C" JL_DLLEXPORT int32_t jl_set_zero_subnormals(int8_t isZero) { return isZero; }
extern "C" JL_DLLEXPORT int32_t jl_get_default_nans(void) { return 0; }
extern "C" JL_DLLEXPORT int32_t jl_set_default_nans(int8_t isDefault) { return isDefault; }

#endif


// ============================================================================
// Global exports (defined after backend)
// ============================================================================

JL_DLLEXPORT jl_value_t *jl_get_cpu_name(void)
{
    return jl_cstr_to_string(host_cpu_name().c_str());
}

JL_DLLEXPORT jl_value_t *jl_get_cpu_features(void)
{
    return jl_cstr_to_string(get_host_feature_string().c_str());
}

extern "C" JL_DLLEXPORT jl_value_t* jl_reflect_clone_targets() {
    // Return the actual JIT target(s) chosen after sysimage matching, so that
    // debug output reflects what pkgimage clones are compared against rather
    // than the unmatched targets parsed from `jl_options.cpu_target`.
    std::vector<uint8_t> data;
    if (!jit_targets.empty()) {
        data = tp::serialize_targets(jit_targets);
    } else {
        jl_clone_targets_t targets = jl_get_llvm_clone_targets(jl_options.cpu_target);
        data.assign(targets.data, targets.data + targets.data_size);
        jl_free_clone_targets(&targets);
    }
    jl_value_t *arr = (jl_value_t*)jl_alloc_array_1d(jl_array_uint8_type, data.size());
    uint8_t *out = jl_array_data(arr, uint8_t);
    memcpy(out, data.data(), data.size());
    return arr;
}

extern "C" JL_DLLEXPORT int32_t jl_get_sysimage_matched_target_index(void) {
    return sysimage_matched_target_index;
}

extern "C" JL_DLLEXPORT jl_value_t *jl_get_sysimage_cpu_target(void) {
    if (sysimage_cpu_target.empty()) {
        return jl_cstr_to_string("native");
    }
    return jl_cstr_to_string(sysimage_cpu_target.c_str());
}

void jl_set_sysimage_cpu_target(const char *cpu_target) {
    if (cpu_target) {
        sysimage_cpu_target = cpu_target;
    }
}

// This file is a part of Julia. License is MIT: https://julialang.org/license

#undef DEBUG
#include "llvm-version.h"
#include "platform.h"

#ifndef __STDC_LIMIT_MACROS
#define __STDC_LIMIT_MACROS
#define __STDC_CONSTANT_MACROS
#endif

#include <setjmp.h>
#include <string>
#include <fstream>
#include <map>
#include <array>
#include <vector>
#include <set>
#include <unordered_set>
#include <functional>
#include <memory>
#include <optional>

// target machine computation
#include <llvm/CodeGen/TargetSubtargetInfo.h>
#include <llvm/MC/TargetRegistry.h>
#include <llvm/Target/TargetOptions.h>
#include <llvm/TargetParser/Host.h>
#include <llvm/Support/TargetSelect.h>
#include <llvm/Object/SymbolSize.h>

#include <llvm/InitializePasses.h>

// IR building
#include <llvm/IR/IntrinsicInst.h>
#include <llvm/Object/ObjectFile.h>
#include <llvm/IR/DIBuilder.h>
#include <llvm/AsmParser/Parser.h>
#include <llvm/DebugInfo/DIContext.h>
#include "llvm/IR/DebugInfoMetadata.h"
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Dominators.h>
#include <llvm/IR/Intrinsics.h>
#include <llvm/IR/Attributes.h>
#include <llvm/IR/AutoUpgrade.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/MDBuilder.h>
#include <llvm/IR/ValueHandle.h>
#include <llvm/Analysis/InstructionSimplify.h>
#include <llvm/Analysis/ValueTracking.h>

// support
#include <llvm/ADT/BitmaskEnum.h>
#include <llvm/ADT/PostOrderIterator.h>
#include <llvm/ADT/SmallBitVector.h>
#include <llvm/ADT/Statistic.h>
#include <llvm/Support/raw_ostream.h>
#include <llvm/Support/FormattedStream.h>
#include <llvm/Support/SourceMgr.h> // for llvmcall
#include <llvm/Transforms/Utils/Cloning.h> // for llvmcall inlining
#include <llvm/Transforms/Utils/BasicBlockUtils.h>
#include <llvm/IR/Verifier.h> // for llvmcall validation
#include <llvm/IR/PassTimingInfo.h>
#include <llvm/IR/ReplaceConstant.h>
#include <llvm/Bitcode/BitcodeWriter.h>

// C API
#include <llvm-c/Types.h>

// for configuration options
#include <llvm/Support/PrettyStackTrace.h>
#include <llvm/Support/CommandLine.h>
#include <llvm/Support/Process.h>

#include <llvm/IR/InlineAsm.h>
#if defined(_CPU_ARM_) || defined(_CPU_AARCH64_)
#  include <sys/utsname.h>
#endif
#if defined(USE_POLLY)
#include <polly/RegisterPasses.h>
#include <polly/ScopDetection.h>
#endif
#include <llvm/Target/TargetMachine.h>

#include "llvm/Support/Path.h" // for llvm::sys::path
#include <llvm/Support/TimeProfiler.h>
#include <llvm/Bitcode/BitcodeReader.h>
#include <llvm/Linker/Linker.h>
#include <llvm/CodeGen/MachineModuleInfo.h>
#include <llvm/CodeGen/MIRPrinter.h>

#ifdef USE_ITTAPI
#include "ittapi/ittnotify.h"
#endif

using namespace llvm;

static bool jl_floattemp_var_needed(const Triple &TT) {
#ifdef JL_NEED_FLOATTEMP_VAR
    return true;
#endif
    return TT.getArch() == Triple::x86;
}

//Drag some useful type functions into our namespace
//to reduce verbosity of our code
static auto getInt1Ty(LLVMContext &ctxt) {
    return Type::getInt1Ty(ctxt);
}
static auto getInt8Ty(LLVMContext &ctxt) {
    return Type::getInt8Ty(ctxt);
}
static auto getInt16Ty(LLVMContext &ctxt) {
    return Type::getInt16Ty(ctxt);
}
static auto getInt32Ty(LLVMContext &ctxt) {
    return Type::getInt32Ty(ctxt);
}
static auto getInt64Ty(LLVMContext &ctxt) {
    return Type::getInt64Ty(ctxt);
}
static auto getHalfTy(LLVMContext &ctxt) {
    return Type::getHalfTy(ctxt);
}
static auto getFloatTy(LLVMContext &ctxt) {
    return Type::getFloatTy(ctxt);
}
static auto getDoubleTy(LLVMContext &ctxt) {
    return Type::getDoubleTy(ctxt);
}
static auto getBFloatTy(LLVMContext &ctxt) {
    return Type::getBFloatTy(ctxt);
}
static auto getFP128Ty(LLVMContext &ctxt) {
    return Type::getFP128Ty(ctxt);
}
static auto getVoidTy(LLVMContext &ctxt) {
    return Type::getVoidTy(ctxt);
}
static auto getCharTy(LLVMContext &ctxt) {
    return getInt32Ty(ctxt);
}
static auto getPointerTy(LLVMContext &ctxt) {
    return PointerType::get(ctxt, 0);
}

typedef Instruction TerminatorInst;

#if defined(_OS_WINDOWS_) && !defined(NOMINMAX)
#define NOMINMAX
#endif

#include "jitlayers.h"
#include "processor.h"
#include "julia_assert.h"

#undef DEBUG_TYPE //LLVM occasionally likes to set DEBUG_TYPE in a header...
#define DEBUG_TYPE "julia_irgen_codegen"

static void setName(jl_codegen_output_t &out, Value *V, const Twine &Name)
{
    // we do the constant check again later, duplicating it here just makes sure the assertion
    // fires on debug builds even if debug info is not enabled
    // note that if this assertion fires then the implication is that the caller of setName
    // is not checking that setName is only called for non-folded instructions (e.g. folded bitcasts
    // and 0-byte geps), which can result in information loss on the renamed instruction.
    assert((isa<Constant>(V) || isa<Instruction>(V)) && "Should only set names on instructions!");
    if (!isa<Constant>(V)) {
        V->setName(Name);
    }
}

static void maybeSetName(jl_codegen_output_t &out, Value *V, const Twine &Name)
{
    // To be used when we may get an Instruction or something that is not an instruction i.e Constants/Arguments
    if (isa<Instruction>(V))
        V->setName(Name);
}

static void setName(jl_codegen_output_t &out, Value *V, std::function<std::string()> GetName)
{
    assert((isa<Constant>(V) || isa<Instruction>(V)) && "Should only set names on instructions!");
    if (!out.get_context().shouldDiscardValueNames() && !isa<Constant>(V))
        V->setName(Twine(GetName()));
}

static void setNameWithField(jl_codegen_output_t &out, Value *V, std::function<StringRef()> GetObjName, jl_datatype_t *jt, unsigned idx, const Twine &suffix) JL_CANSAFEPOINT
{
    assert((isa<Constant>(V) || isa<Instruction>(V)) && "Should only set names on instructions!");
    if (!out.get_context().shouldDiscardValueNames() && !isa<Constant>(V)) {
        if (jl_is_tuple_type(jt)){
            V->setName(Twine(GetObjName()) + "[" + Twine(idx + 1) + "]"+ suffix);
            return;
        }

        if (jl_is_namedtuple_type(jt)) {
            auto names = jl_tparam0(jt);
            assert(jl_is_tuple(names));
            if (idx < jl_nfields(names)) {
                auto name = jl_fieldref(names, idx);
                assert(jl_is_symbol(name));
                V->setName(Twine(GetObjName()) + "." + Twine(jl_symbol_name((jl_sym_t*)name)) + suffix);
                return;
            }
        } else {
            auto flds = jl_field_names(jt);
            if (idx < jl_svec_len(flds)) {
                auto name = jl_svecref(flds, idx);
                assert(jl_is_symbol(name));
                V->setName(Twine(GetObjName()) + "." + Twine(jl_symbol_name((jl_sym_t*)name)) + suffix);
                return;
            }
        }
        V->setName(Twine(GetObjName()) + "." + Twine("unknown field") + suffix);
    }
}


// LLVM 23 redefined BasicBlock::getTerminator() to assume a well-formed block
// (it asserts and returns the last instruction unconditionally) and introduced
// getTerminatorOrNull() for the old null-returning behavior. Codegen inspects
// blocks while they are still under construction, so it needs the latter.
static Instruction *getTerminatorOrNull(BasicBlock *BB) JL_NOTSAFEPOINT
{
    return BB->getTerminatorOrNull();
}

STATISTIC(EmittedAllocas, "Number of allocas emitted");
STATISTIC(EmittedIntToPtrs, "Number of inttoptrs emitted");
STATISTIC(ModulesCreated, "Number of LLVM Modules created");
STATISTIC(EmittedBoxCompares, "Number of box compares emitted");
STATISTIC(EmittedBitsUnionCompares, "Number of bitsunion compares emitted");
STATISTIC(EmittedBitsCompares, "Number of bits compares emitted");
STATISTIC(EmittedEgals, "Number of egals emitted");
STATISTIC(EmittedOpfields, "Number of opfields emitted");
STATISTIC(EmittedBuiltinCalls, "Number of builtin calls emitted");
STATISTIC(EmittedJLCalls, "Number of jlcalls emitted");
STATISTIC(EmittedSpecfunCalls, "Number of specialized calls emitted");
STATISTIC(EmittedInvokes, "Number of invokes emitted");
STATISTIC(EmittedCalls, "Number of calls emitted");
STATISTIC(EmittedUndefVarErrors, "Number of undef var errors emitted");
STATISTIC(EmittedToJLInvokes, "Number of tojlinvoke calls emitted");
STATISTIC(EmittedCFuncInvalidates, "Number of C function invalidates emitted");
STATISTIC(GeneratedCFuncWrappers, "Number of C function wrappers generated");
STATISTIC(GeneratedCCallables, "Number of C-callable functions generated");
STATISTIC(GeneratedInvokeWrappers, "Number of invoke wrappers generated");
STATISTIC(EmittedFunctions, "Number of functions emitted");

extern "C" JL_DLLEXPORT_CODEGEN
void jl_dump_emitted_mi_name_impl(void *s)
{
    **jl_ExecutionEngine->get_dump_emitted_mi_name_stream() = (ios_t*)s;
}

// Prefix rewrites (from, to) registered by Base, mapping source paths recorded in the
// build tree onto the installed sources for JIT debug info.
static std::mutex source_path_lock;
static SmallVector<std::pair<std::string, std::string>, 0> source_path_map;

extern "C" JL_DLLEXPORT_CODEGEN
void jl_set_debuginfo_source_paths_impl(jl_value_t *map)
{
    std::lock_guard<std::mutex> guard(source_path_lock);
    source_path_map.clear();
    size_t n = jl_svec_len(map);
    for (size_t i = 0; i + 1 < n; i += 2)
        source_path_map.emplace_back(jl_string_data(jl_svecref(map, i)),
                                     jl_string_data(jl_svecref(map, i + 1)));
}

// Return (directory, name) for the debug info using the first matching rewrite, without
// file system access. Prefix and name must both be absolute or both relative. The name
// keeps the part after a relative prefix, or the whole absolute path, since that is what
// `code_llvm` and `code_native` print. Unmatched relative names get an empty directory.
static std::pair<std::string, std::string> resolve_source_path(StringRef file) JL_NOTSAFEPOINT
{
    std::lock_guard<std::mutex> guard(source_path_lock);
    bool isabs = sys::path::is_absolute(file);
    for (auto &[from, to] : source_path_map) {
        if (sys::path::is_absolute(from) != isabs || !file.starts_with(from))
            continue;
        StringRef rest = file.substr(from.size());
        SmallString<256> path(to);
        if (isabs) {
            sys::path::append(path, rest);
            sys::path::remove_dots(path, true);
            return {sys::path::parent_path(path).str(), std::string(path)};
        }
        sys::path::remove_dots(path, true);
        return {path.empty() ? "." : std::string(path), rest.str()};
    }
    if (isabs)
        return {sys::path::parent_path(file).str(), file.str()};
    return {};
}

extern "C" {

#include "builtin_proto.h"

extern void __stack_chk_fail();

#ifdef _OS_WINDOWS_
#if defined(_CPU_X86_64_)
#if defined(__MINGW32__)
extern void ___chkstk_ms(void);
#else
extern void __chkstk(void);
#endif
#else
#if defined(__MINGW32__)
#undef _alloca
extern void _alloca(void);
#else
extern void _chkstk(void);
#endif
#endif
//void *force_chkstk(void) {
//    return alloca(40960);
//}
#endif
}

// shared llvm state
#define jl_Module ctx.f->getParent()
#define jl_builderModule(builder) (builder).GetInsertBlock()->getParent()->getParent()
#define prepare_call(Callee) prepare_call_in(jl_Module, (Callee))

// types
namespace {
struct jl_typecache_t {
    PointerType *T_ptr = nullptr;
    Type *T_size = nullptr;
    Type *T_jlvalue = nullptr;
    PointerType *T_pjlvalue = nullptr;
    PointerType *T_prjlvalue = nullptr;
    PointerType *T_ppjlvalue = nullptr;
    PointerType *T_pprjlvalue = nullptr;
    StructType *T_jlgenericmemory = nullptr;
    StructType *T_jlarray = nullptr;
    PointerType *T_pjlarray = nullptr;
    FunctionType *T_jlfunc = nullptr;
    FunctionType *T_jlfuncparams = nullptr;

    IntegerType *T_sigatomic = nullptr;

    unsigned sizeof_ptr = -1u;
    Align alignof_ptr;

    bool initialized = false;

    jl_typecache_t() = default;

    void initialize(LLVMContext &context, const DataLayout &DL) {
        if (initialized) {
            return;
        }
        initialized = true;
        T_ptr = getPointerTy(context);
        T_sigatomic = Type::getIntNTy(context, sizeof(sig_atomic_t) * 8);
        T_size = DL.getIntPtrType(context);
        sizeof_ptr = DL.getPointerSize();
        // use pointer abi alignment for intptr_t
        alignof_ptr = DL.getPointerABIAlignment(0);
        T_jlvalue = JuliaType::get_jlvalue_ty(context);
        T_pjlvalue = getPointerTy(context);
        T_prjlvalue = PointerType::get(context, AddressSpace::Tracked);
        T_ppjlvalue = getPointerTy(context);
        T_pprjlvalue = getPointerTy(context);

        T_jlfunc = JuliaType::get_jlfunc_ty(context);
        assert(T_jlfunc != NULL);
        T_jlfuncparams = JuliaType::get_jlfuncparams_ty(context);
        assert(T_jlfuncparams != NULL);

        T_jlgenericmemory = StructType::get(context, { T_size, T_pprjlvalue /* [, real-owner] */ });
        Type *vaelts[] = { PointerType::get(context, AddressSpace::Loaded),
                           PointerType::get(context, AddressSpace::Tracked),
                           // dimsize[ndims]
        };
        T_jlarray = StructType::get(context, ArrayRef<Type*>(vaelts));
        T_pjlarray = getPointerTy(context);
    }
};
}  // anonymous namespace

namespace {
struct jl_tbaacache_t {
    // Type-based alias analysis nodes. Indentation of comments indicates hierarchy.
    MDNode *tbaa_root = nullptr;       // Everything
    MDNode *tbaa_gcframe = nullptr;      // GC frame
    // LLVM should have enough info for alias analysis of non-gcframe stack slot
    MDNode *tbaa_stack = nullptr;        // Untyped stack slot which aren't julia data
    MDNode *tbaa_memoryselbyte = nullptr;// A selector byte in an isbits Union jl_genericmemory_t
    MDNode *tbaa_data = nullptr;         // Any user data that `pointerset/ref` are allowed to alias
    // This distinguishes what kind of slot is accessed: an ordinary field of a
    // user-defined layout, or one of the object headers the runtime manages. Whether
    // it may be mutated, and by whom, is a property of the memory it lives in, and is
    // described by the alias region instead (see `jl_regions_t`).
    MDNode *tbaa_value = nullptr;          // jl_value_t of statically unknown type; parent of the tags below
    MDNode *tbaa_field = nullptr;              // an ordinary field of a user-defined layout
    MDNode *tbaa_ptrmemorybuf = nullptr;       // a boxed element slot of a jl_genericmemory_t buffer
    MDNode *tbaa_binding = nullptr;            // jl_binding_t::value
    MDNode *tbaa_array = nullptr;              // jl_array_t header
    MDNode *tbaa_arrayptr = nullptr;             // The pointer inside a jl_array_t (to a memoryref)
    MDNode *tbaa_arraysize = nullptr;            // A size in a jl_array_t
    MDNode *tbaa_datatype = nullptr;           // jl_datatype_t fields
    MDNode *tbaa_memory = nullptr;             // jl_genericmemory_t header, never mutated after construction
    MDNode *tbaa_memoryptr = nullptr;            // The pointer inside a jl_genericmemory_t
    MDNode *tbaa_memorylen = nullptr;            // The length in a jl_genericmemory_t
    MDNode *tbaa_memoryown = nullptr;            // The owner in a foreign jl_genericmemory_t
    MDNode *tbaa_const = nullptr;        // Memory that is immutable by the time this compile unit can access it
    MDNode *tbaa_coverage = nullptr;     // Coverage and malloc-log counters; disjoint from all user-visible memory
    DenseMap<jl_datatype_t*, MDNode*> mutable_types; // see `mutable_field`
    bool initialized = false;

    jl_tbaacache_t() = default;

    auto tbaa_make_child(MDBuilder &mbuilder, const char *name, MDNode *parent = nullptr, bool isConstant = false) {
        MDNode *scalar = mbuilder.createTBAAScalarTypeNode(name, parent ? parent : tbaa_root);
        MDNode *n = mbuilder.createTBAAStructTagNode(scalar, scalar, 0, isConstant);
        return std::make_pair(n, scalar);
    }

    void initialize(llvm::LLVMContext &context) {
        if (initialized) {
            assert(&tbaa_root->getContext() == &context);
            return;
        }
        initialized = true;
        MDBuilder mbuilder(context);
        MDNode *jtbaa = mbuilder.createTBAARoot("jtbaa");
        tbaa_root = mbuilder.createTBAAScalarTypeNode("jtbaa", jtbaa);
        tbaa_gcframe = tbaa_make_child(mbuilder, "jtbaa_gcframe").first;
        tbaa_stack = tbaa_make_child(mbuilder, "jtbaa_stack").first;
        tbaa_memoryselbyte = tbaa_make_child(mbuilder, "jtbaa_memoryselbyte").first;
        MDNode *tbaa_data_scalar;
        std::tie(tbaa_data, tbaa_data_scalar) = tbaa_make_child(mbuilder, "jtbaa_data");
        MDNode *tbaa_value_scalar;
        std::tie(tbaa_value, tbaa_value_scalar) =
            tbaa_make_child(mbuilder, "jtbaa_value", tbaa_data_scalar);
        tbaa_field = tbaa_make_child(mbuilder, "jtbaa_field", tbaa_value_scalar).first;
        tbaa_ptrmemorybuf = tbaa_make_child(mbuilder, "jtbaa_ptrmemorybuf", tbaa_value_scalar).first;
        tbaa_binding = tbaa_make_child(mbuilder, "jtbaa_binding", tbaa_value_scalar).first;
        tbaa_datatype = tbaa_make_child(mbuilder, "jtbaa_datatype", tbaa_value_scalar).first;
        MDNode *tbaa_array_scalar;
        std::tie(tbaa_array, tbaa_array_scalar) =
            tbaa_make_child(mbuilder, "jtbaa_array", tbaa_value_scalar);
        tbaa_arrayptr = tbaa_make_child(mbuilder, "jtbaa_arrayptr", tbaa_array_scalar).first;
        tbaa_arraysize = tbaa_make_child(mbuilder, "jtbaa_arraysize", tbaa_array_scalar).first;
        MDNode *tbaa_memory_scalar;
        std::tie(tbaa_memory, tbaa_memory_scalar) =
            tbaa_make_child(mbuilder, "jtbaa_memory", tbaa_value_scalar);
        tbaa_memoryptr = tbaa_make_child(mbuilder, "jtbaa_memoryptr", tbaa_memory_scalar).first;
        tbaa_memorylen = tbaa_make_child(mbuilder, "jtbaa_memorylen", tbaa_memory_scalar).first;
        tbaa_memoryown = tbaa_make_child(mbuilder, "jtbaa_memoryown", tbaa_memory_scalar).first;
        tbaa_const = tbaa_make_child(mbuilder, "jtbaa_const", nullptr, true).first;
        tbaa_coverage = tbaa_make_child(mbuilder, "jtbaa_coverage").first;
    }

    // The tag for a field of a mutable object, described by its type and offset. LLVM concludes that the field can
    // only overlap with accesses that have the same tag, or `tbaa_field` or one of its parents. So this tag is only
    // for the memory of the object: a copy can be written from one field, and stored to another one.
    MDNode *mutable_field(MDBuilder &mbuilder, jl_datatype_t *dt, size_t idx) {
        MDNode *field = cast<MDNode>(tbaa_field->getOperand(1));
        MDNode *&type = mutable_types[dt];
        if (!type) {
            // If only a `UnionAll` is known, `dt` is its body. It has the same name and offsets, so this is the same node.
            SmallVector<std::pair<MDNode*, uint64_t>, 8> fields;
            for (size_t i = 0; i < jl_datatype_nfields(dt); i++)
                if (jl_field_size(dt, i) > 0)
                    fields.push_back({field, jl_field_offset(dt, i)});
            type = mbuilder.createTBAAStructTypeNode(jl_symbol_name(dt->name->name), fields);
        }
        return mbuilder.createTBAAStructTagNode(type, field, jl_field_offset(dt, idx));
    }
};
}  // anonymous namespace

namespace {
struct jl_noaliascache_t {
    // Each domain operates completely independently.
    // "No aliasing" is inferred if it is implied by any domain.

    // memory regions domain
    //
    // A region is worth a scope here only if it says something '!tbaa' cannot.
    // A private copy of an immutable value is `immutdata` because LLVM cannot express
    // this any more accurately on memcpy, and its privacy is visible from its `alloca` address anyways.
    //
    // Rooting invariant (relied upon by `isLoadFromRootedRegion`):
    // if an access's scope set in this domain is contained in
    // {jnoalias_immutdata, jnoalias_mutconstdata}, the base object cannot stop
    // referencing a tracked pointer stored there while the base is live, even across phi nodes.
    struct jl_regions_t {
        MDNode *gcframe = nullptr;        // GC frame
        MDNode *mutdata = nullptr;        // The assignable fields of a mutable jl_value_t
        MDNode *mutconstdata = nullptr;   // The `const` fields of a mutable jl_value_t
        MDNode *immutdata = nullptr;      // The payload of an immutable jl_value_t
        MDNode *memorybuf = nullptr;      // The element data of a jl_genericmemory_t

        jl_regions_t() = default;

        void initialize(llvm::LLVMContext &context) {
            MDBuilder mbuilder(context);
            MDNode *domain = mbuilder.createAliasScopeDomain("jnoalias");

            this->gcframe = mbuilder.createAliasScope("jnoalias_gcframe", domain);
            this->mutdata = mbuilder.createAliasScope("jnoalias_mutdata", domain);
            this->mutconstdata = mbuilder.createAliasScope("jnoalias_mutconstdata", domain);
            this->immutdata = mbuilder.createAliasScope("jnoalias_immutdata", domain);
            this->memorybuf = mbuilder.createAliasScope("jnoalias_memorybuf", domain);
        }
    } regions;

    // `@aliasscope` domain
    struct jl_aliasscope_t {
        MDNode *current = nullptr;

        jl_aliasscope_t() = default;

        // No init required, this->current is only used to store the currently active aliasscope
        void initialize(llvm::LLVMContext &context) {}
    } aliasscope;

    bool initialized;

    jl_noaliascache_t(): regions(), aliasscope(), initialized(false) {}

    void initialize(llvm::LLVMContext &context) {
        if (initialized) {
            assert(&regions.gcframe->getContext() == &context);
            return;
        }
        initialized = true;
        regions.initialize(context);
        aliasscope.initialize(context);
    }
};
}  // anonymous namespace

namespace {
struct jl_debugcache_t {
    // Basic DITypes
    DIDerivedType *jl_pvalue_dillvmt = nullptr;
    DIDerivedType *jl_ppvalue_dillvmt = nullptr;
    DISubroutineType *jl_di_func_sig = nullptr;
    DISubroutineType *jl_di_func_null_sig = nullptr;
    bool initialized = false;

    jl_debugcache_t() = default;
    void initialize(Module *m);
};
}  // anonymous namespace


// constants
static bool type_is_ghost(Type *ty)
{
    return (ty == getVoidTy(ty->getContext()) || ty->isEmptyTy());
}

// whether values of this type are exactly (`===`) the type `T`, so they may be
// inlined as the constant `T`; other `Type{T}` also admit `==`-but-non-egal reps
// (#61323), and a `UnionAll` that is `===` to `T` may have another `var` (#53593).
// Should agree with `Compiler.isconstType` modulo `Type{Union{}}`,
// which threads through the `jl_bottom_type` special cases instead.
static bool is_uniquerep_Type(jl_value_t *t)
{
    return jl_is_typeegal(t) && !jl_has_unionall(jl_typeegal_T(t));
}

namespace {
class JL_GC_TRACKED_TYPE jl_codectx_t;
}  // anonymous namespace
namespace {
struct JuliaVariable {
public:
    StringLiteral name;
    bool isconst;
    Type *(*_type)(Type *T_size);

    JuliaVariable(const JuliaVariable&) = delete;
    JuliaVariable(const JuliaVariable&&) = delete;
    GlobalVariable *realize(Module *m) {
        if (GlobalValue *V = m->getNamedValue(name))
            return cast<GlobalVariable>(V);
        auto T_size = m->getDataLayout().getIntPtrType(m->getContext());
        auto var = new GlobalVariable(*m, _type(T_size),
                isconst, GlobalVariable::ExternalLinkage,
                NULL, name);
        if (Triple(m->getTargetTriple()).isOSWindows())
            var->setDLLStorageClass(GlobalValue::DLLStorageClassTypes::DLLImportStorageClass); // Cross-library imports must be explicit for COFF (Windows)
        return var;
    }
};
}  // anonymous namespace
static inline void add_named_global(JuliaVariable *name, void *addr)
{
    add_named_global(name->name, addr);
}


typedef FunctionType *(*TypeFnContextOnly)(LLVMContext &C);
typedef FunctionType *(*TypeFnContextAndSizeT)(LLVMContext &C, Type *T_size);
typedef FunctionType *(*TypeFnContextAndTriple)(LLVMContext &C, const Triple &triple);

static FunctionType *invoke_type(TypeFnContextOnly f, Module &M)
{
    return f(M.getContext());
}

static FunctionType *invoke_type(TypeFnContextAndSizeT f, Module &M)
{
    return f(M.getContext(), M.getDataLayout().getIntPtrType(M.getContext()));
}

static FunctionType *invoke_type(TypeFnContextAndTriple f, Module &M)
{
    return f(M.getContext(), Triple(M.getTargetTriple()));
}

template<typename TypeFn_t = TypeFnContextOnly>
struct JuliaFunction {
public:
    template <size_t N>
    constexpr JuliaFunction(const char (&cname)[N], TypeFn_t _type, llvm::AttributeList (*_attrs)(llvm::LLVMContext &C))
        : name(StringRef(cname, N-1)), _type(_type), _attrs(_attrs) {}
    JuliaFunction(StringRef cname, TypeFn_t _type, llvm::AttributeList (*_attrs)(llvm::LLVMContext &C))
        : name(cname), _type(_type), _attrs(_attrs) {}
    JuliaFunction(char *cname, TypeFn_t _type, llvm::AttributeList (*_attrs)(llvm::LLVMContext &C)) = delete;

    llvm::StringRef name;
    TypeFn_t _type;
    llvm::AttributeList (*_attrs)(llvm::LLVMContext &C);

    JuliaFunction(const JuliaFunction&) = delete;
    JuliaFunction(const JuliaFunction&&) = delete;
    llvm::Function *realize(llvm::Module *m) {
        if (llvm::GlobalValue *V = m->getNamedValue(name))
            return llvm::cast<llvm::Function>(V);
        llvm::Function *F = llvm::Function::Create(invoke_type(_type, *m),
                         llvm::Function::ExternalLinkage,
                         name, m);
        if (_attrs)
            F->setAttributes(_attrs(m->getContext()));
        // The runtime's C functions never return an undefined scalar. MemorySanitizer needs
        // to know this, as they then don't return a shadow (see `is_c_noundef`).
        if (!name.starts_with("julia.") && F->getReturnType()->isSingleValueType())
            F->addRetAttr(llvm::Attribute::NoUndef);
        return F;
    }
};

template<typename T, typename TypeFn_t>
static inline void add_named_global(JuliaFunction<TypeFn_t> *name, T *addr JL_CANSAFEPOINT)
{
    // cast through integer to avoid c++ pedantic warning about casting between
    // data and code pointers
    add_named_global(name->name, (void*)(uintptr_t)addr);
}
template<typename T>
static inline void add_named_global(StringRef name, T *addr JL_CANSAFEPOINT)
{
    // cast through integer to avoid c++ pedantic warning about casting between
    // data and code pointers
    add_named_global(name, (void*)(uintptr_t)addr);
}
template<typename T>
static inline void add_shared_named_global(StringRef name, T *addr JL_CANSAFEPOINT)
{
    add_shared_named_global(name, (void*)(uintptr_t)addr);
}

static AttributeSet Attributes(LLVMContext &C, std::initializer_list<Attribute::AttrKind> attrkinds, std::initializer_list<Attribute> extra={})
{
    SmallVector<Attribute, 8> attrs(attrkinds.size() + extra.size());
    for (size_t i = 0; i < attrkinds.size(); i++)
        attrs[i] = Attribute::get(C, attrkinds.begin()[i]);
    for (size_t i = 0; i < extra.size(); i++)
        attrs[attrkinds.size() + i] = extra.begin()[i];
    return AttributeSet::get(C, ArrayRef<Attribute>(attrs));
}

static inline Attribute NoCaptureAttr(LLVMContext &C)
{
    return Attribute::getWithCaptureInfo(C, CaptureInfo(CaptureComponents::None));
}

static inline void addNoCaptureAttr(AttrBuilder &param)
{
    param.addCapturesAttr(CaptureInfo(CaptureComponents::None));
}

static Type *get_pjlvalue(LLVMContext &C) { return JuliaType::get_pjlvalue_ty(C); }

static FunctionType *get_func_sig(LLVMContext &C) { return JuliaType::get_jlfunc_ty(C); }
static FunctionType *get_func2_sig(LLVMContext &C) { return JuliaType::get_jlfunc2_ty(C); }
static FunctionType *get_func3_sig(LLVMContext &C) { return JuliaType::get_jlfunc3_ty(C); }

static AttributeList get_func_attrs(LLVMContext &C)
{
    return AttributeList::get(C,
            AttributeSet(),
            Attributes(C, {Attribute::NonNull}),
            {AttributeSet(),
             Attributes(C, {Attribute::NoAlias, Attribute::ReadOnly, Attribute::NoUndef}, {NoCaptureAttr(C)})});
}

static AttributeList get_attrs_noreturn(LLVMContext &C)
{
    return AttributeList::get(C,
                Attributes(C, {Attribute::NoReturn}),
                AttributeSet(),
                {});
}

static AttributeList get_attrs_basic(LLVMContext &C)
{
    return AttributeList::get(C,
                AttributeSet(),
                Attributes(C, {Attribute::NonNull}),
                {});
}

static AttributeList get_attrs_box_float(LLVMContext &C, unsigned nbytes)
{
    auto FnAttrs = AttrBuilder(C);
    FnAttrs.addAttribute(Attribute::WillReturn);
    FnAttrs.addAttribute(Attribute::NoUnwind);
    FnAttrs.addMemoryAttr(MemoryEffects::inaccessibleMemOnly() | MemoryEffects::readOnly());
    auto RetAttrs = AttrBuilder(C);
    RetAttrs.addAttribute(Attribute::NonNull);
    RetAttrs.addDereferenceableAttr(nbytes);
    RetAttrs.addAlignmentAttr(Align(alignof(void*)));
    return AttributeList::get(C,
                AttributeSet::get(C, FnAttrs),
                AttributeSet::get(C, RetAttrs),
                {});
}

static AttributeList get_attrs_box_sext(LLVMContext &C, unsigned nbytes)
{
    auto FnAttrs = AttrBuilder(C);
    FnAttrs.addAttribute(Attribute::WillReturn);
    FnAttrs.addAttribute(Attribute::NoUnwind);
    FnAttrs.addMemoryAttr(MemoryEffects::inaccessibleMemOnly() | MemoryEffects::readOnly());
    auto RetAttrs = AttrBuilder(C);
    RetAttrs.addAttribute(Attribute::NonNull);
    RetAttrs.addAttribute(Attribute::getWithDereferenceableBytes(C, nbytes));
    RetAttrs.addDereferenceableAttr(nbytes);
    RetAttrs.addAlignmentAttr(Align(alignof(void*)));
    return AttributeList::get(C,
                AttributeSet::get(C, FnAttrs),
                AttributeSet::get(C, RetAttrs),
                AttributeSet::get(C, {Attribute::get(C, Attribute::SExt)}));
}

static AttributeList get_attrs_box_zext(LLVMContext &C, unsigned nbytes)
{
    auto FnAttrs = AttrBuilder(C);
    FnAttrs.addAttribute(Attribute::WillReturn);
    FnAttrs.addAttribute(Attribute::NoUnwind);
    FnAttrs.addMemoryAttr(MemoryEffects::inaccessibleMemOnly() | MemoryEffects::readOnly());
    auto RetAttrs = AttrBuilder(C);
    RetAttrs.addAttribute(Attribute::NonNull);
    RetAttrs.addDereferenceableAttr(nbytes);
    RetAttrs.addAlignmentAttr(Align(alignof(void*)));
    return AttributeList::get(C,
                AttributeSet::get(C, FnAttrs),
                AttributeSet::get(C, RetAttrs),
                AttributeSet::get(C, {Attribute::get(C, Attribute::ZExt)}));
}


// global vars
static const auto jlRTLD_DEFAULT_var = new JuliaVariable{
    XSTR(jl_RTLD_DEFAULT_handle),
    true,
    [](Type *T_size) -> Type * { return getPointerTy(T_size->getContext()); },
};
static const auto jlexe_var = new JuliaVariable{
    XSTR(jl_exe_handle),
    true,
    [](Type *T_size) -> Type * { return getPointerTy(T_size->getContext()); },
};
static const auto jldll_var = new JuliaVariable{
    XSTR(jl_libjulia_handle),
    true,
    [](Type *T_size) -> Type * { return getPointerTy(T_size->getContext()); },
};
static const auto jldlli_var = new JuliaVariable{
    XSTR(jl_libjulia_internal_handle),
    true,
    [](Type *T_size) -> Type * { return getPointerTy(T_size->getContext()); },
};
static const auto jl_small_typeof_var = new JuliaVariable{
    XSTR(jl_small_typeof),
    true,
    [](Type *T_size) -> Type * { return getInt8Ty(T_size->getContext()); },
};

static const auto jlstack_chk_guard_var = new JuliaVariable{
    XSTR(__stack_chk_guard),
    true,
    [](Type *T_size) -> Type * { return get_pjlvalue(T_size->getContext()); },
};

static const auto jlgetworld_global = new JuliaVariable{
    XSTR(jl_world_counter),
    false,
    [](Type *T_size) -> Type * { return T_size; },
};

static const auto jlboxed_int8_cache = new JuliaVariable{
    XSTR(jl_boxed_int8_cache),
    true,
    [](Type *T_size) -> Type * { return ArrayType::get(get_pjlvalue(T_size->getContext()), 256); },
};

static const auto jlboxed_uint8_cache = new JuliaVariable{
    XSTR(jl_boxed_uint8_cache),
    true,
    [](Type *T_size) -> Type * { return ArrayType::get(get_pjlvalue(T_size->getContext()), 256); },
};

static const auto jlpgcstack_func = new JuliaFunction<>{
    "julia.get_pgcstack",
    [](LLVMContext &C) { return FunctionType::get(getPointerTy(C), false); },
    nullptr,
};

static const auto jladoptthread_func = new JuliaFunction<>{
    "julia.get_pgcstack_or_new",
    jlpgcstack_func->_type,
    jlpgcstack_func->_attrs,
};


// important functions
// Symbols are not gc-tracked, but we'll treat them as callee rooted anyway,
// because they may come from a gc-rooted location
static const auto jlnew_func = new JuliaFunction<>{
    XSTR(jl_new_structv),
    get_func_sig,
    get_func_attrs,
};
static const auto jlsplatnew_func = new JuliaFunction<>{
    XSTR(jl_new_structt),
    [](LLVMContext &C) {
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(T_prjlvalue,
            {T_prjlvalue, T_prjlvalue}, false);
    },
    get_attrs_basic,
};
static const auto jlthrow_func = new JuliaFunction<>{
    XSTR(jl_throw),
    [](LLVMContext &C) { return FunctionType::get(getVoidTy(C),
            {PointerType::get(C, AddressSpace::CalleeRooted)}, false); },
    get_attrs_noreturn,
};
static const auto jlerror_func = new JuliaFunction<>{
    XSTR(jl_error),
    [](LLVMContext &C) { return FunctionType::get(getVoidTy(C),
            {getPointerTy(C)}, false); },
    get_attrs_noreturn,
};
static const auto jlargumenterror_func = new JuliaFunction<>{
    XSTR(jl_argument_error),
    [](LLVMContext &C) { return FunctionType::get(getVoidTy(C),
            {getPointerTy(C)}, false); },
    get_attrs_noreturn,
};
static const auto jlatomicerror_func = new JuliaFunction<>{
    XSTR(jl_atomic_error),
    [](LLVMContext &C) { return FunctionType::get(getVoidTy(C),
            {getPointerTy(C)}, false); },
    get_attrs_noreturn,
};
static const auto jltypeerror_func = new JuliaFunction<>{
    XSTR(jl_type_error),
    [](LLVMContext &C) { return FunctionType::get(getVoidTy(C),
            {getPointerTy(C), JuliaType::get_prjlvalue_ty(C), PointerType::get(C, AddressSpace::CalleeRooted)}, false); },
    get_attrs_noreturn,
};
static const auto jltypeerror_cfunction_func = new JuliaFunction<>{
    XSTR(jl_type_error_cfunction),
    [](LLVMContext &C) {
        auto T_callee_rooted = PointerType::get(C, AddressSpace::CalleeRooted);
        return FunctionType::get(getVoidTy(C),
            {T_callee_rooted, JuliaType::get_prjlvalue_ty(C), T_callee_rooted}, false); },
    get_attrs_noreturn,
};
static const auto jltypeerror_global_func = new JuliaFunction<>{
    XSTR(jl_type_error_global),
    [](LLVMContext &C) {
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(getVoidTy(C),
            {getPointerTy(C), T_prjlvalue, T_prjlvalue, T_prjlvalue, PointerType::get(C, AddressSpace::CalleeRooted)}, false); },
    get_attrs_noreturn,
};
static const auto jlundefvarerror_func = new JuliaFunction<>{
    XSTR(jl_undefined_var_error),
    [](LLVMContext &C) {
        Type *T = PointerType::get(C, AddressSpace::CalleeRooted);
        return FunctionType::get(getVoidTy(C), {T, T}, false);
    },
    get_attrs_noreturn,
};
static const auto jlhasnofield_func = new JuliaFunction<>{
    XSTR(jl_has_no_field_error),
    [](LLVMContext &C) { return FunctionType::get(getVoidTy(C),
            {PointerType::get(C, AddressSpace::CalleeRooted),
             PointerType::get(C, AddressSpace::CalleeRooted)}, false); },
    get_attrs_noreturn,
};
static const auto jlboundserrorv_func = new JuliaFunction<TypeFnContextAndSizeT>{
    XSTR(jl_bounds_error_ints),
    [](LLVMContext &C, Type *T_size) { return FunctionType::get(getVoidTy(C),
            {PointerType::get(C, AddressSpace::CalleeRooted), getPointerTy(C), T_size}, false); },
    get_attrs_noreturn,
};
static const auto jlboundserror_func = new JuliaFunction<TypeFnContextAndSizeT>{
    XSTR(jl_bounds_error_int),
    [](LLVMContext &C, Type *T_size) { return FunctionType::get(getVoidTy(C),
            {PointerType::get(C, AddressSpace::CalleeRooted), T_size}, false); },
    get_attrs_noreturn,
};
static const auto jlvboundserror_func = new JuliaFunction<TypeFnContextAndSizeT>{
    XSTR(jl_bounds_error_tuple_int),
    [](LLVMContext &C, Type *T_size) { return FunctionType::get(getVoidTy(C),
            {JuliaType::get_pprjlvalue_ty(C), T_size, T_size}, false); },
    get_attrs_noreturn,
};
static const auto jluboundserror_func = new JuliaFunction<TypeFnContextAndSizeT>{
    XSTR(jl_bounds_error_unboxed_int),
    [](LLVMContext &C, Type *T_size) {
        return FunctionType::get(getVoidTy(C),
            {PointerType::get(C, AddressSpace::Derived), JuliaType::get_pjlvalue_ty(C), T_size}, false); },
    get_attrs_noreturn,
};
static const auto jlcheckassign_func = new JuliaFunction<>{
    XSTR(jl_checked_assignment),
    [](LLVMContext &C) {
        auto T_pjlvalue = JuliaType::get_pjlvalue_ty(C);
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(getVoidTy(C),
            {T_pjlvalue, T_pjlvalue, T_pjlvalue, T_pjlvalue, T_prjlvalue}, false); },
    nullptr,
};
static const auto jlcheckreplace_func = new JuliaFunction<>{
    XSTR(jl_checked_replace),
    [](LLVMContext &C) {
        auto T_pjlvalue = JuliaType::get_pjlvalue_ty(C);
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(T_prjlvalue,
            {T_pjlvalue, T_pjlvalue, T_pjlvalue, T_pjlvalue, T_prjlvalue, T_prjlvalue}, false); },
    nullptr,
};
static const auto jlcheckmodify_func = new JuliaFunction<>{
    XSTR(jl_checked_modify),
    [](LLVMContext &C) {
        auto T_pjlvalue = JuliaType::get_pjlvalue_ty(C);
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(T_prjlvalue,
            {T_pjlvalue, T_pjlvalue, T_pjlvalue, T_pjlvalue, T_prjlvalue, T_prjlvalue, T_prjlvalue}, false); },
    nullptr,
};
static const auto jlcheckswap_func = new JuliaFunction<>{
    XSTR(jl_checked_swap),
    [](LLVMContext &C) {
        auto T_pjlvalue = JuliaType::get_pjlvalue_ty(C);
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(T_prjlvalue,
            {T_pjlvalue, T_pjlvalue, T_pjlvalue, T_pjlvalue, T_prjlvalue}, false); },
    nullptr,
};
static const auto jlcheckassignonce_func = new JuliaFunction<>{
    XSTR(jl_checked_assignonce),
    [](LLVMContext &C) {
        auto T_pjlvalue = JuliaType::get_pjlvalue_ty(C);
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(T_prjlvalue,
            {T_pjlvalue, T_pjlvalue, T_pjlvalue, T_pjlvalue, T_prjlvalue}, false); },
    nullptr,
};
static const auto jldeclareglobal_func = new JuliaFunction<>{
    XSTR(jl_declare_global),
    [](LLVMContext &C) {
        auto T_pjlvalue = JuliaType::get_pjlvalue_ty(C);
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(getVoidTy(C),
            {T_pjlvalue, T_pjlvalue, T_prjlvalue, getInt32Ty(C)}, false); },
    nullptr,
};
static const auto jldepwarn_func = new JuliaFunction<>{
    XSTR(jl_binding_depwarn),
    [](LLVMContext &C) {
        auto T_pjlvalue = JuliaType::get_pjlvalue_ty(C);
        return FunctionType::get(getVoidTy(C),
            {T_pjlvalue}, false); },
    nullptr,
};
static const auto jlcheckbpwritable_func = new JuliaFunction<>{
    XSTR(jl_check_binding_currently_writable),
    [](LLVMContext &C) {
        auto T_pjlvalue = JuliaType::get_pjlvalue_ty(C);
        return FunctionType::get(getVoidTy(C),
                {T_pjlvalue, T_pjlvalue, T_pjlvalue, T_pjlvalue}, false);
    },
    nullptr,
};
static const auto jlgetbindingvalue_func = new JuliaFunction<>{
    XSTR(jl_get_binding_value_seqcst),
    [](LLVMContext &C) {
        auto T_pjlvalue = JuliaType::get_pjlvalue_ty(C);
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(T_prjlvalue,
                {T_pjlvalue}, false);
    },
    nullptr,
};
static const auto jlgetbindingpartitionleafvalue_func = new JuliaFunction<>{
    XSTR(jl_get_binding_partition_leaf_value),
    [](LLVMContext &C) {
        auto T_pjlvalue = JuliaType::get_pjlvalue_ty(C);
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(T_prjlvalue,
                {T_pjlvalue}, false);
    },
    nullptr,
};
static const auto jlsparamslotvalue_func = new JuliaFunction<>{
    XSTR(jl_sparam_slot_value),
    [](LLVMContext &C) {
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(T_prjlvalue,
                {T_prjlvalue}, false);
    },
    nullptr,
};
static const auto jlboundp_func = new JuliaFunction<>{
    XSTR(jl_boundp),
    [](LLVMContext &C) {
        auto T_pjlvalue = JuliaType::get_pjlvalue_ty(C);
        return FunctionType::get(getInt32Ty(C),
                {T_pjlvalue, T_pjlvalue, getInt32Ty(C)}, false);
    },
    nullptr,
};
static const auto jltopeval_func = new JuliaFunction<>{
    XSTR(jl_toplevel_eval),
    [](LLVMContext &C) {
        auto T_pjlvalue = JuliaType::get_pjlvalue_ty(C);
        return FunctionType::get(T_pjlvalue,
                {T_pjlvalue, T_pjlvalue}, false);
    },
    [](LLVMContext &C) { return AttributeList::get(C,
            AttributeSet(),
            Attributes(C, {Attribute::NonNull}),
            {}); },
};
static const auto jlcopyast_func = new JuliaFunction<>{
    XSTR(jl_copy_ast),
    [](LLVMContext &C) {
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(T_prjlvalue,
                {T_prjlvalue}, false);
    },
    [](LLVMContext &C) { return AttributeList::get(C,
            AttributeSet(),
            Attributes(C, {Attribute::NonNull}),
            {}); },
};
static const auto jlapplygeneric_func = new JuliaFunction<>{
    XSTR(jl_apply_generic),
    get_func_sig,
    get_func_attrs,
};
static const auto jlapplygenericspans_func = new JuliaFunction<TypeFnContextAndSizeT>{
    XSTR(jl_apply_generic_spans),
    [](LLVMContext &C, Type *T_size) { return FunctionType::get(PointerType::get(C, AddressSpace::Tracked),
            {PointerType::get(C, AddressSpace::Tracked), T_size}, true); },
    [](LLVMContext &C) { return AttributeList::get(C,
            AttributeSet(),
            Attributes(C, {Attribute::NonNull}),
            {}); },
};
static const auto jlinvoke_func = new JuliaFunction<>{
    XSTR(jl_invoke),
    get_func2_sig,
    get_func_attrs,
};
static const auto jlinvokemodify_func = new JuliaFunction<>{
    XSTR(jl_invoke_modify),
    get_func2_sig,
    get_func_attrs,
};
static const auto jlinvokeoc_func = new JuliaFunction<>{
    XSTR(jl_invoke_oc),
    get_func2_sig,
    get_func_attrs,
};
static const auto jlinvoketarget_func = new JuliaFunction<>{
    XSTR(jl_invoke_target),
    get_func2_sig,
    get_func_attrs,
};
static const auto jlopaque_closure_call_func = new JuliaFunction<>{
    XSTR(jl_f_opaque_closure_call),
    get_func_sig,
    get_func_attrs,
};
static const auto jlmethod_func = new JuliaFunction<>{
    XSTR(jl_method_def),
    [](LLVMContext &C) {
        auto T_pjlvalue = getPointerTy(C);
        auto T_prjlvalue = PointerType::get(C, AddressSpace::Tracked);
        return FunctionType::get(T_prjlvalue,
                {T_prjlvalue, T_prjlvalue, T_prjlvalue, T_pjlvalue}, false);
    },
    nullptr,
};
static const auto jlgenericfunction_func = new JuliaFunction<>{
    XSTR(jl_declare_const_gf),
    [](LLVMContext &C) {
        auto T_pjlvalue = getPointerTy(C);
        auto T_prjlvalue = PointerType::get(C, AddressSpace::Tracked);
        return FunctionType::get(T_prjlvalue, {T_pjlvalue, T_pjlvalue}, false);
    },
    nullptr,
};
static const auto jllockvalue_func = new JuliaFunction<>{
    XSTR(jl_lock_value),
    [](LLVMContext &C) { return FunctionType::get(getVoidTy(C),
            {PointerType::get(C, AddressSpace::CalleeRooted)}, false); },
    [](LLVMContext &C) { return AttributeList::get(C,
            AttributeSet(),
            AttributeSet(),
            {Attributes(C, {}, {NoCaptureAttr(C)})}); },
};
static const auto jlunlockvalue_func = new JuliaFunction<>{
    XSTR(jl_unlock_value),
    [](LLVMContext &C) { return FunctionType::get(getVoidTy(C),
            {PointerType::get(C, AddressSpace::CalleeRooted)}, false); },
    [](LLVMContext &C) { return AttributeList::get(C,
            AttributeSet(),
            AttributeSet(),
            {Attributes(C, {}, {NoCaptureAttr(C)})}); },
};
static const auto jllockfield_func = new JuliaFunction<>{
    XSTR(jl_lock_field),
    [](LLVMContext &C) { return FunctionType::get(getVoidTy(C),
            {PointerType::get(C, AddressSpace::Loaded)}, false); },
    [](LLVMContext &C) { return AttributeList::get(C,
            AttributeSet(),
            AttributeSet(),
            {Attributes(C, {}, {NoCaptureAttr(C)})}); },
};
static const auto jlunlockfield_func = new JuliaFunction<>{
    XSTR(jl_unlock_field),
    [](LLVMContext &C) { return FunctionType::get(getVoidTy(C),
            {PointerType::get(C, AddressSpace::Loaded)}, false); },
    [](LLVMContext &C) { return AttributeList::get(C,
            AttributeSet(),
            AttributeSet(),
            {Attributes(C, {}, {NoCaptureAttr(C)})}); },
};
static const auto jlenter_func = new JuliaFunction<>{
    XSTR(jl_enter_handler),
    [](LLVMContext &C) {
        auto T_pjlvalue = JuliaType::get_pjlvalue_ty(C);
        return FunctionType::get(getVoidTy(C),
            {T_pjlvalue, getPointerTy(C)}, false); },
    nullptr,
};
static const auto jl_current_exception_func = new JuliaFunction<>{
    XSTR(jl_current_exception),
    [](LLVMContext &C) { return FunctionType::get(JuliaType::get_prjlvalue_ty(C), {JuliaType::get_pjlvalue_ty(C)}, false); },
    nullptr,
};
static const auto jlleave_func = new JuliaFunction<>{
    XSTR(jl_pop_handler),
    [](LLVMContext &C) {
        auto T_pjlvalue = JuliaType::get_pjlvalue_ty(C);
        return FunctionType::get(getVoidTy(C),
            {T_pjlvalue, getInt32Ty(C)}, false); },
    [](LLVMContext &C) {
            auto FnAttrs = AttrBuilder(C);
            FnAttrs.addAttribute(Attribute::WillReturn);
            FnAttrs.addAttribute(Attribute::NoUnwind);
            auto RetAttrs = AttrBuilder(C);
            return AttributeList::get(C,
                AttributeSet::get(C, FnAttrs),
                AttributeSet(),
                {});
        },
};
static const auto jlleave_noexcept_func = new JuliaFunction<>{
    XSTR(jl_pop_handler_noexcept),
    [](LLVMContext &C) {
        auto T_pjlvalue = JuliaType::get_pjlvalue_ty(C);
        return FunctionType::get(getVoidTy(C),
            {T_pjlvalue, getInt32Ty(C)}, false); },
    [](LLVMContext &C) {
            auto FnAttrs = AttrBuilder(C);
            FnAttrs.addAttribute(Attribute::WillReturn);
            FnAttrs.addAttribute(Attribute::NoUnwind);
            auto RetAttrs = AttrBuilder(C);
            return AttributeList::get(C,
                AttributeSet::get(C, FnAttrs),
                AttributeSet(),
                {});
        },
};
static const auto jl_restore_excstack_func = new JuliaFunction<TypeFnContextAndSizeT>{
    XSTR(jl_restore_excstack),
    [](LLVMContext &C, Type *T_size) {
        auto T_pjlvalue = JuliaType::get_pjlvalue_ty(C);
        return FunctionType::get(getVoidTy(C),
            {T_pjlvalue, T_size}, false); },
    nullptr,
};
static const auto jl_excstack_state_func = new JuliaFunction<TypeFnContextAndSizeT>{
    XSTR(jl_excstack_state),
    [](LLVMContext &C, Type *T_size) {
        auto T_pjlvalue = JuliaType::get_pjlvalue_ty(C);
        return FunctionType::get(T_size, {T_pjlvalue}, false); },
        [](LLVMContext &C) {
            auto FnAttrs = AttrBuilder(C);
            FnAttrs.addAttribute(Attribute::WillReturn);
            FnAttrs.addAttribute(Attribute::NoUnwind);
            FnAttrs.addMemoryAttr(MemoryEffects::readOnly());
            return AttributeList::get(C,
                AttributeSet::get(C, FnAttrs),
                AttributeSet(),
                {});
        },
};
static const auto jlegalx_func = new JuliaFunction<TypeFnContextAndSizeT>{
    XSTR(jl_egal__unboxed),
    [](LLVMContext &C, Type *T_size) {
        Type *T = PointerType::get(C, AddressSpace::Derived);
        return FunctionType::get(getInt32Ty(C), {T, T, T_size}, false); },
    [](LLVMContext &C) {
        AttrBuilder FnAttrs(C);
        FnAttrs.addMemoryAttr(MemoryEffects::inaccessibleOrArgMemOnly(ModRefInfo::Ref));
        FnAttrs.addAttribute(Attribute::NoUnwind);
        FnAttrs.addAttribute(Attribute::WillReturn);
        return AttributeList::get(C,
                AttributeSet::get(C, FnAttrs),
                AttributeSet(),
                {}); },
};
static const auto jl_alloc_obj_func = new JuliaFunction<TypeFnContextAndSizeT>{
    "julia.gc_alloc_obj",
    [](LLVMContext &C, Type *T_size) {
        auto T_pjlvalue = getPointerTy(C);
        auto T_prjlvalue = PointerType::get(C, AddressSpace::Tracked);
        return FunctionType::get(T_prjlvalue,
                {T_pjlvalue, T_size, T_prjlvalue}, false);
    },
    [](LLVMContext &C) {
        auto FnAttrs = AttrBuilder(C);
        // Returns %1 bytes.
        // N.B.: `allocsize` is only valid pre-lowering. We hide accesses that
        // violate its invariants behind intrinsics like julia.typeof.
        FnAttrs.addAllocSizeAttr(1, std::nullopt);
        FnAttrs.addAllocKindAttr(AllocFnKind::Alloc);
        FnAttrs.addMemoryAttr(MemoryEffects::argMemOnly(ModRefInfo::Ref) | MemoryEffects::inaccessibleMemOnly());
        FnAttrs.addAttribute(Attribute::WillReturn);
        FnAttrs.addAttribute(Attribute::NoUnwind);
        auto RetAttrs = AttrBuilder(C);
        RetAttrs.addAttribute(Attribute::NoAlias);
        RetAttrs.addAttribute(Attribute::NonNull);
        return AttributeList::get(C,
            AttributeSet::get(C, FnAttrs),
            AttributeSet::get(C, RetAttrs),
            {});
    },
};
// Allocates a GenericMemory with `nbytes` of data and `length` elements, zeroing the data if
// the last argument is true. LateLowerGCFrame expands it into a single object with inline data
// if `nbytes` is a constant that fits a GC pool, and into a call to
// `jl_alloc_genericmemory_unchecked` otherwise.
static const auto jl_alloc_memory_func = new JuliaFunction<TypeFnContextAndSizeT>{
    "julia.gc_alloc_memory",
    [](LLVMContext &C, Type *T_size) {
        auto T_pjlvalue = getPointerTy(C);
        auto T_prjlvalue = PointerType::get(C, AddressSpace::Tracked);
        return FunctionType::get(T_prjlvalue,
                {T_pjlvalue, T_size, T_prjlvalue, T_size, getInt1Ty(C)}, false);
    },
    [](LLVMContext &C) {
        auto FnAttrs = AttrBuilder(C);
        FnAttrs.addAllocKindAttr(AllocFnKind::Alloc);
        FnAttrs.addMemoryAttr(MemoryEffects::argMemOnly(ModRefInfo::Ref) | MemoryEffects::inaccessibleMemOnly());
        FnAttrs.addAttribute(Attribute::WillReturn);
        FnAttrs.addAttribute(Attribute::NoUnwind);
        auto RetAttrs = AttrBuilder(C);
        RetAttrs.addAttribute(Attribute::NoAlias);
        RetAttrs.addAttribute(Attribute::NonNull);
        return AttributeList::get(C,
            AttributeSet::get(C, FnAttrs),
            AttributeSet::get(C, RetAttrs),
            {});
    },
};
static const auto jl_newbits_func = new JuliaFunction<>{
    XSTR(jl_new_bits),
    [](LLVMContext &C) {
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(T_prjlvalue,
                {T_prjlvalue, getPointerTy(C)}, false);
    },
    [](LLVMContext &C) { return AttributeList::get(C,
            AttributeSet(),
            Attributes(C, {Attribute::NonNull}),
            {}); },
};
// `julia.typeof` does read memory, but it is effectively readnone before we lower
// the allocation function. This is OK as long as we lower `julia.typeof` no later than
// `julia.gc_alloc_obj`.
static const auto jl_typeof_func = new JuliaFunction<>{
    "julia.typeof",
    [](LLVMContext &C) {
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(T_prjlvalue,
                {T_prjlvalue}, false);
    },
    [](LLVMContext &C) {
        AttrBuilder FnAttrs(C);
        FnAttrs.addMemoryAttr(MemoryEffects::none());
        FnAttrs.addAttribute(Attribute::NoUnwind);
        FnAttrs.addAttribute(Attribute::NoRecurse);
        return AttributeList::get(C,
            AttributeSet::get(C, FnAttrs),
            Attributes(C, {Attribute::NonNull}),
            {}); },
};

// `julia.blackbox` is an optimization barrier for GC-tracked pointer values.
// It returns its argument unchanged, but is opaque to the optimizer: it cannot
// be CSE'd, constant-folded, or treated as loop-invariant. Lowered to inline
// asm after GC frame lowering (when the pointer is a raw non-tracked pointer).
static const auto jl_blackbox_func = new JuliaFunction<>{
    "julia.blackbox",
    [](LLVMContext &C) {
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(T_prjlvalue, {T_prjlvalue}, false);
    },
    [](LLVMContext &C) {
        AttrBuilder FnAttrs(C);
        FnAttrs.addMemoryAttr(MemoryEffects::none());
        FnAttrs.addAttribute(Attribute::NoUnwind);
        FnAttrs.addAttribute(Attribute::NoRecurse);
        FnAttrs.addAttribute(Attribute::WillReturn);
        FnAttrs.addAttribute(Attribute::NoSync);
        return AttributeList::get(C,
            AttributeSet::get(C, FnAttrs),
            Attributes(C, {Attribute::NonNull}),
            {}); },
};

static const auto jl_field_write_barrier_p11_func = new JuliaFunction<>{
    "julia.field_write_barrier.p11",
    [](LLVMContext &C) { return FunctionType::get(getVoidTy(C),
            {JuliaType::get_prjlvalue_ty(C), PointerType::get(C, AddressSpace::Derived),
             JuliaType::get_prjlvalue_ty(C)}, true); },
    getWriteBarrierAttributes,
};
static const auto jl_field_write_barrier_p13_func = new JuliaFunction<>{
    "julia.field_write_barrier.p13",
    [](LLVMContext &C) { return FunctionType::get(getVoidTy(C),
            {JuliaType::get_prjlvalue_ty(C), PointerType::get(C, AddressSpace::Loaded),
             JuliaType::get_prjlvalue_ty(C)}, true); },
    getWriteBarrierAttributes,
};

static const auto jl_cancellation_point_func = new JuliaFunction<>{
    "julia.cancellation_point",
    [](LLVMContext &C) {
        return FunctionType::get(getInt32Ty(C), {}, false);
    },
    [](LLVMContext &C) { return AttributeList::get(C,
            Attributes(C, {Attribute::ReturnsTwice}),
            AttributeSet(),
            {}); }
};

static const auto jlisa_func = new JuliaFunction<>{
    XSTR(jl_isa),
    [](LLVMContext &C) {
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(getInt32Ty(C),
            {T_prjlvalue, T_prjlvalue}, false);
    },
    nullptr,
};

static const auto jlsubtype_func = new JuliaFunction<>{
    XSTR(jl_subtype),
    [](LLVMContext &C) {
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(getInt32Ty(C),
            {T_prjlvalue, T_prjlvalue}, false);
    },
    nullptr,
};
static const auto jlapplytype_func = new JuliaFunction<>{
    XSTR(jl_instantiate_type_in_env),
    [](LLVMContext &C) {
        auto T_ptr = PointerType::get(C, 0);
        auto T_tracked = PointerType::get(C, AddressSpace::Tracked);
        auto T_derived = PointerType::get(C, AddressSpace::Derived);
        return FunctionType::get(T_tracked,
            {T_ptr, T_ptr, T_derived}, false);
    },
    [](LLVMContext &C) {
        return AttributeList::get(C,
            AttributeSet(),
            AttributeSet::get(C, ArrayRef<Attribute>({Attribute::get(C, Attribute::NonNull),
                                               Attribute::getWithAlignment(C, Align(16))})),
            {});
    },
};
static const auto jl_object_id__func = new JuliaFunction<TypeFnContextAndSizeT>{
    XSTR(jl_object_id_),
    [](LLVMContext &C, Type *T_size) { return FunctionType::get(T_size,
            {T_size, PointerType::get(C, AddressSpace::Derived)}, false); },
    nullptr,
};
static const auto setjmp_func = new JuliaFunction<TypeFnContextAndTriple>{
    jl_setjmp_name,
    [](LLVMContext &C, const Triple &T) {
        if (T.isOSWindows())
            return FunctionType::get(getInt32Ty(C),
                {getPointerTy(C)}, false);
        return FunctionType::get(getInt32Ty(C),
            {getPointerTy(C), getInt32Ty(C)}, false);
    },
    // A handler can use any value that dominates the `try` directly. LLVM may keep such a value in
    // a stack slot, which the second return of `setjmp` does not restore, so nothing may compute it
    // again while the body of the `try` runs. That holds in the code we emit, because every way
    // back to the definition leaves the `try`, and LLVM can only break it by duplicating the
    // `setjmp`: when it rotates a loop, a second one is at the end of the loop, from where the body
    // begins with the phis for the next round.
    [](LLVMContext &C) { return AttributeList::get(C,
            Attributes(C, {Attribute::ReturnsTwice, Attribute::NoDuplicate}),
            AttributeSet(),
            {}); },
};
static const auto memcmp_func = new JuliaFunction<TypeFnContextAndSizeT>{
    XSTR(memcmp),
    [](LLVMContext &C, Type *T_size) { return FunctionType::get(getInt32Ty(C),
            {getPointerTy(C), getPointerTy(C), T_size}, false); },
    [](LLVMContext &C) {
        AttrBuilder FnAttrs(C);
        FnAttrs.addMemoryAttr(MemoryEffects::argMemOnly(ModRefInfo::Ref));
        FnAttrs.addAttribute(Attribute::NoUnwind);
        return AttributeList::get(C,
            AttributeSet::get(C, FnAttrs),
            AttributeSet(),
            {}); },
    // TODO: inferLibFuncAttributes(*memcmp_func, TLI);
};
static const auto jldlsym_func = new JuliaFunction<>{
    XSTR(jl_load_and_lookup),
    [](LLVMContext &C) { return FunctionType::get(getPointerTy(C),
            {getPointerTy(C), getPointerTy(C), getPointerTy(C)}, false); },
    nullptr,
};
static const auto jllazydlsym_func = new JuliaFunction<>{
    XSTR(jl_lazy_load_and_lookup),
    [](LLVMContext &C) { return FunctionType::get(getPointerTy(C),
            {JuliaType::get_prjlvalue_ty(C), JuliaType::get_prjlvalue_ty(C)}, false); },
    nullptr,
};
static const auto jltypeassert_func = new JuliaFunction<>{
    XSTR(jl_typeassert),
    [](LLVMContext &C) {
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(getVoidTy(C),
            {T_prjlvalue, T_prjlvalue}, false);
    },
    nullptr,
};
static const auto jlgetnthfieldchecked_func = new JuliaFunction<TypeFnContextAndSizeT>{
    XSTR(jl_get_nth_field_checked),
    [](LLVMContext &C, Type *T_size) {
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(T_prjlvalue,
            {T_prjlvalue, T_size}, false);
    },
    [](LLVMContext &C) { return AttributeList::get(C,
            AttributeSet(),
            Attributes(C, {Attribute::NonNull}),
            {}); },
};
static const auto jlfieldindex_func = new JuliaFunction<>{
    XSTR(jl_field_index),
    [](LLVMContext &C) {
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(getInt32Ty(C),
            {T_prjlvalue, T_prjlvalue, getInt32Ty(C)}, false);
    },
    [](LLVMContext &C) {
        AttrBuilder FnAttrs(C);
        FnAttrs.addMemoryAttr(MemoryEffects::readOnly());
        FnAttrs.addAttribute(Attribute::NoUnwind);
        FnAttrs.addAttribute(Attribute::WillReturn);
        return AttributeList::get(C,
            AttributeSet::get(C, FnAttrs),
            AttributeSet(),
            {}); }, // This function can error if the third argument is 1 so don't do that.
};
static const auto jlfieldisdefinedchecked_func = new JuliaFunction<TypeFnContextAndSizeT>{
    XSTR(jl_field_isdefined_checked),
    [](LLVMContext &C, Type *T_size) {
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(getInt32Ty(C),
            {T_prjlvalue, T_size}, false);
    },
    [](LLVMContext &C) { return AttributeList::get(C,
            AttributeSet(),
            Attributes(C, {}),
            {}); },
};
static const auto jlgetcfunctiontrampoline_func = new JuliaFunction<>{
    XSTR(jl_get_cfunction_trampoline),
    [](LLVMContext &C) {
        auto T_pjlvalue = getPointerTy(C);
        auto T_prjlvalue = PointerType::get(C, AddressSpace::Tracked);
        auto T_derived = PointerType::get(C, AddressSpace::Derived);
        return FunctionType::get(T_prjlvalue,
            {
                T_prjlvalue, // f (object)
                T_pjlvalue, // result
                getPointerTy(C), // cache
                T_pjlvalue, // fill
                getPointerTy(C), // trampoline
                T_pjlvalue, // env
                T_derived, // vals
            }, false);
    },
    [](LLVMContext &C) { return AttributeList::get(C,
            AttributeSet(),
            Attributes(C, {Attribute::NonNull}),
            {}); },
};
static const auto jlgetabiconverter_func = new JuliaFunction<TypeFnContextAndSizeT>{
    XSTR(jl_get_abi_converter),
    [](LLVMContext &C, Type *T_size) {
        Type *T_ptr = getPointerTy(C);
        return FunctionType::get(T_ptr, {T_ptr, T_ptr}, false);
    },
    nullptr,
};
static const auto diff_gc_total_bytes_func = new JuliaFunction<>{
    XSTR(jl_gc_diff_total_bytes),
    [](LLVMContext &C) { return FunctionType::get(getInt64Ty(C), false); },
    nullptr,
};
static const auto sync_gc_total_bytes_func = new JuliaFunction<>{
    XSTR(jl_gc_sync_total_bytes),
    [](LLVMContext &C) { return FunctionType::get(getInt64Ty(C),
            {getInt64Ty(C)}, false); },
    nullptr,
};
static const auto jl_allocgenericmemory = new JuliaFunction<TypeFnContextAndSizeT>{
    XSTR(jl_alloc_genericmemory),
    [](LLVMContext &C, Type *T_Size) {
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(T_prjlvalue, // new Memory
                                {T_prjlvalue, // type
                                T_Size        // nelements
                                }, false); },
        [](LLVMContext &C) {
            AttrBuilder FnAttrs(C);
            AttrBuilder RetAttrs(C);
            FnAttrs.addMemoryAttr(MemoryEffects::inaccessibleMemOnly() | MemoryEffects::readOnly());
            FnAttrs.addAttribute(Attribute::WillReturn);
            RetAttrs.addAlignmentAttr(Align(16));
            RetAttrs.addAttribute(Attribute::NonNull);
            RetAttrs.addDereferenceableAttr(16);
            return AttributeList::get(C,
                AttributeSet::get(C, FnAttrs),
                AttributeSet::get(C, RetAttrs),
                {}); },
};
#define BOX_FUNC(ct,at,attrs,nbytes)                                                    \
static const auto box_##ct##_func = new JuliaFunction<>{                           \
    XSTR(jl_box_##ct),                                                           \
    [](LLVMContext &C) { return FunctionType::get(JuliaType::get_prjlvalue_ty(C),\
            {at}, false); },                                                     \
    [](LLVMContext &C) { return attrs(C,nbytes); },                                                                \
}
BOX_FUNC(int16, getInt16Ty(C), get_attrs_box_sext, 2);
BOX_FUNC(uint16, getInt16Ty(C), get_attrs_box_zext, 2);
BOX_FUNC(int32, getInt32Ty(C), get_attrs_box_sext, 4);
BOX_FUNC(uint32, getInt32Ty(C), get_attrs_box_zext, 4);
BOX_FUNC(int64, getInt64Ty(C), get_attrs_box_sext, 8);
BOX_FUNC(uint64, getInt64Ty(C), get_attrs_box_zext, 8);
BOX_FUNC(char, getCharTy(C), get_attrs_box_zext, 1);
BOX_FUNC(float32, getFloatTy(C), get_attrs_box_float, 4);
BOX_FUNC(float64, getDoubleTy(C), get_attrs_box_float, 8);
#undef BOX_FUNC

static const auto box_ssavalue_func = new JuliaFunction<TypeFnContextAndSizeT>{
    XSTR(jl_box_ssavalue),
    [](LLVMContext &C, Type *T_size) {
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(T_prjlvalue,
            {T_size}, false);
    },
    get_attrs_basic,
};
static const auto jldnd_func = new JuliaFunction<>{
    XSTR(jl_f_donotdelete),
    [](LLVMContext &C) {
        return FunctionType::get(getVoidTy(C), true);
    },
    [](LLVMContext &C) {
        AttrBuilder FnAttrs(C);
        FnAttrs.addMemoryAttr(MemoryEffects::inaccessibleMemOnly() | MemoryEffects::readOnly());
        FnAttrs.addAttribute(Attribute::WillReturn);
        FnAttrs.addAttribute(Attribute::NoUnwind);
        return AttributeList::get(C,
                AttributeSet::get(C, FnAttrs),
                Attributes(C, {}),
                {});
    },
};

// placeholder functions

// The `julia.gcroot_flush` intrinsic is a marker function to flush all current
// GC roots, to the shadow stack. It is used in the codegen of `GC.safepoint`/`jl_gc_safepoint`
// and `jl_sigatomic_{begin,end}`. It is removed in late-gc-lowering (no-effect).
static const auto gcroot_flush_func = new JuliaFunction<>{
    "julia.gcroot_flush",
    [](LLVMContext &C) { return FunctionType::get(getVoidTy(C), false); },
    nullptr,
};
static const auto gc_preserve_begin_func = new JuliaFunction<>{
    "llvm.julia.gc_preserve_begin",
    [](LLVMContext &C) { return FunctionType::get(Type::getTokenTy(C), true); },
    nullptr,
};
static const auto gc_preserve_end_func = new JuliaFunction<> {
    "llvm.julia.gc_preserve_end",
    [](LLVMContext &C) { return FunctionType::get(getVoidTy(C), {Type::getTokenTy(C)}, false); },
    nullptr,
};
static const auto pointer_from_objref_func = new JuliaFunction<>{
    "julia.pointer_from_objref",
    [](LLVMContext &C) { return FunctionType::get(JuliaType::get_pjlvalue_ty(C),
            {PointerType::get(C, AddressSpace::Derived)}, false); },
    [](LLVMContext &C) {
        AttrBuilder FnAttrs(C);
        FnAttrs.addMemoryAttr(MemoryEffects::none());
        FnAttrs.addAttribute(Attribute::NoUnwind);
        FnAttrs.addAttribute(Attribute::Speculatable);
        FnAttrs.addAttribute(Attribute::WillReturn);
        FnAttrs.addAttribute(Attribute::NoRecurse);
        FnAttrs.addAttribute(Attribute::NoSync);
        return AttributeList::get(C,
            AttributeSet::get(C, FnAttrs),
            Attributes(C, {Attribute::NonNull}),
            {}); },
};
// The inverse of `julia.pointer_from_objref`: the result is a reference to the object that the
// argument points at, and that object is rooted through it like through any other reference from
// this call on. It is lowered to an address space cast once the GC roots are placed. Until then it
// has to stay where it is relative to every safepoint, and to the control flow that decides if it
// runs: only here is the object known to be alive, so a later root would come too late, and an
// earlier or speculated one could be of something that is not an object. The optimizer moves a cast
// freely, and may move a call that only reads memory past another one, so this claims to modify
// state that only the runtime sees.
static const auto pointer_to_objref_func = new JuliaFunction<>{
    "julia.pointer_to_objref",
    [](LLVMContext &C) { return FunctionType::get(JuliaType::get_prjlvalue_ty(C),
            {getPointerTy(C)}, false); },
    [](LLVMContext &C) {
        AttrBuilder FnAttrs(C);
        FnAttrs.addMemoryAttr(MemoryEffects::inaccessibleMemOnly());
        FnAttrs.addAttribute(Attribute::NoUnwind);
        FnAttrs.addAttribute(Attribute::WillReturn);
        FnAttrs.addAttribute(Attribute::NoRecurse);
        FnAttrs.addAttribute(Attribute::NoSync);
        return AttributeList::get(C,
            AttributeSet::get(C, FnAttrs),
            AttributeSet(),
            {}); },
};
static AttributeList get_objref_slot_attrs(LLVMContext &C)
{
    AttrBuilder FnAttrs(C);
    FnAttrs.addMemoryAttr(MemoryEffects::none());
    FnAttrs.addAttribute(Attribute::NoUnwind);
    FnAttrs.addAttribute(Attribute::Speculatable);
    FnAttrs.addAttribute(Attribute::WillReturn);
    FnAttrs.addAttribute(Attribute::NoRecurse);
    FnAttrs.addAttribute(Attribute::NoSync);
    return AttributeList::get(C, AttributeSet::get(C, FnAttrs), AttributeSet(), {});
}
// Returns its argument, the address of one reference in an object (p11) or in the data of a `Memory` (p13).
// Codegen loads the reference from the result if the type of the object may only be known from a check: LLVM can
// move a load in front of the check if it knows that the memory can be read, for example from the size of an
// allocation. If the object has another type, the loaded value may be anything, and the GC would mark it if it is
// still alive at a safepoint. LLVM doesn't know that the result is the argument. So it only learns that it can
// read the result where a type is known that has a reference in this slot: from the load itself, or from the
// attribute `dereferenceable` of the call, see `objref_slot`. The calls are replaced by their argument right
// before the GC roots are placed.
//
// Simpler forms don't work. The names are those of the tests in Compiler/test/codegen.jl and test/llvmpasses:
// - An argument that is the object and not the slot. LLVM can merge the calls of two checks, and then the size of
//   one type vouches for a slot that holds a reference only in the other type (`two_references`).
// - Loading other data from the result as well (`two_types`, gc-invariant-verifier-objref-slot.ll).
// - Using it only for the object whose type was checked, but not for what is loaded from this object. LLVM can
//   merge the loads of a reference that were done for two types (`second_level`).
// - Taking the type of a loaded reference as known if the type of the object is, see `jl_cgval_t::known_typ`
//   (`stored_value`).
// - Using it for every object. LLVM doesn't know that a store of other data to the object leaves the reference
//   alone (`count_units`).
// - An `addrspacecast`. LLVM knows that it can read the result if it can read the argument
//   (objref-slot.ll).
static const auto objref_slot_p11_func = new JuliaFunction<>{
    "julia.objref_slot.p11",
    [](LLVMContext &C) {
        Type *T = PointerType::get(C, AddressSpace::Derived);
        return FunctionType::get(T, {T}, false);
    },
    get_objref_slot_attrs,
};
static const auto objref_slot_p13_func = new JuliaFunction<>{
    "julia.objref_slot.p13",
    [](LLVMContext &C) {
        Type *T = PointerType::get(C, AddressSpace::Loaded);
        return FunctionType::get(T, {T}, false);
    },
    get_objref_slot_attrs,
};
static const auto gc_loaded_func = new JuliaFunction<>{
    "julia.gc_loaded",
    // # memory(none) nosync nounwind speculatable willreturn norecurse
    // declare nonnull ptr(Loaded) @"julia.gc_loaded"(ptr(Tracked) nocapture readnone, ptr nonnull readnone)
    //  top:
    //   %metadata GC base pointer is ptr(Tracked)
    //   ret addrspacecast ptr to ptr(Loaded)
    // LLVM may run this call where the program doesn't access the data, e.g. in front of the null
    // check of the object. The object can be null and the data pointer undefined there, so nothing
    // here can be `noundef`. `nonnull` alone allows LLVM to use another value instead of null. That
    // is fine for the data pointer, but the object is also a GC root, which LLVM doesn't know.
    [](LLVMContext &C) { return FunctionType::get(PointerType::get(C, AddressSpace::Loaded),
            {JuliaType::get_prjlvalue_ty(C), getPointerTy(C)}, false); },
    [](LLVMContext &C) {
        AttrBuilder FnAttrs(C);
        FnAttrs.addAttribute(Attribute::NoSync);
        FnAttrs.addAttribute(Attribute::NoUnwind);
        FnAttrs.addAttribute(Attribute::Speculatable);
        FnAttrs.addAttribute(Attribute::WillReturn);
        FnAttrs.addAttribute(Attribute::NoRecurse);
        FnAttrs.addMemoryAttr(MemoryEffects::none());
        AttrBuilder RetAttrs(C);
        RetAttrs.addAttribute(Attribute::NonNull);
        return AttributeList::get(C, AttributeSet::get(C,FnAttrs), AttributeSet::get(C,RetAttrs),
                { Attributes(C, {Attribute::ReadNone}, {NoCaptureAttr(C)}),
                  Attributes(C, {Attribute::NonNull, Attribute::ReadNone}) });
                  },
};

// julia.call represents a call with julia calling convention, it is used as
//
//   ptr julia.call(ptr %fptr, ptr %f, ptr %arg1, ptr %arg2, ...)
//
// In late lowering the call will then be rewritten as
//
//   ptr %fptr(ptr %f, ptr args, i64 nargs)
//
// with all the spelled out args appropriately moved into the argument stack buffer.
// By representing it this way rather than allocating the stack buffer earlier, we
// allow LLVM to make more aggressive optimizations on the call arguments.
static const auto julia_call = new JuliaFunction<>{
    "julia.call",
    [](LLVMContext &C) {
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(T_prjlvalue,
            {getPointerTy(C),
             T_prjlvalue}, // %f
            true); }, // %args
    get_attrs_basic,
};

// julia.call2 is like julia.call, except that %arg1 gets passed as a register
// argument at the end of the argument list.
static const auto julia_call2 = new JuliaFunction<>{
    "julia.call2",
    [](LLVMContext &C) {
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        return FunctionType::get(T_prjlvalue,
            {getPointerTy(C),
             T_prjlvalue, // %arg1
             T_prjlvalue}, // %f
            true); }, // %args
    get_attrs_basic,
};

// julia.call3 is like julia.call, except that %fptr is derived rather than tracked
static const auto julia_call3 = new JuliaFunction<>{
    "julia.call3",
    [](LLVMContext &C) {
        auto T_prjlvalue = JuliaType::get_prjlvalue_ty(C);
        Type *T = PointerType::get(C, AddressSpace::Derived);
        return FunctionType::get(T_prjlvalue,
            {getPointerTy(C),
             T}, // %f
            true); }, // %args
    get_attrs_basic,
};


static const auto jltuple_func = new JuliaFunction<>{XSTR(jl_f_tuple), get_func_sig, get_func_attrs};
static const auto jlintrinsic_func = new JuliaFunction<>{XSTR(jl_f_intrinsic_call), get_func3_sig, get_func_attrs};
static const auto jl_new_opaque_closure_jlcall_func = new JuliaFunction<>{XSTR(jl_new_opaque_closure_jlcall), get_func_sig, get_func_attrs};

static const auto mk_builtin_func_map() {
    auto builtin_addrs = new DenseMap<jl_value_t*, JuliaFunction<>*>();
    for (int i = 0; i < jl_n_builtins; i++) {
        jl_value_t *builtin = jl_builtin_instances[i];
        if (builtin) // a couple do not have instances (e.g. IntrinsicFunction)
            (*builtin_addrs)[builtin] = new JuliaFunction<>{StringRef(jl_builtin_f_names[i]), get_func_sig, get_func_attrs};
    }
    return builtin_addrs;
}

static const auto &builtin_func_map() {
    static auto builtins = mk_builtin_func_map();
    return *builtins;
}

static _Atomic(uint64_t) globalUniqueGeneratedNames{1};

// --- code generation ---

// tracks whether codegen is currently able to simply stack-allocate this type
// note that this includes jl_isbits, although codegen should work regardless
static bool jl_is_concrete_immutable(jl_value_t* t)
{
    return jl_may_be_immutable_datatype(t) && ((jl_datatype_t*)t)->isconcretetype && !jl_is_kind(t);
}

static bool jl_is_pointerfree(jl_value_t* t)
{
    if (!jl_is_concrete_immutable(t))
        return 0;
    const jl_datatype_layout_t *layout = ((jl_datatype_t*)t)->layout;
    return layout && layout->npointers == 0;
}

static bool allpointers(size_t size, size_t npointers)
{
    return size == npointers * sizeof(void*);
}

static bool allpointers(jl_datatype_t *typ)
{
    return allpointers(jl_datatype_size(typ), typ->layout->npointers);
}

static unsigned get_box_tindex(jl_datatype_t *jt, jl_value_t *ut) JL_CANSAFEPOINT;


// these queries are usually related, but we split them out here
// for convenience and clarity (and because it changes the calling convention)
// n.b. this must include jl_is_datatype_singleton (ghostType) and primitive types
static bool deserves_stack(jl_value_t* t) JL_CANSAFEPOINT
{
    if (!jl_is_concrete_immutable(t))
        return false;
    jl_datatype_t *dt = (jl_datatype_t*)t;
    return jl_is_datatype_singleton(dt) || jl_datatype_isinlinealloc(dt, /* (require) pointerfree */ 0);
}
static bool deserves_argbox(jl_value_t* t) JL_CANSAFEPOINT
{
    return !deserves_stack(t);
}
static bool deserves_retbox(jl_value_t* t) JL_CANSAFEPOINT
{
    return deserves_argbox(t);
}
static bool deserves_unionbox(jl_value_t* t) JL_CANSAFEPOINT
{
    return !deserves_stack(t);
}
// Whether specialized signatures pass a value of the unboxed type `T` by reference.
// This is the case for aggregates, and for vectors that LLVM would pass in different
// registers depending on the CPU features. Functions from images and from the JIT call
// each other, but may be compiled for different features. On x86, the features make no
// difference for vectors of up to 16 bytes, but wider ones are passed in xmm, ymm or
// zmm registers depending on whether AVX and AVX-512 are enabled.
static bool deserves_byref(const jl_codegen_output_t &out, Type *T)
{
    if (T->isVectorTy())
        return out.TargetTriple.isX86() && out.DL.getTypeStoreSize(T).getFixedValue() > 16;
    return T->isAggregateType();
}
static bool deserves_sret(const jl_codegen_output_t &out, jl_value_t *dt, Type *T)
{
    assert(jl_is_datatype(dt));
    if (T->isVectorTy())
        return deserves_byref(out, T);
    return (size_t)jl_datatype_size(dt) > sizeof(void*) && !T->isFloatingPointTy();
}
static void union_alloca_type(jl_uniontype_t *ut,
        bool &allunbox, size_t &nbytes, size_t &align, size_t &min_align, size_t &inline_roots) JL_CANSAFEPOINT;

// Alias Analysis Info (analogous to llvm::AAMDNodes)
//
// This combines the two orthogonal pieces of alias information codegen tracks for a
// memory location:
//  - *where* it lives: the memory region (gcframe / mutable object fields /
//    immutable object payload / memory buffer), emitted as '!alias.scope' plus
//    '!noalias' from jl_noaliascache_t::jl_regions_t, and
//  - *how* it is stored: which kind of slot it is, emitted as a struct-path '!tbaa'
//    access tag from the jl_tbaacache_t tree. This describes the containing object,
//    not the field's own type: a `memcpy` has one tag for both of its operands, so a
//    tag that varied with the data could not survive a copy. For a field of a mutable
//    object, the tag also describes which field it is (see `mutable_field`), so it
//    must not be used for a copy.
namespace {
struct jl_aliasinfo_t {
    // The set of memory regions an access may touch: each region in the set is one
    // '!alias.scope' scope, and every region outside it goes in '!noalias'.
    // The empty set (`unknown`) adds no region metadata.
    enum class Region : uint8_t {
        unknown   = 0,
        // GC-frame is leaked globally after final-gc-lowering pass.
        gcframe   = 1 << 0,
        // The assignable fields of a heap-allocated jl_value_t, notably including
        // `Array`'s header: the memory a generic `setfield!` writes.
        mutdata   = 1 << 1,
        // The `const` fields of a mutable jl_value_t, including the `GenericMemory`
        // header and `DataType`'s fields. A `setfield!` can never reach these, so
        // what they hold stays reachable for as long as the object is live -- which
        // is what lets late-gc-lowering root through them.
        mutconstdata = 1 << 2,
        // The payload of an immutable jl_value_t: on the heap, or in a codegen-private
        // write-once copy on the stack. Both are the same value and neither is
        // writable once built, so a region has nothing to tell them apart by.
        immutdata = 1 << 3,
        // The element data of a jl_genericmemory_t. An inline element is an immutable
        // value too, but the slot holding it is not: `setindex!` overwrites it in
        // place, so unlike `immutdata` this cannot be rooted through.
        memorybuf = 1 << 4,
        // Any field of a mutable jl_value_t.
        mutfields = mutdata | mutconstdata,
        // Any field of any jl_value_t.
        data      = mutfields | immutdata,
        // Everything a raw `Ptr` may legally read from our alias regions.
        anydata   = data | memorybuf,
        LLVM_MARK_AS_BITMASK_ENUM(memorybuf)
    };

    MDNode *tbaa = nullptr;          // '!tbaa': Struct-path TBAA. TBAA graph forms a tree (indexed by offset).
                                     //          Two pointers do not alias if they are not transitive parents
                                     //          (effectively, subfields) of each other or equal.
    MDNode *tbaa_struct = nullptr;   // '!tbaa.struct': Describes memory layout of struct.
    MDNode *scope = nullptr;         // '!alias.scope': Generic "noalias" memory access sets.
                                     //                 If alias.scope(inst_a) ⊆ noalias(inst_b) (in any "domain")
                                     //                    => inst_a, inst_b do not alias.
    MDNode *noalias = nullptr;       // '!noalias': See '!alias.scope' above.
    Region region = Region::unknown; // the memory region; `scope` and `noalias` are derived from it

    explicit jl_aliasinfo_t() = default;
    explicit jl_aliasinfo_t(jl_codectx_t &ctx, Region r, MDNode *tbaa);
    jl_aliasinfo_t(const jl_aliasinfo_t &) = default;
    jl_aliasinfo_t &operator=(const jl_aliasinfo_t &) = default;

    // Whether this carries any alias information. `jl_cgval_t` relies
    // on this to mean "holds an address".
    explicit operator bool() const {
        return tbaa != nullptr;
    }

    // The same access tag in a different memory region: e.g. a private
    // stack copy of typed data keeps the type's `!tbaa`, while the region
    // records that it is not heap memory.
    jl_aliasinfo_t withRegion(jl_codectx_t &ctx, Region r) const {
        return jl_aliasinfo_t(ctx, r, this->tbaa);
    }

    // Whether the access tag is an immutable one (`jtbaa_const`), meaning nothing
    // may store to this memory for as long as this compilation unit can reach it.
    // This is the axis constant memory is described on -- it has no region.
    bool isConstant() const {
        if (!tbaa || tbaa->getNumOperands() < 4)
            return false;
        auto *imm = mdconst::dyn_extract<ConstantInt>(tbaa->getOperand(3));
        return imm && !imm->isZero();
    }

    // Add !tbaa, !tbaa.struct, !alias.scope, !noalias annotations to an instruction.
    //
    // Also adds `invariant.load` to loads of constant memory.
    Instruction *decorateInst(Instruction *inst) const {

        if (this->tbaa)
            inst->setMetadata(LLVMContext::MD_tbaa, this->tbaa);
        if (this->tbaa_struct)
            inst->setMetadata(LLVMContext::MD_tbaa_struct, this->tbaa_struct);
        if (this->scope)
            inst->setMetadata(LLVMContext::MD_alias_scope, this->scope);
        if (this->noalias)
            inst->setMetadata(LLVMContext::MD_noalias, this->noalias);

        // If this memory is read-only, mark the load with "!invariant.load"
        if (this->isConstant() && isa<LoadInst>(inst))
            inst->setMetadata(LLVMContext::MD_invariant_load, MDNode::get(inst->getContext(), {}));

        return inst;
    }

    // Merge two sets of alias information, for an instruction (such as a memcpy)
    // that accesses both.
    jl_aliasinfo_t merge(const jl_aliasinfo_t &other) const;

    AAMDNodes toAAMDNodes() const
    {
        return AAMDNodes(tbaa, tbaa_struct, scope, noalias, nullptr);
    }
};

// Pre-combined alias info for common memory locations referenced by
// codegen. Access lazily via `ctx.alias()`.
struct jl_aliascache_t {
    jl_aliasinfo_t gcframe;       // GC frame
    jl_aliasinfo_t stack;         // untyped stack slot
    jl_aliasinfo_t data;          // Any user data that `pointerset/ref` are allowed to alias
    jl_aliasinfo_t value;         // jl_value_t of statically unknown type
    jl_aliasinfo_t immut;         // the payload of an immutable jl_value_t
    jl_aliasinfo_t mutab;         // the fields of a mutable jl_value_t
    jl_aliasinfo_t mutab_nonconst; // the non-constant fields of a mutable jl_value_t
    jl_aliasinfo_t binding;       // jl_binding_t::value
    jl_aliasinfo_t datatype;      // datatype
    jl_aliasinfo_t array;         // jl_array_t header
    jl_aliasinfo_t arrayptr;      // The pointer inside a jl_array_t (to a memoryref)
    jl_aliasinfo_t arraysize;     // A size in a jl_array_t
    jl_aliasinfo_t memory;        // jl_genericmemory_t header
    jl_aliasinfo_t memoryptr;     // The pointer inside a jl_genericmemory_t
    jl_aliasinfo_t memorylen;     // The length in a jl_genericmemory_t
    jl_aliasinfo_t memoryown;     // The owner in a foreign jl_genericmemory_t
    jl_aliasinfo_t memorybuf;     // Inline elements of a jl_genericmemory_t
    jl_aliasinfo_t ptrmemorybuf;  // Boxed element slots of a jl_genericmemory_t
    jl_aliasinfo_t memoryselbyte; // a selector byte in an isbits Union jl_genericmemory_t
    jl_aliasinfo_t constant;      // Memory that is immutable by the time this compile unit can access it
    jl_aliasinfo_t coverage;      // Coverage and malloc-log counters

    bool initialized = false;
    void initialize(jl_codectx_t &ctx);
};
}  // anonymous namespace

// A class to hold GC roots that can be either:
// 1. Materialized: a SmallVector of Value* that have already been loaded
// 2. Lazy: a pointer + count + aliasinfo that allows loading on demand
// This allows deferring the load of GC roots until they are actually needed.
namespace {
struct jl_gc_roots_t {
private:
    // Materialized roots (when ptr is null)
    SmallVector<Value*,0> roots;
    // Lazy loading state (when ptr is non-null)
    Value *ptr = nullptr;
    size_t count = 0;
    jl_aliasinfo_t ai;

public:
    // Default constructor - empty roots
    jl_gc_roots_t() = default;

    // Constructor from ArrayRef
    template <typename U>
    explicit jl_gc_roots_t(ArrayRef<U*> roots) : roots(roots.begin(), roots.end()) {}

    // Constructor from SmallVector (move)
    explicit jl_gc_roots_t(SmallVector<Value*,0> &&values) : roots(std::move(values)) {}

    // Constructor for lazy loading
    jl_gc_roots_t(Value *ptr, size_t count, const jl_aliasinfo_t &ai)
        : ptr(ptr), count(count), ai(ai) {}

    // Copy constructor
    jl_gc_roots_t(const jl_gc_roots_t &other) = default;

    // Move constructor
    jl_gc_roots_t(jl_gc_roots_t &&other) = default;

    // Copy assignment
    jl_gc_roots_t &operator=(const jl_gc_roots_t &other) = default;

    // Move assignment
    jl_gc_roots_t &operator=(jl_gc_roots_t &&other) = default;

    // Get the number of roots
    size_t size() const { return ptr ? count : roots.size(); }

    // Check if empty
    bool empty() const { return size() == 0; }

    // Get a pointer to roots (gcframe region)
    Value *get_ptr(jl_codectx_t &ctx) const;

    // Get a single root at index i, loading lazily if needed
    Value *get(jl_codectx_t &ctx, size_t i) const;

    // Truncate to n roots
    void truncate(size_t n) {
        if (ptr) {
            assert(n <= count);
            count = n;
        } else {
            roots.truncate(n);
        }
    }

    // Extract roots from [first, first+numel), lazily
    jl_gc_roots_t slice(jl_codectx_t &ctx, size_t first, size_t numel) const;
    jl_gc_roots_t slice(jl_codectx_t &ctx, Value *first, size_t numel) const;
};
}  // anonymous namespace

// metadata tracking for a llvm Value* during codegen
namespace {
struct JL_GC_TRACKED_TYPE jl_cgval_t {
    Value *V; // may be of type T* or T, or set to NULL if ghost (or if the value has not been initialized yet, for a variable definition)
    // For unions, we may need to keep a reference to the boxed part individually.
    // If this is non-NULL, then, at runtime, it is non-NULL exactly when the value is boxed,
    // in which case `Vboxed == V` (by value); it is NULL while the value is unboxed (or undef).
    // For convenience, we also set this value of isboxed values, in which case
    // it is equal (at compile time) to V.
    // An unboxed value (no TIndex, not isboxed) may also carry a box of itself that exists
    // only on some paths: then, at runtime, `Vboxed` is either NULL or a box holding this
    // value. `boxed` returns that box instead of allocating, and `convert_julia_type_to_union`
    // uses it as the union's box. A value narrowed from a split union, for example, keeps the
    // union's box pointer.

    // If this is non-NULL (at compile time), it is always of type `T_prjlvalue`.
    // N.B.: In general we expect this to always be a dereferenceable pointer at runtime.
    //       However, there are situations where this value may be a runtime NULL
    //       (PhiNodes with undef predecessors or PhiC with undef UpsilonNode).
    //       The middle-end arranges appropriate error checks before any use
    //       of this value that may read a non-dereferenceable Vboxed, with two
    //       exceptions: PhiNode and UpsilonNode arguments which need special
    //       handling to account for the possibility that this may be NULL.
    Value *Vboxed;

    Value *TIndex; // if `V` is a (tagged) Union described by `typ`, this gives the DataType index (1-based, small int) as an i8,
                   // whether the value is boxed or not; 0 if its type has no index (so it is boxed, or undef)
    jl_gc_roots_t inline_roots; // if present, `V` is a pointer, but not in canonical layout
    jl_value_t *constant; // constant value (rooted in linfo.def.roots)
    jl_value_t *typ; // the original type of V, never nullptr
    bool isboxed; // whether this value is a jl_value_t* allocated on the heap with the right type tag
    bool isghost; // whether this value is "ghost"
    jl_aliasinfo_t aliasinfo; // The alias info (region + tbaa) for the memory. Non-empty iff this holds an address.
    // If non-null, this memory location may be promoted on use, by hoisting the
    // destination memory above the promotion point.
    Instruction *promotion_point;
    // If promotion_ssa is non-null, the julia src ssa value that corresponds
    // to the promotion point. This is used for dominator analysis, since LLVM's
    // dominator analysis has algorithmic problems for large basic blocks.
    ssize_t promotion_ssa;
    // Whether `typ` holds wherever the LLVM value is defined. Otherwise, it may only hold where codegen uses the
    // value, because of a check. LLVM can replace a value by another one that it can prove equal, and then the
    // type of that one counts. So this is only set for values that LLVM can't look through:
    // - arguments and the results of specsig calls, as long as LLVM doesn't inline Julia functions
    // - what is loaded from such an argument or result if it is passed by value, because the function doesn't
    //   store to this memory
    // - new objects and constants
    // - φ-nodes and new structs that aren't objects, if it is set for all of the values that they are made of (see
    //   `references_known`): LLVM can only replace them, or the references in them, by these values
    // It is not set for a reference that is loaded from another object, even if the type of that object is known:
    // LLVM can replace the load by a value that was stored there (test `stored_value` in Compiler/test/codegen.jl).
    // Nor is it set for a type that comes from a check (`typeassert`, `PiNode`; `no_layout`), or for φ-nodes with
    // such a value (`phi_node`). If in doubt, leave it unset, which only makes the code slower.
    bool known_typ = false;
    // `V` points into an object: loads of references need `objref_slot`, unless `known_typ` is set
    bool interior = false;
    // The address of the data, right behind the load of the object. Only set if `typ` holds there already, because it
    // is the declared type of the field that the object was loaded from.
    Instruction *typed_data = nullptr;
    bool ispointer() const
    {
        // whether this value is compatible with `data_pointer`
        assert(inline_roots.empty());
        return (bool)aliasinfo;
    }
    jl_cgval_t(Value *Vval, jl_value_t *typ, Value *tindex) : // general value constructor
        V(Vval), // V is allowed to be nullptr in a jl_varinfo_t context, but not during codegen contexts
        Vboxed(nullptr),
        TIndex(tindex),
        inline_roots(),
        constant(nullptr),
        typ(typ),
        isboxed(false),
        isghost(false),
        aliasinfo(),
        promotion_point(nullptr),
        promotion_ssa(-1)
    {
        assert(TIndex == nullptr || TIndex->getType() == getInt8Ty(TIndex->getContext()));
    }
    jl_cgval_t(Value *Vptr, bool isboxed, jl_value_t *typ, Value *tindex, const jl_aliasinfo_t &ai, Value* inline_roots) = delete;
    jl_cgval_t(Value *Vptr, bool isboxed, jl_value_t *typ, Value *tindex, const jl_aliasinfo_t &ai, jl_gc_roots_t inline_roots) : // general pointer constructor
        V(Vptr),
        Vboxed(isboxed ? Vptr : nullptr),
        TIndex(tindex),
        inline_roots(std::move(inline_roots)),
        constant(nullptr),
        typ(typ),
        isboxed(isboxed),
        isghost(false),
        aliasinfo(ai),
        promotion_point(nullptr),
        promotion_ssa(-1)
    {
        if (Vboxed)
            assert(Vboxed->getType() == JuliaType::get_prjlvalue_ty(Vboxed->getContext()));
        assert(ai.tbaa != nullptr);
        assert(TIndex == nullptr || TIndex->getType() == getInt8Ty(TIndex->getContext()));
    }
    explicit jl_cgval_t(jl_value_t *typ) : // ghost value constructor
        // mark explicit to avoid being used implicitly for conversion from nullptr (use jl_cgval_t() instead)
        V(nullptr),
        Vboxed(nullptr),
        TIndex(nullptr),
        inline_roots(),
        constant(((jl_datatype_t*)typ)->instance),
        typ(typ),
        isboxed(false),
        isghost(true),
        aliasinfo(),
        promotion_point(nullptr),
        promotion_ssa(-1)
    {
        assert(jl_is_datatype(typ));
        assert(constant);
    }
    jl_cgval_t(const jl_cgval_t &v, jl_value_t *typ, Value *tindex) JL_CANSAFEPOINT : // copy constructor with new type
        V(v.V),
        Vboxed(v.Vboxed),
        TIndex(tindex),
        inline_roots(v.inline_roots),
        constant(v.constant),
        typ(typ),
        isboxed(v.isboxed),
        isghost(v.isghost),
        aliasinfo(v.aliasinfo),
        promotion_point(v.promotion_point),
        promotion_ssa(v.promotion_ssa),
        known_typ(v.known_typ && v.typ == typ),
        interior(v.interior),
        typed_data(v.typ == typ ? v.typed_data : nullptr)
    {
        if (Vboxed) {
            assert(Vboxed->getType() == JuliaType::get_prjlvalue_ty(Vboxed->getContext()));
            assert(V);
        }
        // this constructor expects we had a badly or equivalently typed version
        // make sure we aren't discarding the actual type information
        if (v.TIndex) {
            assert((TIndex == nullptr) == jl_is_concrete_type(typ));
        }
        else {
            assert(isboxed || v.typ == typ || tindex);
        }
        // discard roots that do not apply anymore
        // or drop this whole value if there are not enough roots to populate it
        if (!inline_roots.empty()) {
            size_t inline_roots_count;
            bool allunbox;
            bool justpointers = false;
            if (tindex) {
                size_t nbytes, align, min_align;
                union_alloca_type((jl_uniontype_t*)typ, allunbox, nbytes, align, min_align, inline_roots_count);
                justpointers = nbytes == 0;
                if (inline_roots_count > inline_roots.size())
                    inline_roots_count = inline_roots.size();
            }
            else if (!deserves_stack(typ)) {
                inline_roots_count = 0;
                allunbox = false;
            }
            else {
                const jl_datatype_layout_t *layout = ((jl_datatype_t*)typ)->layout;
                inline_roots_count = layout ? layout->npointers : 0;
                justpointers = layout ? allpointers((jl_datatype_t*)typ) : 0;
                allunbox = true;
            }
            assert(v.TIndex || inline_roots.size() == inline_roots_count);
            if (V == nullptr && constant == nullptr && !isghost && !tindex && !justpointers)
                *this = jl_cgval_t(); // no data to populate this value
            else if (inline_roots_count < inline_roots.size())
                inline_roots.truncate(inline_roots_count); // drop excess roots
            else if (inline_roots_count > inline_roots.size()) {
                if (allunbox || Vboxed == nullptr) {
                    *this = jl_cgval_t(); // not enough roots/boxes to populate this value
                }
                else {
                    // kill unboxed elements, just keeping boxed ones
                    V = Vboxed;
                    inline_roots.truncate(0);
                    isboxed = true;
                }
            }
            // drop data if all of the content is in the roots
            if (inline_roots_count > 0 && justpointers && Vboxed == nullptr)
                V = nullptr;
        }
    }
    explicit jl_cgval_t() : // undef / unreachable constructor
        V(nullptr),
        Vboxed(nullptr),
        TIndex(nullptr),
        inline_roots(),
        constant(nullptr),
        typ(jl_bottom_type),
        isboxed(false),
        isghost(true),
        aliasinfo(),
        promotion_point(nullptr),
        promotion_ssa(-1)
    {
    }
};
}  // anonymous namespace

// per-local-variable information
namespace {
struct jl_varinfo_t {
    Instruction *boxroot; // an address, if the var might be in a jl_value_t** stack slot (marked ctx.tbaa().tbaa_const, if appropriate)
    jl_cgval_t value; // a stack slot or constant value
    Value *pTIndex; // i8* stack slot for the value.TIndex tag describing `value.V`
    AllocaInst *inline_roots; // stack roots for the inline_roots array, if needed
    size_t inline_roots_count;
    DILocalVariable *dinfo;
    // if the variable might be used undefined and is not boxed
    // this i1 flag is true when it is defined
    Value *defFlag;
    bool isSA; // whether all stores dominate all uses
    bool isVolatile;
    bool isArgument;
    bool usedUndef;
    bool used;

    jl_varinfo_t(LLVMContext &ctxt) : boxroot(nullptr),
                     value(jl_cgval_t()),
                     pTIndex(nullptr),
                     inline_roots(nullptr),
                     inline_roots_count(0),
                     dinfo(nullptr),
                     defFlag(nullptr),
                     isSA(false),
                     isVolatile(false),
                     isArgument(false),
                     usedUndef(false),
                     used(false)
    {
    }
};
}  // anonymous namespace

// information about the context of a piece of code: its enclosing
// function and module, and visible local variables and labels.
namespace {
class JL_GC_TRACKED_TYPE jl_codectx_t {
public:
    // first member, so that all IR emission runs under the default
    // floating-point control state
    jl_fpctrl_default_scope fpctrl_scope;
    IRBuilder<> builder;
    jl_codegen_output_t &emission_context;
    Function *f = NULL;
    MDNode* LoopID = NULL;
    // local var info. globals are not in here.
    SmallVector<jl_varinfo_t, 0> slots;
    std::map<int, jl_varinfo_t> phic_slots;
    std::map<int, SmallVector<int, 0>> phic_slots_for_catch; // catch_dest (1-based) -> PhiC statement indices
    std::map<int, std::pair<Value*, Value*> > scope_restore;
    std::map<jl_value_t*, AllocaInst*> eh_buffers;
    SmallVector<std::pair<CallInst*, BasicBlock*>, 0> eh_setjmps; // setjmp of each handler, and where its second return goes
    SmallVector<jl_cgval_t, 0> SAvalues;
    SmallVector<std::tuple<jl_cgval_t, BasicBlock *, AllocaInst *, PHINode *, SmallVector<PHINode*,0>, jl_value_t *>, 0> PhiNodes;
    SmallVector<bool, 0> ssavalue_assigned;
    SmallVector<int, 0> ssavalue_usecount;
    jl_module_t *module = NULL;
    jl_typecache_t type_cache;
    jl_tbaacache_t tbaa_cache;
    jl_noaliascache_t aliasscope_cache;
    jl_aliascache_t alias_cache;
    jl_method_instance_t *linfo = NULL;
    jl_value_t *rettype = NULL;
    jl_code_info_t *source = NULL;
    jl_array_t *code = NULL;
    const char *name = NULL;
    StringRef file{};
    int32_t line = -1;
    Value *spvals_ptr = NULL;
    Value *argArray = NULL;
    Value *argCount = NULL;
    std::string funcName;
    int vaSlot = -1;        // name of vararg argument
    int nReqArgs = 0;
    int nargs = 0;
    int nvargs = -1;
    bool is_opaque_closure = false;
    // Index of the source statement currently being emitted, for ssaflags
    // lookups (IR_FLAG_RESET_SAFE) by mark_reset_safe, which runs several
    // call-emission layers below the statement loop where the index is no
    // longer in scope. Statement-scoped context exactly like the debug
    // location; it is reset to -1 outside statement emission so calls the
    // compiler inserts on its own (prologue, phi copies, error paths) can
    // never be tagged from a stale statement.
    ssize_t current_stmt_idx = -1;

    // The `gc_preserve_begin` calls of this function, for `emit_gc_preserve_uses`
    SmallVector<CallInst*, 0> gc_preserve_begins;

    Value *pgcstack = NULL;
    Instruction *topalloca = NULL;
    Value *world_age_at_entry = NULL;

    // `AllocaInst *` used as stack temporaries. This opts in to optimization via LLVM's StackColoring pass.
    SmallVector<WeakVH, 0> stack_temporaries;

    // (block, counter) pairs already instrumented in hit mode.
    DenseSet<std::pair<BasicBlock*, void *>> coverage_seen;

    bool external_linkage = false;
    const jl_cgparams_t *params = NULL;

    jl_codectx_t(jl_codegen_output_t &out)
      : builder(out.get_context()),
        emission_context(out),
        external_linkage(out.external_linkage),
        params(out.params) {
    }

    jl_typecache_t &types() {
        type_cache.initialize(builder.getContext(), emission_context.DL);
        return type_cache;
    }

    jl_tbaacache_t &tbaa() {
        tbaa_cache.initialize(builder.getContext());
        return tbaa_cache;
    }

    jl_noaliascache_t &noalias() {
        aliasscope_cache.initialize(builder.getContext());
        return aliasscope_cache;
    }

    const jl_aliascache_t &alias() {
        alias_cache.initialize(*this);
        return alias_cache;
    }
};
}  // anonymous namespace

static void jl_temporary_root(jl_codegen_output_t &ctx, jl_value_t *val) JL_CANSAFEPOINT;
static void jl_temporary_root(jl_codectx_t &ctx, jl_value_t *val) JL_CANSAFEPOINT;

jl_aliasinfo_t::jl_aliasinfo_t(jl_codectx_t &ctx, Region r, MDNode *tbaa): tbaa(tbaa), tbaa_struct(nullptr), region(r) {
    jl_noaliascache_t::jl_regions_t regions = ctx.noalias().regions;
    std::pair<Region,MDNode*> all_scopes[] = {
        { Region::gcframe,   regions.gcframe },
        { Region::mutdata,   regions.mutdata },
        { Region::mutconstdata, regions.mutconstdata },
        { Region::immutdata, regions.immutdata },
        { Region::memorybuf, regions.memorybuf },
    };
    // The regions in the set are added to !alias.scope, all others to !noalias
    SmallVector<Metadata*,5> scopes;
    SmallVector<Metadata*,5> noaliases;
    for (auto const &region: all_scopes) {
        if ((r & region.first) != Region::unknown)
            scopes.push_back(region.second);
        else
            noaliases.push_back(region.second);
    }
    if (!scopes.empty()) {
        this->scope = MDNode::get(ctx.builder.getContext(), scopes);
        this->noalias = MDNode::get(ctx.builder.getContext(), noaliases);
    }
}

jl_aliasinfo_t jl_aliasinfo_t::merge(const jl_aliasinfo_t &other) const {
    // Constant memory is never stored to, and lives in no region, so an access that
    // also touches it can never be the subject of an aliasing query whose answer it
    // changes: keep the other side's claim whole, instead of climbing to the (much
    // coarser) common parent tag.
    if (this->isConstant() || other.isConstant()) {
        jl_aliasinfo_t result = this->isConstant() ? other : *this;
        result.tbaa_struct = nullptr;
        return result;
    }
    jl_aliasinfo_t result;
    result.tbaa = MDNode::getMostGenericTBAA(this->tbaa, other.tbaa);
    result.tbaa_struct = nullptr;
    result.scope = MDNode::getMostGenericAliasScope(this->scope, other.scope);
    result.noalias = MDNode::intersect(this->noalias, other.noalias);
    result.region = (this->region == Region::unknown || other.region == Region::unknown)
        ? Region::unknown : (this->region | other.region);
    return result;
}

void jl_aliascache_t::initialize(jl_codectx_t &ctx)
{
    if (initialized) {
        assert(gcframe.scope && &gcframe.scope->getContext() == &ctx.builder.getContext());
        return;
    }
    initialized = true;
    auto &tbaa = ctx.tbaa();
    using Region = jl_aliasinfo_t::Region;
    gcframe = jl_aliasinfo_t(ctx, Region::gcframe, tbaa.tbaa_gcframe);
    stack = jl_aliasinfo_t(ctx, Region::unknown, tbaa.tbaa_stack);
    data = jl_aliasinfo_t(ctx, Region::anydata, tbaa.tbaa_data);
    binding = jl_aliasinfo_t(ctx, Region::mutdata, tbaa.tbaa_binding);
    value = jl_aliasinfo_t(ctx, Region::data, tbaa.tbaa_value);
    mutab = jl_aliasinfo_t(ctx, Region::mutfields, tbaa.tbaa_field);
    mutab_nonconst = jl_aliasinfo_t(ctx, Region::mutdata, tbaa.tbaa_field);
    immut = jl_aliasinfo_t(ctx, Region::immutdata, tbaa.tbaa_field);
    datatype = jl_aliasinfo_t(ctx, Region::mutconstdata, tbaa.tbaa_datatype);
    array = jl_aliasinfo_t(ctx, Region::mutdata, tbaa.tbaa_array);
    arrayptr = jl_aliasinfo_t(ctx, Region::mutdata, tbaa.tbaa_arrayptr);
    arraysize = jl_aliasinfo_t(ctx, Region::mutdata, tbaa.tbaa_arraysize);
    memory = jl_aliasinfo_t(ctx, Region::mutconstdata, tbaa.tbaa_memory);
    memoryptr = jl_aliasinfo_t(ctx, Region::mutconstdata, tbaa.tbaa_memoryptr);
    memorylen = jl_aliasinfo_t(ctx, Region::mutconstdata, tbaa.tbaa_memorylen);
    memoryown = jl_aliasinfo_t(ctx, Region::mutconstdata, tbaa.tbaa_memoryown);
    memorybuf = jl_aliasinfo_t(ctx, Region::memorybuf, tbaa.tbaa_field);
    ptrmemorybuf = jl_aliasinfo_t(ctx, Region::memorybuf, tbaa.tbaa_ptrmemorybuf);
    memoryselbyte = jl_aliasinfo_t(ctx, Region::memorybuf, tbaa.tbaa_memoryselbyte);
    constant = jl_aliasinfo_t(ctx, Region::unknown, tbaa.tbaa_const);
    coverage = jl_aliasinfo_t(ctx, Region::unknown, tbaa.tbaa_coverage);
}

// Alias info for the inline data of a type.
static jl_aliasinfo_t best_aliasinfo(jl_codectx_t &ctx, jl_value_t *jt);
static jl_aliasinfo_t union_slot_aliasinfo(jl_codectx_t &ctx, jl_value_t *typ);
static jl_aliasinfo_t sret_aliasinfo(jl_codectx_t &ctx, jl_value_t *jlretty, bool all_roots)
{
    if (all_roots)
        return ctx.alias().gcframe;
    // A union return's payload pointer is a select of the buffer and a box.
    if (!jl_is_concrete_type(jlretty))
        return union_slot_aliasinfo(ctx, jlretty);
    // Otherwise the buffer holds no tracked pointers (those travel in the separate
    // return_roots buffer), so it is just another copy of the return value.
    const jl_aliasinfo_t ret_ai = best_aliasinfo(ctx, jlretty);
    assert(ret_ai.region == jl_aliasinfo_t::Region::immutdata);
    return ret_ai;
}
// Alias info for the contents of a union slot that codegen materialized (a phi, a
// local variable of union type, or an `sret` return buffer). Such a slot is addressed
// by a `select` of a private buffer and a box, but is only ever dereferenced for the
// union's inline members, which are immutable by construction -- so `immutdata` is
// a correct refinement. The rooting invariant at `jl_regions_t` permits it too because
// the buffer will not hold tracked pointers (those are managed separately).
// TODO: examine each element of `typ` to build a more precise tag.
static jl_aliasinfo_t union_slot_aliasinfo(jl_codectx_t &ctx, jl_value_t *typ)
{
    (void)typ;
    return ctx.alias().immut;
}

// Whether `ai` has the tag of a field of a mutable object, see `jl_tbaacache_t::mutable_field`
static bool is_mutable_field(const jl_aliasinfo_t &ai)
{
    return ai.tbaa && ai.tbaa->getOperand(0) != ai.tbaa->getOperand(1);
}

// Alias info for a private, write-once copy of the data `src_ai` describes: the same
// access tag, re-homed in `immutdata`.
static jl_aliasinfo_t private_copy_aliasinfo(jl_codectx_t &ctx, const jl_aliasinfo_t &src_ai, jl_value_t *typ)
{
    // Fall back to the type when there is no tag to inherit (a register aggregate) or
    // it is `jtbaa_const`, which would claim the stores filling this copy cannot exist.
    // The tag of a field is only for the field itself, see `jl_tbaacache_t::mutable_field`.
    if (is_mutable_field(src_ai))
        return ctx.alias().immut;
    return (src_ai && !src_ai.isConstant() ? src_ai : best_aliasinfo(ctx, typ))
        .withRegion(ctx, jl_aliasinfo_t::Region::immutdata);
}

// Select the best (most precise) alias info for a value of the given julia
// type, when accessed as heap data (e.g. through a boxed pointer).
static jl_aliasinfo_t best_aliasinfo(jl_codectx_t &ctx, jl_value_t *jt)
{
    const jl_aliascache_t &alias = ctx.alias();
    jt = jl_unwrap_unionall(jt);
    // only an egality-pinned type value is known to be represented as a
    // DataType; an `==`-only `Type{X}` also admits e.g. UnionAll reps (#61323)
    if (jt == (jl_value_t*)jl_datatype_type ||
        (is_uniquerep_Type(jt) && jl_is_datatype(jl_some_Type_T(jt))))
        return alias.datatype;
    if (!jl_is_datatype(jt))
        return alias.value;
    if (jl_is_abstracttype(jt))
        return alias.value;
    if (jl_is_genericmemory_type(jt))
        return alias.memory;
    if (jl_is_array_type(jt))
        return alias.array;
    if (jt == (jl_value_t*)jl_binding_type)
        return alias.binding;
    // If we're here, we know all subtypes are (im)mutable, even if we
    // don't know what the exact type is
    return jl_is_mutable(jt) ? alias.mutab : alias.immut;
}

// Alias info for the element data of a `jl_genericmemory_t` with this layout.
// This helps with aiding vectorization in seeing the mutable store to the memory
// is disjoint from the reads of all the other objects (such as the array header fields).
static jl_aliasinfo_t memorybuf_aliasinfo(jl_codectx_t &ctx, const jl_datatype_layout_t *layout)
{
    if (layout->flags.arrayelem_isboxed)
        return ctx.alias().ptrmemorybuf;
    return ctx.alias().memorybuf;
}

static Type *julia_type_to_llvm(jl_codectx_t &ctx, jl_value_t *jt, bool *isboxed = NULL) JL_CANSAFEPOINT;
static jl_cgval_t emit_expr(jl_codectx_t &ctx, jl_value_t *expr, ssize_t ssaval = -1) JL_CANSAFEPOINT;
static jl_cgval_t emit_checked_var(jl_codectx_t &ctx, Value *bp, jl_sym_t *name, jl_value_t *scope, bool isvol, const jl_aliasinfo_t &ai, AtomicOrdering order=AtomicOrdering::Unordered) JL_CANSAFEPOINT;
static jl_cgval_t emit_sparam(jl_codectx_t &ctx, size_t i) JL_CANSAFEPOINT;
static Value *emit_condition(jl_codectx_t &ctx, const jl_cgval_t &condV, const Twine &msg) JL_CANSAFEPOINT;
static Value *get_current_task(jl_codectx_t &ctx);
static Value *get_current_ptls(jl_codectx_t &ctx);
static Value *get_tls_world_age(jl_codectx_t &ctx);
static Value *get_scope_field(jl_codectx_t &ctx);
static Value *get_tls_world_age_field(jl_codectx_t &ctx);
static LoadInst *emit_tls_world_age_load(jl_codectx_t &ctx);
static StoreInst *emit_tls_world_age_store(jl_codectx_t &ctx, Value *world);
static LoadInst *emit_world_counter_load(jl_codectx_t &ctx, AtomicOrdering order = AtomicOrdering::Acquire);
static LoadInst *emit_in_pure_callback_load(jl_codectx_t &ctx);
static void CreateTrap(IRBuilder<> &irbuilder, bool create_new_block = true);
static CallInst *emit_jlcall(jl_codectx_t &ctx, Value *theFptr, Value *theF,
                             ArrayRef<jl_cgval_t> args, size_t nargs, JuliaFunction<> *trampoline) JL_CANSAFEPOINT;
static CallInst *emit_jlcall(jl_codectx_t &ctx, JuliaFunction<> *theFptr, Value *theF,
                             ArrayRef<jl_cgval_t> args, size_t nargs, JuliaFunction<> *trampoline) JL_CANSAFEPOINT;
static Value *emit_f_is(jl_codectx_t &ctx, const jl_cgval_t &arg1, const jl_cgval_t &arg2,
                        Value *nullcheck1 = nullptr, Value *nullcheck2 = nullptr) JL_CANSAFEPOINT;
static jl_cgval_t emit_new_struct(jl_codectx_t &ctx, jl_value_t *ty, size_t nargs, ArrayRef<jl_cgval_t> argv, bool is_promotable=false) JL_CANSAFEPOINT;
static jl_cgval_t emit_invoke(jl_codectx_t &ctx, const jl_cgval_t &lival, ArrayRef<jl_cgval_t> argv, size_t nargs, jl_value_t *rt, bool always_inline) JL_CANSAFEPOINT;

static Value *literal_pointer_val(jl_codectx_t &ctx, jl_value_t *p) JL_CANSAFEPOINT;
static unsigned julia_alignment(jl_value_t *jt) JL_CANSAFEPOINT;
static void recombine_value(jl_codectx_t &ctx, const jl_cgval_t &x, Value *dst, jl_aliasinfo_t const &dst_ai, Align alignment, bool isVolatile) JL_CANSAFEPOINT;

static GlobalVariable *prepare_global_in(Module *M, JuliaVariable *G)
{
    return G->realize(M);
}

template<typename TypeFn_t>
static Function *prepare_call_in(Module *M, JuliaFunction<TypeFn_t> *G)
{
    return G->realize(M);
}

static inline GlobalVariable *prepare_global_in(Module *M, GlobalVariable *G)
{
    if (G->getParent() == M)
        return G;
    GlobalValue *local = M->getNamedValue(G->getName());
    if (!local) {
        // Copy the GlobalVariable, but without the initializer, so it becomes a declaration
        GlobalVariable *proto = new GlobalVariable(*M, G->getValueType(),
                G->isConstant(), G->getLinkage(),
                nullptr, G->getName(), nullptr, G->getThreadLocalMode());
        if (proto->hasLocalLinkage()) {
            proto->setInitializer(G->getInitializer());
        }
        proto->copyAttributesFrom(G);
        return proto;
    }
    return cast<GlobalVariable>(local);
}

static Value *emit_ptrgep(jl_codectx_t &ctx, Value *base, size_t byte_offset, const Twine &Name="")
{
    if (byte_offset == 0)
        return base;
    auto *gep = ctx.builder.CreateConstInBoundsGEP1_32(getInt8Ty(ctx.builder.getContext()), base, byte_offset);
    setName(ctx.emission_context, gep, Name);
    return gep;
}

// Check if the current statement has the reset_safe flag set
static bool current_stmt_is_reset_safe(jl_codectx_t &ctx)
{
    if (ctx.current_stmt_idx < 0 || ctx.source == nullptr || ctx.source->ssaflags == nullptr)
        return false;
    size_t nstmts = jl_array_dim0(ctx.source->ssaflags);
    if ((size_t)ctx.current_stmt_idx >= nstmts)
        return false;
    uint32_t flag = jl_array_data(ctx.source->ssaflags, uint32_t)[ctx.current_stmt_idx];
    return (flag & IR_FLAG_RESET_SAFE) != 0;
}

// Check whether a set of encoded ipo_purity_bits proves the callee's own IPO
// effects reset-safe. N.B.: kept in sync with Compiler/src/effects.jl
// (encode_effects); 0 means "no recorded effects" and is treated
// conservatively.
static bool effects_ipo_reset_safe(uint32_t effects) JL_NOTSAFEPOINT
{
    return effects != 0 &&
           ((effects >> 3) & 0x03u) == 0u && // is_effect_free
           ((effects >> 15) & 0x03u) == 0u;  // is_reset_safe
}

// Mark a call instruction with reset_safe metadata if the current statement has the flag
static void mark_reset_safe(jl_codectx_t &ctx, CallInst *call)
{
    if (call && current_stmt_is_reset_safe(ctx)) {
        LLVMContext &llvmctx = ctx.builder.getContext();
        MDNode *md = MDNode::get(llvmctx, {});
        call->setMetadata("julia.reset_safe", md);
    }
}

static Value *emit_ptrgep(jl_codectx_t &ctx, Value *base, Value *byte_offset, const Twine &Name="")
{
    auto *gep = ctx.builder.CreateInBoundsGEP(getInt8Ty(ctx.builder.getContext()), base, byte_offset, Name);
    setName(ctx.emission_context, gep, Name);
    return gep;
}


// --- convenience functions for tagging llvm values with julia types ---

// Globals are created in the datalayout's globals address space, which isn't 0 on targets
// like AMDGPU and SPIR-V. Loads and stores can use such a global directly, but where its
// address is used as a generic pointer (a call argument, a select operand, an initializer)
// it has to be cast first.
static Constant *generic_global_ptr(Constant *GV)
{
    return ConstantExpr::getPointerBitCastOrAddrSpaceCast(GV, getPointerTy(GV->getContext()));
}

static GlobalVariable *get_pointer_to_constant(jl_codegen_output_t &emission_context, Constant *val, Align align, const Twine &name, Module &M)
{
    GlobalVariable *&gv = emission_context.mergedConstants[val];
    auto get_gv = [&](const Twine &name) {
        auto gv = new GlobalVariable(
                M,
                val->getType(),
                true,
                GlobalVariable::PrivateLinkage,
                val,
                name);
        gv->setUnnamedAddr(GlobalValue::UnnamedAddr::Global);
        gv->setAlignment(align);
        return gv;
    };
    if (gv == nullptr) {
        gv = get_gv(name + "#" + Twine(emission_context.mergedConstants.size()));
    }
    else if (gv->getParent() != &M) {
        StringRef gvname = gv->getName();
        gv = M.getNamedGlobal(gvname);
        if (!gv) {
            gv = get_gv(gvname);
        }
    }
    assert(val == gv->getInitializer());
    return gv;
}

static AllocaInst *emit_static_alloca(jl_codectx_t &ctx, Type *lty, Align align, bool mark_lifetime = true)
{
    ++EmittedAllocas;
    AllocaInst *AI = new AllocaInst(lty, ctx.topalloca->getModule()->getDataLayout().getAllocaAddrSpace(), nullptr, align, "",
                /*InsertBefore=*/ctx.topalloca->getIterator()
    );
    if (mark_lifetime)
        ctx.stack_temporaries.push_back(AI);
    return AI;
}

static AllocaInst *emit_static_alloca(jl_codectx_t &ctx, unsigned nb, Align align, bool mark_lifetime = true)
{
    // Stupid hack: SROA takes hints from the element type, and will happily split this allocation into lots of unaligned bits
    // if it cannot find something better to do, which is terrible for performance.
    // However, if we emit this with an element size equal to the alignment, it will instead split it into aligned chunks
    // which is great for performance and vectorization.
    // Cap element size at 64 bits since not all backends support larger integers.
    unsigned elsize = std::min(align.value(), (uint64_t)8);
    if (alignTo(nb, elsize) == elsize) // don't bother with making an array of length 1
        return emit_static_alloca(ctx, ctx.builder.getIntNTy(elsize * 8), align, mark_lifetime);
    return emit_static_alloca(ctx, ArrayType::get(ctx.builder.getIntNTy(elsize * 8), alignTo(nb, elsize) / elsize), align, mark_lifetime);
}

static AllocaInst *emit_static_roots(jl_codectx_t &ctx, unsigned nroots)
{
    // GC frames are not valid to optimize with LLVM's StackColoring pass, which has `undef`
    // semantics when slots are dead, rather than NULL / frozen semantics the GC requires.
    bool _mark_lifetime = false;
    AllocaInst *staticroots = emit_static_alloca(ctx, ctx.types().T_prjlvalue, Align(sizeof(void*)), _mark_lifetime);
    staticroots->setOperand(0, ConstantInt::get(getInt32Ty(ctx.builder.getContext()), nroots));
    IRBuilder<> builder(ctx.topalloca);
    jl_aliasinfo_t ai = ctx.alias().gcframe;
    // make sure these are nullptr early from LLVM's perspective, in case it decides to SROA it
    ai.decorateInst(builder.CreateMemSet(staticroots, builder.getInt8(0), nroots * sizeof(void*), staticroots->getAlign()))->moveAfter(ctx.topalloca);
    return staticroots;
}

static void undef_derived_strct(jl_codectx_t &ctx, Value *ptr, jl_datatype_t *sty)
{
    assert(ptr->getType()->getPointerAddressSpace() != AddressSpace::Tracked);
    size_t first_offset = sty->layout->nfields ? jl_field_offset(sty, 0) : 0;
    if (first_offset != 0)
        ctx.builder.CreateMemSet(ptr, ConstantInt::get(getInt8Ty(ctx.builder.getContext()), 0), first_offset, MaybeAlign(0));
    // GC pointer fields are now zeroed by LateLowerGCFrame based on the
    // julia.gc_alloc_ptr_offsets operand bundle on the allocation call.
    // This ensures zeroing happens after allocation lowering, preventing
    // optimization passes from sinking it past safepoints.
}

static Value *emit_inttoptr(jl_codectx_t &ctx, Value *v, Type *ty)
{
    // Almost all of our inttoptr are generated due to representing `Ptr` with `ctx.types().T_size`
    // in LLVM and most of these integers are generated from `ptrtoint` in the first place.
    if (auto I = dyn_cast<PtrToIntInst>(v)) {
        auto ptr = I->getOperand(0);
        if (ty->getPointerAddressSpace() == ptr->getType()->getPointerAddressSpace())
            return ptr;
        else
            return ctx.builder.CreateAddrSpaceCast(ptr, ty);
    }
    ++EmittedIntToPtrs;
    return ctx.builder.CreateIntToPtr(v, ty);
}

static inline jl_cgval_t ghostValue(jl_codectx_t &ctx, jl_value_t *typ)
{
    if (typ == jl_bottom_type)
        return jl_cgval_t(); // Undef{}
    if (typ == (jl_value_t*)jl_typeofbottom_type) {
        // normalize TypeofBottom to Type{Union{}}
        typ = jl_atomic_load_relaxed(&jl_typeofbottom_type->name->Typeofwrapper);
    }
    if (jl_is_some_Type(typ)) {
        // only `TypeEgal{T}` and `Type{Union{}}` have a single (constant) value
        assert(is_uniquerep_Type(typ) || jl_some_Type_T(typ) == jl_bottom_type);
        if (jl_some_Type_T(typ) == jl_bottom_type) {
            // `Union{}` is the instance of the singleton `TypeofBottom`, and so a ghost like any other
            jl_cgval_t ghost((jl_value_t*)jl_typeofbottom_type);
            ghost.typ = typ;
            return ghost;
        }
        jl_cgval_t constant(NULL, true, typ, NULL, best_aliasinfo(ctx, typ), jl_gc_roots_t());
        constant.constant = jl_some_Type_T(typ);
        return constant;
    }
    return jl_cgval_t(typ);
}
static inline jl_cgval_t ghostValue(jl_codectx_t &ctx, jl_datatype_t *typ)
{
    return ghostValue(ctx, (jl_value_t*)typ);
}

static inline jl_cgval_t mark_julia_const(jl_codectx_t &ctx, jl_value_t *jv) JL_CANSAFEPOINT
{
    jl_value_t *typ;
    if (jl_is_type(jv) && jv != jl_bottom_type) {
        // match `Compiler.widenconst`: a known type value has the egality kind
        typ = jl_wrap_TypeEgal(jv);
        jl_temporary_root(ctx, typ);
    }
    else {
        typ = jl_typeof(jv);
        if (jl_is_datatype_singleton((jl_datatype_t*)typ))
            return ghostValue(ctx, typ);
    }
    jl_cgval_t constant(NULL, true, typ, NULL, best_aliasinfo(ctx, typ), jl_gc_roots_t());
    constant.constant = jv;
    constant.known_typ = true;
    return constant;
}


static inline jl_cgval_t mark_julia_slot(Value *v, jl_value_t *typ, Value *tindex, const jl_aliasinfo_t &ai, jl_gc_roots_t &&inline_roots=jl_gc_roots_t())
{
    // this enables lazy-copying of immutable values and stack or argument slots
    jl_cgval_t tagval(v, false, typ, tindex, ai, std::move(inline_roots));
    return tagval;
}

static bool valid_as_globalinit(const Value *v) {
    if (isa<ConstantExpr>(v)) {
        // llvm can't handle all the things that could be inside a ConstantExpr
        // (such as addrspacecast), and we don't really mind losing this optimization
        return false;
    }
    if (const auto *CC = dyn_cast<ConstantAggregate>(v)) {
        for (const Value *elem : CC->operand_values())
            if (!valid_as_globalinit(elem))
                return false;
    }
    return isa<Constant>(v);
}

static Type *zext_struct_type(Type *T);
static Value *zext_struct(jl_codectx_t &ctx, Value *V);
static Value *zext_struct_helper(jl_codectx_t &ctx, Value *V, Type *T2);
static Value *trunc_struct_helper(jl_codectx_t &ctx, Value *V, Type *T2);
static Type *julia_memory_access_type(Type *register_type, jl_value_t *jt);

// TODO: in the future, assume all callers will handle the interior pointers separately, and have
// have zext_struct strip them out, so we aren't saving those to the stack here causing shadow stores
// to be necessary too
static inline jl_cgval_t value_to_pointer(jl_codectx_t &ctx, Value *v, jl_value_t *typ, Value *tindex) JL_CANSAFEPOINT
{
    Value *loc;
    v = zext_struct_helper(ctx, v, julia_memory_access_type(v->getType(), typ));
    Align align(julia_alignment(typ));
    // A write-once copy of the value, so it keeps the type's access tag and the
    // `immutdata` region the value has anywhere else.
    jl_aliasinfo_t ai = best_aliasinfo(ctx, typ)
        .withRegion(ctx, jl_aliasinfo_t::Region::immutdata);
    if (valid_as_globalinit(v)) { // llvm can't handle all the things that could be inside a ConstantExpr
        assert(jl_is_concrete_type(typ)); // not legal to have an unboxed abstract type
        loc = get_pointer_to_constant(ctx.emission_context, cast<Constant>(v), align, "_j_const", *jl_Module);
        ai = ctx.alias().constant; // this copy lives in a private constant global
    }
    else {
        AllocaInst *slot = emit_static_alloca(ctx, v->getType(), align);
        setName(ctx.emission_context, slot, [&]() {
            std::string type_str = jl_is_datatype(typ) ? jl_symbol_name(((jl_datatype_t*)typ)->name->name) : "<unknown type>";
            return "slot::" + type_str;
        });
        ctx.builder.CreateAlignedStore(v, slot, align);
        loc = slot;
    }
    return mark_julia_slot(loc, typ, tindex, ai);
}
static inline jl_cgval_t value_to_pointer(jl_codectx_t &ctx, const jl_cgval_t &v) JL_CANSAFEPOINT
{
    if (!v.inline_roots.empty()) {
        if (allpointers((jl_datatype_t*)v.typ))
            return mark_julia_slot(v.inline_roots.get_ptr(ctx), v.typ, v.TIndex, ctx.alias().gcframe);
        Align align(julia_alignment(v.typ));
        Type *ty = julia_type_to_llvm(ctx, v.typ);
        // Rooted through the TrackedStores shadow machinery: no markers.
        AllocaInst *loc = emit_static_alloca(ctx, ty, align, /*mark_lifetime*/false);
        setName(ctx.emission_context, loc, [&]() {
            std::string type_str = jl_is_datatype(v.typ) ? jl_symbol_name(((jl_datatype_t*)v.typ)->name->name) : "<unknown type>";
            return "slot::" + type_str;
        });
        jl_datatype_t *dt = (jl_datatype_t *)v.typ;
        size_t npointers = dt->layout->first_ptr >= 0 ? dt->layout->npointers : 0;
        if (npointers > 0) {
            IRBuilderBase::InsertPointGuard InsertPoint(ctx.builder);
            ctx.builder.SetInsertPoint(ctx.topalloca->getParent(), ++ctx.topalloca->getIterator());
            for (size_t i = 0; i < npointers; i++) {
                // make sure these are nullptr early from LLVM's perspective, in case it decides to SROA it
                Value *ptr_field = emit_ptrgep(ctx, loc, jl_ptr_offset(dt, i) * sizeof(void *));
                ctx.builder.CreateAlignedStore(
                    Constant::getNullValue(ctx.types().T_prjlvalue), ptr_field, Align(sizeof(void *)));
            }
        }
        // The pointers written back here are a silent copy of the ones the separate
        // roots buffer holds; this buffer is never itself a root.
        jl_aliasinfo_t slot_ai = private_copy_aliasinfo(ctx, v.aliasinfo, v.typ);
        recombine_value(ctx, v, loc, slot_ai, align, false);
        return mark_julia_slot(loc, v.typ, v.TIndex, slot_ai);
    }
    if (v.ispointer() || v.V == nullptr)
        return v;
    return value_to_pointer(ctx, v.V, v.typ, v.TIndex);
}

static inline jl_cgval_t mark_julia_type(jl_codectx_t &ctx, Value *v, bool isboxed, jl_value_t *typ) JL_CANSAFEPOINT
{
    if (jl_is_some_Type(typ)) {
        if (is_uniquerep_Type(typ)) {
            // replace T::Type{T} with T
            return ghostValue(ctx, typ);
        }
    }
    else if (jl_is_datatype(typ) && jl_is_datatype_singleton((jl_datatype_t*)typ)) {
        // no need to explicitly load/store a constant/ghost value
        return ghostValue(ctx, typ);
    }
    Type *T = julia_type_to_llvm(ctx, typ);
    if (type_is_ghost(T))
        return ghostValue(ctx, typ);
    if (isboxed)
        return jl_cgval_t(v, isboxed, typ, NULL, best_aliasinfo(ctx, typ), jl_gc_roots_t());
    if (v && v->getType()->isAggregateType()) {
        // eagerly put this back onto the stack
        // llvm mem2reg pass will remove this if unneeded
        if (CountTrackedPointers(v->getType()).count == 0)
            return value_to_pointer(ctx, v, typ, NULL);
        // TODO: move (split) pointers to stack also
        //if (!jl_is_genericmemoryref_type(typ)) {
        //    auto copy = split_value(ctx, jl_cgval_t(v, typ, NULL), Align(julia_alignment(typ)));
        //    return mark_julia_slot(copy.first, typ, NULL, ctx.alias().stack, copy.second);
        //}
    }
    return jl_cgval_t(v, typ, NULL);
}

static inline jl_cgval_t mark_julia_type(jl_codectx_t &ctx, Value *v, bool isboxed, jl_datatype_t *typ) JL_CANSAFEPOINT
{
    return mark_julia_type(ctx, v, isboxed, (jl_value_t*)typ);
}

static Value *emit_exactly_isa(jl_codectx_t &ctx, const jl_cgval_t &arg, jl_datatype_t *dt, bool could_be_null=false) JL_CANSAFEPOINT;
static jl_cgval_t convert_julia_type_to_union(jl_codectx_t &ctx, const jl_cgval_t &v, jl_value_t *typ, bool allow_mismatch) JL_CANSAFEPOINT;

// see if it might be profitable (and cheap) to change the type of v to typ,
static inline jl_cgval_t update_julia_type(jl_codectx_t &ctx, const jl_cgval_t &v, jl_value_t *typ, bool allow_mismatch=false) JL_CANSAFEPOINT
{
    if (typ == (jl_value_t*)jl_typeofbottom_type)
        return ghostValue(ctx, typ); // normalize TypeofBottom to Type{Union{}}
    if (v.typ == jl_bottom_type || typ == (jl_value_t*)jl_any_type || jl_egal(v.typ, typ))
        return v; // fast-path
    if (v.constant)
        return jl_isa(v.constant, typ) ? v : jl_cgval_t();
    if (jl_is_concrete_type(typ)) {
        if (jl_is_concrete_type(v.typ)) {
            // type mismatch: changing from one leaftype to another
            if (!allow_mismatch)
                CreateTrap(ctx.builder);
            return jl_cgval_t();
        }
        if (((jl_datatype_t*)typ)->layout) {
            Type *T = julia_type_to_llvm(ctx, typ);
            if (type_is_ghost(T))
                return ghostValue(ctx, typ);
        }
    }
    else if (jl_is_concrete_type(v.typ) && !jl_is_kind(v.typ)) {
        return v;
    }
    if (v.TIndex) {
        jl_value_t *utyp = jl_unwrap_unionall(typ);
        if (jl_is_datatype(utyp)) {
            bool alwaysboxed;
            if (jl_is_concrete_type(utyp))
                alwaysboxed = deserves_unionbox(utyp) || get_box_tindex((jl_datatype_t*)utyp, v.typ) == 0;
            else
                alwaysboxed = !((jl_datatype_t*)utyp)->name->abstract && ((jl_datatype_t*)utyp)->name->mutabl;
            if (!v.Vboxed && alwaysboxed) {
                // type mismatch (there weren't any boxed values in the union)
                if (!allow_mismatch)
                    CreateTrap(ctx.builder);
                return jl_cgval_t();
            }
            if (v.Vboxed && (v.isboxed || alwaysboxed)) {
                return jl_cgval_t(v.Vboxed, true, typ, NULL, best_aliasinfo(ctx, typ), jl_gc_roots_t());
            }
        }
        if (!jl_is_concrete_type(typ))
            return v; // not generally worth trying to change type info (which would require recomputing tindex)
        if (v.V == NULL && v.inline_roots.empty()) {
            // type mismatch (there weren't any non-ghost values in the union)
            if (!allow_mismatch)
                CreateTrap(ctx.builder);
            return jl_cgval_t();
        }
        if (v.Vboxed) {
            // keep the box only where it holds this value, so that boxing the
            // value again can reuse it
            jl_cgval_t ret(v, typ, NULL);
            Value *istyp = ctx.builder.CreateICmpEQ(v.TIndex, ConstantInt::get(getInt8Ty(ctx.builder.getContext()),
                    get_box_tindex((jl_datatype_t*)typ, v.typ)));
            ret.Vboxed = ctx.builder.CreateSelect(istyp, v.Vboxed, Constant::getNullValue(ctx.types().T_prjlvalue));
            return ret;
        }
    }
    return jl_cgval_t(v, typ, NULL);
}

Value *jl_gc_roots_t::get(jl_codectx_t &ctx, size_t i) const
{
    if (ptr) {
        // Lazy mode - load the root on demand
        Type *T_prjlvalue = ctx.types().T_prjlvalue;
        LoadInst *load = ctx.builder.CreateAlignedLoad(T_prjlvalue, emit_ptrgep(ctx, ptr, i * sizeof(jl_value_t*)), Align(sizeof(void*)));
        ai.decorateInst(load);
        return load;
    }
    return roots[i];
}

Value *jl_gc_roots_t::get_ptr(jl_codectx_t &ctx) const
{
    if (ptr)
        return ptr;
    const jl_aliasinfo_t &roots_ai = ctx.alias().gcframe;
    Value *copyptr = emit_static_roots(ctx, size());
    for (size_t i = 0; i < size(); i++) {
        StoreInst *SI = ctx.builder.CreateAlignedStore(get(ctx, i), emit_ptrgep(ctx, copyptr, i * sizeof(void*)), Align(sizeof(void*)));
        roots_ai.decorateInst(SI);
    }
    return copyptr;
}

jl_gc_roots_t jl_gc_roots_t::slice(jl_codectx_t &ctx, size_t first, size_t numel) const {
    if (numel == 0)
        return jl_gc_roots_t();
    else if (ptr)
        return jl_gc_roots_t(emit_ptrgep(ctx, ptr, first * sizeof(void*)), numel, ai);
    else
        return jl_gc_roots_t(ArrayRef(roots).slice(first, numel));
}

jl_gc_roots_t jl_gc_roots_t::slice(jl_codectx_t &ctx, Value *first, size_t numel) const {
    if (numel == 0)
        return jl_gc_roots_t();
    // selecting roots with a runtime index requires them to be in memory
    Value *base = get_ptr(ctx);
    Value *slot = ctx.builder.CreateInBoundsGEP(ctx.types().T_prjlvalue, base, first);
    return jl_gc_roots_t(slot, numel, ptr ? ai : ctx.alias().gcframe);
}

// --- allocating local variables ---

static jl_sym_t *slot_symbol(jl_codectx_t &ctx, int s)
{
    return (jl_sym_t*)jl_array_ptr_ref(ctx.source->slotnames, s);
}

static void store_def_flag(jl_codectx_t &ctx, const jl_varinfo_t &vi, bool val)
{
    assert((!vi.boxroot || vi.pTIndex) && "undef check is null pointer for boxed things");
    assert(vi.usedUndef && vi.defFlag && "undef flag codegen corrupted");
    ctx.builder.CreateStore(ConstantInt::get(getInt1Ty(ctx.builder.getContext()), val), vi.defFlag, vi.isVolatile);
}

static void alloc_def_flag(jl_codectx_t &ctx, jl_varinfo_t& vi)
{
    assert((!vi.boxroot || vi.pTIndex) && "undef check is null pointer for boxed things");
    if (vi.usedUndef) {
        vi.defFlag = emit_static_alloca(ctx, getInt1Ty(ctx.builder.getContext()), Align(1));
        setName(ctx.emission_context, vi.defFlag, "isdefined");
        store_def_flag(ctx, vi, false);
    }
}


// --- utilities ---

static void CreateTrap(IRBuilder<> &irbuilder, bool create_new_block)
{
    Function *f = irbuilder.GetInsertBlock()->getParent();
    Function *trap_func = Intrinsic::getOrInsertDeclaration(
            f->getParent(),
            Intrinsic::trap);
    irbuilder.CreateCall(trap_func);
    irbuilder.CreateUnreachable();
    if (create_new_block) {
        BasicBlock *newBB = BasicBlock::Create(irbuilder.getContext(), "after_noret", f);
        irbuilder.SetInsertPoint(newBB);
    }
    else {
        irbuilder.ClearInsertionPoint();
    }
}

#if 0 // this code is likely useful, but currently unused
#ifndef JL_NDEBUG
static void CreateConditionalAbort(IRBuilder<> &irbuilder, Value *test)
{
    Function *f = irbuilder.GetInsertBlock()->getParent();
    BasicBlock *abortBB = BasicBlock::Create(irbuilder.getContext(), "debug_abort", f);
    BasicBlock *postBB = BasicBlock::Create(irbuilder.getContext(), "post_abort", f);
    irbuilder.CreateCondBr(test, abortBB, postBB);
    irbuilder.SetInsertPoint(abortBB);
    Function *trap_func = Intrinsic::getOrInsertDeclaration(
            f->getParent(),
            Intrinsic::trap);
    irbuilder.CreateCall(trap_func);
    irbuilder.CreateUnreachable();
    irbuilder.SetInsertPoint(postBB);
}
#endif
#endif


#include "cgutils.cpp"

// new value is a split union and needs to be converted to that format
// this always sets TIndex (or returns unreachable)
static jl_cgval_t convert_julia_type_to_union(jl_codectx_t &ctx, const jl_cgval_t &v, jl_value_t *typ, bool allow_mismatch)
{
    if (v.typ == jl_bottom_type || (v.TIndex && jl_egal(v.typ, typ)))
        return v; // fast-path
    assert(jl_is_uniontype(typ));

    Value *union_box_tindex = ConstantInt::get(getInt8Ty(ctx.builder.getContext()), 0);
    Value *new_tindex = union_box_tindex;
    bool computed_new_index_early = v.TIndex == nullptr;
    if (computed_new_index_early) {
        if (jl_is_concrete_type(v.typ) || v.constant) {
            unsigned new_idx = get_box_tindex((jl_datatype_t*)(v.constant ? jl_typeof(v.constant) : v.typ), typ);
            if (new_idx) {
                new_tindex = ConstantInt::get(getInt8Ty(ctx.builder.getContext()), new_idx);
                if (v.constant && !v.isghost) {
                    // same representation as for a value that was boxed, but the index and so the roots are known
                    jl_datatype_t *jt = (jl_datatype_t*)jl_typeof(v.constant);
                    Value *box = boxed(ctx, v);
                    jl_gc_roots_t roots(extract_gc_roots(ctx, decay_derived(ctx, box), jt, jl_datatype_layout(jt)->npointers, v.aliasinfo));
                    jl_cgval_t ret(box, true, typ, new_tindex, v.aliasinfo, std::move(roots));
                    ret.constant = v.constant;
                    return ret;
                }
                if (!v.isboxed && v.V && v.inline_roots.empty() && !v.ispointer()) {
                    // previous value was unboxed (leaftype) and hoisted (!pointer) with statically computed union tindex
                    // TODO: remove this branch once all consumers of v.TIndex understand how to handle a non-ispointer value
                    jl_cgval_t ret(value_to_pointer(ctx, v), typ, new_tindex);
                    ret.inline_roots = jl_gc_roots_t(ExtractTrackedValues(ctx, v.V));
                    return ret;
                }
            }
            else if (jl_subtype(v.typ, typ)) {
                // convert to a simple isboxed value, since it must be boxed in the new union
                return jl_cgval_t(boxed(ctx, v), true, typ, new_tindex, best_aliasinfo(ctx, typ), jl_gc_roots_t());
            }
            else {
                if (!allow_mismatch)
                    CreateTrap(ctx.builder);
                return jl_cgval_t();
            }
        }
        else {
            // previous value was boxed, compute union tindex at runtime
            assert(v.isboxed);
            new_tindex = compute_box_tindex(ctx, v, typ, allow_mismatch);
        }
    }

    jl_cgval_t ret(v);
    if (!computed_new_index_early) {
        SmallBitVector skip_box(1, true);
        Value *tindex = v.TIndex;
        // compute the TIndex mapping from v.typ -> typ to compute what to do with each unboxed item
        unsigned counter = 0;
        for_each_uniontype_small(
            // for each old union-split value
            [&](unsigned idx, jl_datatype_t *jt) JL_CANSAFEPOINT {
                unsigned new_idx = get_box_tindex(jt, typ);
                bool t;
                if (new_idx) {
                    // found a matching element,
                    // match it against either the unboxed index
                    Value *cmp = ctx.builder.CreateICmpEQ(tindex, ConstantInt::get(getInt8Ty(ctx.builder.getContext()), idx));
                    new_tindex = ctx.builder.CreateSelect(cmp, ConstantInt::get(getInt8Ty(ctx.builder.getContext()), new_idx), new_tindex);
                    t = true;
                }
                else if (!jl_subtype((jl_value_t*)jt, typ)) {
                    // new value doesn't need to be boxed
                    // since it isn't part of the new union
                    t = true;
                }
                else {
                    // will actually need to box this element
                    // since it appeared as a leaftype in the original type
                    // but not in the remark type
                    t = false;
                }
                skip_box.resize(idx + 1, t);
            },
            v.typ,
            counter);
        if (!skip_box.all()) {
            // some values weren't unboxed in the new union
            // but are in the new, so box them now
            // (a value that was boxed already keeps its box)
            Value *boxv = box_union(ctx, v, skip_box);
            Value *slotv;
            jl_aliasinfo_t ai;
            if (v.V == nullptr) {
                // v.V might be NULL if it was all constants or didn't have bits data before
                slotv = boxv;
                ai = v.inline_roots.empty() ? ctx.alias().constant : ctx.alias().immut;
            }
            else if (!v.inline_roots.empty() || v.ispointer()) {
                slotv = v.V;
                ai = v.aliasinfo;
            }
            else {
                jl_cgval_t oldv = value_to_pointer(ctx, v.V, v.typ, v.TIndex);
                slotv = oldv.V;
                ai = oldv.aliasinfo;
            }
            if (slotv != boxv) {
                Value *isboxv = ctx.builder.CreateIsNotNull(boxv);
                slotv = ctx.builder.CreateSelect(isboxv,
                            decay_derived(ctx, boxv),
                            decay_derived(ctx, slotv));
            }
            // recreate ret with new representation (except new_tindex isn't fully computed yet)
            ret = jl_cgval_t(slotv, false, typ, v.TIndex, ai, ret.inline_roots);
            assert(boxv->getType() == ctx.types().T_prjlvalue);
            ret.Vboxed = boxv;
            ret.constant = v.constant;
        }
    }

    // Now reverse the scan to compute if any boxed items should now be tagged:
    //
    // If the old value was boxed and unknown (type tag 0),
    // it is possible that the tag was actually one of the types
    // that are now explicitly represented. To find out, we need
    // to compare typeof(v.Vboxed) (i.e. the type of the unknown
    // value) against all the types that are now explicitly
    // selected and select the appropriate one as our new tindex.
    if (v.Vboxed || v.isboxed) {
        BasicBlock *currBB = ctx.builder.GetInsertBlock();

        BasicBlock *union_isaBB = NULL;
        if (computed_new_index_early) {
            union_isaBB = BasicBlock::Create(ctx.builder.getContext(), "union_isa", ctx.f);
            ctx.builder.SetInsertPoint(union_isaBB);
            union_box_tindex = new_tindex;
        }
        else {
            // We lazily create a BB for this, once we decide that we
            // actually need it. (similar to compute_box_tindex)
            Value *union_box_dt = NULL;
            auto maybe_setup_union_isa = [&]() JL_CANSAFEPOINT {
                if (!union_isaBB) {
                    union_isaBB = BasicBlock::Create(ctx.builder.getContext(), "union_isa", ctx.f);
                    ctx.builder.SetInsertPoint(union_isaBB);
                    union_box_dt = emit_typeof(ctx, v.Vboxed, /*maybe_null*/allow_mismatch, true);
                }
            };
            // If we don't find a match. The type remains unknown
            // (0). We could use `v.Tindex`, here, since we know
            // it has to be 0, but it seems likely the backend
            // will like the explicit constant better.
            unsigned counter = 0;
            for_each_uniontype_small(
                // for each new union-split value
                [&](unsigned idx, jl_datatype_t *jt) JL_CANSAFEPOINT {
                    unsigned old_idx = v.TIndex ? get_box_tindex(jt, v.typ) : 0;
                    if (old_idx == 0 && jl_subtype((jl_value_t*)jt, v.typ)) {
                        // present, but didn't handle this item before, select its new union index
                        maybe_setup_union_isa();
                        Value *cmp = ctx.builder.CreateICmpEQ(emit_tagfrom(ctx, jt), union_box_dt);
                        union_box_tindex = ctx.builder.CreateSelect(cmp, ConstantInt::get(getInt8Ty(ctx.builder.getContext()), idx), union_box_tindex);
                    }
                },
                typ,
                counter);
        }

        // if anything did change from boxed to unboxed which has new roots, load roots for it
        BasicBlock *post_union_isaBB = ctx.builder.GetInsertBlock();
        if (union_isaBB) {
            uint32_t add_roots_count = 0;
            uint32_t add_roots_inline = 0;
            unsigned counter = 0;
            for_each_uniontype_small(
                // for each new union-split value
                [&](unsigned idx, jl_datatype_t *jt) JL_CANSAFEPOINT {
                    unsigned old_idx = v.TIndex ? get_box_tindex(jt, v.typ) : 0;
                    if (old_idx == 0) {
                        if (jl_datatype_layout(jt)->npointers) {
                            if (!jl_subtype((jl_value_t*)jt, v.typ))
                                return;
                            add_roots_count += 1;
                            add_roots_inline = std::max(add_roots_inline, jl_datatype_layout(jt)->npointers);
                        }
                    }
                },
                typ,
                counter);
            BasicBlock *postBB = BasicBlock::Create(ctx.builder.getContext(), "post_union_isa", ctx.f);
            ctx.builder.SetInsertPoint(currBB);
            if (v.TIndex) {
                Value *wasunknown = ctx.builder.CreateICmpEQ(v.TIndex, ConstantInt::get(getInt8Ty(ctx.builder.getContext()), 0));
                ctx.builder.CreateCondBr(wasunknown, union_isaBB, postBB);
            }
            else {
                ctx.builder.CreateBr(union_isaBB);
            }
            ctx.builder.SetInsertPoint(postBB);
            PHINode *tindex_phi = nullptr;
            if (v.TIndex) {
                tindex_phi = ctx.builder.CreatePHI(getInt8Ty(ctx.builder.getContext()), 2 + add_roots_count);
                tindex_phi->addIncoming(new_tindex, currBB);
                tindex_phi->addIncoming(union_box_tindex, post_union_isaBB);
                new_tindex = tindex_phi;
            }
            else {
                new_tindex = union_box_tindex;
            }
            setName(ctx.emission_context, new_tindex, "tindex");
            // if adding new roots to the union, load those now
            if (add_roots_count && (v.TIndex || v.isboxed)) {
                Value *Vnull = Constant::getNullValue(ctx.types().T_prjlvalue);
                // Load existing roots into a local SmallVector - must be done at currBB
                // so the loaded values dominate the incoming edges for the PHI nodes
                // n.b. the types that already were unboxed may have more roots than the new ones
                size_t nroots = std::max(ret.inline_roots.size(), (size_t)add_roots_inline);
                SmallVector<Value*,0> new_roots(nroots, Vnull);
                if (!ret.inline_roots.empty()) {
                    ctx.builder.SetInsertPoint(currBB->getTerminator());
                    for (size_t i = 0; i < ret.inline_roots.size(); i++)
                        new_roots[i] = ret.inline_roots.get(ctx, i);
                    ctx.builder.SetInsertPoint(postBB);
                }
                // replace new ret.inline_roots with PHI
                for (size_t i = 0; i < nroots; i++) {
                    Value *rooti = new_roots[i];
                    PHINode *phi = ctx.builder.CreatePHI(rooti->getType(), 2 + add_roots_count);
                    if (v.TIndex)
                        phi->addIncoming(rooti, currBB);
                    phi->addIncoming(rooti, post_union_isaBB);
                    new_roots[i] = phi;
                }
                ret.inline_roots = jl_gc_roots_t(std::move(new_roots));
                ctx.builder.SetInsertPoint(post_union_isaBB);
                Value *Vboxed = v.Vboxed;
                SwitchInst *SW = ctx.builder.CreateSwitch(union_box_tindex, postBB, add_roots_count);
                unsigned counter = 0;
                for_each_uniontype_small(
                    // for each new union-split value
                    // n.b. this assumes that split_union_into has the same on-stack format (minus roots) as the un-split value
                    [&](unsigned idx, jl_datatype_t *jt) JL_CANSAFEPOINT {
                        unsigned old_idx = v.TIndex ? get_box_tindex(jt, v.typ) : 0;
                        if (old_idx == 0) {
                            auto npointers = jl_datatype_layout(jt)->npointers;
                            if (npointers) {
                                if (!jl_subtype((jl_value_t*)jt, v.typ))
                                    return;
                                BasicBlock *splitunboxBB = BasicBlock::Create(ctx.builder.getContext(), "split_unbox_union", ctx.f);
                                SW->addCase(ConstantInt::get(getInt8Ty(ctx.builder.getContext()), idx), splitunboxBB);
                                ctx.builder.SetInsertPoint(splitunboxBB);
                                auto newroots = Vboxed ? extract_gc_roots(ctx, jl_cgval_t(Vboxed, true, (jl_value_t*)jt, NULL, v.aliasinfo, jl_gc_roots_t()), npointers) : extract_gc_roots(ctx, v, npointers);
                                ctx.builder.CreateBr(postBB);
                                splitunboxBB = ctx.builder.GetInsertBlock();
                                if (tindex_phi)
                                    tindex_phi->addIncoming(union_box_tindex, splitunboxBB);
                                for (size_t i = 0; i < nroots; i++) {
                                    Value *rooti = i < newroots.size() ? newroots[i] : Vnull;
                                    cast<PHINode>(ret.inline_roots.get(ctx, i))->addIncoming(rooti, splitunboxBB);
                                }
                            }
                        }
                    },
                    typ,
                    counter);
            }
            else {
                ctx.builder.SetInsertPoint(post_union_isaBB);
                ctx.builder.CreateBr(postBB);
            }
            ctx.builder.SetInsertPoint(postBB);
        }
    }
    else if (computed_new_index_early && v.inline_roots.empty() && jl_is_concrete_type(v.typ)) {
        jl_datatype_t *jt = (jl_datatype_t*)v.typ;
        auto npointers = jl_datatype_layout(jt)->npointers;
        if (npointers)
            ret.inline_roots = jl_gc_roots_t(extract_gc_roots(ctx, v, npointers));
    }

    if (!computed_new_index_early && isa<ConstantInt>(new_tindex) && cast<ConstantInt>(new_tindex)->isZero()) {
        // The new index is always 0: if the type of the value is part of the new union, the value is boxed there.
        // (Another constant names a type that the new union can hold unboxed, so the roots must be kept.)
        // TODO: use ret.Vboxed or box_union directly to set skip instead of emitting a trap?
        return jl_cgval_t(boxed(ctx, v), true, typ, new_tindex, best_aliasinfo(ctx, typ), jl_gc_roots_t());
    }
    // some of the values are still unboxed
    setName(ctx.emission_context, new_tindex, "tindex");
    return jl_cgval_t(ret, typ, new_tindex);
}

std::unique_ptr<Module> jl_create_llvm_module(StringRef name, LLVMContext &context,
                                              const DataLayout &DL, const Triple &triple,
                                              Module *source) JL_NOTSAFEPOINT
{
    ++ModulesCreated;
    auto m = std::make_unique<Module>(name, context);
    m->setDataLayout(DL);
    m->setTargetTriple(triple);

    if (source) {
        // Copy module flags from source module
        SmallVector<Module::ModuleFlagEntry, 8> Flags;
        source->getModuleFlagsMetadata(Flags);
        for (const auto &Flag : Flags) {
            m->addModuleFlag(Flag.Behavior, Flag.Key->getString(), Flag.Val);
        }
    }

    // Set default Julia flags
    if (m->getDwarfVersion() == 0) {
        m->addModuleFlag(llvm::Module::Warning, "Dwarf Version", 5);
        m->addModuleFlag(llvm::Module::Warning, "Debug Info Version",
                         llvm::DEBUG_METADATA_VERSION);
    }

    if (triple.isOSWindows() && triple.getArch() == Triple::x86) {
        // tell Win32 to assume the stack is always 16-byte aligned,
        // and to ensure that it is 16-byte aligned for out-going calls,
        // to ensure compatibility with GCC codes
        if (m->getOverrideStackAlignment() == 0)
            m->setOverrideStackAlignment(16);
    }
#if defined(JL_DEBUG_BUILD)
    if (m->getStackProtectorGuard().empty())
        m->setStackProtectorGuard("global");
#endif

    return m;
}

static void jl_name_jlfunc_args(jl_codegen_output_t &out, Function *F) JL_NOTSAFEPOINT
{
    assert(F->arg_size() == 3);
    F->getArg(0)->setName("function::Core.Function");
    F->getArg(1)->setName("args::Any[]");
    F->getArg(2)->setName("nargs::UInt32");
}

static void jl_name_jlfuncparams_args(jl_codegen_output_t &out, Function *F) JL_NOTSAFEPOINT
{
    assert(F->arg_size() == 4);
    F->getArg(0)->setName("function::Core.Function");
    F->getArg(1)->setName("args::Any[]");
    F->getArg(2)->setName("nargs::UInt32");
    F->getArg(3)->setName("sparams::Any");
}

void jl_init_function(Function *F, const jl_codegen_output_t &params) JL_NOTSAFEPOINT
{
    auto &TT = params.TargetTriple;
    // set any attributes that *must* be set on all functions
    AttrBuilder attr(F->getContext());
    if (TT.isOSWindows() && TT.getArch() == Triple::x86) {
        // tell Win32 to assume the stack is always 16-byte aligned,
        // and to ensure that it is 16-byte aligned for out-going calls,
        // to ensure compatibility with GCC codes
        attr.addStackAlignmentAttr(16);
    }
    if (TT.isOSWindows() && TT.getArch() == Triple::x86_64) {
        attr.addUWTableAttr(llvm::UWTableKind::Default); // force NeedsWinEH
    }
    attr.addAttribute("frame-pointer", "all");
    if (!TT.isOSWindows() && !JL_FEAT_TEST(params, sanitize_address)) {
        // ASAN won't like us accessing undefined memory causing spurious issues,
        // and Windows has platform-specific handling which causes it to mishandle
        // this annotation. Other platforms should just ignore this if they don't
        // implement it.
        attr.addAttribute("probe-stack", "inline-asm");
        //attr.addAttribute("stack-probe-size", "4096"); // can use this to change the default
    }
    if (JL_FEAT_TEST(params, sanitize_address))
        attr.addAttribute(Attribute::SanitizeAddress);
    if (JL_FEAT_TEST(params, sanitize_memory))
        attr.addAttribute(Attribute::SanitizeMemory);
    F->addFnAttrs(attr);
}

// Like `jl_init_function`, for a function with the signature of a `jl_fptr_args_t` or
// `jl_fptr_sparam_t`, which the runtime may call from C.
static void jl_init_jlfunc(Function *F, const jl_codegen_output_t &params) JL_NOTSAFEPOINT
{
    jl_init_function(F, params);
    if (JL_FEAT_TEST(params, sanitize_memory)) {
        // C callers don't pass a shadow for these parameters (see `is_c_noundef`)
        for (Argument &A : F->args())
            A.addAttr(Attribute::NoUndef);
    }
}

static bool uses_specsig(jl_value_t *sig, bool needsparams, jl_value_t *rettype, bool prefer_specsig) JL_CANSAFEPOINT
{
    if (needsparams)
        return false;
    if (sig == (jl_value_t*)jl_anytuple_type)
        return false;
    if (!jl_is_datatype(sig))
        return false;
    if (jl_nparams(sig) == 0)
        return false;
    if (jl_vararg_kind(jl_tparam(sig, jl_nparams(sig) - 1)) == JL_VARARG_UNBOUND)
        return false;
    // not invalid, consider if specialized signature is worthwhile
    // n.b. sig is sometimes wrong for OC (tparam0 might be the captures type of the specialization, even though what gets passed in that slot is an OC object), so prefer_specsig is always set (instead of recomputing tparam0 using get_oc_type)
    if (prefer_specsig)
        return true;
    if (!deserves_retbox(rettype) && !jl_is_datatype_singleton((jl_datatype_t*)rettype) && rettype != (jl_value_t*)jl_bool_type)
        return true;
    if (jl_is_uniontype(rettype)) {
        bool allunbox;
        size_t nbytes, align, min_align, return_roots;
        union_alloca_type((jl_uniontype_t*)rettype, allunbox, nbytes, align, min_align, return_roots);
        if (nbytes > 0 || return_roots > 0)
            return true; // some elements of the union could be returned unboxed avoiding allocation
    }
    if (jl_nparams(sig) <= 3) // few parameters == more efficient to pass directly
        return true;
    bool allSingleton = true;
    for (size_t i = 0; i < jl_nparams(sig); i++) {
        jl_value_t *sigt = jl_tparam(sig, i);
        // TODO: sigt = unwrap_va(sigt)
        bool issing = jl_is_datatype(sigt) && jl_is_datatype_singleton((jl_datatype_t*)sigt);
        allSingleton &= issing;
        if (!deserves_argbox(sigt) && !issing) {
            return true;
        }
    }
    if (allSingleton)
        return true;
    return false; // jlcall sig won't require any box allocations
}

static std::pair<bool, bool> uses_specsig(jl_value_t *abi, jl_method_instance_t *lam, jl_value_t *rettype, bool prefer_specsig) JL_CANSAFEPOINT
{
    bool needsparams = false;
    if (jl_is_method(lam->def.method)) {
        if ((size_t)jl_subtype_env_size(lam->def.method->sig) != jl_svec_len(lam->sparam_vals))
            needsparams = true;
        for (size_t i = 0; i < jl_svec_len(lam->sparam_vals); ++i) {
            jl_value_t *sp = jl_svecref(lam->sparam_vals, i);
            if (jl_is_svec(sp) || jl_has_free_typevars(sp))
                needsparams = true;
        }
    }
    return std::make_pair(uses_specsig(abi, needsparams, rettype, prefer_specsig), needsparams);
}


// Logging for code coverage and memory allocation

static void visitLine(jl_codectx_t &ctx, Value *pv, Value *addend, const char *name, bool hit_only)
{
    // Separate accesses avoid the atomic RMW overhead reported in #62424.
    // Unordered accesses can be promoted out of loops, while the counters'
    // own alias region and TBAA tag keep them from blocking optimizations of
    // program memory.
    jl_aliasinfo_t ai = ctx.alias().coverage;
    if (hit_only) {
        // Racing stores are harmless because hit mode records only zero or one.
        StoreInst *s = ctx.builder.CreateAlignedStore(
            ConstantInt::get(getInt64Ty(ctx.builder.getContext()), 1), pv, Align(8));
        s->setOrdering(AtomicOrdering::Unordered);
        ai.decorateInst(s);
        return;
    }
    LoadInst *v = ctx.builder.CreateAlignedLoad(getInt64Ty(ctx.builder.getContext()), pv, Align(8), name);
    v->setOrdering(AtomicOrdering::Unordered);
    ai.decorateInst(v);
    Value *sum = ctx.builder.CreateAdd(v, addend);
    StoreInst *s = ctx.builder.CreateAlignedStore(sum, pv, Align(8));
    s->setOrdering(AtomicOrdering::Unordered);
    ai.decorateInst(s);
}

// Code coverage

// The only producer of the `jl_covctr` name prefix, which `isCoverageCounter`
// in aotcompile.cpp relies on to recognize counters when partitioning images.
static GlobalVariable *newCoverageCounter(jl_codectx_t &ctx)
{
    Type *T_i64 = getInt64Ty(ctx.builder.getContext());
    auto counter = new GlobalVariable(ctx.emission_context.get_module(), T_i64, false,
                                      GlobalVariable::InternalLinkage, ConstantInt::get(T_i64, 0),
                                      ctx.emission_context.make_name("jl_covctr"));
    counter->setAlignment(Align(8));
    return counter;
}

// Images allocate no runtime slots: the image table records (file, line,
// user code) for every counter and the loader registers them after relocation.
static GlobalVariable *imageCoverageCounter(jl_codectx_t &ctx, StringRef filename, int line, bool is_user_code)
{
    auto &c = ctx.emission_context.image_coverage_counters[{filename.data(), line}];
    if (!c.first)
        c.first = newCoverageCounter(ctx);
    // A sysimage records Base's own sources relative to the base directory, so
    // such a location is never user code, whatever module the enclosing thunk
    // happens to be compiled in (`sysimg.jl` evaluates into an anonymous
    // module, for one). Package images only ever record absolute paths.
    c.second |= is_user_code && jl_isabspath(filename.data());
    return c.first;
}

// Record a line as instrumented without emitting a counter update, so that
// unreached lines are still reported (with a zero count).
static void coverageAllocLine(jl_codectx_t &ctx, StringRef filename, int line, bool is_user_code)
{
    if (filename == "" || filename == "none" || filename == "no file" || filename == "<missing>" || line < 0)
        return;
    if (ctx.emission_context.imaging_mode) {
        imageCoverageCounter(ctx, filename, line, is_user_code);
        return;
    }
    jl_coverage_alloc_line(filename.data(), line);
}

// The definition line and file of the method that a frame belongs to, or 0 if it has none.
static int32_t coverageDefLine(jl_value_t *func, StringRef &file)
{
    if (func && jl_is_method_instance(func))
        func = ((jl_method_instance_t*)func)->def.value;
    if (func && jl_is_method(func)) {
        jl_method_t *m = (jl_method_t*)func;
        if (m->line > 0) {
            file = jl_symbol_name(m->file);
            return m->line;
        }
    }
    return 0;
}

static void coverageVisitLine(jl_codectx_t &ctx, StringRef filename, int line, bool is_user_code)
{
    if (filename == "" || filename == "none" || filename == "no file" || filename == "<missing>" || line < 0)
        return;
    bool hit_only = jl_options.code_coverage_mode == JL_COVERAGE_MODE_HIT;
    // Unlike an absolute runtime address, a module-local global is both
    // visible to alias analysis and stable across processes.
    GlobalVariable *counter;
    if (ctx.emission_context.imaging_mode) {
        counter = imageCoverageCounter(ctx, filename, line, is_user_code);
    }
    else {
        // Allocating the runtime slot marks the line as instrumented, even if
        // the generated module is never linked or run. The linker metadata
        // maps the counter's final address back to `slot`.
        _Atomic(uint64_t) *slot = jl_coverage_data_pointer(filename.data(), line);
        GlobalVariable *&c = ctx.emission_context.coverage_counters[slot];
        if (!c)
            c = newCoverageCounter(ctx);
        counter = c;
    }
    if (hit_only) {
        // One store per block is enough to mark the line as reached.
        if (!ctx.coverage_seen.insert({ctx.builder.GetInsertBlock(), (void*)counter}).second)
            return;
    }
    visitLine(ctx, counter, ConstantInt::get(getInt64Ty(ctx.builder.getContext()), 1), "lcnt", hit_only);
}

// Memory allocation log (malloc_log)

static void mallocVisitLine(jl_codectx_t &ctx, StringRef filename, int line, Value *sync)
{
    if (ctx.emission_context.imaging_mode)
        return; // TODO
    if (filename == "" || filename == "none" || filename == "no file" || filename == "<missing>" || line < 0)
        return;
    Value *addend = sync
        ? ctx.builder.CreateCall(prepare_call(sync_gc_total_bytes_func), {sync})
        : ctx.builder.CreateCall(prepare_call(diff_gc_total_bytes_func), {});
    // Allocation tracking retains its existing process-local counters.
    Value *pv = ConstantExpr::getIntToPtr(
        ConstantInt::get(ctx.types().T_size, (uintptr_t)jl_malloc_data_pointer(filename.data(), line)),
        getPointerTy(ctx.builder.getContext()));
    visitLine(ctx, pv, addend, "bytecnt", false);
}

// --- constant determination ---

static jl_value_t *static_apply_type(jl_codectx_t &ctx, ArrayRef<jl_cgval_t> args, size_t nargs) JL_CANSAFEPOINT
{
    assert(nargs > 1);
    SmallVector<jl_value_t *, 0> v(nargs);
    for (size_t i = 0; i < nargs; i++) {
        if (!args[i].constant)
            return NULL;
        v[i] = args[i].constant;
    }
    assert(v[0] == BUILTIN(apply_type));
    size_t last_age = jl_current_task->world_age;
    // call apply_type, but ignore errors. we know that will work in world 1.
    jl_current_task->world_age = 1;
    jl_value_t *result;
    JL_TRY {
        result = jl_apply(v.data(), nargs);
    }
    JL_CATCH {
        result = NULL;
    }
    jl_current_task->world_age = last_age;
    return result;
}

static jl_value_t *binding_const_world1(jl_binding_t *bnd) JL_CANSAFEPOINT
{
    return bnd ? jl_binding_primordial_const(bnd) : nullptr;
}

// try to statically evaluate, NULL if not possible. note that this may allocate, and as
// such the resulting value should not be embedded directly in the generated code.
static jl_value_t *static_eval(jl_codectx_t &ctx, jl_value_t *ex, ssize_t max_idx = SSIZE_MAX) JL_CANSAFEPOINT
{
    if (jl_is_binding_partition(ex)) {
        jl_binding_partition_t *bpart = (jl_binding_partition_t*)ex;
        enum jl_partition_kind kind = jl_binding_kind(bpart);
        if (jl_bkind_is_real_constant(kind))
            return bpart->restriction;
        return NULL;
    }
    if (jl_is_symbol(ex)) {
        jl_sym_t *sym = (jl_sym_t*)ex;
        jl_binding_t *bnd = jl_get_module_binding(ctx.module, sym, 1);
        jl_value_t *cval = binding_const_world1(bnd);
        if (cval)
            return cval;
        return NULL;
    }
    if (jl_is_slotnumber(ex) || jl_is_argument(ex))
        return NULL;
    if (jl_is_ssavalue(ex)) {
        ssize_t idx = ((jl_ssavalue_t*)ex)->id - 1;
        assert(idx >= 0);
        if (ctx.ssavalue_assigned[idx]) {
            if (ctx.SAvalues[idx].constant)
                return ctx.SAvalues[idx].constant;
            if (idx < max_idx) {
                jl_value_t *def = jl_array_ptr_ref((jl_array_t*)ctx.source->code, idx);
                if (jl_is_expr(def))
                    return static_eval(ctx, def, idx);
            }
        }
        return NULL;
    }
    if (jl_is_quotenode(ex))
        return jl_fieldref(ex, 0);
    if (jl_is_method_instance(ex))
        return NULL;
    jl_module_t *m = NULL;
    jl_sym_t *s = NULL;
    if (jl_is_globalref(ex)) {
        s = jl_globalref_name(ex);
        jl_binding_t *bnd = jl_get_module_binding(jl_globalref_mod(ex), s, 1);
        jl_value_t *v = binding_const_world1(bnd);
        if (v)
            return v;
        return NULL;
    }
    if (jl_is_expr(ex)) {
        jl_expr_t *e = (jl_expr_t*)ex;
        if (e->head == jl_call_sym) {
            jl_value_t *f = static_eval(ctx, jl_exprarg(e, 0), max_idx);
            if (f) {
                if (jl_array_dim0(e->args) == 3 && (f == BUILTIN(getfield) || f == BUILTIN(getglobal))) {
                    m = (jl_module_t*)static_eval(ctx, jl_exprarg(e, 1), max_idx);
                    // Check the tag before evaluating `s` so that a value of random
                    // type won't be corrupted.
                    if (!m || !jl_is_module(m))
                        return NULL;
                    // Assumes that the module is rooted somewhere.
                    s = (jl_sym_t*)static_eval(ctx, jl_exprarg(e, 2), max_idx);
                    if (s && jl_is_symbol(s)) {
                        jl_binding_t *bnd = jl_get_module_binding(m, s, 1);
                        jl_value_t *v = binding_const_world1(bnd);
                        if (v)
                            return v;
                    }
                }
                else if (f==BUILTIN(tuple) || f==BUILTIN(apply_type)) {
                    size_t i;
                    size_t n = jl_array_dim0(e->args)-1;
                    if (n==0 && f==BUILTIN(tuple))
                        return (jl_value_t*)jl_emptytuple;
                    jl_value_t **v;
                    JL_GC_PUSHARGS(v, n+1);
                    v[0] = f;
                    for (i = 0; i < n; i++) {
                        v[i+1] = static_eval(ctx, jl_exprarg(e, i+1), max_idx);
                        if (v[i+1] == NULL) {
                            JL_GC_POP();
                            return NULL;
                        }
                    }
                    size_t last_age = jl_current_task->world_age;
                    // here we know we're calling specific builtin functions that work in world 1.
                    jl_current_task->world_age = 1;
                    jl_value_t *result;
                    JL_TRY {
                        result = jl_apply(v, n+1);
                    }
                    JL_CATCH {
                        result = NULL;
                    }
                    jl_current_task->world_age = last_age;
                    JL_GC_POP();
                    return result;
                }
            }
        }
        else if (e->head == jl_static_parameter_sym) {
            size_t idx = jl_unbox_long(jl_exprarg(e, 0));
            if (idx <= jl_svec_len(ctx.linfo->sparam_vals)) {
                jl_value_t *e = jl_svecref(ctx.linfo->sparam_vals, idx - 1);
                return jl_sparam_defined_value(e);
            }
        }
        return NULL;
    }
    return ex;
}

static bool slot_eq(jl_value_t *e, int sl)
{
    return (jl_is_slotnumber(e) || jl_is_argument(e)) && jl_slot_number(e)-1 == sl;
}

// --- code gen for intrinsic functions ---

#include "intrinsics.cpp"

// --- find volatile variables ---

// assigned in a try block and used outside that try block
static bool local_var_occurs(jl_value_t *e, int sl)
{
    if (slot_eq(e, sl)) {
        return true;
    }
    else if (jl_is_expr(e)) {
        jl_expr_t *ex = (jl_expr_t*)e;
        size_t alength = jl_array_dim0(ex->args);
        for(int i=0; i < (int)alength; i++) {
            if (local_var_occurs(jl_exprarg(ex,i),sl))
                return true;
        }
    }
    else if (jl_is_returnnode(e)) {
        jl_value_t *retexpr = jl_returnnode_value(e);
        if (retexpr != NULL)
            return local_var_occurs(retexpr, sl);
    }
    else if (jl_is_gotoifnot(e)) {
        return local_var_occurs(jl_gotoifnot_cond(e), sl);
    }
    else if (jl_is_enternode(e)) {
        jl_value_t *scope = jl_enternode_scope(e);
        if (scope)
            return local_var_occurs(scope, sl);
    }
    return false;
}

static bool have_try_block(jl_array_t *stmts)
{
    size_t slength = jl_array_dim0(stmts);
    for (int i = 0; i < (int)slength; i++) {
        jl_value_t *st = jl_array_ptr_ref(stmts, i);
        if (jl_is_enternode(st)) {
            int last = jl_enternode_catch_dest(st);
            if (last == 0)
                continue;
            return 1;
        }
    }
    return 0;
}

// conservative marking of all variables potentially used after a catch block that were assigned after the try
static void mark_volatile_vars(jl_array_t *stmts, SmallVectorImpl<jl_varinfo_t> &slots, const std::set<int> &bbstarts)
{
    if (!have_try_block(stmts))
        return;
    size_t slength = jl_array_dim0(stmts);
    BitVector assigned_in_block(slots.size()); // since we don't have domtree access, conservatively only ignore slots assigned in the same basic block
    for (int j = 0; j < (int)slength; j++) {
        if (bbstarts.count(j + 1))
            assigned_in_block.reset();
        jl_value_t *stmt = jl_array_ptr_ref(stmts, j);
        int assigned = -1;
        if (jl_is_expr(stmt)) {
            jl_expr_t *e = (jl_expr_t*)stmt;
            if (e->head == jl_assign_sym) {
                jl_value_t *l = jl_exprarg(e, 0);
                if (jl_is_slotnumber(l)) {
                    assigned = jl_slot_number(l)-1;
                    stmt = jl_exprarg(e, 1); // may still use the old value of the slot
                }
            }
        }
        for (int slot = 0; slot < (int)slots.size(); slot++) {
            if (!assigned_in_block.test(slot) && local_var_occurs(stmt, slot)) {
                jl_varinfo_t &vi = slots[slot];
                vi.isVolatile = true;
            }
        }
        if (assigned != -1)
            assigned_in_block.set(assigned);
    }
}

// --- use analysis ---

// a very simple, conservative use analysis
// to eagerly remove slot assignments that are never read from

template <typename callback>
static void general_use_analysis(jl_codectx_t &ctx, jl_value_t *expr, callback &f)
{
    if (f(expr)) {
        return;
    }
    else if (jl_is_expr(expr)) {
        jl_expr_t *e = (jl_expr_t*)expr;
        if (e->head == jl_method_sym) {
            general_use_analysis(ctx, jl_exprarg(e, 0), f);
            if (jl_expr_nargs(e) > 1) {
                general_use_analysis(ctx, jl_exprarg(e, 1), f);
                general_use_analysis(ctx, jl_exprarg(e, 2), f);
            }
        }
        else if (e->head == jl_assign_sym) {
            // don't consider assignment LHS as a variable "use"
            general_use_analysis(ctx, jl_exprarg(e, 1), f);
        }
        else {
            size_t i, elen = jl_array_dim0(e->args);
            for (i = 0; i < elen; i++) {
                general_use_analysis(ctx, jl_exprarg(e, i), f);
            }
        }
    }
    else if (jl_is_returnnode(expr)) {
        jl_value_t *retexpr = jl_returnnode_value(expr);
        if (retexpr != NULL)
            general_use_analysis(ctx, retexpr, f);
    }
    else if (jl_is_gotoifnot(expr)) {
        general_use_analysis(ctx, jl_gotoifnot_cond(expr), f);
    }
    else if (jl_is_enternode(expr)) {
        jl_value_t *scope = jl_enternode_scope(expr);
        if (scope)
            general_use_analysis(ctx, scope, f);
    }
    else if (jl_is_pinode(expr)) {
        general_use_analysis(ctx, jl_fieldref_noalloc(expr, 0), f);
    }
    else if (jl_is_upsilonnode(expr)) {
        jl_value_t *val = jl_fieldref_noalloc(expr, 0);
        if (val)
            general_use_analysis(ctx, val, f);
    }
    else if (jl_is_phicnode(expr)) {
        jl_array_t *values = (jl_array_t*)jl_fieldref_noalloc(expr, 0);
        size_t i, elen = jl_array_nrows(values);
        for (i = 0; i < elen; i++) {
            jl_value_t *v = jl_array_ptr_ref(values, i);
            general_use_analysis(ctx, v, f);
        }
    }
    else if (jl_is_phinode(expr)) {
        jl_array_t *values = (jl_array_t*)jl_fieldref_noalloc(expr, 1);
        size_t i, elen = jl_array_nrows(values);
        for (i = 0; i < elen; i++) {
            jl_value_t *v = jl_array_ptr_ref(values, i);
            if (v)
                general_use_analysis(ctx, v, f);
        }
    }
}

static void simple_use_analysis(jl_codectx_t &ctx, jl_value_t *expr)
{
    auto scan_slot_arg = [&](jl_value_t *expr) {
        if (jl_is_slotnumber(expr) || jl_is_argument(expr)) {
            int i = jl_slot_number(expr) - 1;
            ctx.slots[i].used = true;
            return true;
        }
        return false;
    };
    return general_use_analysis(ctx, expr, scan_slot_arg);
}

// --- gc root utils ---

// ---- Get Element Pointer (GEP) instructions within the GC frame ----

static void jl_temporary_root(jl_codegen_output_t &ctx, jl_value_t *val)
{
    if (ctx.temporary_roots && !jl_is_globally_rooted(val)) {
        JL_GC_PUSH1(&val);
        jl_array_t *roots = ctx.temporary_roots;
        if (ctx.temporary_roots_set.find(val) == ctx.temporary_roots_set.end()) {
            jl_array_ptr_1d_push(roots, val);
            ctx.temporary_roots_set.insert(val);
        }
        JL_GC_POP();
    }
}
static void jl_temporary_root(jl_codectx_t &ctx, jl_value_t *val)
{
    jl_temporary_root(ctx.emission_context, val);
}

// --- generating function calls ---

static jl_cgval_t emit_globalref_runtime(jl_codectx_t &ctx, jl_binding_t *bnd, jl_module_t *mod, jl_sym_t *name) JL_CANSAFEPOINT
{
    Value *bp = julia_binding_gv(ctx, bnd);
    Value *v = ctx.builder.CreateCall(prepare_call(jlgetbindingvalue_func), { bp });
    undef_var_error_ifnot(ctx, ctx.builder.CreateIsNotNull(v), name, (jl_value_t*)mod);
    return mark_julia_type(ctx, v, true, jl_any_type);
}

// Whether a read of this partition can be emitted inline from the partition object alone,
// as `jl_get_binding_partition_value` defines it. Two kinds cannot: a binding import (which
// leaf it resolves to depends on the calling world) and a backdated constant (whose read has
// a side effect, `check_backdated_binding`). Freezing the kind is safe even for a partition
// that arrived without an inference edge (user code can pass any partition to the builtins):
// a partition object is only mutated in the world that creates it, and backdating splices in
// fresh partitions rather than rewriting old ones. That backdating can thereby supersede a
// guard or weakly-declared partition in its own worlds is inference's concern, not this
// function's: `resolve_read` never freezes those kinds.
static bool globalref_partition_is_inlinable(jl_binding_partition_t *bpart) JL_NOTSAFEPOINT
{
    enum jl_partition_kind kind = jl_binding_kind(bpart);
    return !jl_bkind_is_some_binding_import(kind) && kind != PARTITION_KIND_BACKDATED_CONST;
}

static jl_cgval_t emit_globalref_partition(jl_codectx_t &ctx, jl_binding_partition_t *bpart, AtomicOrdering order=AtomicOrdering::Unordered, jl_globalref_t *gr=nullptr) JL_CANSAFEPOINT
{
    jl_binding_t *bnd = jl_binding_partition_owner(bpart);
    jl_module_t *mod = gr ? gr->mod : bnd->globalref->mod;
    jl_sym_t *name = gr ? gr->name : bnd->globalref->name;
    enum jl_partition_kind kind = jl_binding_kind(bpart);
    if (!globalref_partition_is_inlinable(bpart)) {
        assert(!gr); // this was checked here already
        Value *v = ctx.builder.CreateCall(prepare_call(jlgetbindingpartitionleafvalue_func),
                                          { literal_pointer_val(ctx, (jl_value_t*)bpart) });
        undef_var_error_ifnot(ctx, ctx.builder.CreateIsNotNull(v), name, (jl_value_t*)mod);
        return mark_julia_type(ctx, v, true, jl_any_type);
    }
    if (!jl_bkind_is_some_global(kind)) {
        // A constant (or, with a NULL restriction, a guard or undefined constant). The restriction
        // of a cyclic import is not its value, since it has none.
        jl_value_t *constval = jl_bkind_is_some_cyclic_import(kind) ? nullptr : bpart->restriction;
        if (!constval) {
            undef_var_error_ifnot(ctx, ConstantInt::get(getInt1Ty(ctx.builder.getContext()), 0), name, (jl_value_t*)mod);
            return jl_cgval_t();
        }
        if (jl_generating_output()) {
            // root is required to allow bindings to be pruned, especially by `--trim`
            jl_temporary_root(ctx, constval);
        }
        return mark_julia_const(ctx, constval);
    }
    jl_value_t *ty = kind == PARTITION_KIND_DECLARED ? nullptr : bpart->restriction;
    Value *bpval = julia_binding_pvalue(ctx, julia_binding_gv(ctx, bnd));
    if (ty == nullptr)
        ty = (jl_value_t*)jl_any_type;
    return update_julia_type(ctx, emit_checked_var(ctx, bpval, name, (jl_value_t*)mod, false, ctx.alias().binding, order), ty);
}

// Emit the out-of-line store path for a global: check that the binding is currently
// writable and perform `op`.
// `bpart` is the partition the store was resolved against, or NULL: the runtime validates
// the stored value against, and raises errors from, that partition, or resolves the binding
// at the current world age when given NULL.
// `modifyop` is the reduce function's code instance for a StoreKind::Modify that came from
// an `:invoke_modify`, or NULL.
// Returns the operation's language-level result (converting runtime protocols as needed):
// boxed, except for StoreKind::SetOnce, which is an i1, or NULL for StoreKind::Set.
static Value *emit_globalop_runtime_call(jl_codectx_t &ctx, StoreKind op, Value *bp,
                                         jl_binding_partition_t *bpart,
                                         jl_module_t *mod, jl_sym_t *sym,
                                         const jl_cgval_t &rval, const jl_cgval_t &cmp,
                                         const jl_cgval_t *modifyop) JL_CANSAFEPOINT
{
    Value *m = literal_pointer_val(ctx, (jl_value_t*)mod);
    Value *s = literal_pointer_val(ctx, (jl_value_t*)sym);
    Value *part;
    if (bpart)
        part = literal_pointer_val(ctx, (jl_value_t*)bpart);
    else
        part = Constant::getNullValue(ctx.types().T_pjlvalue);
    ctx.builder.CreateCall(prepare_call(jlcheckbpwritable_func),
        { bp, part, m, s });
    switch (op) {
    case StoreKind::Set:
        ctx.builder.CreateCall(prepare_call(jlcheckassign_func),
                { bp, part, m, s, boxed(ctx, rval) });
        return nullptr;
    case StoreKind::Replace:
        return ctx.builder.CreateCall(prepare_call(jlcheckreplace_func),
                { bp, part, m, s, boxed(ctx, cmp), boxed(ctx, rval) });
    case StoreKind::Swap:
        return ctx.builder.CreateCall(prepare_call(jlcheckswap_func),
                { bp, part, m, s, boxed(ctx, rval) });
    case StoreKind::Modify: {
        Value *target = modifyop ? boxed(ctx, *modifyop) : Constant::getNullValue(ctx.types().T_prjlvalue);
        return ctx.builder.CreateCall(prepare_call(jlcheckmodify_func),
                { bp, part, m, s, boxed(ctx, cmp), boxed(ctx, rval), target });
    }
    case StoreKind::SetOnce: {
        Value *old = ctx.builder.CreateCall(prepare_call(jlcheckassignonce_func),
                { bp, part, m, s, boxed(ctx, rval) });
        // jl_checked_assignonce returns the previous value, or NULL when the store succeeds.
        return ctx.builder.CreateIsNull(old);
    }
    case StoreKind::Unset:
        break; // Unset is not a valid operation for globals
    }
    abort(); // unreachable
}

static jl_cgval_t emit_globalref(jl_codectx_t &ctx, jl_module_t *mod, jl_sym_t *name, AtomicOrdering order) JL_CANSAFEPOINT
{
    jl_binding_t *bnd = jl_get_module_binding(mod, name, 1);
    // Codegen only folds a world-1 immortal constant on its own; everything else is
    // reformulated by inference or read from the binding at runtime.
    jl_value_t *constval = binding_const_world1(bnd);
    if (constval) {
        if (jl_generating_output()) {
            // root is required to allow bindings to be pruned by `--trim`
            jl_temporary_root(ctx, constval);
        }
        return mark_julia_const(ctx, constval);
    }
    return emit_globalref_runtime(ctx, bnd, mod, name);
}

// Emit a store to global `bnd`. `bpart` is the partition inference resolved the store
// against (a `*_partition` store node), or NULL for a store by module and name, which the
// runtime resolves at the calling world. Only a typed global partition is stored inline.
// Every other kind defers to the runtime checked-assign helpers, which are handed `bpart`
// itself so they validate, and raise errors from, the same partition: a constant, which
// cannot be assigned; a guard; an import, which only user code can supply; and a
// weakly-declared global, which backdating can supersede within its own worlds
// (see `PARTITION_KIND_BACKDATED_CONST`).
static jl_cgval_t emit_globalop(jl_codectx_t &ctx, jl_binding_t *bnd, jl_binding_partition_t *bpart,
                                jl_cgval_t rval, const jl_cgval_t &cmp,
                                AtomicOrdering Order, AtomicOrdering FailOrder,
                                StoreKind op, const jl_cgval_t *modifyop) JL_CANSAFEPOINT
{
    jl_module_t *mod = bnd->globalref->mod;
    jl_sym_t *sym = bnd->globalref->name;
    Value *bp = julia_binding_gv(ctx, bnd);
    const char *fname = store_kind_name(op, "global");
    if (bpart && jl_binding_kind(bpart) == PARTITION_KIND_GLOBAL && bpart->restriction) {
        jl_value_t *ty = bpart->restriction;
        if (op != StoreKind::Modify) {
            emit_typecheck_global(ctx, rval, ty, fname, mod, sym);
            rval = update_julia_type(ctx, rval, ty);
            if (rval.typ == jl_bottom_type)
                return jl_cgval_t();
        }
        return typed_store(ctx, julia_binding_pvalue(ctx, bp), rval, cmp, ty,
                           ctx.alias().binding, nullptr, bp, /*isboxed*/true,
                           Order, FailOrder, 0, nullptr, op, /*maybe_null*/true,
                           modifyop, fname, mod, sym);
    }
    Value *r = emit_globalop_runtime_call(ctx, op, bp, bpart, mod, sym, rval, cmp, modifyop);
    switch (op) {
    case StoreKind::Set:
        return rval;
    case StoreKind::Replace:
    case StoreKind::Swap:
    case StoreKind::Modify:
        return mark_julia_type(ctx, r, true, jl_any_type);
    case StoreKind::SetOnce:
        return mark_julia_type(ctx, r, false, jl_bool_type);
    case StoreKind::Unset:
        abort(); // Unset is not a valid operation for globals
    }
    abort(); // unreachable
}

// Codegen for the global store builtins, by module and name
//   setglobal!(mod, name, value[, order])
//   swapglobal!(mod, name, value[, order])
//   replaceglobal!(mod, name, expected, desired[, order[, failorder]])
//   setglobalonce!(mod, name, value[, order[, failorder]])
//   modifyglobal!(mod, name, op, value[, order])
// and their `*_partition` counterparts produced by inference, which take a single resolved
// partition in place of the module and name. The target must be constant (the partition is
// always carried as one; the module and name usually are), as must any order given; otherwise
// this falls back to a generic builtin call. A resolvable `modifyglobal!` is upgraded to the
// partition form whether or not the inliner gave it an `:invoke_modify` node, so `modifyop` --
// that node's code instance for the reduce function -- is null for a plain call.
static bool emit_f_opglobal(jl_codectx_t &ctx, jl_cgval_t *ret, jl_value_t *f,
                            ArrayRef<jl_cgval_t> argv, size_t nargs, const jl_cgval_t *modifyop) JL_CANSAFEPOINT
{
    StoreKind op;
    bool is_partition = true;
    if (f == BUILTIN(setglobal_partition))
        op = StoreKind::Set;
    else if (f == BUILTIN(replaceglobal_partition))
        op = StoreKind::Replace;
    else if (f == BUILTIN(swapglobal_partition))
        op = StoreKind::Swap;
    else if (f == BUILTIN(modifyglobal_partition))
        op = StoreKind::Modify;
    else if (f == BUILTIN(setglobalonce_partition))
        op = StoreKind::SetOnce;
    else {
        is_partition = false;
        if (f == BUILTIN(setglobal))
            op = StoreKind::Set;
        else if (f == BUILTIN(replaceglobal))
            op = StoreKind::Replace;
        else if (f == BUILTIN(swapglobal))
            op = StoreKind::Swap;
        else if (f == BUILTIN(modifyglobal))
            op = StoreKind::Modify;
        else {
            assert(f == BUILTIN(setglobalonce));
            op = StoreKind::SetOnce;
        }
    }
    bool has_cmp = op == StoreKind::Replace || op == StoreKind::Modify;
    bool has_fail_order = op == StoreKind::Replace || op == StoreKind::SetOnce;
    // argument layout: target (1 or 2), [cmp], val, [order, [failorder]]
    size_t ntarget = is_partition ? 1 : 2;
    size_t nfixed = ntarget + (has_cmp ? 2 : 1);
    if (nargs < nfixed || nargs > nfixed + (has_fail_order ? 2 : 1))
        return false;
    // resolve the target first: without a constant one there is nothing to emit inline
    jl_binding_t *bnd;
    jl_binding_partition_t *bpart = nullptr;
    if (is_partition) {
        const jl_cgval_t &part = argv[1];
        if (!part.constant || !jl_is_binding_partition(part.constant))
            return false;
        bpart = (jl_binding_partition_t*)part.constant;
        bnd = jl_binding_partition_owner(bpart);
    }
    else {
        const jl_cgval_t &mod = argv[1];
        const jl_cgval_t &sym = argv[2];
        if (!mod.constant || !jl_is_module(mod.constant) || !sym.constant || !jl_is_symbol(sym.constant))
            return false;
        bnd = jl_get_module_binding((jl_module_t*)mod.constant, (jl_sym_t*)sym.constant, 1);
    }
    const jl_cgval_t undefval;
    jl_cgval_t val = argv[nfixed];
    const jl_cgval_t &cmp = has_cmp ? argv[nfixed - 1] : undefval;
    enum jl_memory_order order = jl_memory_order_release;
    const char *fname = store_kind_name(op, "global");
    if (nargs > nfixed) {
        const jl_cgval_t &ord = argv[nfixed + 1];
        emit_typecheck(ctx, ord, (jl_value_t*)jl_symbol_type, fname);
        if (!ord.constant)
            return false;
        order = jl_get_atomic_order((jl_sym_t*)ord.constant, op != StoreKind::Set, true);
    }
    enum jl_memory_order fail_order = order;
    if (has_fail_order && nargs > nfixed + 1) {
        const jl_cgval_t &ord = argv[nfixed + 2];
        emit_typecheck(ctx, ord, (jl_value_t*)jl_symbol_type, fname);
        if (!ord.constant)
            return false;
        fail_order = jl_get_atomic_order((jl_sym_t*)ord.constant, true, false);
    }
    if (order == jl_memory_order_invalid || fail_order == jl_memory_order_invalid || fail_order > order) {
        emit_atomic_error(ctx, "invalid atomic ordering");
        *ret = jl_cgval_t(); // unreachable
        return true;
    }
    if (order == jl_memory_order_notatomic) {
        std::string msg(fname);
        msg += ": module binding cannot be written non-atomically";
        emit_atomic_error(ctx, msg.c_str());
        *ret = jl_cgval_t(); // unreachable
        return true;
    }
    else if (fail_order == jl_memory_order_notatomic) {
        std::string msg(fname);
        msg += ": module binding cannot be accessed non-atomically";
        emit_atomic_error(ctx, msg.c_str());
        *ret = jl_cgval_t(); // unreachable
        return true;
    }
    if (val.typ == jl_bottom_type || (has_cmp && cmp.typ == jl_bottom_type)) {
        *ret = jl_cgval_t(); // unreachable
        return true;
    }
    *ret = emit_globalop(ctx, bnd, bpart, val, cmp,
                         get_llvm_atomic_order(order), get_llvm_atomic_order(fail_order),
                         op, modifyop);
    return true;
}

static Value *emit_box_compare(jl_codectx_t &ctx, const jl_cgval_t &arg1, const jl_cgval_t &arg2,
                               Value *nullcheck1, Value *nullcheck2) JL_CANSAFEPOINT
{
    ++EmittedBoxCompares;
    if (jl_pointer_egal(arg1.typ) || jl_pointer_egal(arg2.typ)) {
        // if we can be certain we won't try to load from the pointer (because
        // we know boxed is trivial), we can skip the separate null checks
        // and just do the ICmpEQ test
        if (!arg1.TIndex && !arg2.TIndex)
            nullcheck1 = nullcheck2 = nullptr;
    }
    return emit_nullcheck_guard2(ctx, nullcheck1, nullcheck2, [&] () JL_CANSAFEPOINT {
        Value *varg1 = decay_derived(ctx, boxed(ctx, arg1));
        Value *varg2 = decay_derived(ctx, boxed(ctx, arg2));
        if (jl_pointer_egal(arg1.typ) || jl_pointer_egal(arg2.typ)) {
            return ctx.builder.CreateICmpEQ(varg1, varg2);
        }
        Value *neq = ctx.builder.CreateICmpNE(varg1, varg2);
        return emit_guarded_test(ctx, neq, true, [&] () JL_CANSAFEPOINT {
            Value *dtarg = emit_typeof(ctx, arg1, false, true);
            Value *dt_eq = ctx.builder.CreateICmpEQ(dtarg, emit_typeof(ctx, arg2, false, true));
            return emit_guarded_test(ctx, dt_eq, false, [&] () {
                return ctx.builder.CreateTrunc(ctx.builder.CreateCall(prepare_call(jlegalx_func),
                                                                      {varg1, varg2, dtarg}), getInt1Ty(ctx.builder.getContext()));
            });
        });
    });
}

static Value *emit_bits_compare(jl_codectx_t &ctx, const jl_cgval_t &arg1, const jl_cgval_t &arg2) JL_CANSAFEPOINT;

static Value *emit_bitsunion_compare(jl_codectx_t &ctx, const jl_cgval_t &arg1, const jl_cgval_t &arg2) JL_CANSAFEPOINT
{
    ++EmittedBitsUnionCompares;
    assert(jl_egal(arg1.typ, arg2.typ) && arg1.TIndex && arg2.TIndex && jl_is_uniontype(arg1.typ) && "unimplemented");
    Value *tindex = arg1.TIndex;
    Value *tindex2 = arg2.TIndex;
    Value *typeeq = ctx.builder.CreateICmpEQ(tindex, tindex2);
    setName(ctx.emission_context, typeeq, "typematch");
    tindex = ctx.builder.CreateSelect(typeeq, tindex, ConstantInt::get(getInt8Ty(ctx.builder.getContext()), 0x00));
    BasicBlock *defaultBB = BasicBlock::Create(ctx.builder.getContext(), "unionbits_is_boxed", ctx.f);
    SwitchInst *switchInst = ctx.builder.CreateSwitch(tindex, defaultBB);
    BasicBlock *postBB = BasicBlock::Create(ctx.builder.getContext(), "post_unionbits_is", ctx.f);
    ctx.builder.SetInsertPoint(postBB);
    PHINode *phi = ctx.builder.CreatePHI(getInt1Ty(ctx.builder.getContext()), 2);
    switchInst->addCase(ConstantInt::get(getInt8Ty(ctx.builder.getContext()), 0), postBB);
    phi->addIncoming(ConstantInt::get(getInt1Ty(ctx.builder.getContext()), 0), switchInst->getParent());
    unsigned counter = 0;
    bool allunboxed = for_each_uniontype_small(
        [&](unsigned idx, jl_datatype_t *jt) JL_CANSAFEPOINT {
            BasicBlock *tempBB = BasicBlock::Create(ctx.builder.getContext(), "unionbits_is", ctx.f);
            ctx.builder.SetInsertPoint(tempBB);
            switchInst->addCase(ConstantInt::get(getInt8Ty(ctx.builder.getContext()), idx), tempBB);
            jl_cgval_t sel_arg1 = update_julia_type(ctx, arg1, (jl_value_t*)jt);
            jl_cgval_t sel_arg2 = update_julia_type(ctx, arg2, (jl_value_t*)jt);
            Value *cmp = emit_bits_compare(ctx, sel_arg1, sel_arg2);
            tempBB = ctx.builder.GetInsertBlock(); // could have changed
            phi->addIncoming(cmp, tempBB);
            ctx.builder.CreateBr(postBB);
        },
        arg1.typ,
        counter);
    assert(allunboxed); (void)allunboxed;
    ctx.builder.SetInsertPoint(defaultBB);
    Function *trap_func = Intrinsic::getOrInsertDeclaration(
        ctx.f->getParent(),
        Intrinsic::trap);
    ctx.builder.CreateCall(trap_func);
    ctx.builder.CreateUnreachable();
    ctx.builder.SetInsertPoint(postBB);
    setName(ctx.emission_context, phi, "unionbits_is");
    return phi;
}

static Value *emit_bits_compare(jl_codectx_t &ctx, const jl_cgval_t &arg1, const jl_cgval_t &arg2)
{
    ++EmittedBitsCompares;
    if (arg1.typ == jl_bottom_type || arg2.typ == jl_bottom_type)
        return PoisonValue::get(getInt1Ty(ctx.builder.getContext()));

    jl_value_t *argty = (arg1.constant ? jl_typeof(arg1.constant) : arg1.typ);
    bool isboxed;
    Type *at = julia_type_to_llvm(ctx, arg1.typ, &isboxed);
    assert(jl_is_datatype(argty) && argty == (arg2.constant ? jl_typeof(arg2.constant) : arg2.typ) && !isboxed);

    if (type_is_ghost(at))
        return ConstantInt::get(getInt1Ty(ctx.builder.getContext()), 1);

    if (at->isIntegerTy() || at->isPointerTy() || at->isFloatingPointTy()) {
        Type *at_int = INTT(at, ctx.emission_context.DL);
        Value *varg1 = emit_unbox(ctx, at_int, arg1);
        Value *varg2 = emit_unbox(ctx, at_int, arg2);
        return ctx.builder.CreateICmpEQ(varg1, varg2);
    }

    if (at->isVectorTy()) {
        // in LLVM, a `VecElement` of a tuple that is a vector is the vector itself
        while (jl_is_vecelement_type(argty))
            argty = jl_svecref(((jl_datatype_t*)argty)->types, 0);
        jl_svec_t *types = ((jl_datatype_t*)argty)->types;
        Value *answer = ConstantInt::get(getInt1Ty(ctx.builder.getContext()), 1);
        Value *varg1 = emit_unbox(ctx, at, arg1);
        Value *varg2 = emit_unbox(ctx, at, arg2);
        for (size_t i = 0, l = jl_svec_len(types); i < l; i++) {
            jl_value_t *fldty = jl_svecref(types, i);
            Value *subAns, *fld1, *fld2;
            fld1 = ctx.builder.CreateExtractElement(varg1, ConstantInt::get(getInt32Ty(ctx.builder.getContext()), i)),
            fld2 = ctx.builder.CreateExtractElement(varg2, ConstantInt::get(getInt32Ty(ctx.builder.getContext()), i)),
            subAns = emit_bits_compare(ctx,
                    mark_julia_type(ctx, fld1, false, fldty),
                    mark_julia_type(ctx, fld2, false, fldty));
            answer = ctx.builder.CreateAnd(answer, subAns);
        }
        return answer;
    }

    if (at->isAggregateType()) { // Struct or Array
        jl_datatype_t *sty = (jl_datatype_t*)argty;
        size_t sz = jl_datatype_size(sty);
        if (sz > 512 && !sty->layout->flags.haspadding && sty->layout->flags.isbitsegal) {
            jl_cgval_t parg1 = value_to_pointer(ctx, arg1);
            jl_cgval_t parg2 = value_to_pointer(ctx, arg2);
            Value *varg1 = emit_pointer_from_objref(ctx, data_pointer(ctx, parg1));
            Value *varg2 = emit_pointer_from_objref(ctx, data_pointer(ctx, parg2));
            SmallVector<Value*, 0> gc_uses;
            // these roots may seem a bit overkill, but we want to make sure
            // that a!=b implies (a,)!=(b,) even if a and b are unused and
            // therefore could be freed and then the memory for a reused for b
            // memcmp reads the storage through pointers that no longer carry the object
            gc_uses.append(get_gc_roots_for(ctx, arg1, /*storage_used*/true));
            gc_uses.append(get_gc_roots_for(ctx, arg2, /*storage_used*/true));
            OperandBundleDef OpBundle("jl_roots", gc_uses);
            auto answer = ctx.builder.CreateCall(prepare_call(memcmp_func), {
                        varg1,
                        varg2,
                        ConstantInt::get(ctx.types().T_size, sz) },
                    ArrayRef<OperandBundleDef>(&OpBundle, gc_uses.empty() ? 0 : 1));

            // If either argument is in the mixed pointer/data split form,
            // value_to_pointer will copy it to a fresh alloca in the canonical
            // layout.  We need to use the copied version's alias info.
            if (parg1.aliasinfo || parg2.aliasinfo) {
                jl_aliasinfo_t ai;
                if (!parg1.aliasinfo) {
                    ai = parg2.aliasinfo;
                }
                else if (!parg2.aliasinfo) {
                    ai = parg1.aliasinfo;
                }
                else {
                    ai = parg1.aliasinfo.merge(parg2.aliasinfo);
                }
                ai.decorateInst(answer);
            }
            return ctx.builder.CreateICmpEQ(answer, ConstantInt::get(getInt32Ty(ctx.builder.getContext()), 0));
        }
        else {
            jl_svec_t *types = sty->types;
            Value *answer = ConstantInt::get(getInt1Ty(ctx.builder.getContext()), 1);
            for (size_t i = 0, l = jl_svec_len(types); i < l; i++) {
                jl_value_t *fldty = jl_svecref(types, i);
                if (type_is_ghost(julia_type_to_llvm(ctx, fldty)))
                    continue;
                Value *nullcheck1 = nullptr;
                Value *nullcheck2 = nullptr;
                auto fld1 = emit_getfield_knownidx(ctx, arg1, i, sty, jl_memory_order_notatomic, &nullcheck1);
                auto fld2 = emit_getfield_knownidx(ctx, arg2, i, sty, jl_memory_order_notatomic, &nullcheck2);
                Value *fld_answer;
                if (jl_field_isptr(sty, i) && jl_is_concrete_immutable(fldty)) {
                    // concrete immutables that are !isinlinealloc might be reference cycles
                    // issue #37872
                    fld_answer = emit_box_compare(ctx, fld1, fld2, nullcheck1, nullcheck2);
                }
                else {
                    fld_answer = emit_f_is(ctx, fld1, fld2, nullcheck1, nullcheck2);
                }
                answer = ctx.builder.CreateAnd(answer, fld_answer);
            }
            return answer;
        }
    }
    assert(0 && "what is this llvm type?");
    abort();
}

// emit code for is (===).
// If either `nullcheck1` or `nullcheck2` are non-NULL, they are pointer values
// representing the undef-ness of `arg1` and `arg2`.
// This can only happen when comparing two fields of the same type and the result should be
// true if both are NULL
// Like the runtime counterpart, this is codegen guaranteed to be non-allocating and to exclude safepoints
static Value *emit_f_is(jl_codectx_t &ctx, const jl_cgval_t &arg1, const jl_cgval_t &arg2,
                        Value *nullcheck1, Value *nullcheck2)
{
    ++EmittedEgals;
    // handle simple static expressions with no side-effects
    if (arg1.constant && arg2.constant)
        return ConstantInt::get(getInt1Ty(ctx.builder.getContext()), jl_egal(arg1.constant, arg2.constant));

    jl_value_t *rt1 = (arg1.constant ? jl_typeof(arg1.constant) : arg1.typ);
    jl_value_t *rt2 = (arg2.constant ? jl_typeof(arg2.constant) : arg2.typ);
    if (jl_is_concrete_type(rt1) && jl_is_concrete_type(rt2) && !jl_is_kind(rt1) && !jl_is_kind(rt2) && rt1 != rt2) {
        // disjoint concrete leaf types are never equal (quick test)
        return ConstantInt::get(getInt1Ty(ctx.builder.getContext()), 0);
    }

    if (arg1.isghost || arg2.isghost || arg1.constant == jl_bottom_type ||
        arg2.constant == jl_bottom_type) {
        // comparing to a singleton object, special case for value `jl_bottom_type`
        // since it is normalized to `::Type{Union{}}` instead...
        if (arg1.TIndex)
            return emit_nullcheck_guard(ctx, nullcheck1, [&] () JL_CANSAFEPOINT {
                return emit_exactly_isa(ctx, arg1, (jl_datatype_t*)rt2); // rt2 is a singleton type
            });
        if (arg2.TIndex)
            return emit_nullcheck_guard(ctx, nullcheck2, [&] () JL_CANSAFEPOINT {
                return emit_exactly_isa(ctx, arg2, (jl_datatype_t*)rt1); // rt1 is a singleton type
            });
        if (!(arg1.isboxed || arg1.constant) || !(arg2.isboxed || arg2.constant))
            // not TIndex && not boxed implies it is an unboxed value of a different type from this singleton
            // (which was probably caught above, but just to be safe, we repeat it here explicitly)
            return ConstantInt::get(getInt1Ty(ctx.builder.getContext()), 0);
        Value *varg1 = arg1.constant ? literal_pointer_val(ctx, arg1.constant) : arg1.Vboxed;
        Value *varg2 = arg2.constant ? literal_pointer_val(ctx, arg2.constant) : arg2.Vboxed;
        // rooting these values isn't needed since we won't load this pointer
        // and we know at least one of them is a unique Singleton
        // which is already enough to ensure pointer uniqueness for this test
        // even if the other pointer managed to get garbage collected
        // TODO: use emit_pointer_from_objref instead, per comment above
        return ctx.builder.CreateICmpEQ(decay_derived(ctx, varg1), decay_derived(ctx, varg2));
    }

    if (jl_type_intersection(rt1, rt2) == (jl_value_t*)jl_bottom_type) // types are disjoint (exhaustive test)
        return ConstantInt::get(getInt1Ty(ctx.builder.getContext()), 0);

    // can compare any concrete immutable by bits, except for UnionAll
    // which has a special non-bits based egal
    bool justbits1 = jl_is_concrete_immutable(rt1) && !jl_is_kind(rt1);
    bool justbits2 = jl_is_concrete_immutable(rt2) && !jl_is_kind(rt2);
    if (justbits1 || justbits2) { // whether this type is unique'd by value
        return emit_nullcheck_guard2(ctx, nullcheck1, nullcheck2, [&] () JL_CANSAFEPOINT -> Value* {
            jl_datatype_t *typ = (jl_datatype_t*)(justbits1 ? rt1 : rt2);
            if (typ == jl_bool_type) { // aka jl_pointer_egal
                // some optimizations for bool, since pointer comparison may be better
                if ((arg1.isboxed || arg1.constant) && (arg2.isboxed || arg2.constant)) { // aka have-fast-pointer
                    Value *varg1 = arg1.constant ? literal_pointer_val(ctx, arg1.constant) : arg1.Vboxed;
                    Value *varg2 = arg2.constant ? literal_pointer_val(ctx, arg2.constant) : arg2.Vboxed;
                    return ctx.builder.CreateICmpEQ(decay_derived(ctx, varg1), decay_derived(ctx, varg2));
                }
            }
            if (rt1 == rt2)
                return emit_bits_compare(ctx, arg1, arg2);
            Value *same_type = emit_exactly_isa(ctx, (justbits1 ? arg2 : arg1), typ);
            BasicBlock *currBB = ctx.builder.GetInsertBlock();
            BasicBlock *isaBB = BasicBlock::Create(ctx.builder.getContext(), "is", ctx.f);
            BasicBlock *postBB = BasicBlock::Create(ctx.builder.getContext(), "post_is", ctx.f);
            ctx.builder.CreateCondBr(same_type, isaBB, postBB);
            ctx.builder.SetInsertPoint(isaBB);
            Value *bitcmp = emit_bits_compare(ctx,
                    update_julia_type(ctx, arg1, (jl_value_t*)typ),
                    update_julia_type(ctx, arg2, (jl_value_t*)typ));
            isaBB = ctx.builder.GetInsertBlock(); // might have changed
            ctx.builder.CreateBr(postBB);
            ctx.builder.SetInsertPoint(postBB);
            PHINode *cmp = ctx.builder.CreatePHI(getInt1Ty(ctx.builder.getContext()), 2);
            cmp->addIncoming(ConstantInt::get(getInt1Ty(ctx.builder.getContext()), 0), currBB);
            cmp->addIncoming(bitcmp, isaBB);
            return cmp;
        });
    }

    // TODO: handle the case where arg1.typ is not exactly arg2.typ, or when
    // one of these isn't union, or when the union can be pointer
    if (arg1.TIndex && arg2.TIndex && jl_egal(arg1.typ, arg2.typ) &&
        jl_is_uniontype(arg1.typ) && is_uniontype_allunboxed(arg1.typ))
        return emit_nullcheck_guard2(ctx, nullcheck1, nullcheck2, [&] () JL_CANSAFEPOINT {
            return emit_bitsunion_compare(ctx, arg1, arg2);
        });

    return emit_box_compare(ctx, arg1, arg2, nullcheck1, nullcheck2);
}

static bool emit_f_opfield(jl_codectx_t &ctx, jl_cgval_t *ret, jl_value_t *f,
                           ArrayRef<jl_cgval_t> argv, size_t nargs, const jl_cgval_t *modifyop) JL_CANSAFEPOINT
{
    ++EmittedOpfields;
    StoreKind op;
    if (f == BUILTIN(setfield))
        op = StoreKind::Set;
    else if (f == BUILTIN(replacefield))
        op = StoreKind::Replace;
    else if (f == BUILTIN(swapfield))
        op = StoreKind::Swap;
    else if (f == BUILTIN(modifyfield))
        op = StoreKind::Modify;
    else {
        assert(f == BUILTIN(setfieldonce));
        op = StoreKind::SetOnce;
    }
    bool has_cmp = op == StoreKind::Replace || op == StoreKind::Modify;
    const jl_cgval_t undefval;
    const jl_cgval_t &obj = argv[1];
    const jl_cgval_t &fld = argv[2];
    jl_cgval_t val = argv[has_cmp ? 4 : 3];
    const jl_cgval_t &cmp = has_cmp ? argv[3] : undefval;
    enum jl_memory_order order = jl_memory_order_notatomic;
    const char *fname = store_kind_name(op, "field");
    if (nargs >= (has_cmp ? 5u : 4u)) {
        const jl_cgval_t &ord = argv[has_cmp ? 5 : 4];
        emit_typecheck(ctx, ord, (jl_value_t*)jl_symbol_type, fname);
        if (!ord.constant)
            return false;
        order = jl_get_atomic_order((jl_sym_t*)ord.constant, op != StoreKind::Set, true);
    }
    enum jl_memory_order fail_order = order;
    bool has_fail_order = op == StoreKind::Replace || op == StoreKind::SetOnce;
    if (has_fail_order && nargs == (op == StoreKind::Replace ? 6u : 5u)) {
        const jl_cgval_t &ord = argv[op == StoreKind::Replace ? 6 : 5];
        emit_typecheck(ctx, ord, (jl_value_t*)jl_symbol_type, fname);
        if (!ord.constant)
            return false;
        fail_order = jl_get_atomic_order((jl_sym_t*)ord.constant, true, false);
    }
    if (order == jl_memory_order_invalid || fail_order == jl_memory_order_invalid || fail_order > order) {
        emit_atomic_error(ctx, "invalid atomic ordering");
        *ret = jl_cgval_t(); // unreachable
        return true;
    }

    jl_datatype_t *uty = (jl_datatype_t*)jl_unwrap_unionall(obj.typ);
    if (jl_is_datatype(uty) && jl_struct_try_layout(uty)) {
        ssize_t idx = -1;
        if (fld.constant && jl_is_symbol(fld.constant)) {
            idx = jl_field_index(uty, (jl_sym_t*)fld.constant, 0);
        }
        else if (fld.constant && fld.typ == (jl_value_t*)jl_long_type) {
            ssize_t i = jl_unbox_long(fld.constant);
            if (i > 0 && i <= (ssize_t)jl_datatype_nfields(uty))
                idx = i - 1;
        }
        if (idx != -1) {
            jl_value_t *ft = jl_field_type(uty, idx);
            if (!jl_has_free_typevars(ft)) {
                if (op != StoreKind::Modify) {
                    emit_typecheck(ctx, val, ft, fname);
                    val = update_julia_type(ctx, val, ft);
                    if (val.typ == jl_bottom_type)
                        return true;
                }
                // TODO: attempt better codegen for approximate types
                bool isboxed = jl_field_isptr(uty, idx);
                bool isatomic = jl_field_isatomic(uty, idx);
                bool needlock = isatomic && !isboxed && jl_datatype_size(normalize_typeofbottom_layout_alias(ft)) > MAX_ATOMIC_SIZE;
                *ret = jl_cgval_t();
                if (isatomic == (order == jl_memory_order_notatomic)) {
                    std::string msg(fname);
                    msg += isatomic ? ": atomic field cannot be written non-atomically"
                                    : ": non-atomic field cannot be written atomically";
                    emit_atomic_error(ctx, msg.c_str());
                }
                else if (isatomic == (fail_order == jl_memory_order_notatomic)) {
                    std::string msg(fname);
                    msg += isatomic ? ": atomic field cannot be accessed non-atomically"
                                    : ": non-atomic field cannot be accessed atomically";
                    emit_atomic_error(ctx, msg.c_str());
                }
                else if (!uty->name->mutabl) {
                    std::string msg(fname);
                    msg += ": immutable struct of type ";
                    msg += jl_symbol_name(uty->name->name);
                    msg += " cannot be changed";
                    emit_error(ctx, msg);
                }
                else if (jl_field_isconst(uty, idx)) {
                    std::string msg(fname);
                    msg += ": const field .";
                    msg += jl_symbol_name((jl_sym_t*)jl_svecref(jl_field_names(uty), idx));
                    msg += " of type ";
                    msg += jl_symbol_name(uty->name->name);
                    msg += " cannot be changed";
                    emit_error(ctx, msg);
                }
                else {
                    assert(obj.isboxed);
                    *ret = emit_setfield(ctx, uty, obj, idx, val, cmp, true,
                            (needlock || order <= jl_memory_order_notatomic)
                                ? AtomicOrdering::NotAtomic
                                : get_llvm_atomic_order(order),
                            (needlock || fail_order <= jl_memory_order_notatomic)
                                ? AtomicOrdering::NotAtomic
                                : get_llvm_atomic_order(fail_order),
                            needlock ? boxed(ctx, obj) : nullptr,
                            op,
                            modifyop, fname);
                }
                return true;
            }
        }
    }
    return false;
}

static jl_cgval_t emit_isdefinedglobal(jl_codectx_t &ctx, jl_module_t *modu, jl_sym_t *name, int allow_import, enum jl_memory_order order) JL_CANSAFEPOINT
{
    assert(order >= jl_memory_order_unordered); (void)order;
    jl_binding_t *bnd = allow_import ? jl_get_binding(modu, name) : jl_get_module_binding(modu, name, 0);
    // As in `emit_globalref`, codegen shortcuts only the world-1 immortal constant, which
    // is always defined; everything else uses the runtime definedness query.
    if (allow_import && binding_const_world1(bnd))
        return mark_julia_const(ctx, jl_true);
    Value *isdef = ctx.builder.CreateCall(prepare_call(jlboundp_func), {
            literal_pointer_val(ctx, (jl_value_t*)modu),
            literal_pointer_val(ctx, (jl_value_t*)name),
            ConstantInt::get(getInt32Ty(ctx.builder.getContext()), allow_import)
        });
    isdef = ctx.builder.CreateTrunc(isdef, getInt1Ty(ctx.builder.getContext()));
    return mark_julia_type(ctx, isdef, false, jl_bool_type);
}

static jl_cgval_t emit_isdefinedglobal_partition(jl_codectx_t &ctx, jl_binding_partition_t *bpart, enum jl_memory_order order) JL_CANSAFEPOINT
{
    enum jl_partition_kind kind = jl_binding_kind(bpart);
    assert(globalref_partition_is_inlinable(bpart));
    if (!jl_bkind_is_some_global(kind))
        return mark_julia_const(ctx, jl_bkind_is_defined_constant(kind) ? jl_true : jl_false);
    // A typed or weakly-declared global: the binding's own value slot.
    Value *bp = julia_binding_gv(ctx, jl_binding_partition_owner(bpart));
    bp = julia_binding_pvalue(ctx, bp);
    LoadInst *v = ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue, bp, Align(sizeof(void*)));
    jl_aliasinfo_t ai = ctx.alias().binding;
    ai.decorateInst(v);
    v->setOrdering(get_llvm_atomic_order(order));
    Value *isnull = ctx.builder.CreateICmpNE(v, Constant::getNullValue(ctx.types().T_prjlvalue));
    return mark_julia_type(ctx, isnull, false, jl_bool_type);
}

static bool emit_f_opmemory(jl_codectx_t &ctx, jl_cgval_t *ret, jl_value_t *f,
                            ArrayRef<jl_cgval_t> argv, size_t nargs, const jl_cgval_t *modifyop) JL_CANSAFEPOINT
{
    StoreKind op;
    if (f == BUILTIN(memoryrefunset))
        op = StoreKind::Unset;
    else if (f == BUILTIN(memoryrefset))
        op = StoreKind::Set;
    else if (f == BUILTIN(memoryrefreplace))
        op = StoreKind::Replace;
    else if (f == BUILTIN(memoryrefswap))
        op = StoreKind::Swap;
    else if (f == BUILTIN(memoryrefmodify))
        op = StoreKind::Modify;
    else {
        assert(f == BUILTIN(memoryrefsetonce));
        op = StoreKind::SetOnce;
    }
    bool has_cmp = op == StoreKind::Replace || op == StoreKind::Modify;

    const jl_cgval_t undefval;
    const jl_cgval_t &ref = argv[1];
    jl_value_t *mty_dt = jl_unwrap_unionall(ref.typ);
    if (!jl_is_genericmemoryref_type(mty_dt) || !jl_is_concrete_type(mty_dt))
        return false;

    jl_value_t *kind = jl_tparam0(mty_dt);
    jl_value_t *ety = jl_tparam1(mty_dt);
    jl_value_t *addrspace = jl_tparam2(mty_dt); (void)addrspace; // TODO
    mty_dt = jl_field_type_concrete((jl_datatype_t*)mty_dt, 1);
    if (kind != (jl_value_t*)jl_not_atomic_sym && kind != (jl_value_t*)jl_atomic_sym)
        return false;

    const jl_cgval_t &cmp = has_cmp ? argv[2] : undefval;
    enum jl_memory_order order = jl_memory_order_notatomic;
    const char *fname = store_kind_name(op, "memory");
    {
        const jl_cgval_t &ord = argv[has_cmp ? 4 : (op != StoreKind::Unset ? 3 : 2)];
        emit_typecheck(ctx, ord, (jl_value_t*)jl_symbol_type, fname);
        if (!ord.constant)
            return false;
        order = jl_get_atomic_order((jl_sym_t*)ord.constant, op != StoreKind::Set && op != StoreKind::Unset, true);
    }
    enum jl_memory_order fail_order = order;
    bool has_fail_order = op == StoreKind::Replace || op == StoreKind::SetOnce;
    if (has_fail_order) {
        const jl_cgval_t &ord = argv[op == StoreKind::Replace ? 5 : 4];
        emit_typecheck(ctx, ord, (jl_value_t*)jl_symbol_type, fname);
        if (!ord.constant)
            return false;
        fail_order = jl_get_atomic_order((jl_sym_t*)ord.constant, true, false);
    }
    if (order == jl_memory_order_invalid || fail_order == jl_memory_order_invalid || fail_order > order) {
        emit_atomic_error(ctx, "invalid atomic ordering");
        *ret = jl_cgval_t(); // unreachable
        return true;
    }

    jl_value_t *boundscheck = argv[nargs].constant;
    emit_typecheck(ctx, argv[nargs], (jl_value_t*)jl_bool_type, fname);
    const jl_datatype_layout_t *layout = ((jl_datatype_t*)mty_dt)->layout;
    bool isboxed = layout->flags.arrayelem_isboxed;
    bool isunion = layout->flags.arrayelem_isunion;
    bool isatomic = layout->flags.arrayelem_isatomic || layout->flags.arrayelem_islocked;
    bool needlock = layout->flags.arrayelem_islocked;
    size_t elsz = layout->size;
    size_t al = layout->alignment;
    if (al > JL_HEAP_ALIGNMENT)
        al = JL_HEAP_ALIGNMENT;
    if (isatomic == (order == jl_memory_order_notatomic)) {
        std::string msg(fname);
        msg += isatomic ? ": atomic memory cannot be written non-atomically"
                        : ": non-atomic memory cannot be written atomically";
        emit_atomic_error(ctx, msg.c_str());
        *ret = jl_cgval_t();
        return true;
    }
    else if (isatomic == (fail_order == jl_memory_order_notatomic)) {
        std::string msg(fname);
        msg += isatomic ? ": atomic memory cannot be accessed non-atomically"
                        : ": non-atomic memory cannot be accessed atomically";
        emit_atomic_error(ctx, msg.c_str());
        *ret = jl_cgval_t();
        return true;
    }
    Value *mem = emit_memoryref_mem(ctx, ref, layout);
    Value *mlen = nullptr; // only loaded when needed
    if (memoryref_bounds_check_enabled(ctx, boundscheck)) {
        mlen = emit_genericmemorylen(ctx, mem, ref.typ);
        BasicBlock *failBB, *endBB;
        failBB = BasicBlock::Create(ctx.builder.getContext(), "oob");
        endBB = BasicBlock::Create(ctx.builder.getContext(), "load");
        ctx.builder.CreateCondBr(ctx.builder.CreateIsNull(mlen), failBB, endBB);
        failBB->insertInto(ctx.f);
        ctx.builder.SetInsertPoint(failBB);
        ctx.builder.CreateCall(prepare_call(jlboundserror_func), { mark_callee_rooted(ctx, mem), ConstantInt::get(ctx.types().T_size, 1) });
        ctx.builder.CreateUnreachable();
        endBB->insertInto(ctx.f);
        ctx.builder.SetInsertPoint(endBB);
    }
    if (op == StoreKind::Unset) {
        // If there are no GC pointer slots to clear, unset is a no-op.
        // For boxed (reference) memory, layout->first_ptr is -1 since the layout
        // is just a pointer slot — but we still need to null the slot.
        if (!isboxed && (isunion || layout->first_ptr < 0)) {
            *ret = mark_julia_const(ctx, jl_nothing);
            return true;
        }
        Value *ptr = emit_memoryref_ptr(ctx, ref, layout);
        Value *lock = nullptr;
        if (needlock) {
            assert(!isboxed); // boxed slots are pointer-sized and never need a mutex
            lock = ptr;
            ptr = emit_ptrgep(ctx, ptr, LLT_ALIGN(sizeof(jl_mutex_t), JL_SMALL_BYTE_ALIGNMENT));
        }
        AtomicOrdering Order = (needlock || order <= jl_memory_order_notatomic)
                                ? AtomicOrdering::NotAtomic
                                : get_llvm_atomic_order(order);
        // Use Release ordering for boxed non-atomic stores so the GC sees a fully-formed pointer
        AtomicOrdering storeOrder = (Order == AtomicOrdering::NotAtomic && isboxed)
                                     ? AtomicOrdering::Release : Order;
        Type *elty = isboxed ? ctx.types().T_prjlvalue : julia_type_to_llvm(ctx, ety);
        // Atomic stores require an integer or pointer scalar type; cast aggregates to iN
        if (Order != AtomicOrdering::NotAtomic && !elty->isIntOrPtrTy()) {
            unsigned nb = jl_datatype_size(ety);
            unsigned nb2 = PowerOf2Ceil(nb);
            elty = Type::getIntNTy(ctx.builder.getContext(), 8 * nb2);
        }
        if (lock)
            emit_lockstate_value(ctx, lock, true);
        // Emit a barrier covering all reference slots in the element before clearing it.
        // Offsets are relative to `ptr`, which points past any element lock.
        Value *null_child = Constant::getNullValue(ctx.types().T_prjlvalue);
        if (isboxed) {
            emit_write_barrier(ctx, mem, ptr, null_child);
        }
        else {
            auto *dt = (jl_datatype_t*)ety;
            SmallVector<unsigned, 4> offsets;
            SmallVector<Value*, 4> children;
            for (size_t i = 0; i < dt->layout->npointers; i++) {
                offsets.push_back(jl_ptr_offset(dt, i) * ctx.types().sizeof_ptr);
                children.push_back(null_child);
            }
            emit_field_write_barrier(ctx, mem, ptr, children, offsets);
        }
        emit_aliased_store(ctx, Constant::getNullValue(elty), ptr, Align(al),
                           memorybuf_aliasinfo(ctx, layout),
                           ctx.noalias().aliasscope.current, storeOrder);
        if (lock)
            emit_lockstate_value(ctx, lock, false);
        *ret = mark_julia_const(ctx, jl_nothing);
        return true;
    }
    jl_cgval_t val = argv[has_cmp ? 3 : 2];

    if (op != StoreKind::Modify) {
        emit_typecheck(ctx, val, ety, fname);
        val = update_julia_type(ctx, val, ety);
        if (val.typ == jl_bottom_type)
            return true;
    }
    AtomicOrdering Order = (needlock || order <= jl_memory_order_notatomic)
                            ? AtomicOrdering::NotAtomic
                            : get_llvm_atomic_order(order);
    AtomicOrdering FailOrder = (needlock || fail_order <= jl_memory_order_notatomic)
                        ? AtomicOrdering::NotAtomic
                        : get_llvm_atomic_order(fail_order);
    Value *ptr = nullptr;
    bool fenced = false;
    Value *ptindex = nullptr;
    Value *lock = nullptr;
    Value *data_owner = nullptr;
    bool maybenull = true;
    jl_aliasinfo_t ai_ptindex;

    if (isunion) {
        assert(!isatomic && !needlock);
        Value *V = emit_memoryref_FCA(ctx, ref, layout);
        Value *idx0 = CreateSimplifiedExtractValue(ctx, V, 0);
        Value *mem = CreateSimplifiedExtractValue(ctx, V, 1);
        Value *data = emit_genericmemoryptr(ctx, mem, layout, AddressSpace::Loaded);
        Type *AT = ArrayType::get(IntegerType::get(ctx.builder.getContext(), 8 * al), (elsz + al - 1) / al);
        // compute tindex from val
        if (elsz == 0) {
            ptindex = data;
        }
        else {
            // isbits union selector bytes are stored after mem->length
            if (!mlen)
                mlen = emit_genericmemorylen(ctx, mem, ref.typ);
            ptindex = ctx.builder.CreateInBoundsGEP(AT, data, mlen);
            data = ctx.builder.CreateInBoundsGEP(AT, data, idx0);
        }
        ptindex = emit_ptrgep(ctx, ptindex, idx0);
        ptr = data;
        ai_ptindex = ctx.alias().memoryselbyte;
    }
    else {
        ptr = (layout->size == 0 ? nullptr : emit_memoryref_ptr(ctx, ref, layout));
        if (needlock) {
            assert(ptr);
            lock = ptr;
            // ptr += sizeof(lock);
            ptr = emit_ptrgep(ctx, ptr, LLT_ALIGN(sizeof(jl_mutex_t), JL_SMALL_BYTE_ALIGNMENT));
        }
        if (isboxed || layout->first_ptr >= 0) { // if elements are just bits, don't need a write barrier
            data_owner = emit_memoryref_mem(ctx, ref, layout);
            fenced = op != StoreKind::Set && !ref.known_typ;
        }
    }
    *ret = typed_store(ctx,
                ptr,
                val, cmp, ety,
                memorybuf_aliasinfo(ctx, layout),
                isunion ? nullptr : ctx.noalias().aliasscope.current,
                data_owner,
                isboxed,
                Order,
                FailOrder,
                al,
                lock,
                op,
                maybenull,
                modifyop,
                fname,
                nullptr,
                nullptr,
                ptindex,
                ai_ptindex,
                fenced);
    return true;
}

static jl_llvm_functions_t
    emit_function(
        jl_codegen_output_t &out,
        jl_method_instance_t *lam,
        jl_code_info_t *src,
        jl_value_t *abi,
        jl_value_t *jlrettype,
        jl_code_instance_t *codeinst = nullptr) JL_CANSAFEPOINT;

static void emit_hasnofield_error_ifnot(jl_codectx_t &ctx, Value *ok, jl_datatype_t *type, jl_cgval_t name) JL_CANSAFEPOINT;

static bool emit_builtin_call(jl_codectx_t &ctx, jl_cgval_t *ret, jl_value_t *f,
                              ArrayRef<jl_cgval_t> argv, size_t nargs, jl_value_t *rt,
                              jl_expr_t *ex, bool is_promotable) JL_CANSAFEPOINT
// returns true if the call has been handled
{
    ++EmittedBuiltinCalls;
    if (f == BUILTIN(is) && nargs == 2) {
        // emit comparison test
        Value *ans = emit_f_is(ctx, argv[1], argv[2]);
        *ret = mark_julia_type(ctx, ans, false, jl_bool_type);
        return true;
    }

    else if (f == BUILTIN(ifelse) && nargs == 3) {
        *ret = emit_ifelse(ctx, argv[1], argv[2], argv[3], rt);
        return true;
    }

    else if (f == BUILTIN(typeof) && nargs == 1) {
        const jl_cgval_t &p = argv[1];
        if (p.constant)
            *ret = mark_julia_const(ctx, jl_typeof(p.constant));
        else if (jl_is_concrete_type(p.typ))
            *ret = mark_julia_const(ctx, p.typ);
        else
            *ret = mark_julia_type(ctx, emit_typeof(ctx, p, false, false), true, jl_datatype_type);
        return true;
    }

    else if (f == BUILTIN(typeassert) && nargs == 2) {
        const jl_cgval_t &arg = argv[1];
        const jl_cgval_t &ty = argv[2];
        if (jl_is_some_Type(ty.typ) && !jl_has_free_typevars(ty.typ)) {
            jl_value_t *tp0 = jl_some_Type_T(ty.typ);
            emit_typecheck(ctx, arg, tp0, "typeassert");
            *ret = update_julia_type(ctx, arg, tp0);
            return true;
        }
        if (jl_subtype(ty.typ, (jl_value_t*)jl_type_type)) {
            Value *rt_arg = boxed(ctx, arg);
            Value *rt_ty = boxed(ctx, ty);
            ctx.builder.CreateCall(prepare_call(jltypeassert_func), {rt_arg, rt_ty});
            *ret = arg;
            return true;
        }
    }

    else if (f == BUILTIN(isa) && nargs == 2) {
        const jl_cgval_t &arg = argv[1];
        const jl_cgval_t &ty = argv[2];
        if (jl_is_some_Type(ty.typ) && !jl_has_free_typevars(ty.typ)) {
            jl_value_t *tp0 = jl_some_Type_T(ty.typ);
            Value *isa_result = emit_isa(ctx, arg, tp0, Twine()).first;
            *ret = mark_julia_type(ctx, isa_result, false, jl_bool_type);
            return true;
        }
    }

    else if (f == BUILTIN(issubtype) && nargs == 2) {
        const jl_cgval_t &ta = argv[1];
        const jl_cgval_t &tb = argv[2];
        if (jl_is_some_Type(ta.typ) && !jl_has_free_typevars(ta.typ) &&
            jl_is_some_Type(tb.typ) && !jl_has_free_typevars(tb.typ)) {
            int issub = jl_subtype(jl_some_Type_T(ta.typ), jl_some_Type_T(tb.typ));
            *ret = mark_julia_type(ctx, ConstantInt::get(getInt8Ty(ctx.builder.getContext()), issub), false, jl_bool_type);
            return true;
        }
    }

    else if (f == BUILTIN(_apply_iterate) && nargs >= 3) {
        auto is_va = [&](const jl_cgval_t &arg) {
            if (ctx.vaSlot > 0 && ctx.argArray)
                if (LoadInst *load = dyn_cast_or_null<LoadInst>(arg.V))
                    return load->getPointerOperand() == ctx.slots[ctx.vaSlot].boxroot;
            return false;
        };
        bool all_spans = true;
        for (size_t i = 3; i <= nargs; i++)
            all_spans &= is_va(argv[i]) || argv[i].typ == (jl_value_t*)jl_simplevector_type;
        if (all_spans) {
            size_t nspans = nargs - 2;
            SmallVector<Value*, 4> data(nspans), lens(nspans), roots;
            for (size_t i = 0; i < nspans; i++) {
                const jl_cgval_t &arg = argv[i + 3];
                if (is_va(arg)) {
                    data[i] = emit_ptrgep(ctx, ctx.argArray, ctx.nReqArgs * sizeof(jl_value_t*));
                    lens[i] = emit_n_varargs(ctx);
                }
                else {
                    Value *svec_val = boxed(ctx, arg);
                    data[i] = emit_ptrgep(ctx, emit_pointer_from_objref(ctx, svec_val), ctx.types().sizeof_ptr);
                    lens[i] = ctx.builder.CreateAlignedLoad(ctx.types().T_size, decay_derived(ctx, svec_val), Align(ctx.types().sizeof_ptr));
                    roots.push_back(svec_val);
                }
            }
            Value *theF = boxed(ctx, argv[2]);
            SmallVector<OperandBundleDef, 1> bundles;
            if (!roots.empty())
                bundles.emplace_back("jl_roots", roots);
            Value *r;
            if (nspans == 1) {
                Value *len = lens[0];
#ifdef _P64
                len = ctx.builder.CreateTrunc(len, getInt32Ty(ctx.builder.getContext()));
#endif
                r = ctx.builder.CreateCall(prepare_call(jlapplygeneric_func), { theF, data[0], len }, bundles);
            }
            else {
                SmallVector<Value*, 8> args{theF, ConstantInt::get(ctx.types().T_size, nspans)};
                for (size_t i = 0; i < nspans; i++) {
                    args.push_back(data[i]);
                    args.push_back(lens[i]);
                }
                CallInst *call = ctx.builder.CreateCall(prepare_call(jlapplygenericspans_func), args, bundles);
                LLVMContext &C = ctx.builder.getContext();
                for (size_t i = 0; i < nspans; i++)
                    call->setAttributes(call->getAttributes().addParamAttributes(C, 2 + 2 * i,
                        AttrBuilder(C, Attributes(C, {Attribute::NoAlias, Attribute::ReadOnly, Attribute::NoUndef}, {NoCaptureAttr(C)}))));
                r = call;
            }
            *ret = mark_julia_type(ctx, r, true, jl_any_type);
            return true;
        }
    }

    else if ((f == BUILTIN(invokelatest) && nargs >= 1) ||
             (f == BUILTIN(invoke_in_world) && nargs >= 2 &&
              argv[1].typ == (jl_value_t*)jl_ulong_type)) {
        // Equivalent to jl_f_invokelatest / jl_f_invoke_in_world, but emitted
        // inline so that the call through the builtin fptr is avoided and the
        // world argument (if any) does not need to be boxed:
        //   size_t last_age = ct->world_age;
        //   if (!ct->ptls->in_pure_callback) {
        //       size_t world_counter = jl_atomic_load_acquire(&jl_world_counter);
        //       // invokelatest has no world argument and always uses world_counter
        //       ct->world_age = world < world_counter ? world : world_counter;
        //   }
        //   ret = jl_apply_generic(args[i], &args[i+1], nargs - i - 1);
        //   ct->world_age = last_age;
        // If the applied call throws, the world age is restored by
        // jl_eh_restore_state at the enclosing catch, as for the builtins.
        size_t fidx = (f == BUILTIN(invoke_in_world)) ? 2 : 1; // index of the applied function in argv
        Instruction *last_age = emit_tls_world_age_load(ctx);
        last_age->setName("last_age");
        LoadInst *in_pure_callback = emit_in_pure_callback_load(ctx);
        Value *not_pure = ctx.builder.CreateICmpEQ(in_pure_callback,
                ConstantInt::get(in_pure_callback->getType(), 0));
        LoadInst *world_counter = emit_world_counter_load(ctx);
        Value *target_world = world_counter;
        if (f == BUILTIN(invoke_in_world)) {
            Value *world = emit_unbox(ctx, ctx.types().T_size, argv[1]);
            target_world = ctx.builder.CreateSelect(
                ctx.builder.CreateICmpULT(world, world_counter), world, world_counter);
        }
        Value *new_age = ctx.builder.CreateSelect(not_pure, target_world, last_age);
        emit_tls_world_age_store(ctx, new_age);
        Value *r = emit_jlcall(ctx, jlapplygeneric_func, nullptr, argv.drop_front(fidx), nargs - fidx + 1, julia_call);
        emit_tls_world_age_store(ctx, last_age);
        *ret = mark_julia_type(ctx, r, true, rt);
        return true;
    }

    else if (f == BUILTIN(tuple)) {
        if (nargs == 0) {
            *ret = ghostValue(ctx, jl_emptytuple_type);
            return true;
        }
        if (jl_is_tuple_type(rt) && jl_is_concrete_type(rt) && nargs == jl_datatype_nfields(rt)) {
            *ret = emit_new_struct(ctx, rt, nargs, argv.drop_front(), is_promotable);
            return true;
        }
    }

    else if (f == BUILTIN(svec)) {
        if (nargs == 0) {
            *ret = mark_julia_const(ctx, (jl_value_t*)jl_emptysvec);
            return true;
        }
        // Svec layout: [length] [ptr0] [ptr1] ... [ptr_n-1]
        // Use zeroinit_region to zero the pointer array - this must happen before
        // any safepoint (e.g., boxed() below) to prevent GC from seeing uninitialized pointers
        AllocZeroinitRegion zeroinit(sizeof(jl_svec_t), ctx.types().sizeof_ptr * nargs);
        Value *svec = emit_allocobj(ctx, ctx.types().sizeof_ptr * (nargs + 1),
                                    ctx.builder.CreateIntToPtr(emit_tagfrom(ctx, jl_simplevector_type), ctx.types().T_pjlvalue),
                                    true, julia_alignment((jl_value_t*)jl_simplevector_type),
                                    {}, zeroinit);
        Value *svec_derived = decay_derived(ctx, svec);
        ctx.builder.CreateAlignedStore(ConstantInt::get(ctx.types().T_size, nargs), svec_derived, Align(ctx.types().sizeof_ptr));
        for (size_t i = 0; i < nargs; i++) {
            Value *elem = boxed(ctx, argv[i + 1]);
            Value *elem_ptr = emit_ptrgep(ctx, svec_derived, ctx.types().sizeof_ptr * (i + 1));
            emit_write_barrier(ctx, svec, elem_ptr, elem);
            auto *store = ctx.builder.CreateAlignedStore(elem, elem_ptr, Align(ctx.types().sizeof_ptr));
            store->setOrdering(AtomicOrdering::Release);
        }
        *ret = mark_julia_type(ctx, svec, true, jl_simplevector_type);
        return true;
    }

    else if (f == BUILTIN(throw) && nargs == 1) {
        Value *arg1 = boxed(ctx, argv[1]);
        raise_exception(ctx, arg1);
        *ret = jl_cgval_t();
        return true;
    }

    else if (f == BUILTIN(memorynew) && (nargs == 2)) {
        const jl_cgval_t &memty = argv[1];
        if (!memty.constant)
            return false;
        jl_datatype_t *typ = (jl_datatype_t*) memty.constant;
        if (!jl_is_concrete_type((jl_value_t*)typ) || !jl_is_genericmemory_type(typ))
            return false;
        jl_genericmemory_t *inst = (jl_genericmemory_t*)((jl_datatype_t*)typ)->instance;
        if (inst == NULL)
            return false;
        if (argv[2].constant) {
            if (!jl_is_long(argv[2].constant))
                return false;
            // Cast to a unsigned size and let `emit_const_len_memorynew`
            // make sure that `nel` fits in a positive signed integer.
            size_t nel = (size_t)jl_unbox_long(argv[2].constant);
            *ret = emit_const_len_memorynew(ctx, typ, nel, inst);
        }
        else {
            *ret = emit_memorynew(ctx, typ, argv[2], inst);
        }
        return true;
    }

    else if (f == BUILTIN(memoryrefnew) && nargs == 1) {
        const jl_cgval_t &mem = argv[1];
        jl_datatype_t *mty_dt = (jl_datatype_t*)jl_unwrap_unionall(mem.typ);
        if (jl_is_genericmemory_type(mty_dt) && jl_is_concrete_type((jl_value_t*)mty_dt)) {
            jl_value_t *typ = jl_apply_type((jl_value_t*)jl_genericmemoryref_type, jl_svec_data(mty_dt->parameters), jl_svec_len(mty_dt->parameters));
            const jl_datatype_layout_t *layout = mty_dt->layout;
            *ret = _emit_memoryref(ctx, mem, layout, typ);
            return true;
        }
    }

    else if (f == BUILTIN(memoryrefnew) && (nargs == 2 || nargs == 3)) {
        const jl_cgval_t &ref = argv[1];
        jl_datatype_t *mty_dt = (jl_datatype_t*)jl_unwrap_unionall(ref.typ);
        if (jl_is_genericmemoryref_type(mty_dt) && jl_is_concrete_type((jl_value_t*)mty_dt)) {
            mty_dt = (jl_datatype_t*)jl_field_type_concrete(mty_dt, 1);
            const jl_datatype_layout_t *layout = mty_dt->layout;
            jl_value_t *boundscheck = nargs == 3 ? argv[3].constant : nullptr;
            if (nargs == 3)
                emit_typecheck(ctx, argv[3], (jl_value_t*)jl_bool_type, "memoryrefnew");
            *ret = emit_memoryref(ctx, ref, argv[2], boundscheck, layout);
            return true;
        }
        if (jl_is_genericmemory_type(mty_dt) && jl_is_concrete_type((jl_value_t*)mty_dt)) {
            const jl_datatype_layout_t *layout = mty_dt->layout;
            jl_value_t *boundscheck = nargs == 3 ? argv[3].constant : nullptr;
            if (nargs == 3)
                emit_typecheck(ctx, argv[3], (jl_value_t*)jl_bool_type, "memoryrefnew");
            jl_value_t *typ = jl_apply_type((jl_value_t*)jl_genericmemoryref_type, jl_svec_data(mty_dt->parameters), jl_svec_len(mty_dt->parameters));
            *ret = emit_memoryref_direct(ctx, ref, argv[2], typ, boundscheck, layout);
            return true;
        }
    }

    else if (f == BUILTIN(memoryrefoffset) && nargs == 1) {
        const jl_cgval_t &ref = argv[1];
        jl_value_t *mty_dt = jl_unwrap_unionall(ref.typ);
        if (jl_is_genericmemoryref_type(mty_dt) && jl_is_concrete_type(mty_dt)) {
            mty_dt = jl_field_type_concrete((jl_datatype_t*)mty_dt, 1);
            const jl_datatype_layout_t *layout = ((jl_datatype_t*)mty_dt)->layout;
            *ret = emit_memoryref_offset(ctx, ref, layout);
            return true;
        }
    }

    else if ((f == BUILTIN(unsafe_memoryrefload) || f == BUILTIN(unsafe_memoryrefstore)) && nargs == 4) {
        const jl_cgval_t &ref = argv[1];
        jl_value_t *rty = jl_unwrap_unionall(ref.typ);
        if (!jl_is_genericmemoryref_type(rty) || !jl_is_concrete_type(rty) ||
            jl_tparam0(rty) != (jl_value_t*)jl_not_atomic_sym || !jl_isbits(jl_tparam1(rty)))
            return false;
        jl_value_t *addrspace = jl_tparam2(rty);
        if (!jl_is_addrspacecore(addrspace) || jl_unbox_uint8(addrspace) != 0)
            return false;
        jl_datatype_t *mty = (jl_datatype_t*)jl_field_type_concrete((jl_datatype_t*)rty, 1);
        const jl_datatype_layout_t *layout = mty->layout;
        if (layout->size == 0)
            return false;
        bool isget = f == BUILTIN(unsafe_memoryrefload);
        jl_value_t *ety = isget ? argv[2].constant : argv[2].typ;
        if (!ety || !jl_isbits(ety))
            return false;
        emit_typecheck(ctx, argv[3], (jl_value_t*)jl_long_type,
                       isget ? "unsafe_memoryrefload" : "unsafe_memoryrefstore!");
        emit_typecheck(ctx, argv[4], (jl_value_t*)jl_bool_type,
                       isget ? "unsafe_memoryrefload" : "unsafe_memoryrefstore!");
        Value *offset = emit_unbox(ctx, ctx.types().T_size, argv[3]);
        Value *ptr = emit_memoryref_ptr(ctx, ref, layout);
        if (memoryref_bounds_check_enabled(ctx, argv[4].constant)) {
            Value *mem = emit_memoryref_mem(ctx, ref, layout);
            Value *base = emit_genericmemoryptr(ctx, mem, layout, 0);
            Value *data = CreateSimplifiedExtractValue(ctx, emit_memoryref_FCA(ctx, ref, layout), 0);
            Value *pos = ctx.builder.CreateSub(ctx.builder.CreatePtrToInt(data, ctx.types().T_size),
                                              ctx.builder.CreatePtrToInt(base, ctx.types().T_size));
            Value *len = ctx.builder.CreateNUWMul(emit_genericmemorylen(ctx, mem, ref.typ),
                                                ConstantInt::get(ctx.types().T_size, layout->size));
            Value *size = ConstantInt::get(ctx.types().T_size, jl_datatype_size(ety));
            Value *start = ctx.builder.CreateAdd(pos, offset);
            Value *valid = ctx.builder.CreateAnd(ctx.builder.CreateICmpULE(pos, len),
                ctx.builder.CreateAnd(ctx.builder.CreateICmpULE(size, len),
                                      ctx.builder.CreateICmpULE(start, ctx.builder.CreateSub(len, size))));
            BasicBlock *failBB = BasicBlock::Create(ctx.builder.getContext(), "oob", ctx.f);
            BasicBlock *endBB = BasicBlock::Create(ctx.builder.getContext(), "byteaccess", ctx.f);
            ctx.builder.CreateCondBr(valid, endBB, failBB);
            ctx.builder.SetInsertPoint(failBB);
            ctx.builder.CreateCall(prepare_call(jlboundserror_func),
                { mark_callee_rooted(ctx, boxed(ctx, ref)), offset });
            ctx.builder.CreateUnreachable();
            ctx.builder.SetInsertPoint(endBB);
        }
        ptr = ctx.builder.CreateInBoundsGEP(getInt8Ty(ctx.builder.getContext()), ptr, offset);
        if (isget) {
            *ret = typed_load(ctx, ptr, nullptr, ety, memorybuf_aliasinfo(ctx, layout), nullptr,
                              false, AtomicOrdering::NotAtomic, false, 1);
        }
        else {
            *ret = typed_store(ctx, ptr, argv[2], jl_cgval_t(), ety, memorybuf_aliasinfo(ctx, layout),
                               nullptr, nullptr, false, AtomicOrdering::NotAtomic, AtomicOrdering::NotAtomic,
                               1, nullptr, StoreKind::Set, false, nullptr, "unsafe_memoryrefstore!", nullptr, nullptr);
        }
        return true;
    }

    else if ((f == BUILTIN(memoryrefget) || f == BUILTIN(const_memoryrefget)) && nargs == 3) {
        // only const_memoryrefget loads may carry the current aliasscope (see Base.Experimental.Const)
        bool isconstload = f == BUILTIN(const_memoryrefget);
        const jl_cgval_t &ref = argv[1];
        jl_value_t *mty_dt = jl_unwrap_unionall(ref.typ);
        if (jl_is_genericmemoryref_type(mty_dt) && jl_is_concrete_type(mty_dt)) {
            jl_value_t *kind = jl_tparam0(mty_dt);
            jl_value_t *ety = jl_tparam1(mty_dt);
            jl_value_t *addrspace = jl_tparam2(mty_dt); (void)addrspace; // TODO
            mty_dt = jl_field_type_concrete((jl_datatype_t*)mty_dt, 1);
            if (kind != (jl_value_t*)jl_not_atomic_sym && kind != (jl_value_t*)jl_atomic_sym)
                return false;
            enum jl_memory_order order = jl_memory_order_unspecified;
            const std::string fname = "memoryrefget";
            {
                const jl_cgval_t &ord = argv[2];
                emit_typecheck(ctx, ord, (jl_value_t*)jl_symbol_type, fname);
                if (!ord.constant)
                    return false;
                order = jl_get_atomic_order((jl_sym_t*)ord.constant, true, false);
            }
            if (order == jl_memory_order_invalid) {
                emit_atomic_error(ctx, "invalid atomic ordering");
                *ret = jl_cgval_t(); // unreachable
                return true;
            }
            bool isatomic = kind == (jl_value_t*)jl_atomic_sym;
            if (!isatomic && order != jl_memory_order_notatomic && order != jl_memory_order_unspecified) {
                emit_atomic_error(ctx, "memoryrefget: non-atomic memory cannot be accessed atomically");
                *ret = jl_cgval_t(); // unreachable
                return true;
            }
            if (isatomic && order == jl_memory_order_notatomic) {
                emit_atomic_error(ctx, "memoryrefget: atomic memory cannot be accessed non-atomically");
                *ret = jl_cgval_t(); // unreachable
                return true;
            }
            if (order == jl_memory_order_unspecified) {
                order = isatomic ? jl_memory_order_unordered : jl_memory_order_notatomic;
            }
            jl_value_t *boundscheck = argv[3].constant;
            emit_typecheck(ctx, argv[3], (jl_value_t*)jl_bool_type, "memoryrefget");
            const jl_datatype_layout_t *layout = ((jl_datatype_t*)mty_dt)->layout;
            Value *mlen = nullptr; // only loaded when needed
            if (memoryref_bounds_check_enabled(ctx, boundscheck)) {
                Value *mem = emit_memoryref_mem(ctx, ref, layout);
                mlen = emit_genericmemorylen(ctx, mem, ref.typ);
                BasicBlock *failBB, *endBB;
                failBB = BasicBlock::Create(ctx.builder.getContext(), "oob");
                endBB = BasicBlock::Create(ctx.builder.getContext(), "load");
                ctx.builder.CreateCondBr(ctx.builder.CreateIsNull(mlen), failBB, endBB);
                failBB->insertInto(ctx.f);
                ctx.builder.SetInsertPoint(failBB);
                ctx.builder.CreateCall(prepare_call(jlboundserror_func), { mark_callee_rooted(ctx, mem), ConstantInt::get(ctx.types().T_size, 1) });
                ctx.builder.CreateUnreachable();
                endBB->insertInto(ctx.f);
                ctx.builder.SetInsertPoint(endBB);
            }
            bool isboxed = layout->flags.arrayelem_isboxed;
            bool isunion = layout->flags.arrayelem_isunion;
            size_t elsz = layout->size;
            size_t al = layout->alignment;
            if (al > JL_HEAP_ALIGNMENT)
                al = JL_HEAP_ALIGNMENT;
            bool needlock = layout->flags.arrayelem_islocked;
            AtomicOrdering Order = (needlock || order <= jl_memory_order_notatomic)
                                    ? (isboxed ? AtomicOrdering::Unordered : AtomicOrdering::NotAtomic)
                                    : get_llvm_atomic_order(order);
            bool maybenull = true;
            if (!isboxed && !isunion && elsz == 0) {
                assert(jl_is_datatype_singleton((jl_datatype_t*)normalize_typeofbottom_layout_alias(ety)));
                *ret = ghostValue(ctx, ety);
                if (isStrongerThanMonotonic(Order))
                    ctx.builder.CreateFence(Order);
            }
            else if (isunion) {
                assert(!isatomic && !needlock);
                Value *V = emit_memoryref_FCA(ctx, ref, layout);
                Value *idx0 = CreateSimplifiedExtractValue(ctx, V, 0);
                Value *mem = CreateSimplifiedExtractValue(ctx, V, 1);
                Value *data = emit_genericmemoryptr(ctx, mem, layout, AddressSpace::Loaded);
                Value *ptindex;
                if (elsz == 0) {
                    ptindex = data;
                }
                else {
                    Type *AT = ArrayType::get(IntegerType::get(ctx.builder.getContext(), 8 * al), (elsz + al - 1) / al);
                    // isbits union selector bytes are stored after mem->length bytes
                    if (!mlen)
                        mlen = emit_genericmemorylen(ctx, mem, ref.typ);
                    ptindex = ctx.builder.CreateInBoundsGEP(AT, data, mlen);
                    data = ctx.builder.CreateInBoundsGEP(AT, data, idx0);
                }
                ptindex = emit_ptrgep(ctx, ptindex, idx0);
                *ret = typed_load(ctx, data, NULL, ety, memorybuf_aliasinfo(ctx, layout), nullptr, false,
                        AtomicOrdering::NotAtomic, false, 0, nullptr, ptindex, ctx.alias().memoryselbyte);
            }
            else {
                Value *ptr = (layout->size == 0 ? nullptr : emit_memoryref_ptr(ctx, ref, layout));
                bool fenced = !ref.known_typ && (isboxed || layout->first_ptr >= 0);
                Value *lock = nullptr;
                if (needlock) {
                    assert(ptr);
                    lock = ptr;
                    // ptr += sizeof(lock);
                    ptr = emit_ptrgep(ctx, ptr, LLT_ALIGN(sizeof(jl_mutex_t), JL_SMALL_BYTE_ALIGNMENT));
                    emit_lockstate_value(ctx, lock, true);
                }
                *ret = typed_load(ctx, ptr, nullptr, ety,
                        memorybuf_aliasinfo(ctx, layout),
                        isconstload ? ctx.noalias().aliasscope.current : nullptr,
                        isboxed, Order, maybenull, al, nullptr, nullptr, jl_aliasinfo_t(), fenced);
                if (needlock) {
                    emit_lockstate_value(ctx, lock, false);
                }
            }
            return true;
        }
    }

    else if ((f == BUILTIN(memoryrefunset) && nargs == 3) ||
             (f == BUILTIN(memoryrefset) && nargs == 4) ||
             (f == BUILTIN(memoryrefswap) && nargs == 4) ||
             (f == BUILTIN(memoryrefreplace) && nargs == 6) ||
             (f == BUILTIN(memoryrefmodify) && nargs == 5) ||
             (f == BUILTIN(memoryrefsetonce) && nargs == 5)) {
        return emit_f_opmemory(ctx, ret, f, argv, nargs, nullptr);
    }

    else if (f == BUILTIN(memoryref_isassigned) && nargs == 3) {
        const jl_cgval_t &ref = argv[1];
        jl_value_t *mty_dt = jl_unwrap_unionall(ref.typ);
        if (jl_is_genericmemoryref_type(mty_dt) && jl_is_concrete_type(mty_dt)) {
            jl_value_t *kind = jl_tparam0(mty_dt);
            mty_dt = jl_field_type_concrete((jl_datatype_t*)mty_dt, 1);
            if (kind != (jl_value_t*)jl_not_atomic_sym && kind != (jl_value_t*)jl_atomic_sym)
                return false;
            enum jl_memory_order order = jl_memory_order_unspecified;
            const std::string fname = "memoryref_isassigned";
            {
                const jl_cgval_t &ord = argv[2];
                emit_typecheck(ctx, ord, (jl_value_t*)jl_symbol_type, fname);
                if (!ord.constant)
                    return false;
                order = jl_get_atomic_order((jl_sym_t*)ord.constant, true, false);
            }
            if (order == jl_memory_order_invalid) {
                emit_atomic_error(ctx, "invalid atomic ordering");
                *ret = jl_cgval_t(); // unreachable
                return true;
            }
            const jl_datatype_layout_t *layout = ((jl_datatype_t*)mty_dt)->layout;
            bool isatomic = layout->flags.arrayelem_isatomic || layout->flags.arrayelem_islocked;
            if (!isatomic && order != jl_memory_order_notatomic && order != jl_memory_order_unspecified) {
                emit_atomic_error(ctx, "memoryref_isassigned: non-atomic memory cannot be accessed atomically");
                *ret = jl_cgval_t(); // unreachable
                return true;
            }
            if (isatomic && order == jl_memory_order_notatomic) {
                emit_atomic_error(ctx, "memoryref_isassigned: atomic memory cannot be accessed non-atomically");
                *ret = jl_cgval_t(); // unreachable
                return true;
            }
            if (order == jl_memory_order_unspecified) {
                order = isatomic ? jl_memory_order_unordered : jl_memory_order_notatomic;
            }
            jl_value_t *boundscheck = argv[3].constant;
            emit_typecheck(ctx, argv[3], (jl_value_t*)jl_bool_type, fname);
            Value *oob = nullptr;
            if (memoryref_bounds_check_enabled(ctx, boundscheck)) {
                Value *mem = emit_memoryref_mem(ctx, ref, layout);
                oob = ctx.builder.CreateIsNull(emit_genericmemorylen(ctx, mem, ref.typ));
            }
            bool isboxed = layout->flags.arrayelem_isboxed;
            if (isboxed || layout->first_ptr >= 0) {
                bool needlock = layout->flags.arrayelem_islocked;
                AtomicOrdering Order = (needlock || order <= jl_memory_order_notatomic)
                                        ? (isboxed ? AtomicOrdering::Unordered : AtomicOrdering::NotAtomic)
                                        : get_llvm_atomic_order(order);
                PHINode *result = nullptr;
                if (oob) {
                    BasicBlock *passBB, *endBB, *fromBB;
                    passBB = BasicBlock::Create(ctx.builder.getContext(), "load");
                    endBB = BasicBlock::Create(ctx.builder.getContext(), "oob");

                    passBB->insertInto(ctx.f);
                    endBB->insertInto(ctx.f);
                    fromBB = ctx.builder.CreateCondBr(oob, endBB, passBB)->getParent();
                    ctx.builder.SetInsertPoint(endBB);
                    result = ctx.builder.CreatePHI(getInt1Ty(ctx.builder.getContext()), 2);
                    result->addIncoming(ConstantInt::get(result->getType(), 0), fromBB);
                    setName(ctx.emission_context, result, "arraysize");
                    ctx.builder.SetInsertPoint(passBB);
                }
                Value *elem = emit_memoryref_ptr(ctx, ref, layout);
                if (!isboxed)
                    elem = emit_ptrgep(ctx, elem, layout->first_ptr * sizeof(void*));
                else if (needlock)
                    // n.b. no actual lock acquire needed, as the check itself only needs to load a single pointer and check for null
                    // elem += sizeof(lock);
                    elem = emit_ptrgep(ctx, elem, LLT_ALIGN(sizeof(jl_mutex_t), JL_SMALL_BYTE_ALIGNMENT));
                if (!ref.known_typ)
                    elem = emit_objref_slot(ctx, elem);
                // emit this using the same type as BUILTIN(memoryrefget)
                // so that LLVM may be able to load-load forward them and fold the result
                jl_aliasinfo_t ai = memorybuf_aliasinfo(ctx, layout);
                LoadInst *fldv = ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue, elem, ctx.types().alignof_ptr);
                fldv->setOrdering(Order);
                ai.decorateInst(mark_load_noundef(fldv));
                Value *isdef = ctx.builder.CreateIsNotNull(fldv);
                setName(ctx.emission_context, isdef, fname);
                if (oob) {
                    assert(result);
                    result->addIncoming(isdef, ctx.builder.CreateBr(result->getParent())->getParent());
                    ctx.builder.SetInsertPoint(result->getParent());
                    isdef = result;
                }
                *ret = mark_julia_type(ctx, isdef, false, jl_bool_type);
            }
            else if (oob) {
                Value *isdef = ctx.builder.CreateNot(oob);
                *ret = mark_julia_type(ctx, isdef, false, jl_bool_type);
            }
            else {
                *ret = mark_julia_const(ctx, jl_true);
            }
            return true;
        }
    }


    else if (f == BUILTIN(getfield) && (nargs == 2 || nargs == 3 || nargs == 4)) {
        const jl_cgval_t &obj = argv[1];
        const jl_cgval_t &fld = argv[2];
        enum jl_memory_order order = jl_memory_order_unspecified;
        jl_value_t *boundscheck = jl_true;

        if (nargs == 4) {
            const jl_cgval_t &ord = argv[3];
            const jl_cgval_t &inb = argv[4];
            emit_typecheck(ctx, ord, (jl_value_t*)jl_symbol_type, "getfield");
            emit_typecheck(ctx, inb, (jl_value_t*)jl_bool_type, "getfield");
            if (!ord.constant)
                return false;
            order = jl_get_atomic_order((jl_sym_t*)ord.constant, true, false);
            if (inb.constant == jl_false)
                boundscheck = jl_false;
        }
        else if (nargs == 3) {
            const jl_cgval_t &arg3 = argv[3];
            if (arg3.constant && jl_is_symbol(arg3.constant))
                order = jl_get_atomic_order((jl_sym_t*)arg3.constant, true, false);
            else if (arg3.constant == jl_false)
                boundscheck = jl_false;
            else if (arg3.typ != (jl_value_t*)jl_bool_type)
                return false;
        }
        if (order == jl_memory_order_invalid) {
            emit_atomic_error(ctx, "invalid atomic ordering");
            *ret = jl_cgval_t(); // unreachable
            return true;
        }

        jl_datatype_t *utt = (jl_datatype_t*)jl_unwrap_unionall(obj.typ);
        // requires an egality-pinned type value: an `==`-only `Type{X}` element
        // admits reps whose representation differs from `typeof(X)` (#61323)
        if (is_uniquerep_Type((jl_value_t*)utt) && jl_is_concrete_type(jl_some_Type_T((jl_value_t*)utt)))
            utt = (jl_datatype_t*)jl_typeof(jl_some_Type_T((jl_value_t*)utt));

        if (fld.constant && jl_is_symbol(fld.constant)) {
            jl_sym_t *name = (jl_sym_t*)fld.constant;
            if (obj.constant && jl_is_module(obj.constant)) {
                *ret = emit_globalref(ctx, (jl_module_t*)obj.constant, name, order == jl_memory_order_unspecified ? AtomicOrdering::Unordered : get_llvm_atomic_order(order));
                return true;
            }

            if (jl_is_datatype(utt) && jl_struct_try_layout(utt)) {
                ssize_t idx = jl_field_index(utt, name, 0);
                if (idx != -1 && !jl_has_free_typevars(jl_field_type(utt, idx))) {
                    *ret = emit_getfield_knownidx(ctx, obj, idx, utt, order);
                    return true;
                }
            }
        }
        else if (fld.typ == (jl_value_t*)jl_long_type) {
            if (ctx.vaSlot > 0 && (order == jl_memory_order_notatomic || order == jl_memory_order_unspecified)) {
                // optimize VA tuple
                if (LoadInst *load = dyn_cast_or_null<LoadInst>(obj.V)) {
                    if (load->getPointerOperand() == ctx.slots[ctx.vaSlot].boxroot && ctx.argArray) {
                        Value *valen = emit_n_varargs(ctx);
                        jl_cgval_t va_ary( // fake instantiation of a cgval, in order to call emit_bounds_check (it only checks the `.V` field)
                                emit_ptrgep(ctx, ctx.argArray, ctx.nReqArgs * sizeof(jl_value_t*)),
                                NULL, NULL);
                        Value *idx = emit_unbox(ctx, ctx.types().T_size, fld);
                        idx = emit_bounds_check(ctx, va_ary, NULL, idx, valen, boundscheck);
                        idx = ctx.builder.CreateAdd(idx, ConstantInt::get(ctx.types().T_size, ctx.nReqArgs));
                        Instruction *v = ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue, ctx.builder.CreateInBoundsGEP(ctx.types().T_prjlvalue, ctx.argArray, idx), Align(sizeof(void*)));
                        setName(ctx.emission_context, v, "getfield");
                        // if we know the result type of this load, we will mark that information here too
                        jl_aliasinfo_t ai = ctx.alias().value;
                        ai.decorateInst(maybe_mark_load_dereferenceable(v, false, rt));
                        *ret = mark_julia_type(ctx, v, /*boxed*/ true, rt);
                        return true;
                    }
                }
            }

            if (jl_is_datatype(utt)) {
                if (jl_struct_try_layout(utt)) {
                    size_t nfields = jl_datatype_nfields(utt);
                    // integer index
                    size_t idx;
                    if (fld.constant && (idx = jl_unbox_long(fld.constant) - 1) < nfields) {
                        if (!jl_has_free_typevars(jl_field_type(utt, idx))) {
                            // known index
                            *ret = emit_getfield_knownidx(ctx, obj, idx, utt, order);
                            return true;
                        }
                    }
                    else {
                        // unknown index
                        Value *vidx = emit_unbox(ctx, ctx.types().T_size, fld);
                        if (emit_getfield_unknownidx(ctx, ret, obj, vidx, utt, boundscheck, order)) {
                            return true;
                        }
                    }
                }
                Value *vidx = emit_unbox(ctx, ctx.types().T_size, fld);
                if (jl_is_tuple_type(utt) && is_tupletype_homogeneous(utt->parameters, true)) {
                    // For tuples, we can emit code even if we don't know the exact
                    // type (e.g. because we don't know the length). This is possible
                    // as long as we know that all elements are of the same (leaf) type.
                    if (order != jl_memory_order_notatomic && order != jl_memory_order_unspecified)
                        return false; // the builtin throws the error for the order, but a BoundsError first
                    jl_cgval_t ptrobj = obj.isboxed ? obj : value_to_pointer(ctx, obj);
                    // Determine which was the type that was homogeneous
                    jl_value_t *jt = jl_tparam0(utt);
                    if (jl_is_vararg(jt))
                        jt = jl_unwrap_vararg(jt);
                    assert(jl_is_datatype(jt));
                    // This is not necessary for correctness, but allows to omit
                    // the extra code for getting the length of the tuple
                    if (!bounds_check_enabled(ctx, boundscheck)) {
                        vidx = ctx.builder.CreateSub(vidx, ConstantInt::get(ctx.types().T_size, 1));
                    }
                    else {
                        vidx = emit_bounds_check(ctx, ptrobj, (jl_value_t*)ptrobj.typ, vidx,
                            emit_datatype_nfields(ctx, emit_typeof(ctx, ptrobj, false, false)),
                            jl_true);
                    }
                    bool isboxed = !jl_datatype_isinlinealloc((jl_datatype_t*)jt, 0);
                    Value *ptr = data_pointer(ctx, ptrobj);
                    bool fenced = (isboxed || jl_type_hasptr(jt)) && needs_objref_slot(ptrobj);
                    *ret = typed_load(ctx, ptr, vidx,
                            isboxed ? (jl_value_t*)jl_any_type : jt,
                            ptrobj.aliasinfo, nullptr, isboxed, AtomicOrdering::NotAtomic, false,
                            0, nullptr, nullptr, jl_aliasinfo_t(), fenced);
                    return true;
                }

                bool maybeatomic = !jl_struct_try_layout(utt) || utt->name->atomicfields != NULL;
                if (order != jl_memory_order_unspecified && !(order == jl_memory_order_notatomic && !maybeatomic))
                    return false; // whether the order is allowed depends on the field

                // Unknown object, but field known to be integer
                vidx = ctx.builder.CreateSub(vidx, ConstantInt::get(ctx.types().T_size, 1));
                Value *fld_val = ctx.builder.CreateCall(prepare_call(jlgetnthfieldchecked_func), { boxed(ctx, obj), vidx }, "getfield");
                *ret = mark_julia_type(ctx, fld_val, true, jl_any_type);
                return true;
            }
        }
        else if (fld.typ == (jl_value_t*)jl_symbol_type) { // Known type but unknown symbol
            if (jl_is_datatype(utt) && (utt != jl_module_type) && jl_struct_try_layout(utt)) {
                if ((jl_datatype_nfields(utt) == 1 && !jl_is_namedtuple_type(utt) && !jl_is_tuple_type(utt))) {
                    jl_svec_t *fn = jl_field_names(utt);
                    assert(jl_svec_len(fn) == 1);
                    Value *typ_sym = literal_pointer_val(ctx, jl_svecref(fn, 0));
                    Value *cond = ctx.builder.CreateICmpEQ(mark_callee_rooted(ctx, typ_sym), mark_callee_rooted(ctx, boxed(ctx, fld)));
                    emit_hasnofield_error_ifnot(ctx, cond, utt, fld);
                    *ret = emit_getfield_knownidx(ctx, obj, 0, utt, order);
                    return true;
                }
                else {
                    Value *index = ctx.builder.CreateCall(prepare_call(jlfieldindex_func),
                            {emit_typeof(ctx, obj, false, false), boxed(ctx, fld), ConstantInt::get(getInt32Ty(ctx.builder.getContext()), 0)});
                    Value *cond = ctx.builder.CreateICmpNE(index, ConstantInt::get(getInt32Ty(ctx.builder.getContext()), -1, true));
                    emit_hasnofield_error_ifnot(ctx, cond, utt, fld);
                    Value *idx2 = ctx.builder.CreateAdd(ctx.builder.CreateIntCast(index, ctx.types().T_size, false), ConstantInt::get(ctx.types().T_size, 1)); // getfield_unknown is 1 based
                    if (emit_getfield_unknownidx(ctx, ret, obj, idx2, utt, jl_false, order))
                        return true;
                }
            }
        }
        return false;
    }

    else if (f == BUILTIN(getglobal) && (nargs == 2 || nargs == 3)) {
        const jl_cgval_t &mod = argv[1];
        const jl_cgval_t &sym = argv[2];
        enum jl_memory_order order = jl_memory_order_unspecified;

        if (nargs == 3) {
            const jl_cgval_t &arg3 = argv[3];
            if (arg3.constant && jl_is_symbol(arg3.constant))
                order = jl_get_atomic_order((jl_sym_t*)arg3.constant, true, false);
            else
                return false;
        }
        else
            order = jl_memory_order_monotonic;

        if (order == jl_memory_order_invalid || order == jl_memory_order_notatomic) {
            emit_atomic_error(ctx, order == jl_memory_order_invalid ? "invalid atomic ordering" : "getglobal: module binding cannot be read non-atomically");
            *ret = jl_cgval_t(); // unreachable
            return true;
        }

        if (sym.constant && jl_is_symbol(sym.constant)) {
            jl_sym_t *name = (jl_sym_t*)sym.constant;
            if (mod.constant && jl_is_module(mod.constant)) {
                *ret = emit_globalref(ctx, (jl_module_t*)mod.constant, name, get_llvm_atomic_order(order));
                return true;
            }
        }

        return false;
    }

    else if (f == BUILTIN(getglobal_partition) && nargs == 3) {
        const jl_cgval_t &acc = argv[1];
        const jl_cgval_t &part = argv[2];
        const jl_cgval_t &ord = argv[3];
        if (!acc.constant || !jl_is_globalref(acc.constant) ||
            !part.constant || !jl_is_binding_partition(part.constant) ||
            !ord.constant || !jl_is_symbol(ord.constant))
            return false;
        jl_binding_partition_t *bpart = (jl_binding_partition_t*)part.constant;
        if (!globalref_partition_is_inlinable(bpart))
            return false;
        enum jl_memory_order order = jl_get_atomic_order((jl_sym_t*)ord.constant, true, false);
        if (order == jl_memory_order_invalid) {
            emit_atomic_error(ctx, "invalid atomic ordering");
            *ret = jl_cgval_t();
            return true;
        }
        if (order == jl_memory_order_notatomic) {
            emit_atomic_error(ctx, "getglobal: module binding cannot be read non-atomically");
            *ret = jl_cgval_t();
            return true;
        }
        *ret = emit_globalref_partition(ctx, bpart, get_llvm_atomic_order(order),
                                        (jl_globalref_t*)acc.constant);
        return true;
    }

    else if (f == BUILTIN(setglobal_partition) || f == BUILTIN(swapglobal_partition) ||
             f == BUILTIN(replaceglobal_partition) || f == BUILTIN(setglobalonce_partition) ||
             f == BUILTIN(modifyglobal_partition) ||
             f == BUILTIN(setglobal) || f == BUILTIN(swapglobal) ||
             f == BUILTIN(replaceglobal) || f == BUILTIN(setglobalonce) ||
             f == BUILTIN(modifyglobal)) {
        return emit_f_opglobal(ctx, ret, f, argv, nargs, nullptr);
    }

    else if (f == BUILTIN(isdefinedglobal_partition) && nargs == 2) {
        const jl_cgval_t &part = argv[1];
        const jl_cgval_t &ord = argv[2];
        if (!part.constant || !jl_is_binding_partition(part.constant) ||
            !ord.constant || !jl_is_symbol(ord.constant))
            return false;
        jl_binding_partition_t *bpart = (jl_binding_partition_t*)part.constant;
        if (!globalref_partition_is_inlinable(bpart))
            return false;
        enum jl_memory_order order = jl_get_atomic_order((jl_sym_t*)ord.constant, true, false);
        if (order == jl_memory_order_invalid) {
            emit_atomic_error(ctx, "invalid atomic ordering");
            *ret = jl_cgval_t();
            return true;
        }
        if (order == jl_memory_order_notatomic) {
            emit_atomic_error(ctx, "isdefined: module binding cannot be accessed non-atomically");
            *ret = jl_cgval_t();
            return true;
        }
        *ret = emit_isdefinedglobal_partition(ctx, bpart, order);
        return true;
    }

    else if (f == BUILTIN(depwarn_binding) && nargs == 1) {
        const jl_cgval_t &b = argv[1];
        if (!b.constant || !jl_is_binding(b.constant))
            return false;
        ctx.builder.CreateCall(prepare_call(jldepwarn_func), { literal_pointer_val(ctx, b.constant) });
        *ret = ghostValue(ctx, jl_nothing_type);
        return true;
    }

    else if ((f == BUILTIN(setfield) && (nargs == 3 || nargs == 4)) ||
             (f == BUILTIN(swapfield) && (nargs == 3 || nargs == 4)) ||
             (f == BUILTIN(replacefield) && (nargs == 4 || nargs == 5 || nargs == 6)) ||
             (f == BUILTIN(modifyfield) && (nargs == 4 || nargs == 5)) ||
             (f == BUILTIN(setfieldonce) && (nargs == 3 || nargs == 4 || nargs == 5))) {
        return emit_f_opfield(ctx, ret, f, argv, nargs, nullptr);
    }

    else if (f == BUILTIN(_svec_len) && nargs == 1 && argv[1].typ == (jl_value_t*)jl_simplevector_type) {
        const jl_cgval_t &obj = argv[1];
        Value *len;
        if (obj.constant && jl_is_svec(obj.constant)) {
            len = ConstantInt::get(ctx.types().T_size, jl_svec_len(obj.constant));
        }
        else {
            Value *svec_val = decay_derived(ctx, boxed(ctx, obj));
            len = ctx.builder.CreateAlignedLoad(ctx.types().T_size, svec_val, Align(ctx.types().sizeof_ptr));
        }
        *ret = mark_julia_type(ctx, len, false, jl_long_type);
        return true;
    }

    else if (f == BUILTIN(_svec_ref) && nargs == 2 && argv[1].typ == (jl_value_t*)jl_simplevector_type &&
             argv[2].typ == (jl_value_t*)jl_long_type) {
        const jl_cgval_t &obj = argv[1];
        Value *svec = boxed(ctx, obj);
        Value *svec_val = decay_derived(ctx, svec);
        Value *len;
        if (obj.constant && jl_is_svec(obj.constant))
            len = ConstantInt::get(ctx.types().T_size, jl_svec_len(obj.constant));
        else
            len = ctx.builder.CreateAlignedLoad(ctx.types().T_size, svec_val, Align(ctx.types().sizeof_ptr));
        Value *idx = emit_unbox(ctx, ctx.types().T_size, argv[2]);
        // like the builtin, check bounds even with --check-bounds=no
        Value *im1 = ctx.builder.CreateSub(idx, ConstantInt::get(ctx.types().T_size, 1));
        Value *ok = ctx.builder.CreateICmpULT(im1, len);
        BasicBlock *failBB = BasicBlock::Create(ctx.builder.getContext(), "fail", ctx.f);
        BasicBlock *passBB = BasicBlock::Create(ctx.builder.getContext(), "pass");
        MDBuilder MDB(ctx.builder.getContext());
        SmallVector<uint32_t, 2> Weights{2000, 1};
        ctx.builder.CreateCondBr(ok, passBB, failBB, MDB.createBranchWeights(Weights));
        ctx.builder.SetInsertPoint(failBB);
        ctx.builder.CreateCall(prepare_call(jlboundserror_func), { mark_callee_rooted(ctx, svec), idx });
        ctx.builder.CreateUnreachable();
        passBB->insertInto(ctx.f);
        ctx.builder.SetInsertPoint(passBB);
        Value *data = emit_ptrgep(ctx, svec_val, ctx.types().sizeof_ptr);
        Value *addr = ctx.builder.CreateInBoundsGEP(ctx.types().T_prjlvalue, data, im1);
        if (needs_objref_slot(obj))
            addr = emit_objref_slot(ctx, addr);
        LoadInst *v = ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue, addr, Align(ctx.types().sizeof_ptr));
        v->setOrdering(AtomicOrdering::Unordered);
        setName(ctx.emission_context, v, "svec_ref");
        *ret = mark_julia_type(ctx, v, true, rt);
        return true;
    }

    else if (f == BUILTIN(nfields) && nargs == 1) {
        const jl_cgval_t &obj = argv[1];
        if (ctx.vaSlot > 0) {
            // optimize VA tuple
            if (LoadInst *load = dyn_cast_or_null<LoadInst>(obj.V)) {
                if (load->getPointerOperand() == ctx.slots[ctx.vaSlot].boxroot) {
                    *ret = mark_julia_type(ctx, emit_n_varargs(ctx), false, jl_long_type);
                    return true;
                }
            }
        }
        ssize_t nf = -1;
        if (obj.constant) {
            nf = jl_datatype_nfields(jl_typeof(obj.constant));
        }
        else if (is_uniquerep_Type(obj.typ)) {
            jl_value_t *tp0 = jl_some_Type_T(obj.typ);
            if (jl_is_datatype(tp0) && jl_is_datatype_singleton((jl_datatype_t*)tp0))
                nf = jl_datatype_nfields((jl_value_t*)jl_datatype_type);
        }
        else if (jl_is_concrete_type(obj.typ)) {
            nf = jl_datatype_nfields(obj.typ);
        }
        Value *sz;
        if (nf != -1)
            sz = ConstantInt::get(ctx.types().T_size, nf);
        else
            sz = emit_datatype_nfields(ctx, emit_typeof(ctx, obj, false, false));
        *ret = mark_julia_type(ctx, sz, false, jl_long_type);
        return true;
    }

    else if (f == BUILTIN(fieldtype) && (nargs == 2 || nargs == 3)) {
        const jl_cgval_t &typ = argv[1];
        const jl_cgval_t &fld = argv[2];
        // requires an egality-pinned type value: an `==`-only `Type{X}` element
        // admits e.g. UnionAll reps without DataType field layout (#61323)
        if ((is_uniquerep_Type(typ.typ) && jl_is_concrete_type(jl_some_Type_T(typ.typ))) ||
                (typ.constant && jl_is_concrete_type(typ.constant))) {
            if (fld.typ == (jl_value_t*)jl_long_type) {
                assert(typ.isboxed);
                Value *tyv = boxed(ctx, typ);
                Value *types_svec = emit_datatype_types(ctx, tyv);
                Value *types_len = emit_datatype_nfields(ctx, tyv);
                Value *idx = emit_unbox(ctx, ctx.types().T_size, fld);
                jl_value_t *boundscheck = (nargs == 3 ? argv[3].constant : jl_true);
                if (nargs == 3)
                    emit_typecheck(ctx, argv[3], (jl_value_t*)jl_bool_type, "fieldtype");
                emit_bounds_check(ctx, typ, (jl_value_t*)jl_datatype_type, idx, types_len, boundscheck);
                Value *fieldtyp_p = ctx.builder.CreateInBoundsGEP(ctx.types().T_prjlvalue, decay_derived(ctx, types_svec), idx);
                jl_aliasinfo_t ai = ctx.alias().constant;
                Value *fieldtyp = ai.decorateInst(ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue, fieldtyp_p, Align(sizeof(void*))));
                setName(ctx.emission_context, fieldtyp, "fieldtype");
                *ret = mark_julia_type(ctx, fieldtyp, true, (jl_value_t*)jl_type_type);
                return true;
            }
        }
    }

    else if (f == BUILTIN(sizeof) && nargs == 1) {
        const jl_cgval_t &obj = argv[1];
        jl_datatype_t *sty = (jl_datatype_t*)jl_unwrap_unionall(obj.typ);
        assert(jl_string_type->name->mutabl);
        if (sty == jl_string_type || sty == jl_simplevector_type) {
            if (obj.constant) {
                size_t sz;
                if (sty == jl_string_type) {
                    sz = jl_string_len(obj.constant);
                }
                else {
                    sz = (1 + jl_svec_len(obj.constant)) * sizeof(void*);
                }
                *ret = mark_julia_type(ctx, ConstantInt::get(ctx.types().T_size, sz), false, jl_long_type);
                return true;
            }
            // String and SimpleVector's length fields have the same layout
            auto ptr = boxed(ctx, obj);
            jl_aliasinfo_t ai = ctx.alias().constant;
            Value *len = ai.decorateInst(ctx.builder.CreateAlignedLoad(ctx.types().T_size, ptr, ctx.types().alignof_ptr));
            MDBuilder MDB(ctx.builder.getContext());
            if (sty == jl_simplevector_type) {
                auto rng = MDB.createRange(
                    Constant::getNullValue(ctx.types().T_size), ConstantInt::get(ctx.types().T_size, INTPTR_MAX / sizeof(void*) - 1));
                cast<LoadInst>(len)->setMetadata(LLVMContext::MD_range, rng);
                len = ctx.builder.CreateMul(len, ConstantInt::get(ctx.types().T_size, sizeof(void*)));
                len = ctx.builder.CreateAdd(len, ConstantInt::get(ctx.types().T_size, sizeof(void*)));
            }
            else {
                auto rng = MDB.createRange(Constant::getNullValue(ctx.types().T_size), ConstantInt::get(ctx.types().T_size, INTPTR_MAX));
                cast<LoadInst>(len)->setMetadata(LLVMContext::MD_range, rng);
            }
            setName(ctx.emission_context, len, "sizeof");
            *ret = mark_julia_type(ctx, len, false, jl_long_type);
            return true;
        }
        else if (jl_is_genericmemory_type(sty)) {
            Value *v = boxed(ctx, obj);
            auto len = emit_genericmemorylen(ctx, v, (jl_value_t*)sty);
            auto elsize = emit_genericmemoryelsize(ctx, v, obj.typ, true);
            *ret = mark_julia_type(ctx, ctx.builder.CreateMul(len, elsize), false, jl_long_type);
            return true;
        }
    }

    else if (f == BUILTIN(apply_type) && nargs > 0) {
        if (jl_is_method(ctx.linfo->def.method)) {
            // don't bother codegen constant-folding for toplevel.
            jl_value_t *ty = static_apply_type(ctx, argv, nargs + 1);
            if (ty != NULL) {
                JL_GC_PUSH1(&ty);
                jl_temporary_root(ctx, ty);
                JL_GC_POP();
                *ret = mark_julia_const(ctx, ty);
                return true;
            }
        }
    }

    else if (f == BUILTIN(isdefinedglobal) && (nargs == 2 || nargs == 3 || nargs == 4)) {
        const jl_cgval_t &mod = argv[1];
        const jl_cgval_t &sym = argv[2];
        bool allow_import = true;
        enum jl_memory_order order = jl_memory_order_unspecified;

        if (nargs >= 3) {
            const jl_cgval_t &arg3 = argv[3];
            if (arg3.constant && jl_is_bool(arg3.constant))
                allow_import = jl_unbox_bool(arg3.constant);
            else
                return false;
        }

        if (nargs == 4) {
            const jl_cgval_t &arg4 = argv[4];
            if (arg4.constant && jl_is_symbol(arg4.constant))
                order = jl_get_atomic_order((jl_sym_t*)arg4.constant, true, false);
            else
                return false;
        }
        else
            order = jl_memory_order_unordered;

        if (order < jl_memory_order_unordered) {
            return false;
        }

        if (!mod.constant || !sym.constant || !jl_is_symbol(sym.constant) || !jl_is_module(mod.constant)) {
            return false;
        }

        *ret = emit_isdefinedglobal(ctx, (jl_module_t*)mod.constant, (jl_sym_t*)sym.constant, allow_import, order);
        return true;
    }

    else if (f == BUILTIN(isdefined) && (nargs == 2 || nargs == 3)) {
        const jl_cgval_t &obj = argv[1];
        const jl_cgval_t &fld = argv[2];
        jl_datatype_t *stt = (jl_datatype_t*)obj.typ;
        ssize_t fieldidx = -1;
        if (is_uniquerep_Type((jl_value_t*)stt)) {
            // the representation type of an egality-pinned `TypeEgal{T}` is
            // typeof(T); an `==`-only `Type{T}` element admits other reps (#61323)
            // TODO: could use `issingletontype` predicate here, providing better type knowledge
            // than only handling DataType
            jl_value_t *tp0 = jl_some_Type_T((jl_value_t*)stt);
            if (jl_is_concrete_type(tp0))
                stt = (jl_datatype_t*)jl_typeof(tp0);
            else
                return false;
        }
        if (!jl_is_concrete_type((jl_value_t*)stt) || jl_is_array_type(stt) ||
            stt == jl_module_type) { // TODO: use ->layout here instead of concrete_type
            goto isdefined_unknown_idx;
        }
        assert(jl_is_datatype(stt));

        if (fld.constant && jl_is_symbol(fld.constant)) {
            jl_sym_t *sym = (jl_sym_t*)fld.constant;
            fieldidx = jl_field_index(stt, sym, 0);
        }
        else if (fld.constant && fld.typ == (jl_value_t*)jl_long_type) {
            fieldidx = jl_unbox_long(fld.constant) - 1;
        }
        else {
isdefined_unknown_idx:
            if (nargs == 3 || fld.typ != (jl_value_t*)jl_long_type)
                return false;
            Value *vidx = emit_unbox(ctx, ctx.types().T_size, fld);
            vidx = ctx.builder.CreateSub(vidx, ConstantInt::get(ctx.types().T_size, 1));
            Value *isd = ctx.builder.CreateCall(prepare_call(jlfieldisdefinedchecked_func), { boxed(ctx, obj), vidx });
            isd = ctx.builder.CreateTrunc(isd, getInt8Ty(ctx.builder.getContext()));
            *ret = mark_julia_type(ctx, isd, false, jl_bool_type);
            return true;
        }
        enum jl_memory_order order = jl_memory_order_unspecified;
        if (nargs == 3) {
            const jl_cgval_t &ord = argv[3];
            emit_typecheck(ctx, ord, (jl_value_t*)jl_symbol_type, "isdefined");
            if (!ord.constant)
                return false;
            order = jl_get_atomic_order((jl_sym_t*)ord.constant, true, false);
        }
        if (order == jl_memory_order_invalid) {
            emit_atomic_error(ctx, "invalid atomic ordering");
            *ret = jl_cgval_t(); // unreachable
            return true;
        }
        ssize_t nf = jl_datatype_nfields(stt);
        if (fieldidx < 0 || fieldidx >= nf) {
            if (order != jl_memory_order_unspecified) {
                emit_atomic_error(ctx, "isdefined: atomic ordering cannot be specified for nonexistent field");
                *ret = jl_cgval_t(); // unreachable
                return true;
            }
            *ret = mark_julia_const(ctx, jl_false);
            return true;
        }
        bool isatomic = jl_field_isatomic(stt, fieldidx);
        if (!isatomic && order != jl_memory_order_notatomic && order != jl_memory_order_unspecified) {
            emit_atomic_error(ctx, "isdefined: non-atomic field cannot be accessed atomically");
            *ret = jl_cgval_t(); // unreachable
            return true;
        }
        if (isatomic && order == jl_memory_order_notatomic) {
            emit_atomic_error(ctx, "isdefined: atomic field cannot be accessed non-atomically");
            *ret = jl_cgval_t(); // unreachable
            return true;
        }
        else if (!field_may_be_null(obj, stt, fieldidx)) {
            *ret = mark_julia_const(ctx, jl_true);
        }
        else if (jl_field_isptr(stt, fieldidx) || jl_type_hasptr(jl_field_type(stt, fieldidx))) {
            Value *fldv;
            size_t offs = jl_field_offset(stt, fieldidx) / sizeof(jl_value_t*);
            if (!obj.inline_roots.empty()) {
                auto offsets = split_value_field(stt, fieldidx);
                assert(offsets.second >= 0);
                fldv = obj.inline_roots.get(ctx, offsets.second);
            }
            else if (obj.ispointer()) {
                auto ai = best_field_aliasinfo(ctx, obj, stt, fieldidx);
                if (!jl_field_isptr(stt, fieldidx))
                    offs += ((jl_datatype_t*)jl_field_type(stt, fieldidx))->layout->first_ptr;
                Value *addr = objref_slot(ctx, obj, offs * sizeof(jl_value_t*));
                // emit this using the same type as emit_getfield_knownidx
                // so that LLVM may be able to load-load forward them and fold the result
                fldv = ai.decorateInst(mark_load_noundef(ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue, addr, ctx.types().alignof_ptr)));
                cast<LoadInst>(fldv)->setOrdering(order <= jl_memory_order_notatomic ? AtomicOrdering::Unordered : get_llvm_atomic_order(order));
            }
            else {
                fldv = ctx.builder.CreateExtractValue(obj.V, offs);
                if (!jl_field_isptr(stt, fieldidx)) {
                    fldv = extract_first_ptr(ctx, fldv);
                    assert(fldv);
                }
            }
            Value *isdef = ctx.builder.CreateIsNotNull(fldv);
            setName(ctx.emission_context, isdef, "isdefined");
            *ret = mark_julia_type(ctx, isdef, false, jl_bool_type);
        }
        else {
            *ret = mark_julia_const(ctx, jl_true);
        }
        if (order > jl_memory_order_monotonic && ret->constant) {
            // fence instructions may only have acquire, release, acq_rel, or seq_cst ordering.
            ctx.builder.CreateFence(get_llvm_atomic_order(order));
        }
        return true;
    }

    else if (f == BUILTIN(current_scope) && (nargs == 0)) {
        Instruction *v = ctx.alias().mutab_nonconst.decorateInst(
            ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue, get_scope_field(ctx), ctx.types().alignof_ptr));
        *ret = mark_julia_type(ctx, v, /*boxed*/ true, rt);
        return true;
    }

    else if (f == BUILTIN(donotdelete)) {
        // For now we emit this as a vararg call to the builtin
        // (which doesn't look at the arguments). In the future,
        // this should be an LLVM builtin.
        *ret = mark_julia_const(ctx, jl_nothing);
        FunctionType *Fty = FunctionType::get(getVoidTy(ctx.builder.getContext()), true);
        Function *dnd = prepare_call(jldnd_func);
        SmallVector<Value*, 1> call_args;

        for (size_t i = 1; i <= nargs; ++i) {
            const jl_cgval_t &obj = argv[i];
            if (obj.V) {
                // TODO is this strong enough to constitute a read of any contained
                // pointers?
                Value *V = obj.V;
                if (obj.isboxed) {
                    V = emit_pointer_from_objref(ctx, V);
                }
                call_args.push_back(V);
            }
        }
        ctx.builder.CreateCall(Fty, dnd, call_args);
        return true;
    }

    else if (f == BUILTIN(compilerbarrier) && (nargs == 2)) {
        jl_value_t *setting = argv[1].constant;
        if (setting != (jl_value_t*)jl_symbol("type") &&
            setting != (jl_value_t*)jl_symbol("const") &&
            setting != (jl_value_t*)jl_symbol("conditional") &&
            setting != (jl_value_t*)jl_symbol("blackbox"))
            return false; // the runtime call throws the error for an invalid setting
        if (setting == (jl_value_t*)jl_symbol("blackbox")) {
            const jl_cgval_t &obj = argv[2];
            if (obj.V) {
                Value *V = obj.V;
                Type *Ty = V->getType();
                if (obj.isboxed) {
                    // Boxed GC-tracked pointer: emit julia.blackbox intrinsic,
                    // lowered to inline asm after GC frame expansion.
                    Function *BB = prepare_call(jl_blackbox_func);
                    Value *result = ctx.builder.CreateCall(BB, {boxed(ctx, obj)});
                    *ret = mark_julia_type(ctx, result, true, obj.typ);
                } else if (Ty->isSingleValueType() && !Ty->isPointerTy()) {
                    // Non-pointer scalar (int, float): fits in a register, use "=r,0".
                    FunctionType *AsmFTy = FunctionType::get(Ty, {Ty}, false);
                    InlineAsm *IA = InlineAsm::get(AsmFTy, "", "=r,0", /*hasSideEffects=*/false);
                    Value *result = ctx.builder.CreateCall(AsmFTy, IA, {V});
                    *ret = mark_julia_type(ctx, result, false, obj.typ);
                } else {
                    // Unboxed struct, or unboxed pointer (e.g. Ptr{T} passed
                    // as addrspace(11)): clobber memory so LLVM can't assume
                    // the value is invariant.
                    FunctionType *VoidFTy = FunctionType::get(getVoidTy(ctx.builder.getContext()), false);
                    InlineAsm *IA = InlineAsm::get(VoidFTy, "", "~{memory}", /*hasSideEffects=*/true);
                    ctx.builder.CreateCall(VoidFTy, IA);
                    *ret = obj;
                }
            } else {
                // Ghost type (e.g. Nothing) — pass through
                *ret = obj;
            }
        } else {
            *ret = argv[2];
        }
        return true;
    }

    else if (f == BUILTIN(cancellation_point) && nargs == 1) {
        // Only lower inline when the argument is statically known to be a
        // token source or nothing; fall back to the runtime builtin (which
        // also type-checks) otherwise. CancellationTokenSource is concrete
        // (hence final), so type equality is the full subtype check; Bottom
        // and abstract types take the runtime call.
        jl_value_t *srct = argv[1].typ;
        auto ok_arm = [](jl_value_t *t) {
            return t == (jl_value_t*)jl_nothing_type ||
                   t == (jl_value_t*)jl_cancel_source_type;
        };
        bool known_src = srct == (jl_value_t*)jl_cancel_source_type;
        bool known_nothing = srct == (jl_value_t*)jl_nothing_type;
        bool known_union = known_src || known_nothing ||
            (jl_is_uniontype(srct) && ok_arm(((jl_uniontype_t*)srct)->a) &&
             ok_arm(((jl_uniontype_t*)srct)->b));
        if (!known_union)
            return false; // emit as a runtime call for the dynamic type check

        Value *ct = get_current_task(ctx);
        Value *src = boxed(ctx, argv[1]);
        Value *bound_ptr = emit_ptrgep(ctx, ct, offsetof(jl_task_t, bound_cancel_token), "bound_cancel_token");
        Value *bound_default_ptr = emit_ptrgep(ctx, ct, offsetof(jl_task_t, bound_cancel_default), "bound_cancel_default");
        jl_aliasinfo_t ai = ctx.alias().mutab_nonconst;
        Value *nothing_val = track_pjlvalue(ctx, literal_pointer_val(ctx, jl_nothing));
        Type *T_int8 = getInt8Ty(ctx.builder.getContext());

        BasicBlock *src_bb = BasicBlock::Create(ctx.builder.getContext(), "cancel_pt_src", ctx.f);
        BasicBlock *rebind_bb = BasicBlock::Create(ctx.builder.getContext(), "cancel_pt_rebind", ctx.f);
        BasicBlock *point_bb = BasicBlock::Create(ctx.builder.getContext(), "cancel_pt_point", ctx.f);
        BasicBlock *loadst_bb = BasicBlock::Create(ctx.builder.getContext(), "cancel_pt_state", ctx.f);
        BasicBlock *nothing_bb = BasicBlock::Create(ctx.builder.getContext(), "cancel_pt_nothing", ctx.f);
        BasicBlock *clear_bb = BasicBlock::Create(ctx.builder.getContext(), "cancel_pt_clear", ctx.f);
        BasicBlock *merge_bb = BasicBlock::Create(ctx.builder.getContext(), "cancel_pt_merge", ctx.f);

        Value *is_nothing = known_src ? ConstantInt::getFalse(ctx.builder.getContext()) :
            known_nothing ? ConstantInt::getTrue(ctx.builder.getContext()) :
            ctx.builder.CreateICmpEQ(decay_derived(ctx, src), decay_derived(ctx, nothing_val));
        ctx.builder.CreateCondBr(is_nothing, nothing_bb, src_bb);

        // src === nothing: clear a stale binding (store only on change)
        ctx.builder.SetInsertPoint(nothing_bb);
        LoadInst *bound0 = ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue, bound_ptr, ctx.types().alignof_ptr);
        bound0->setOrdering(AtomicOrdering::Monotonic);
        ai.decorateInst(bound0);
        Value *already_clear = ctx.builder.CreateICmpEQ(decay_derived(ctx, bound0), decay_derived(ctx, nothing_val));
        ctx.builder.CreateCondBr(already_clear, point_bb, clear_bb);

        ctx.builder.SetInsertPoint(clear_bb);
        emit_write_barrier(ctx, ct, bound_ptr, nothing_val);
        StoreInst *clear_store = ctx.builder.CreateAlignedStore(nothing_val, bound_ptr, ctx.types().alignof_ptr);
        clear_store->setOrdering(AtomicOrdering::Monotonic);
        ai.decorateInst(clear_store);
        // The binding is now an explicit `nothing`, not the scoped-default
        // cache (the skip path above keeps a matching cache intact).
        ai.decorateInst(ctx.builder.CreateAlignedStore(ConstantInt::get(T_int8, 0), bound_default_ptr, Align(1)));
        ctx.builder.CreateBr(point_bb);

        // src is a token source: publish the binding (store only on rebind,
        // so steady-state checks in a loop do not dirty the cache line), then
        // load its cancellation state
        ctx.builder.SetInsertPoint(src_bb);
        LoadInst *bound1 = ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue, bound_ptr, ctx.types().alignof_ptr);
        bound1->setOrdering(AtomicOrdering::Monotonic);
        ai.decorateInst(bound1);
        Value *same = ctx.builder.CreateICmpEQ(decay_derived(ctx, bound1), decay_derived(ctx, src));
        ctx.builder.CreateCondBr(same, point_bb, rebind_bb);

        ctx.builder.SetInsertPoint(rebind_bb);
        // N.B.: Do NOT annotate julia.reset_safe here. We want the LLVM pass
        // to reset any live region before this.
        emit_write_barrier(ctx, ct, bound_ptr, src);
        StoreInst *bind_store = ctx.builder.CreateAlignedStore(src, bound_ptr, ctx.types().alignof_ptr);
        bind_store->setOrdering(AtomicOrdering::Release);
        ai.decorateInst(bind_store);
        // A rebind publishes an explicit source: it may differ from the
        // scoped default, so the cache flag must drop (the same-source skip
        // path keeps a matching cache intact).
        ai.decorateInst(ctx.builder.CreateAlignedStore(ConstantInt::get(T_int8, 0), bound_default_ptr, Align(1)));
        ctx.builder.CreateBr(point_bb);

        // The cancellation point intrinsic (which the CancellationLowering
        // pass expands into the reset region publication) must come after all
        // of the binding bookkeeping above: the rebind path's write barrier
        // is an ordinary call, so the pass clears the published region before
        // it. Emitting the intrinsic afterwards keeps the region live from
        // here through a following reset_safe foreign call; only the state
        // load below may follow it, so that a longjmp back onto the setjmp
        // re-reads the now-cancelled state.
        ctx.builder.SetInsertPoint(point_bb);
        Value *marker = ctx.builder.CreateCall(prepare_call(jl_cancellation_point_func));
        ctx.builder.CreateCondBr(is_nothing, merge_bb, loadst_bb);

        ctx.builder.SetInsertPoint(loadst_bb);
        Value *state_ptr = emit_ptrgep(ctx, decay_derived(ctx, src), offsetof(jl_cancel_source_t, state), "cancel_state");
        LoadInst *st_load = ctx.builder.CreateAlignedLoad(T_int8, state_ptr, Align(1));
        st_load->setOrdering(AtomicOrdering::Monotonic);
        jl_aliasinfo_t ai_src = ctx.alias().mutab;
        ai_src.decorateInst(st_load);
        ctx.builder.CreateBr(merge_bb);

        // Merge and fold in the preempt bit (0x40): set when a cooperative
        // yield is pending (preempt_request, level-triggered) or when the
        // marker's setjmp returned the preempt shootdown code - the
        // shootdown that reset this point also set the request, but its
        // store may race this load, so both sources are honored.
        ctx.builder.SetInsertPoint(merge_bb);
        PHINode *st = ctx.builder.CreatePHI(T_int8, 2);
        st->addIncoming(ConstantInt::get(T_int8, 0), point_bb);
        st->addIncoming(st_load, loadst_bb);
        Value *is_preempt_code = ctx.builder.CreateICmpEQ(marker,
            ConstantInt::get(getInt32Ty(ctx.builder.getContext()), JL_RESET_CODE_PREEMPT));
        Value *preempt_ptr = emit_ptrgep(ctx, ct, offsetof(jl_task_t, preempt_request), "preempt_request");
        LoadInst *preempt = ctx.builder.CreateAlignedLoad(T_int8, preempt_ptr, Align(1));
        preempt->setOrdering(AtomicOrdering::Monotonic);
        ai.decorateInst(preempt);
        Value *has_preempt = ctx.builder.CreateOr(is_preempt_code,
            ctx.builder.CreateICmpNE(preempt, ConstantInt::get(T_int8, 0)));
        Value *pbit = ctx.builder.CreateSelect(has_preempt, ConstantInt::get(T_int8, 0x40), ConstantInt::get(T_int8, 0));
        Value *result = ctx.builder.CreateOr(st, pbit);

        *ret = mark_julia_type(ctx, result, /*boxed*/ false, (jl_value_t*)jl_uint8_type);
        return true;
    }

    return false;
}

// Returns ctx.types().T_prjlvalue
static CallInst *emit_jlcall(jl_codectx_t &ctx, Value *theFptr, Value *theF,
                             ArrayRef<jl_cgval_t> argv, size_t nargs, JuliaFunction<> *trampoline)
{
    ++EmittedJLCalls;
    Function *TheTrampoline = prepare_call(trampoline);
    // emit arguments
    SmallVector<Value*, 4> theArgs;
    theArgs.push_back(theFptr);
    if (theF)
        theArgs.push_back(theF);
    for (size_t i = 0; i < nargs; i++) {
        Value *arg;
        if (i == 0 && trampoline == julia_call3) {
            const jl_cgval_t &f = argv[i];
            arg = f.inline_roots.empty() && f.ispointer() ? data_pointer(ctx, f) : value_to_pointer(ctx, f).V;
            arg = decay_derived(ctx, arg);
        }
        else {
            arg = boxed(ctx, argv[i]);
        }
        theArgs.push_back(arg);
    }
    CallInst *result = ctx.builder.CreateCall(TheTrampoline, theArgs);
    result->setAttributes(TheTrampoline->getAttributes());
    // N.B.: no julia.reset_safe tag here even for reset_safe statements: the
    // jlcall trampoline is implicitly-inserted runtime machinery (dispatch,
    // builtin fallbacks), not covered by the statement's IPO contract, and
    // CancellationLowering treats it as an unsafe point regardless.
    // TODO: we could add readonly attributes in many cases to the args
    return result;
}

// Returns ctx.types().T_prjlvalue
static CallInst *emit_jlcall(jl_codectx_t &ctx, JuliaFunction<> *theFptr, Value *theF,
                             ArrayRef<jl_cgval_t> argv, size_t nargs, JuliaFunction<> *trampoline)
{
    return emit_jlcall(ctx, prepare_call(theFptr), theF, argv, nargs, trampoline);
}

static jl_cgval_t emit_call_specfun_other(jl_codectx_t &ctx, bool is_opaque_closure, jl_value_t *specTypes, jl_value_t *jlretty, jl_returninfo_t &returninfo, ArrayRef<jl_cgval_t> argv, size_t nargs, uint32_t effects = 0) JL_CANSAFEPOINT
{
    ++EmittedSpecfunCalls;
    // emit specialized call site
    bool gcstack_arg = JL_FEAT_TEST(ctx, gcstack_arg);
    size_t nfargs = returninfo.decl.getFunctionType()->getNumParams();
    SmallVector<Value *, 0> argvals(nfargs);
    unsigned idx = 0;
    AllocaInst *result = nullptr;

    if (returninfo.cc == jl_returninfo_t::SRet || returninfo.cc == jl_returninfo_t::Union) {
        if (returninfo.all_roots) {
            result = emit_static_roots(ctx, returninfo.union_bytes / sizeof(void *));
        } else {
            result = emit_static_alloca(ctx, returninfo.union_bytes, Align(returninfo.union_align));
        }
        setName(ctx.emission_context, result, [&]() {
            std::string type_str = jl_is_datatype(jlretty) ? jl_symbol_name(((jl_datatype_t*)jlretty)->name->name) : "<unknown type>";
            return "sret::" + type_str;
        });
        argvals[idx] = result;
        idx++;
    }

    AllocaInst *return_roots = nullptr;
    if (returninfo.return_roots) {
        return_roots = emit_static_roots(ctx, returninfo.return_roots);
        setName(ctx.emission_context, return_roots, [&]() {
            std::string type_str = jl_is_datatype(jlretty) ? jl_symbol_name(((jl_datatype_t*)jlretty)->name->name) : "<unknown type>";
            return "return_roots::" + type_str;
        });
        argvals[idx] = return_roots;
        idx++;
    }
    if (gcstack_arg) {
        argvals[idx] = ctx.pgcstack;
        idx++;
    }
    // Passing a pointer to a stack slot keeps the slot in memory for the whole function. If the
    // call never returns, pass a copy that is made here instead, so that SROA can still promote
    // the slot, and only the path that throws has to write the value to memory.
    auto copy_required = [&](const jl_cgval_t &arg) {
        return jlretty == jl_bottom_type && !arg.isboxed && arg.V &&
               (!arg.inline_roots.empty() || arg.ispointer()) &&
               isa<AllocaInst>(arg.V->stripInBoundsOffsets());
    };
    for (size_t i = 0; i < nargs; i++) {
        // n.b.: specTypes is required to be a datatype by construction for specsig
        if (is_opaque_closure && i == 0) {
            // Special implementation for opaque closures: their jt and thus
            // julia_type_to_llvm values are likely wrong (based on captures instead of the OC), so override the
            // behavior here to directly pass the expected pointer directly instead of
            // computing it from the available information
            // jl_value_t *oc_type = (jl_value_t*)jl_any_type; // more accurately: get_oc_type(specTypes, jlretty)
            jl_cgval_t arg = argv[i];
            if (arg.isghost) {
                argvals[idx] = Constant::getNullValue(ctx.builder.getPtrTy(AddressSpace::Derived));
            }
            else {
                if (!arg.isboxed)
                    arg = value_to_pointer(ctx, arg);
                argvals[idx] = decay_derived(ctx, data_pointer(ctx, arg));
            }
            idx++;
            continue;
        }
        jl_value_t *jt = jl_nth_slot_type(specTypes, i);
        jl_cgval_t arg = update_julia_type(ctx, argv[i], jt);
        if (arg.typ == jl_bottom_type) {
            emit_error(ctx, "(INTERNAL ERROR - IR Validity): Argument type mismatch in Expr(:invoke)");
            return jl_cgval_t();
        }
        if (is_uniquerep_Type(jt)) {
            continue;
        }
        else {
            bool isboxed = deserves_argbox(jt);
            Type *et = isboxed ? ctx.types().T_prjlvalue : julia_type_to_llvm(ctx, jt);
            if (type_is_ghost(et))
                continue;
            assert(idx < nfargs);
            if (isboxed) {
                argvals[idx] = boxed(ctx, arg);
            }
            else if (deserves_byref(ctx.emission_context, et)) {
                auto tracked = CountTrackedPointers(et);
                if (tracked.count && !tracked.all) {
                    auto [val, roots, result_tbaa] = split_value(ctx, arg, Align(julia_alignment(jt)), copy_required(arg));
                    Value *proots = roots.get_ptr(ctx);
                    assert(val);
                    argvals[idx] = decay_derived(ctx, val);
                    argvals[++idx] = proots;
                }
                else if (!tracked.count && copy_required(arg)) {
                    Value *val = std::get<0>(split_value(ctx, arg, Align(julia_alignment(jt)), /*copy_required*/true));
                    argvals[idx] = decay_derived(ctx, val);
                }
                else {
                    if (!arg.isboxed)
                        arg = value_to_pointer(ctx, arg);
                    argvals[idx] = decay_derived(ctx, data_pointer(ctx, arg));
                }
            }
            else {
                Value *val = emit_unbox(ctx, et, arg);
                if (!val) {
                    // There was a type mismatch of some sort - exit early
                    emit_error(ctx, "(INTERNAL ERROR - IR Validity): Argument type mismatch in Expr(:invoke)");
                    return jl_cgval_t();
                }
                argvals[idx] = val;
            }
        }
        idx++;
    }
    assert(idx == nfargs);
    CallInst *call = ctx.builder.CreateCall(returninfo.decl, argvals);
    call->setAttributes(returninfo.attrs);
    if (gcstack_arg && ctx.emission_context.use_swiftcc)
        call->setCallingConv(CallingConv::Swift);
    // Mark as reset_safe only if the current statement has that flag AND the
    // invoked code's own IPO effects agree: the statement flag may stem from
    // a constant-propagation refinement stronger than the generic code being
    // invoked here, and only callees whose own effects are reset_safe have
    // their implicit runtime machinery instrumented to participate in a
    // spanned reset region (see llvm-cancellation-lowering.cpp).
    if (effects_ipo_reset_safe(effects))
        mark_reset_safe(ctx, call);

    jl_cgval_t retval;
    switch (returninfo.cc) {
        case jl_returninfo_t::Boxed:
            retval = mark_julia_type(ctx, call, true, jlretty);
            break;
        case jl_returninfo_t::Register:
            retval = mark_julia_type(ctx, call, false, jlretty);
            break;
        case jl_returninfo_t::SRet:
            assert(result);
            retval = mark_julia_slot(result,
                                     jlretty,
                                     NULL,
                                     sret_aliasinfo(ctx, jlretty, returninfo.all_roots),
                                     make_lazy_gc_roots(return_roots, returninfo.return_roots, ctx.alias().gcframe));
            break;
        case jl_returninfo_t::Union: {
            Value *box = ctx.builder.CreateExtractValue(call, 0);
            Value *tindex = ctx.builder.CreateExtractValue(call, 1);
            Value *derived = ctx.builder.CreateSelect(
                ctx.builder.CreateIsNull(box),
                decay_derived(ctx, result),
                decay_derived(ctx, box)
            );
            retval = mark_julia_slot(derived,
                                     jlretty,
                                     tindex,
                                     sret_aliasinfo(ctx, jlretty, returninfo.all_roots),
                                     make_lazy_gc_roots(return_roots, returninfo.return_roots, ctx.alias().gcframe));
            retval.Vboxed = box;
            break;
        }
        case jl_returninfo_t::Ghosts:
            retval = mark_julia_slot(NULL, jlretty, call, best_aliasinfo(ctx, jlretty));
            break;
    }
    return retval;
}

static jl_cgval_t emit_call_specfun_other(jl_codectx_t &ctx, bool is_opaque_closure, jl_value_t *specTypes, jl_value_t *jlretty, llvm::Value *callee, StringRef specFunctionObject,
                                          ArrayRef<jl_cgval_t> argv, size_t nargs, jl_returninfo_t::CallingConv *cc, unsigned *nreturn_roots, jl_value_t *inferred_retty,
                                          uint32_t effects = 0) JL_CANSAFEPOINT
{
    ++EmittedSpecfunCalls;
    // emit specialized call site
    jl_returninfo_t returninfo = get_specsig_function(ctx.emission_context, jl_Module, callee, specFunctionObject, specTypes, jlretty, is_opaque_closure);
    *cc = returninfo.cc;
    *nreturn_roots = returninfo.return_roots;
    jl_cgval_t retval = emit_call_specfun_other(ctx, is_opaque_closure, specTypes, jlretty, returninfo, argv, nargs, effects);
    retval.known_typ = true;
    // see if inference has a different / better type for the call than the lambda
    return update_julia_type(ctx, retval, inferred_retty);
}

static jl_cgval_t emit_call_specfun_other(jl_codectx_t &ctx, jl_method_instance_t *mi, jl_value_t *jlretty, StringRef specFunctionObject,
                                          ArrayRef<jl_cgval_t> argv, size_t nargs, jl_returninfo_t::CallingConv *cc, unsigned *return_roots, jl_value_t *inferred_retty) JL_CANSAFEPOINT
{
    bool is_opaque_closure = jl_is_method(mi->def.value) && mi->def.method->is_for_opaque_closure;
    return emit_call_specfun_other(ctx, is_opaque_closure, mi->specTypes, jlretty, NULL,
        specFunctionObject, argv, nargs, cc, return_roots, inferred_retty);
}

static jl_cgval_t emit_call_specfun_other(jl_codectx_t &ctx, jl_code_instance_t *ci, StringRef specFunctionObject,
    ArrayRef<jl_cgval_t> argv, size_t nargs, jl_returninfo_t::CallingConv *cc, unsigned *return_roots, jl_value_t *inferred_retty) JL_CANSAFEPOINT
{
    jl_method_instance_t *mi = jl_get_ci_mi(ci);
    bool is_opaque_closure = jl_is_method(mi->def.value) && mi->def.method->is_for_opaque_closure;
    return emit_call_specfun_other(ctx, is_opaque_closure, get_ci_abi(ci), ci->rettype, NULL,
        specFunctionObject, argv, nargs, cc, return_roots, inferred_retty,
        jl_atomic_load_relaxed(&ci->ipo_purity_bits));
}

static jl_cgval_t emit_call_specfun_boxed(jl_codectx_t &ctx, jl_value_t *jlretty, StringRef specFunctionObject,
                                          ArrayRef<jl_cgval_t> argv, size_t nargs, jl_value_t *inferred_retty) JL_CANSAFEPOINT
{
    Value *theFptr;
    theFptr = jl_Module->getOrInsertFunction(specFunctionObject, ctx.types().T_jlfunc).getCallee();
    cast<Function>(theFptr)->addRetAttr(Attribute::NonNull);
    Value *ret = emit_jlcall(ctx, theFptr, nullptr, argv, nargs, julia_call);
    return update_julia_type(ctx, mark_julia_type(ctx, ret, true, jlretty), inferred_retty);
}

static jl_cgval_t emit_invoke(jl_codectx_t &ctx, jl_expr_t *ex, jl_value_t *rt) JL_CANSAFEPOINT
{
    jl_value_t **args = jl_array_data(ex->args, jl_value_t*);
    size_t arglen = jl_array_dim0(ex->args);
    size_t nargs = arglen - 1;
    assert(arglen >= 2);

    jl_cgval_t lival = emit_expr(ctx, args[0]);
    SmallVector<jl_cgval_t, 0> argv(nargs);
    for (size_t i = 0; i < nargs; ++i) {
        argv[i] = emit_expr(ctx, args[i + 1]);
        if (argv[i].typ == jl_bottom_type)
            return jl_cgval_t();
    }
    return emit_invoke(ctx, lival, argv, nargs, rt, false);
}

static jl_cgval_t emit_invoke(jl_codectx_t &ctx, const jl_cgval_t &lival, ArrayRef<jl_cgval_t> argv, size_t nargs, jl_value_t *rt, bool always_inline)
{
    ++EmittedInvokes;
    bool handled = false;
    jl_cgval_t result;
    if (lival.constant) {
        jl_method_instance_t *mi;
        jl_value_t *ci = nullptr;
        if (jl_is_method_instance(lival.constant)) {
            mi = (jl_method_instance_t*)lival.constant;
        }
        else if (jl_is_code_instance(lival.constant)) {
            ci = lival.constant;
            mi = jl_get_ci_mi((jl_code_instance_t*)ci);
        } else {
            emit_error(ctx, "(Internal ERROR - IR Validity): Invoke target is not a method instance or code instance");
            return jl_cgval_t();
        }
        assert(jl_is_method_instance(mi));
        if (mi == ctx.linfo) {
            // handle self-recursion specially (TODO: assuming ci is a valid invoke for mi?)
            Function *f = ctx.f;
            FunctionType *ft = f->getFunctionType();
            if (ft == ctx.types().T_jlfunc) {
                Value *ret = emit_jlcall(ctx, f, nullptr, argv, nargs, julia_call);
                result = update_julia_type(ctx, mark_julia_type(ctx, ret, true, ctx.rettype), rt);
            }
            else if (ft == ctx.types().T_jlfuncparams) {
                Value *ret = emit_jlcall(ctx, f, ctx.spvals_ptr, argv, nargs, julia_call2);
                result = update_julia_type(ctx, mark_julia_type(ctx, ret, true, ctx.rettype), rt);
            }
            else {
                unsigned return_roots = 0;
                jl_returninfo_t::CallingConv cc = jl_returninfo_t::CallingConv::Boxed;
                StringRef protoname = f->getName();
                result = emit_call_specfun_other(ctx, mi, ctx.rettype, protoname, argv, nargs, &cc, &return_roots, rt);
            }
            handled = true;
        }
        else {
            if (ci) {
                jl_code_instance_t *codeinst = (jl_code_instance_t*)ci;
                auto invoke = jl_atomic_load_acquire(&codeinst->invoke);
                 // check if we know how to handle this specptr
                if (invoke == jl_fptr_const_return_addr) {
                    result = mark_julia_const(ctx, codeinst->rettype_const);
                }
                else {
                    bool specsig, needsparams;
                    std::tie(specsig, needsparams) = uses_specsig(get_ci_abi(codeinst), mi, codeinst->rettype, ctx.params->prefer_specsig);
                    if (needsparams) {
                        // `jl_invoke` dispatches natively, so a foreign CI must be called through itself
                        Value *r = codeinst->owner != jl_nothing
                            ? emit_jlcall(ctx, jlinvoketarget_func, track_pjlvalue(ctx, literal_pointer_val(ctx, ci)), argv, nargs, julia_call2)
                            : emit_jlcall(ctx, jlinvoke_func, track_pjlvalue(ctx, literal_pointer_val(ctx, (jl_value_t*)mi)), argv, nargs, julia_call2);
                        result = mark_julia_type(ctx, r, true, rt);
                    }
                    else {
                        StringRef protoname = ctx.emission_context.get_call_target(
                            codeinst, specsig, always_inline);
                        jl_returninfo_t::CallingConv cc = jl_returninfo_t::CallingConv::Boxed;
                        unsigned return_roots = 0;
                        if (specsig)
                            result = emit_call_specfun_other(ctx, codeinst, protoname, argv, nargs, &cc, &return_roots, rt);
                        else
                            result = emit_call_specfun_boxed(ctx, codeinst->rettype, protoname, argv, nargs, rt);
                    }
                }
                handled = true;
            }
        }
    }
    if (!handled) {
        Value *r = emit_jlcall(ctx, jlinvoke_func, boxed(ctx, lival), argv, nargs, julia_call2);
        result = mark_julia_type(ctx, r, true, rt);
    }
    if (result.typ == jl_bottom_type) {
#ifndef JL_NDEBUG
        emit_error(ctx, "(INTERNAL ERROR - IR Validity): Returned from function we expected not to.");
#endif
        CreateTrap(ctx.builder);
    }
    return result;
}

static jl_cgval_t emit_invoke_modify(jl_codectx_t &ctx, jl_expr_t *ex, jl_value_t *rt) JL_CANSAFEPOINT
{
    ++EmittedInvokes;
    jl_value_t **args = jl_array_data(ex->args, jl_value_t*);
    size_t arglen = jl_array_dim0(ex->args);
    size_t nargs = arglen - 1;
    assert(arglen >= 2);
    jl_cgval_t lival = emit_expr(ctx, args[0]);
    SmallVector<jl_cgval_t, 0> argv(nargs);
    for (size_t i = 0; i < nargs; ++i) {
        argv[i] = emit_expr(ctx, args[i + 1]);
        if (argv[i].typ == jl_bottom_type)
            return jl_cgval_t();
    }
    const jl_cgval_t &f = argv[0];
    if (f.constant) {
        jl_cgval_t ret;
        if (f.constant == BUILTIN(modifyfield)) {
            if (emit_f_opfield(ctx, &ret, BUILTIN(modifyfield), argv, nargs - 1, &lival))
                return ret;
        }
        else if (f.constant == BUILTIN(modifyglobal) || f.constant == BUILTIN(modifyglobal_partition)) {
            if (emit_f_opglobal(ctx, &ret, f.constant, argv, nargs - 1, &lival))
                return ret;
        }
        else if (f.constant == BUILTIN(memoryrefmodify)) {
            if (emit_f_opmemory(ctx, &ret, BUILTIN(memoryrefmodify), argv, nargs - 1, &lival))
                return ret;
        }
        else if (jl_is_intrinsic(f.constant)) {
            JL_I::intrinsic fi = (intrinsic)*(uint32_t*)jl_data_ptr(f.constant);
            if (fi == JL_I::atomic_pointermodify && jl_intrinsic_nargs((int)fi) == nargs - 1) {
                if (emit_atomic_pointerop(ctx, &ret, fi, ArrayRef<jl_cgval_t>(argv).drop_front(), nargs - 1, &lival))
                    return ret;
            }
        }
    }
    Value *oldnew = emit_jlcall(ctx, jlinvokemodify_func, boxed(ctx, lival), argv, nargs, julia_call2);
    return mark_julia_type(ctx, oldnew, true, rt);
}

static jl_cgval_t emit_specsig_oc_call(jl_codectx_t &ctx, jl_value_t *oc_type, jl_value_t *sigtype, MutableArrayRef<jl_cgval_t> argv /*n.b. this mutation is unusual */, size_t nargs) JL_CANSAFEPOINT
{
    jl_datatype_t *oc_argt = (jl_datatype_t *)jl_tparam0(oc_type);
    jl_value_t *oc_rett = jl_tparam1(oc_type);
    jl_svec_t *types = jl_get_fieldtypes((jl_datatype_t*)oc_argt);
    size_t ntypes = jl_svec_len(types);
    for (size_t i = 0; i < nargs-1; ++i) {
        jl_value_t *typ = i >= ntypes ? jl_svecref(types, ntypes-1) : jl_svecref(types, i);
        if (jl_is_vararg(typ))
            typ = jl_unwrap_vararg(typ);
        emit_typecheck(ctx, argv[i+1], typ, "typeassert");
        argv[i+1] = update_julia_type(ctx, argv[i+1], typ);
        if (argv[i+1].typ == jl_bottom_type)
            return jl_cgval_t();
    }
    jl_returninfo_t::CallingConv cc = jl_returninfo_t::CallingConv::Boxed;
    unsigned return_roots = 0;

    // Load specptr
    jl_cgval_t &theArg = argv[0];
    jl_cgval_t closure_specptr = emit_getfield_knownidx(ctx, theArg, 4, (jl_datatype_t*)oc_type, jl_memory_order_notatomic);
    Value *specptr = emit_unbox(ctx, ctx.types().T_size, update_julia_type(ctx, closure_specptr, (jl_value_t*)jl_voidpointer_type));
    specptr = emit_inttoptr(ctx, specptr, ctx.types().T_ptr);
    JL_GC_PUSH1(&sigtype);
    jl_cgval_t r = emit_call_specfun_other(ctx, true, sigtype, oc_rett, specptr, "", argv, nargs,
        &cc, &return_roots, oc_rett);
    JL_GC_POP();
    return r;
}

static jl_cgval_t emit_call(jl_codectx_t &ctx, jl_expr_t *ex, jl_value_t *rt, bool is_promotable) JL_CANSAFEPOINT
{
    ++EmittedCalls;
    jl_value_t **args = jl_array_data(ex->args, jl_value_t*);
    size_t nargs = jl_array_dim0(ex->args);
    assert(nargs >= 1);
    jl_cgval_t f = emit_expr(ctx, args[0]);
    if (f.typ == jl_bottom_type) {
        return jl_cgval_t();
    }

    // a couple intrinsics (really just llvmcall, though partly cglobal too)
    // have non-standard (aka invalid) evaluation semantics, so we must handle these first
    if (f.constant && jl_is_intrinsic(f.constant)) {
        JL_I::intrinsic fi = (intrinsic)*(uint32_t*)jl_data_ptr(f.constant);
        unsigned expected_nargs = jl_intrinsic_nargs((int)fi);
        // with a wrong number of arguments, call `jl_f_intrinsic_call` below, which throws
        if (fi == JL_I::cglobal || !expected_nargs || expected_nargs == nargs - 1)
            return emit_intrinsic(ctx, fi, args, nargs - 1);
    }

    size_t n_generic_args = nargs;
    SmallVector<jl_cgval_t, 0> argv(n_generic_args);
    argv[0] = f;
    for (size_t i = 1; i < nargs; ++i) {
        argv[i] = emit_expr(ctx, args[i]);
        if (argv[i].typ == jl_bottom_type)
            return jl_cgval_t(); // anything past here is unreachable
    }

    if (f.typ == (jl_value_t*)jl_intrinsic_type) {
        Value *ret = emit_jlcall(ctx, prepare_call(jlintrinsic_func), nullptr, argv, nargs, julia_call3);
        setName(ctx.emission_context, ret, "Builtin_ret");
        return mark_julia_type(ctx, ret, true, rt);
    }
    else if (f.constant && jl_isa(f.constant, (jl_value_t*)jl_builtin_type)) {
        jl_cgval_t result;
        bool handled = emit_builtin_call(ctx, &result, f.constant, argv, nargs - 1, rt, ex, is_promotable);
        if (handled)
            return result;
        auto it = builtin_func_map().find(f.constant);
        if (it != builtin_func_map().end()) {
            Value *ret = emit_jlcall(ctx, it->second, Constant::getNullValue(ctx.types().T_prjlvalue), ArrayRef<jl_cgval_t>(argv).drop_front(), nargs - 1, julia_call);
            setName(ctx.emission_context, ret, it->second->name + "_ret");
            return mark_julia_type(ctx, ret, true, rt);
        }
    }

    // handle calling an OpaqueClosure
    if (jl_is_concrete_type(f.typ) && jl_subtype(f.typ, (jl_value_t*)jl_opaque_closure_type)) {
        jl_value_t *oc_argt = jl_tparam0(f.typ);
        jl_value_t *oc_rett = jl_tparam1(f.typ);
        if (jl_is_datatype(oc_argt) && jl_tupletype_length_compat(oc_argt, nargs-1)) {
            jl_value_t *sigtype = jl_argtype_with_function_type((jl_value_t*)f.typ, (jl_value_t*)oc_argt);
            if (uses_specsig(sigtype, false, oc_rett, true)) {
                JL_GC_PUSH1(&sigtype);
                jl_cgval_t r = emit_specsig_oc_call(ctx, f.typ, sigtype, argv, nargs);
                JL_GC_POP();
                return r;
            }
            // TODO: else emit_oc_call
        }
    }
    // emit function and arguments
    Value *callval = emit_jlcall(ctx, jlapplygeneric_func, nullptr, argv, n_generic_args, julia_call);
    return mark_julia_type(ctx, callval, true, rt);
}

// --- accessing and assigning variables ---

static void emit_hasnofield_error_ifnot(jl_codectx_t &ctx, Value *ok, jl_datatype_t *type, jl_cgval_t name)
{
    ++EmittedUndefVarErrors;
    assert(name.typ == (jl_value_t*)jl_symbol_type);
    BasicBlock *err = BasicBlock::Create(ctx.builder.getContext(), "err", ctx.f);
    BasicBlock *ifok = BasicBlock::Create(ctx.builder.getContext(), "ok");
    ctx.builder.CreateCondBr(ok, ifok, err);
    ctx.builder.SetInsertPoint(err);
    ctx.builder.CreateCall(prepare_call(jlhasnofield_func),
                          {mark_callee_rooted(ctx, literal_pointer_val(ctx, (jl_value_t*)type)),
                           mark_callee_rooted(ctx, boxed(ctx, name))});
    ctx.builder.CreateUnreachable();
    ifok->insertInto(ctx.f);
    ctx.builder.SetInsertPoint(ifok);
}

static jl_cgval_t emit_checked_var(jl_codectx_t &ctx, Value *bp, jl_sym_t *name, jl_value_t *scope, bool isvol, const jl_aliasinfo_t &ai, AtomicOrdering order)
{
    LoadInst *v = ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue, bp, Align(sizeof(void*)));
    setName(ctx.emission_context, v, jl_symbol_name(name) + StringRef(".checked"));
    if (isvol)
        v->setVolatile(true);
    v->setOrdering(order == AtomicOrdering::NotAtomic ? AtomicOrdering::Unordered : order);
    mark_load_noundef(v);
    if (ai) {
        ai.decorateInst(v);
    }
    undef_var_error_ifnot(ctx, ctx.builder.CreateIsNotNull(v), name, scope);
    return mark_julia_type(ctx, v, true, jl_any_type);
}

static jl_cgval_t emit_sparam(jl_codectx_t &ctx, size_t i)
{
    if (jl_svec_len(ctx.linfo->sparam_vals) > 0) {
        jl_value_t *e = jl_sparam_defined_value(jl_svecref(ctx.linfo->sparam_vals, i));
        if (e != NULL) {
            return mark_julia_const(ctx, e);
        }
    }
    Value *bp = emit_ptrgep(ctx, maybe_decay_tracked(ctx, ctx.spvals_ptr), i * sizeof(jl_value_t*) + sizeof(jl_svec_t));
    jl_aliasinfo_t ai = ctx.alias().constant;
    Value *sp = ai.decorateInst(ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue, bp, Align(sizeof(void*))));
    setName(ctx.emission_context, sp, "sparam");
    // A SimpleVector slot is an env uncertainty marker: a pinned marker reads
    // as its `==`-representative, an unconstrained one is undefined.
    Value *notmarker = ctx.builder.CreateICmpNE(emit_typeof(ctx, sp, false, true), emit_tagfrom(ctx, jl_simplevector_type));
    BasicBlock *fromBB = ctx.builder.GetInsertBlock();
    BasicBlock *resolveBB = BasicBlock::Create(ctx.builder.getContext(), "sparam_marker", ctx.f);
    BasicBlock *joinBB = BasicBlock::Create(ctx.builder.getContext(), "sparam_join", ctx.f);
    ctx.builder.CreateCondBr(notmarker, joinBB, resolveBB);
    ctx.builder.SetInsertPoint(resolveBB);
    Value *resolved = ctx.builder.CreateCall(prepare_call(jlsparamslotvalue_func), {sp});
    ctx.builder.CreateBr(joinBB);
    ctx.builder.SetInsertPoint(joinBB);
    PHINode *spval = ctx.builder.CreatePHI(ctx.types().T_prjlvalue, 2);
    spval->addIncoming(sp, fromBB);
    spval->addIncoming(resolved, resolveBB);
    setName(ctx.emission_context, spval, "sparam_value");
    Value *isdef = ctx.builder.CreateICmpNE(spval, Constant::getNullValue(ctx.types().T_prjlvalue));
    jl_unionall_t *sparam = (jl_unionall_t*)ctx.linfo->def.method->sig;
    for (size_t j = 0; j < i; j++) {
        sparam = (jl_unionall_t*)sparam->body;
        assert(jl_is_unionall(sparam));
    }
    undef_var_error_ifnot(ctx, isdef, sparam->var->name, (jl_value_t*)jl_static_parameter_sym);
    return mark_julia_type(ctx, spval, true, jl_any_type);
}

static jl_cgval_t emit_isdefined(jl_codectx_t &ctx, jl_value_t *sym, int allow_import) JL_CANSAFEPOINT
{
    Value *isnull = NULL;
    if (jl_is_slotnumber(sym) || jl_is_argument(sym)) {
        size_t sl = jl_slot_number(sym) - 1;
        jl_varinfo_t &vi = ctx.slots[sl];
        if (!vi.usedUndef)
            return mark_julia_const(ctx, jl_true);
        if (vi.boxroot == NULL || vi.pTIndex != NULL) {
            assert(vi.defFlag);
            isnull = ctx.builder.CreateAlignedLoad(getInt1Ty(ctx.builder.getContext()), vi.defFlag, Align(1), vi.isVolatile);
        }
        if (vi.boxroot != NULL) {
            Value *boxed = ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue, vi.boxroot, Align(sizeof(void*)), vi.isVolatile);
            Value *box_isnull = ctx.builder.CreateICmpNE(boxed, Constant::getNullValue(ctx.types().T_prjlvalue));
            if (vi.pTIndex) {
                // value is either boxed in the stack slot, or unboxed in value
                // as indicated by the box being NULL
                isnull = ctx.builder.CreateOr(box_isnull, isnull);
            }
            else {
                isnull = box_isnull;
            }
        }
    }
    else if (jl_is_expr(sym)) {
        assert(((jl_expr_t*)sym)->head == jl_static_parameter_sym && "malformed isdefined expression");
        size_t i = jl_unbox_long(jl_exprarg(sym, 0)) - 1;
        if (jl_svec_len(ctx.linfo->sparam_vals) > 0) {
            jl_value_t *e = jl_svecref(ctx.linfo->sparam_vals, i);
            if (jl_sparam_defined_value(e) != NULL) {
                return mark_julia_const(ctx, jl_true);
            }
        }
        Value *bp = emit_ptrgep(ctx, maybe_decay_tracked(ctx, ctx.spvals_ptr), i * sizeof(jl_value_t*) + sizeof(jl_svec_t));
        jl_aliasinfo_t ai = ctx.alias().constant;
        Value *sp = ai.decorateInst(ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue, bp, Align(sizeof(void*))));
        // defined also for pinned uncertainty markers, matching emit_sparam
        Value *resolved = ctx.builder.CreateCall(prepare_call(jlsparamslotvalue_func), {sp});
        isnull = ctx.builder.CreateICmpNE(resolved, Constant::getNullValue(ctx.types().T_prjlvalue));
    }
    else {
        assert(false && "malformed expression");
    }
    return mark_julia_type(ctx, isnull, false, jl_bool_type);
}

// `is_phic`: this is the slot of a PhiC node. If the value is undefined, it may hold a null box,
// but there is no error for that here, since a PhiC node may copy a value that is never used.
static jl_cgval_t emit_varinfo(jl_codectx_t &ctx, jl_varinfo_t &vi, jl_sym_t *varname, bool is_phic=false) JL_CANSAFEPOINT {
    jl_cgval_t v;
    Value *isnull = NULL;
    if (vi.boxroot == NULL || vi.pTIndex != NULL) {
        if ((!vi.isVolatile && vi.isSA) || vi.isArgument || vi.value.constant || !(vi.value.V || vi.inline_roots)) {
            v = vi.value;
        }
        else {
            // copy value to a non-mutable (non-volatile SSA) location
            // since this might be a union slot, the most convenient approach to copying
            // is to move the whole alloca chunk
            AllocaInst *ssaslot = nullptr;
            // n.b. an all-ghost union has no bits, and so no alias info of its own
            jl_aliasinfo_t slot_ai = vi.value.aliasinfo ? vi.value.aliasinfo : best_aliasinfo(ctx, vi.value.typ);
            if (vi.value.V) {
                auto stack_ai = slot_ai;
                AllocaInst *varslot = cast<AllocaInst>(vi.value.V);
                Type *T = varslot->getAllocatedType();
                assert(!varslot->isArrayAllocation() && "variables not expected to be VLA");
                ssaslot = cast<AllocaInst>(varslot->clone());
                setName(ctx.emission_context, ssaslot, varslot->getName() + StringRef(".ssa"));
                ssaslot->insertAfter(varslot);
                if (vi.isVolatile) {
                    Value *unbox = ctx.builder.CreateAlignedLoad(zext_struct_type(ssaslot->getAllocatedType()), varslot, varslot->getAlign(), true);
                    stack_ai.decorateInst(ctx.builder.CreateAlignedStore(unbox, ssaslot, ssaslot->getAlign()));
                }
                else {
                    const DataLayout &DL = jl_Module->getDataLayout();
                    uint64_t sz = DL.getTypeStoreSize(T);
                    emit_memcpy(ctx, ssaslot, stack_ai, vi.value, sz, ssaslot->getAlign(), varslot->getAlign());
                }
            }
            v = mark_julia_slot(ssaslot, vi.value.typ, nullptr, slot_ai);
        }
        if (vi.pTIndex)
            v.TIndex = ctx.builder.CreateAlignedLoad(getInt8Ty(ctx.builder.getContext()), vi.pTIndex, Align(1), vi.isVolatile);
        if (vi.inline_roots) {
            AllocaInst *varslot = vi.inline_roots;
            size_t nroots = vi.inline_roots_count;
            auto T_prjlvalue = varslot->getAllocatedType();
            if (auto AT = dyn_cast<ArrayType>(T_prjlvalue)) {
                nroots *= AT->getNumElements();
                T_prjlvalue = AT->getElementType();
            }
            assert(T_prjlvalue == ctx.types().T_prjlvalue);
            SmallVector<Value*,0> gcroots(nroots);
            auto roots_ai = ctx.alias().gcframe;
            for (size_t i = 0; i < nroots; i++) {
                Value *ptr = emit_ptrgep(ctx, varslot, i * sizeof(jl_value_t*));
                gcroots[i] = roots_ai.decorateInst(ctx.builder.CreateAlignedLoad(T_prjlvalue, ptr, Align(sizeof(void*)), vi.isVolatile));
            }
            v.inline_roots = jl_gc_roots_t(std::move(gcroots));
        }
        if (vi.usedUndef) {
            assert(vi.defFlag);
            isnull = ctx.builder.CreateAlignedLoad(getInt1Ty(ctx.builder.getContext()), vi.defFlag, Align(1), vi.isVolatile);
        }
    }
    if (vi.boxroot != NULL) {
        Instruction *boxed = ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue, vi.boxroot, Align(sizeof(void*)), vi.isVolatile);
        Value *box_isnull = NULL;
        if (vi.usedUndef)
            box_isnull = ctx.builder.CreateICmpNE(boxed, Constant::getNullValue(ctx.types().T_prjlvalue));
        maybe_mark_load_dereferenceable(boxed, vi.usedUndef || vi.pTIndex || is_phic, vi.value.typ);
        if (vi.pTIndex) {
            // value is either boxed in the stack slot, or unboxed in value
            // as indicated by the box being NULL
            Value *load_unbox = ctx.builder.CreateIsNull(boxed);
            if (vi.usedUndef)
                isnull = ctx.builder.CreateOr(box_isnull, isnull);
            if (v.V) // v.V will be null if it is a union of all ghost values
                v.V = ctx.builder.CreateSelect(load_unbox, decay_derived(ctx, v.V), decay_derived(ctx, boxed));
            else
                v.V = boxed;
            v.Vboxed = boxed;
        }
        else {
            v = mark_julia_type(ctx, boxed, true, vi.value.typ);
            if (vi.usedUndef)
                isnull = box_isnull;
        }
    }
    if (isnull) {
        setName(ctx.emission_context, isnull, jl_symbol_name(varname) + StringRef("_is_null"));
        undef_var_error_ifnot(ctx, isnull, varname, (jl_value_t*)jl_local_sym);
    }
    return v;
}

static jl_cgval_t emit_local(jl_codectx_t &ctx, jl_value_t *slotload) JL_CANSAFEPOINT
{
    size_t sl = jl_slot_number(slotload) - 1;
    jl_varinfo_t &vi = ctx.slots[sl];
    jl_sym_t *sym = slot_symbol(ctx, sl);
    if (sym == jl_unused_sym) {
        // This shouldn't happen in well-formed input, but let's be robust,
        // since we otherwise cause undefined behavior here.
        emit_error(ctx, "(INTERNAL ERROR - IR Validity): Tried to use `#undef#` argument.");
        return jl_cgval_t();
    }
    return emit_varinfo(ctx, vi, sym);
}

static void emit_vi_assignment_unboxed(jl_codectx_t &ctx, jl_varinfo_t &vi, Value *isboxed, const jl_cgval_t &rval_info) JL_CANSAFEPOINT
{
    if (vi.usedUndef)
        store_def_flag(ctx, vi, true);

    if (!vi.value.constant) { // check that this is not a virtual store
        assert(vi.inline_roots || vi.value.ispointer() || (vi.pTIndex && vi.value.V == NULL));
        assert(jl_egal(vi.value.typ, rval_info.typ));
        // store value
        if (vi.pTIndex && vi.value.V) // TODO: use lifetime-end here instead
            ctx.builder.CreateStore(UndefValue::get(cast<AllocaInst>(vi.value.V)->getAllocatedType()), vi.value.V);
        // Sometimes we can get into situations where the LHS and RHS
        // are the same slot. We're not allowed to memcpy in that case
        // due to LLVM bugs.
        // This check should probably mostly catch the relevant situations.
        if (vi.value.V != nullptr ? vi.value.V != rval_info.V : vi.inline_roots != nullptr) {
            jl_aliasinfo_t ai = vi.value.aliasinfo ? vi.value.aliasinfo : best_aliasinfo(ctx, vi.value.typ);
            auto roots_ai = ctx.alias().gcframe;
            if (rval_info.TIndex) {
                if (vi.value.V)
                    emit_unionmove(ctx, vi.value.V, vi.value.typ, ai, rval_info, rval_info.TIndex, /*skip*/isboxed, vi.isVolatile);
                assert(rval_info.inline_roots.size() <= vi.inline_roots_count);
                store_all_roots(ctx, rval_info.inline_roots, vi.inline_roots, roots_ai, vi.isVolatile);
            }
            else {
                Align align(julia_alignment(rval_info.typ));
                split_value_into(ctx, rval_info, align, vi.value.V, align, ai, vi.inline_roots, roots_ai, vi.isVolatile);
            }
        }
    }
    else {
        assert(vi.pTIndex == NULL);
    }
}

static bool phinode_references_known(jl_codectx_t &ctx, jl_value_t *phi, jl_value_t *type, bool isboxed, SmallVectorImpl<size_t> &seen) JL_CANSAFEPOINT;

// Whether a value that is made of the `value` in the IR, which has this `type`, can have `known_typ`: like
// `references_known`, but also for a statement that codegen hasn't seen yet, because it emits a φ-node before the values
// that come from other blocks. `seen` are the statements (times two, plus `isboxed`) that it has looked at.
static bool ir_references_known(jl_codectx_t &ctx, jl_value_t *value, jl_value_t *type, bool isboxed, SmallVectorImpl<size_t> &seen) JL_CANSAFEPOINT
{
    if (!value) // undefined
        return false;
    if (jl_is_quotenode(value))
        return jl_typeof(jl_quotenode_value(value)) == type;
    if (jl_is_argument(value)) {
        const jl_varinfo_t &vi = ctx.slots[jl_slot_number(value) - 1];
        return vi.isArgument && !vi.boxroot && !vi.pTIndex && vi.value.typ == type && references_known(vi.value, isboxed);
    }
    if (!jl_is_ssavalue(value))
        return false;
    size_t id = ((jl_ssavalue_t*)value)->id - 1;
    if (id >= ctx.ssavalue_assigned.size()) // allowed in dead code
        return false;
    if (ctx.ssavalue_assigned[id] && ctx.SAvalues[id].typ == type && references_known(ctx.SAvalues[id], isboxed))
        return true;
    jl_value_t *types = ctx.source->ssavaluetypes;
    if (!jl_is_array(types) || jl_array_ptr_ref(types, id) != type)
        return false;
    if (is_contained(seen, 2 * id + isboxed)) // a loop: only the values that enter it matter
        return true;
    if (seen.size() == 16) // don't spend too much time on this
        return false;
    seen.push_back(2 * id + isboxed);
    jl_value_t *stmt = jl_array_ptr_ref(ctx.code, id);
    if (jl_is_phinode(stmt))
        return phinode_references_known(ctx, stmt, type, isboxed, seen);
    if (!jl_is_expr(stmt))
        return false;
    jl_expr_t *ex = (jl_expr_t*)stmt;
    if (ex->head == jl_invoke_sym) // inference knows the type of the result without a check
        return true;
    if (ex->head != jl_new_sym || !jl_is_concrete_type(type))
        return false;
    if (isboxed)
        return true;
    jl_datatype_t *dt = (jl_datatype_t*)type;
    size_t nf = jl_datatype_nfields(dt);
    if (jl_expr_nargs(ex) != nf + 1) // a reference that isn't set is NULL
        return false;
    for (size_t i = 0; i < nf; i++) {
        jl_value_t *ft = jl_field_type_concrete(dt, i);
        bool isptr = jl_field_isptr(dt, i);
        if ((isptr || jl_type_hasptr(ft)) && !ir_references_known(ctx, jl_exprarg(ex, i + 1), ft, isptr, seen))
            return false;
    }
    return true;
}

static bool phinode_references_known(jl_codectx_t &ctx, jl_value_t *phi, jl_value_t *type, bool isboxed, SmallVectorImpl<size_t> &seen)
{
    jl_array_t *values = (jl_array_t*)jl_fieldref_noalloc(phi, 1);
    for (size_t i = 0; i < jl_array_nrows(values); i++) {
        if (!ir_references_known(ctx, jl_array_ptr_ref(values, i), type, isboxed, seen))
            return false;
    }
    return true;
}

static void emit_phinode_assign(jl_codectx_t &ctx, ssize_t idx, jl_value_t *r) JL_CANSAFEPOINT
{
    jl_value_t *ssavalue_types = (jl_value_t*)ctx.source->ssavaluetypes;
    jl_value_t *phiType = NULL;
    if (jl_is_array(ssavalue_types)) {
        phiType = jl_array_ptr_ref(ssavalue_types, idx);
    }
    else {
        phiType = (jl_value_t*)jl_any_type;
    }
    jl_array_t *edges = (jl_array_t*)jl_fieldref_noalloc(r, 0);
    BasicBlock *BB = ctx.builder.GetInsertBlock();
    auto InsertPt = BB->getFirstInsertionPt();
    if (phiType == jl_bottom_type) {
        return;
    }
    AllocaInst *dest = nullptr;
    SmallVector<PHINode*,0> roots;
    // N.B.: For any memory space, used as a phi,
    // we need to emit space twice here. The reason for this is that
    // phi nodes may be arguments of other phi nodes, so if we don't
    // have two buffers, one may be overwritten before its value is
    // used. Hopefully LLVM will be able to fold this back where legal.
    if (jl_is_uniontype(phiType)) {
        bool allunbox;
        size_t min_align, nbytes, inline_roots;
        dest = try_emit_union_alloca(ctx, ((jl_uniontype_t*)phiType), allunbox, min_align, nbytes, inline_roots);
        if (dest || allunbox || inline_roots) {
            Value *ptr = nullptr;
            PHINode *ptr_phi = nullptr;
            jl_aliasinfo_t ai = union_slot_aliasinfo(ctx, phiType);
            PHINode *Tindex_phi = PHINode::Create(getInt8Ty(ctx.builder.getContext()), jl_array_nrows(edges), "tindex_phi");
            Tindex_phi->insertInto(BB, InsertPt);
            if (inline_roots) {
                roots.resize(inline_roots);
                for (size_t nr = 0; nr < inline_roots; nr++) {
                    auto root_phi = PHINode::Create(ctx.types().T_prjlvalue, jl_array_nrows(edges), "root_phi");
                    root_phi->insertInto(BB, InsertPt);
                    roots[nr] = root_phi;
                }
            }
            if (dest || inline_roots) {
                ptr_phi = PHINode::Create(ctx.types().T_prjlvalue, jl_array_nrows(edges), "ptr_phi");
                ptr_phi->insertInto(BB, InsertPt);
                if (dest) {
                    // With no roots to fill, every edge puts an unboxed member in the slot, even
                    // one that also has a box, so only a value with no index is read from its box.
                    Value *isboxed = inline_roots ? ctx.builder.CreateIsNotNull(ptr_phi) :
                        ctx.builder.CreateICmpEQ(Tindex_phi, ConstantInt::get(getInt8Ty(ctx.builder.getContext()), 0));
                    AllocaInst *phi = cast<AllocaInst>(dest->clone());
                    phi->insertAfter(dest);
                    setName(ctx.emission_context, phi, "union_phi");
                    ctx.builder.CreateMemCpy(phi, Align(min_align), dest, dest->getAlign(), nbytes, false);
                    ctx.builder.CreateLifetimeEnd(dest);
                    ptr = ctx.builder.CreateSelect(isboxed,
                        decay_derived(ctx, ptr_phi),
                        decay_derived(ctx, phi));
                }
                else {
                    ptr = decay_derived(ctx, ptr_phi);
                }
            }
            jl_cgval_t val = mark_julia_slot(ptr, phiType, Tindex_phi, ai, jl_gc_roots_t(ArrayRef(roots)));
            val.Vboxed = ptr_phi;
            ctx.PhiNodes.push_back(std::make_tuple(val, BB, dest, ptr_phi, roots, r));
            ctx.SAvalues[idx] = val;
            ctx.ssavalue_assigned[idx] = true;
            return;
        }
    }
    bool isboxed = !deserves_stack(phiType);
    Type *vtype = isboxed ? ctx.types().T_prjlvalue : julia_type_to_llvm(ctx, phiType);
    // The frontend should really not emit this, but we allow it
    // for convenience.
    if (type_is_ghost(vtype)) {
        assert(jl_is_datatype(phiType) && jl_is_datatype_singleton((jl_datatype_t*)phiType));
        // Skip adding it to the PhiNodes list, since we didn't create one.
        ctx.SAvalues[idx] = mark_julia_const(ctx, ((jl_datatype_t*)phiType)->instance);
        ctx.ssavalue_assigned[idx] = true;
        return;
    }
    jl_cgval_t slot;
    PHINode *value_phi = NULL;
    if (!isboxed && vtype->isAggregateType()) {
        // the value will be moved into dest in the predecessor critical block.
        // here it's moved into phi in the successor (from dest)
        auto tracked = CountTrackedPointers(vtype);
        if (tracked.count) {
            roots.resize(tracked.count);
            assert(tracked.count == split_value_size((jl_datatype_t*)phiType).second);
            for (size_t nr = 0; nr < tracked.count; nr++) {
                auto root_phi = PHINode::Create(ctx.types().T_prjlvalue, jl_array_nrows(edges), "root_phi");
                root_phi->insertInto(BB, InsertPt);
                roots[nr] = root_phi;
            }
        }
        AllocaInst *phi = nullptr;
        if (!tracked.all) {
            Align align(julia_alignment(phiType));
            unsigned nb = jl_datatype_size(phiType);
            bool _mark_lifetime = false; // per-edge markers placed below
            dest = emit_static_alloca(ctx, nb, align, _mark_lifetime);
            setName(ctx.emission_context, dest, [&]() {
                std::string type_str = jl_is_datatype(phiType) ? jl_symbol_name(((jl_datatype_t*)phiType)->name->name) : "<unknown type>";
                return "phi::" + type_str;
            });
            phi = cast<AllocaInst>(dest->clone());
            phi->insertBefore(dest->getIterator());
            setName(ctx.emission_context, phi, [&]() {
                std::string type_str = jl_is_datatype(phiType) ? jl_symbol_name(((jl_datatype_t*)phiType)->name->name) : "<unknown type>";
                return "phi_result::" + type_str;
            });
            ctx.stack_temporaries.push_back(phi);
            ctx.builder.CreateMemCpy(phi, align, dest, align, nb, false);
            ctx.builder.CreateLifetimeEnd(dest);
        }
        slot = mark_julia_slot(phi, phiType, NULL, best_aliasinfo(ctx, phiType), jl_gc_roots_t(ArrayRef(roots)));
    }
    else {
        value_phi = PHINode::Create(vtype, jl_array_nrows(edges), "value_phi");
        value_phi->insertInto(BB, InsertPt);
        slot = mark_julia_type(ctx, value_phi, isboxed, phiType);
    }
    if (isboxed || !roots.empty()) {
        SmallVector<size_t,16> seen{2 * (size_t)idx + isboxed};
        slot.known_typ = phinode_references_known(ctx, r, phiType, isboxed, seen);
    }
    ctx.PhiNodes.push_back(std::make_tuple(slot, BB, dest, value_phi, roots, r));
    ctx.SAvalues[idx] = slot;
    ctx.ssavalue_assigned[idx] = true;
    return;
}

static void emit_phic_slot_clear(jl_codectx_t &ctx, jl_varinfo_t &vi, bool dead=false) JL_CANSAFEPOINT;

static void emit_ssaval_assign(jl_codectx_t &ctx, ssize_t ssaidx_0based, jl_value_t *r) JL_CANSAFEPOINT
{
    assert(!ctx.ssavalue_assigned[ssaidx_0based]);
    if (jl_is_phinode(r)) {
        return emit_phinode_assign(ctx, ssaidx_0based, r);
    }

    jl_cgval_t slot;
    if (jl_is_phicnode(r)) {
        auto it = ctx.phic_slots.find(ssaidx_0based);
        if (it == ctx.phic_slots.end()) {
            it = ctx.phic_slots.emplace(ssaidx_0based, jl_varinfo_t(ctx.builder.getContext())).first;
        }
        slot = emit_varinfo(ctx, it->second, jl_symbol("phic"), /*is_phic*/true);
        // `emit_varinfo` copied the contents somewhere rooted independently of the
        // slot, and this is the only read of it, so the slot is now dead (#52533).
        emit_phic_slot_clear(ctx, it->second, /*dead*/true);
    }
    else {
        slot = emit_expr(ctx, r, ssaidx_0based);
    }
    if (slot.isboxed || slot.TIndex) {
        // see if inference suggested a different type for the ssavalue than the expression
        // e.g. sometimes the information is inconsistent after inlining getfield on a Tuple
        jl_value_t *ssavalue_types = (jl_value_t*)ctx.source->ssavaluetypes;
        if (jl_is_array(ssavalue_types)) {
            jl_value_t *declType = jl_array_ptr_ref(ssavalue_types, ssaidx_0based);
            if (declType != slot.typ) {
                slot = update_julia_type(ctx, slot, declType);
            }
        }
    }
    if (ctx.ssavalue_usecount[ssaidx_0based] != 1) {
        // Some statements only pass on another ssavalue, e.g. a PiNode, `ifelse` or `setfield!`. That value can be
        // promotable because it has one use, but the memory must not be promoted for each use of this one.
        slot.promotion_point = nullptr;
        slot.promotion_ssa = -1;
    }
    ctx.SAvalues[ssaidx_0based] = slot; // now SAvalues[ssaidx_0based] contains the SAvalue
    ctx.ssavalue_assigned[ssaidx_0based] = true;
}

// The tindex for storing a union to a place without a box. `tindex` may be 0, if the value is
// undefined or has a type that is not in the union. The program never reads such a value, but
// `box_union` may still box it, and traps on 0 if there is no box. So use the first type instead.
static Value *inbounds_tindex(jl_codectx_t &ctx, Value *tindex)
{
    return ctx.builder.CreateSelect(ctx.builder.CreateIsNull(tindex),
            ConstantInt::get(getInt8Ty(ctx.builder.getContext()), 0x01), tindex);
}

static void emit_varinfo_assign(jl_codectx_t &ctx, jl_varinfo_t &vi, const jl_cgval_t &rhs, jl_value_t *l=NULL, bool allow_mismatch=false) JL_CANSAFEPOINT
{
    if (!vi.used || vi.value.typ == jl_bottom_type)
        return;

    // convert rval-type to lval-type
    jl_value_t *slot_type = vi.value.typ;
    // If allow_mismatch is set, type mismatches (or null values) will not result in traps.
    // This is used for upsilon nodes, where the destination can have a narrower
    // type than the store, if inference determines that the store is never read.
    jl_cgval_t rval_info = update_julia_type(ctx, rhs, slot_type, allow_mismatch);
    if (rval_info.typ == jl_bottom_type)
        return;

    // compute / store tindex info
    if (vi.pTIndex) {
        rval_info = convert_julia_type_to_union(ctx, rval_info, slot_type, allow_mismatch);
        if (rval_info.typ == jl_bottom_type)
            return;
        Value *tindex = rval_info.TIndex;
        if (allow_mismatch && !vi.boxroot)
            tindex = inbounds_tindex(ctx, tindex);
        ctx.builder.CreateStore(tindex, vi.pTIndex, vi.isVolatile);
    }

    // store boxed variables
    Value *isboxed = NULL;
    if (vi.boxroot) {
        Value *rval;
        if (vi.pTIndex && !rval_info.isboxed) {
            if (rval_info.Vboxed) {
                isboxed = ctx.builder.CreateIsNotNull(rval_info.Vboxed);
                rval = rval_info.Vboxed;
            }
            else {
                rval = Constant::getNullValue(ctx.types().T_prjlvalue);
            }
        }
        else {
            rval = boxed(ctx, rval_info);
        }
        ctx.builder.CreateStore(rval, vi.boxroot, vi.isVolatile);
    }

    // store unboxed variables
    if (!vi.boxroot || (vi.pTIndex && !rval_info.isboxed)) {
        Value *skip = nullptr;
        if (allow_mismatch) {
            if (vi.pTIndex)
                skip = ctx.builder.CreateIsNull(rval_info.TIndex);
            else {
                jl_datatype_t *dt = is_typeofbottom_typealias(vi.value.typ) ?
                    jl_typeofbottom_type : (jl_datatype_t*)vi.value.typ;
                skip = ctx.builder.CreateNot(emit_exactly_isa(ctx, rhs, dt, true));
            }
        }
        emit_guarded_test(ctx, skip ? ctx.builder.CreateNot(skip) : nullptr, nullptr, [&] () JL_CANSAFEPOINT {
            // internally this skips assignment if isboxed is true
            emit_vi_assignment_unboxed(ctx, vi, isboxed, rval_info);
            return nullptr;
        });
    }
    else if (vi.pTIndex && !rval_info.inline_roots.empty()) {
        auto roots_ai = ctx.alias().gcframe;
        assert(rval_info.inline_roots.size() <= vi.inline_roots_count);
        store_all_roots(ctx, rval_info.inline_roots, vi.inline_roots, roots_ai, vi.isVolatile);
    }

    return;
}

// Emit `l = r`, returning the value stored. A partition LHS is a resolved default-order
// `setglobal!` (see `reformulate_globals_pass!`), whose value the statement may still be used for.
static jl_cgval_t emit_assignment(jl_codectx_t &ctx, jl_value_t *l, jl_value_t *r, ssize_t ssaval) JL_CANSAFEPOINT
{
    assert(!jl_is_ssavalue(l));
    jl_cgval_t rval_info = emit_expr(ctx, r, ssaval);
    if (rval_info.typ == jl_bottom_type)
        return jl_cgval_t();

    if (jl_is_slotnumber(l)) {
        int sl = jl_slot_number(l) - 1;
        // it's a local variable
        jl_varinfo_t &vi = ctx.slots[sl];
        emit_varinfo_assign(ctx, vi, rval_info, l);
        return rval_info;
    }

    if (jl_is_binding_partition(l)) {
        jl_binding_partition_t *bpart = (jl_binding_partition_t*)l;
        jl_binding_t *bnd = jl_binding_partition_owner(bpart);
        return emit_globalop(ctx, bnd, bpart, rval_info, jl_cgval_t(),
                             AtomicOrdering::Release, AtomicOrdering::NotAtomic, StoreKind::Set, nullptr);
    }

    jl_module_t *mod;
    jl_sym_t *sym;
    if (jl_is_symbol(l)) {
        mod = ctx.module;
        sym = (jl_sym_t*)l;
    }
    else {
        assert(jl_is_globalref(l));
        mod = jl_globalref_mod(l);
        sym = jl_globalref_name(l);
    }
    // Global variable. Does not need debug info because the debugger knows about
    // its memory location.
    return emit_globalop(ctx, jl_get_module_binding(mod, sym, 1), nullptr, rval_info, jl_cgval_t(),
                         AtomicOrdering::Release, AtomicOrdering::NotAtomic, StoreKind::Set, nullptr);
}

// Drop the gc references a PhiC slot holds, by storing null over them. Only
// valid where the PhiC node can no longer be dynamically observed. When `dead`,
// the slot will never be read again, so only the references need dropping -- the
// union tindex is left stale rather than in bounds, and a slot holding no
// references needs no store at all.
static void emit_phic_slot_clear(jl_codectx_t &ctx, jl_varinfo_t &vi, bool dead) JL_CANSAFEPOINT
{
    if (dead && !vi.boxroot && !vi.inline_roots)
        return;
    if (vi.boxroot) {
        // memory optimization: eagerly clear this gc-root now
        ctx.builder.CreateAlignedStore(Constant::getNullValue(ctx.types().T_prjlvalue), vi.boxroot, Align(sizeof(void*)), true);
    }
    // note that a union slot may carry inline roots alongside its tindex, so this
    // is deliberately not part of the `pTIndex` else-branch below
    if (vi.inline_roots) {
        // memory optimization: make gc pointers re-initialized to NULL
        AllocaInst *ssaroots = vi.inline_roots;
        size_t nroots = vi.inline_roots_count;
        auto T_prjlvalue = ssaroots->getAllocatedType();
        if (auto AT = dyn_cast<ArrayType>(T_prjlvalue)) {
            nroots *= AT->getNumElements();
            T_prjlvalue = AT->getElementType();
        }
        assert(T_prjlvalue == ctx.types().T_prjlvalue);
        Value *nullval = Constant::getNullValue(T_prjlvalue);
        auto stack_ai = ctx.alias().gcframe;
        for (size_t i = 0; i < nroots; i++) {
            stack_ai.decorateInst(ctx.builder.CreateAlignedStore(nullval, emit_ptrgep(ctx, ssaroots, i * sizeof(void*)), ssaroots->getAlign(), true));
        }
    }
    if (vi.pTIndex) {
        if (dead)
            return;
        // We don't care what the contents of the variable are, but it
        // does need to satisfy the union invariants (i.e. inbounds
        // tindex, or 0 with a NULL box for undef).
        ctx.builder.CreateAlignedStore(
            ConstantInt::get(getInt8Ty(ctx.builder.getContext()), vi.boxroot ? 0x00 : 0x01),
            vi.pTIndex, Align(1), true);
    }
    else {
        assert(!vi.value.V || vi.value.constant || vi.value.typ == jl_bottom_type ||
               vi.inline_roots || vi.value.ispointer());
    }
}

static void emit_upsilonnode(jl_codectx_t &ctx, ssize_t phic, jl_value_t *val) JL_CANSAFEPOINT
{
    auto it = ctx.phic_slots.find(phic);
    if (it == ctx.phic_slots.end()) {
        it = ctx.phic_slots.emplace(phic, jl_varinfo_t(ctx.builder.getContext())).first;
    }
    jl_varinfo_t &vi = it->second;
    // If the val is null, we can ignore the store.
    // The middle end guarantees that the value from this
    // upsilon node is not dynamically observed.
    if (val) {
        jl_cgval_t rval_info = emit_expr(ctx, val);
        if (rval_info.typ == jl_bottom_type) {
            // as a special case, PhiC nodes are allowed to use undefined
            // values, since they are just copy operations, so we need to
            // ignore the store (it will not by dynamically observed), while
            // normally, for any other operation result, we'd assume this store
            // was unreachable and dead
            val = NULL;
        }
        else {
            emit_varinfo_assign(ctx, vi, rval_info, NULL, true);
        }
    }
    if (!val)
        emit_phic_slot_clear(ctx, vi);
}

// Clear every PhiC slot of the catch block starting at statement `catch_dest`
// (1-based). Safe once the handler is popped: a catch block is only reached from
// its `EnterNode`, and slot2ssa re-initializes the slots at the top of every
// enter block, so re-entering the region restores them.
static void emit_phic_slots_clear_for_catch(jl_codectx_t &ctx, intptr_t catch_dest) JL_CANSAFEPOINT
{
    auto phics = ctx.phic_slots_for_catch.find(catch_dest);
    if (phics == ctx.phic_slots_for_catch.end())
        return;
    for (int i : phics->second) {
        auto it = ctx.phic_slots.find(i);
        if (it != ctx.phic_slots.end())
            emit_phic_slot_clear(ctx, it->second, /*dead*/true);
    }
}

// --- convert expression to code ---

static jl_cgval_t emit_cfunction(jl_codectx_t &ctx, jl_value_t *output_type, const jl_cgval_t &fexpr, jl_value_t *rt, jl_svec_t *argt) JL_CANSAFEPOINT;

static Value *emit_condition(jl_codectx_t &ctx, const jl_cgval_t &condV, const Twine &msg)
{
    bool isbool = (condV.typ == (jl_value_t*)jl_bool_type);
    if (!isbool) {
        if (condV.TIndex) {
            // check whether this might be bool
            isbool = jl_subtype((jl_value_t*)jl_bool_type, condV.typ);
        }
        emit_typecheck(ctx, condV, (jl_value_t*)jl_bool_type, msg);
    }
    if (isbool) {
        Value *cond = emit_unbox(ctx, getInt1Ty(ctx.builder.getContext()), update_julia_type(ctx, condV, (jl_value_t*)jl_bool_type));
        return ctx.builder.CreateNot(cond);
    }
    if (condV.isboxed) {
        return ctx.builder.CreateICmpEQ(boxed(ctx, condV),
            track_pjlvalue(ctx, literal_pointer_val(ctx, jl_false)));
    }
    // not a boolean (unreachable dead code)
    return PoisonValue::get(getInt1Ty(ctx.builder.getContext()));
}

static Value *emit_condition(jl_codectx_t &ctx, jl_value_t *cond, const Twine &msg) JL_CANSAFEPOINT
{
    return emit_condition(ctx, emit_expr(ctx, cond), msg);
}

static CallInst *emit_gc_preserve_begin(jl_codectx_t &ctx, ArrayRef<Value*> vals)
{
    CallInst *begin = ctx.builder.CreateCall(prepare_call(gc_preserve_begin_func), vals);
    ctx.gc_preserve_begins.push_back(begin);
    return begin;
}

// Add `roots` to the values that `call` keeps alive
static void add_jl_roots(CallInst *call, ArrayRef<Value*> roots)
{
    SmallVector<Value*, 4> operands(roots);
    SmallVector<OperandBundleDef, 2> bundles;
    call->getOperandBundlesAsDefs(bundles);
    // The passes expect at most one of these bundles
    erase_if(bundles, [&] (OperandBundleDef &bundle) {
        if (bundle.getTag() != "jl_roots")
            return false;
        append_range(operands, bundle.inputs());
        return true;
    });
    bundles.emplace_back("jl_roots", operands);
    CallInst *new_call = CallInst::Create(call, bundles, call->getIterator());
    new_call->takeName(call);
    new_call->copyMetadata(*call);
    call->replaceAllUsesWith(new_call);
    call->eraseFromParent();
}

// Lowering ends a `GC.@preserve` region where its body completes, but not where a `return`, `break`,
// `continue`, `@goto` or an error leaves it. LLVM doesn't know that the calls on such a path have
// to stay dominated by the `gc_preserve_begin`: it can sink the same call from two regions into a
// common successor, or copy the `gc_preserve_begin` but not the calls after it. (A `gc_preserve_end`
// after the call prevents both, as long as no pass removes it, since it needs the token of its
// `gc_preserve_begin`, and a token can't be a phi. Marking the `gc_preserve_begin` as `noduplicate`
// would only prevent the copies.)
//
// So use the values once more at the end of these paths, which is where control flow leaves the
// blocks that the `gc_preserve_begin` dominates. Then they are live during the calls, wherever LLVM
// moves those, like other values that are used after a call, unless LLVM finds out that the use is
// never reached.
static void emit_gc_preserve_uses(jl_codectx_t &ctx)
{
    SmallDenseMap<BasicBlock*, SmallVector<CallInst*, 1>, 8> begins, ends;
    for (CallInst *begin : ctx.gc_preserve_begins) {
        begins[begin->getParent()].push_back(begin);
        for (User *end : begin->users())
            ends[cast<Instruction>(end)->getParent()].push_back(begin);
    }
    // Find the regions that are open at the end of each block, from the innermost to the outermost.
    // The immediate dominator has the same ones, except for those that begin or end in the block,
    // so they can share the list. A region with several `gc_preserve_end`s, e.g. a scope with
    // several exits, still counts as open where these paths join. Its values then live longer than
    // needed.
    struct OpenRegion {
        CallInst *begin;
        OpenRegion *next;
    };
    DominatorTree DT(*ctx.f);
    SpecificBumpPtrAllocator<OpenRegion> alloc;
    DenseMap<BasicBlock*, OpenRegion*> open;
    SmallVector<BasicBlock*, 0> bbs;
    for (DomTreeNode *node : depth_first(&DT)) {
        BasicBlock *bb = node->getBlock();
        bbs.push_back(bb);
        OpenRegion *regions = node->getIDom() ? open.lookup(node->getIDom()->getBlock()) : nullptr;
        for (CallInst *begin : begins.lookup(bb))
            regions = new (alloc.Allocate()) OpenRegion{begin, regions};
        for (CallInst *begin : ends.lookup(bb)) {
            // Regions inside of this one can still be open, e.g. if a `break` has left them, or if
            // they end later in this block. Put those back.
            SmallVector<CallInst*, 0> inner;
            for (; regions && regions->begin != begin; regions = regions->next)
                inner.push_back(regions->begin);
            regions = regions ? regions->next : nullptr;
            for (CallInst *call : reverse(inner))
                regions = new (alloc.Allocate()) OpenRegion{call, regions};
        }
        open[bb] = regions;
    }
    // Get the values of the regions that are open at the end of `bb`, but not in `succ`
    auto get_roots = [&] (BasicBlock *bb, BasicBlock *succ) {
        SmallVector<Value*, 4> roots;
        for (OpenRegion *region = open.lookup(bb); region; region = region->next) {
            if (succ && DT.properlyDominates(region->begin->getParent(), succ))
                break;
            append_range(roots, region->begin->args());
        }
        return roots;
    };
    auto emit_use = [&] (Instruction *before, ArrayRef<Value*> roots) {
        ctx.builder.SetInsertPoint(before);
        CallInst *begin = ctx.builder.CreateCall(prepare_call(gc_preserve_begin_func), roots);
        ctx.builder.CreateCall(prepare_call(gc_preserve_end_func), {begin});
        return begin;
    };
    df_iterator_default_set<BasicBlock*> returning;
    for (BasicBlock *bb : bbs) {
        if (succ_empty(bb))
            for (BasicBlock *pred : inverse_depth_first_ext(bb, returning))
                (void)pred;
    }
    // LLVM may find out that a loop in a region is never left, and remove what uses the token or the
    // values after it. Then nothing keeps it from copying the `gc_preserve_begin`, e.g. if it unrolls
    // a loop around the region. If several copies lead to the inner loop, they can't all dominate it,
    // but late GC lowering only preserves the values of those that do. In this order, only the back
    // edge of a loop leads to a visited block, and a region that begins in that block is not around
    // the loop.
    SmallPtrSet<BasicBlock*, 32> visited;
    for (BasicBlock *bb : ReversePostOrderTraversal<Function*>(ctx.f)) {
        visited.insert(bb);
        for (BasicBlock *succ : successors(bb)) {
            if (!visited.count(succ))
                continue;
            for (OpenRegion *region = open.lookup(succ); region; region = region->next) {
                if (region->begin->getParent() != succ)
                    region->begin->setCannotDuplicate();
            }
        }
    }
    for (BasicBlock *bb : bbs) {
        if (!open.lookup(bb))
            continue;
        Instruction *term = bb->getTerminator();
        if (!returning.count(bb)) {
            // An infinite loop, or a block that leads to one, may never leave the region. JuliaLICM can
            // move the use in front of the loop, and then removes its `end`, since the loop has no
            // exit. So LLVM must not copy its `begin`, since the copies can't all dominate the loop.
            emit_use(term, get_roots(bb, nullptr))->setCannotDuplicate();
        }
        else if (succ_empty(bb)) {
            // Nothing can follow a call that LLVM knows not to return, so that has to use the values
            CallInst *noreturn = nullptr;
            for (Instruction &I : *bb) {
                auto *call = dyn_cast<CallInst>(&I);
                if (!call || isa<IntrinsicInst>(call))
                    continue;
                if (call->getType()->isTokenTy())
                    noreturn = nullptr; // the values may not exist before this
                else if (!noreturn && call->doesNotReturn())
                    noreturn = call;
            }
            // Other calls that always throw have a trap after them, and LLVM removes what follows that
            auto *trap = dyn_cast_or_null<IntrinsicInst>(term->getPrevNode());
            if (noreturn)
                add_jl_roots(noreturn, get_roots(bb, nullptr));
            else if (trap && trap->getIntrinsicID() == Intrinsic::trap)
                emit_use(trap, get_roots(bb, nullptr));
            else
                emit_use(term, get_roots(bb, nullptr));
        }
        else {
            SmallVector<BasicBlock*, 2> succs(successors(bb));
            for (BasicBlock *succ : succs) {
                auto roots = get_roots(bb, succ);
                if (!roots.empty())
                    emit_use(succs.size() == 1 ? term : SplitEdge(bb, succ, &DT)->getTerminator(), roots);
            }
        }
    }
    ctx.builder.ClearInsertionPoint();
}

static void emit_stmtpos(jl_codectx_t &ctx, jl_value_t *expr, int ssaval_result) JL_CANSAFEPOINT
{
    if (jl_is_ssavalue(expr) && ssaval_result == -1)
        return; // value not used, no point in attempting codegen for it
    if (jl_is_slotnumber(expr) && ssaval_result == -1) {
        size_t sl = jl_slot_number(expr) - 1;
        jl_varinfo_t &vi = ctx.slots[sl];
        if (vi.usedUndef)
            (void)emit_expr(ctx, expr);
        return;
    }
    if (jl_is_argument(expr) && ssaval_result == -1) {
        return;
    }
    if (jl_is_newvarnode(expr)) {
        jl_value_t *var = jl_fieldref(expr, 0);
        assert(jl_is_slotnumber(var));
        jl_varinfo_t &vi = ctx.slots[jl_slot_number(var)-1];
        if (vi.usedUndef) {
            // create a new uninitialized variable
            Value *lv = vi.boxroot;
            if (lv != NULL)
                ctx.builder.CreateStore(Constant::getNullValue(ctx.types().T_prjlvalue), lv, vi.isVolatile);
            if (lv == NULL || vi.pTIndex != NULL)
                store_def_flag(ctx, vi, false);
        }
        return;
    }
    if (!jl_is_expr(expr)) {
        assert(ssaval_result != -1);
        emit_ssaval_assign(ctx, ssaval_result, expr);
        return;
    }
    jl_expr_t *ex = (jl_expr_t*)expr;
    jl_value_t **args = jl_array_data(ex->args, jl_value_t*);
    jl_sym_t *head = ex->head;
    if (head == jl_meta_sym || head == jl_inbounds_sym || head == jl_coverageeffect_sym
            || head == jl_aliasscope_sym || head == jl_popaliasscope_sym || head == jl_inline_sym || head == jl_noinline_sym) {
        // some expression types are metadata and can be ignored
        // in statement position
        return;
    }
    else if (head == jl_leave_sym) {
        Value *scope_to_restore = nullptr, *token = nullptr;
        SmallVector<AllocaInst*> handler_to_end;
        SmallVector<intptr_t> catch_dests_to_clear;
        for (size_t i = 0; i < jl_expr_nargs(ex); ++i) {
            jl_value_t *arg = args[i];
            if (arg == jl_nothing)
                continue;
            assert(jl_is_ssavalue(arg));
            size_t enter_idx = ((jl_ssavalue_t*)arg)->id - 1;
            jl_value_t *enter_stmt = jl_array_ptr_ref(ctx.code, enter_idx);
            if (enter_stmt == jl_nothing)
                continue;
            if (ctx.scope_restore.count(enter_idx)) {
                std::tie(token, scope_to_restore) = ctx.scope_restore[enter_idx];
                ctx.builder.CreateCall(prepare_call(gc_preserve_end_func), {token});
            }
            if (intptr_t catch_dest = jl_enternode_catch_dest(enter_stmt)) {
                handler_to_end.push_back(ctx.eh_buffers[enter_stmt]);
                // We're not actually setting up the exception frames for these, so
                // we don't need to exit them.
                scope_to_restore = nullptr; // restored by exception handler
                catch_dests_to_clear.push_back(catch_dest);
            }
        }
        ctx.builder.CreateCall(prepare_call(jlleave_noexcept_func), {get_current_task(ctx), ConstantInt::get(getInt32Ty(ctx.builder.getContext()), handler_to_end.size())});
        for (AllocaInst *handler : handler_to_end) {
            ctx.builder.CreateLifetimeEnd(handler);
        }
        // Deferred until after the pop: until then an asynchronous exception could
        // still reach the catch block and observe the cleared slots.
        for (intptr_t catch_dest : catch_dests_to_clear) {
            emit_phic_slots_clear_for_catch(ctx, catch_dest);
        }
        if (scope_to_restore) {
            Value *scope_ptr = get_scope_field(ctx);
#ifdef GC_BARRIER_ON_TASKS
            emit_write_barrier(ctx, get_current_task(ctx), scope_ptr, scope_to_restore);
#else
            // No barrier required: old Tasks are implicitly in the GC remset
#endif
            ctx.alias().mutab_nonconst.decorateInst(
                ctx.builder.CreateAlignedStore(scope_to_restore, scope_ptr, ctx.types().alignof_ptr));
            // This inline restore is the only scope swap not bracketed by the
            // exception-handler save/restore, so it must invalidate the
            // task's cached scoped-default cancellation token itself (see
            // bound_cancel_default in julia_threads.h).
            Value *bcd_ptr = emit_ptrgep(ctx, get_current_task(ctx), offsetof(jl_task_t, bound_cancel_default), "bound_cancel_default");
            ctx.alias().mutab_nonconst.decorateInst(
                ctx.builder.CreateAlignedStore(ConstantInt::get(getInt8Ty(ctx.builder.getContext()), 0), bcd_ptr, Align(1)));
        }
    }
    else if (head == jl_pop_exception_sym) {
        jl_cgval_t excstack_state = emit_expr(ctx, jl_exprarg(expr, 0));
        assert(excstack_state.V && excstack_state.V->getType() == ctx.types().T_size);
        ctx.builder.CreateCall(prepare_call(jl_restore_excstack_func), {get_current_task(ctx), excstack_state.V});
        return;
    }
    else {
        assert(ssaval_result != -1);
        emit_ssaval_assign(ctx, ssaval_result, expr);
    }
}

static std::pair<Function*, Function*> get_oc_function(jl_codectx_t &ctx, jl_method_t *closure_method, jl_tupletype_t *env_t, jl_tupletype_t *argt_typ, jl_value_t *rettype) JL_CANSAFEPOINT
{
    jl_svec_t *sig_args = NULL;
    jl_value_t *sigtype = NULL;
    JL_GC_PUSH2(&sig_args, &sigtype);

    size_t nsig = 1 + jl_svec_len(argt_typ->parameters);
    sig_args = jl_alloc_svec_uninit(nsig);
    jl_svecset(sig_args, 0, env_t);
    for (size_t i = 0; i < jl_svec_len(argt_typ->parameters); ++i) {
        jl_svecset(sig_args, 1+i, jl_svecref(argt_typ->parameters, i));
    }
    sigtype = jl_apply_tuple_type_v(jl_svec_data(sig_args), nsig);

    jl_method_instance_t *mi;
    jl_code_instance_t *ci;

    if (closure_method->source) {
        mi = jl_specializations_get_linfo(closure_method, sigtype, jl_emptysvec);
        ci = (jl_code_instance_t*)jl_rettype_inferred_addr(mi, ctx.source->min_world, ctx.source->max_world);
    }
    else {
        mi = (jl_method_instance_t*)jl_atomic_load_relaxed(&closure_method->specializations);
        assert(jl_is_method_instance(mi));
        ci = jl_atomic_load_relaxed(&mi->cache);
    }
    if (ci == NULL || (jl_value_t*)ci == jl_nothing || ci->rettype != rettype || !jl_egal(sigtype, mi->specTypes)) { // TODO: correctly handle the ABI conversion if rettype != ci->rettype
        JL_GC_POP();
        return std::make_pair((Function*)NULL, (Function*)NULL);
    }

    // method lookup code (similar to emit_invoke, and the inverse of emit_specsig_oc_call)
    bool specsig = uses_specsig(sigtype, false, rettype, true);
    std::string name;
    std::string oc;

    StringRef proto_oc = ctx.emission_context.get_call_target(ci, false, false);

    // Get the fptr1 OC
    Function *F = nullptr;
    if (GlobalValue *V = jl_Module->getNamedValue(proto_oc)) {
        F = cast<Function>(V);
    }
    else {
        F = Function::Create(get_func_sig(ctx.builder.getContext()),
                             Function::ExternalLinkage,
                             proto_oc, jl_Module);
        jl_init_jlfunc(F, ctx.emission_context);
        jl_name_jlfunc_args(ctx.emission_context, F);
        F->setAttributes(AttributeList::get(ctx.builder.getContext(), {get_func_attrs(ctx.builder.getContext()), F->getAttributes()}));
    }

    // Get the specsig (if applicable)
    Function *specF = nullptr;
    bool is_opaque_closure = jl_is_method(mi->def.value) && mi->def.method->is_for_opaque_closure;
    assert(is_opaque_closure);
    if (specsig) {
        StringRef protoname = ctx.emission_context.get_call_target(ci, true, false);
        jl_returninfo_t returninfo = get_specsig_function(ctx.emission_context, jl_Module, nullptr, protoname, mi->specTypes, rettype, is_opaque_closure);
        specF = cast<Function>(returninfo.decl.getCallee());
    }

    JL_GC_POP();
    return std::make_pair(F, specF);
}

// `expr` is not actually clobbered in JL_TRY
JL_GCC_IGNORE_START("-Wclobbered")
static jl_cgval_t emit_expr(jl_codectx_t &ctx, jl_value_t *expr, ssize_t ssaidx_0based)
{
    if (jl_is_symbol(expr)) {
        jl_sym_t *sym = (jl_sym_t*)expr;
        return emit_globalref(ctx, ctx.module, sym, AtomicOrdering::Unordered);
    }
    if (jl_is_slotnumber(expr) || jl_is_argument(expr)) {
        return emit_local(ctx, expr);
    }
    if (jl_is_ssavalue(expr)) {
        ssize_t idx = ((jl_ssavalue_t*)expr)->id - 1;
        assert(idx >= 0);
        if (!ctx.ssavalue_assigned[idx]) {
            ctx.ssavalue_assigned[idx] = true; // (assignment, not comparison test)
            return jl_cgval_t(); // dead code branch
        }
        else {
            return ctx.SAvalues[idx]; // at this point, SAvalues[idx] actually contains the SAvalue
        }
    }
    if (jl_is_globalref(expr)) {
        return emit_globalref(ctx, jl_globalref_mod(expr), jl_globalref_name(expr), AtomicOrdering::Unordered);
    }
    if (jl_is_binding_partition(expr)) {
        return emit_globalref_partition(ctx, (jl_binding_partition_t*)expr);
    }
    if (jl_is_linenode(expr)) {
        jl_error("LineNumberNode in value position");
    }
    if (jl_is_gotonode(expr)) {
        jl_error("GotoNode in value position");
    }
    if (jl_is_gotoifnot(expr)) {
        jl_error("GotoIfNot in value position");
    }
    if (jl_is_pinode(expr)) {
        return update_julia_type(ctx, emit_expr(ctx, jl_fieldref_noalloc(expr, 0)), jl_fieldref_noalloc(expr, 1), true);
    }
    if (!jl_is_expr(expr)) {
        jl_value_t *val = expr;
        if (jl_is_quotenode(expr))
            val = jl_fieldref_noalloc(expr, 0);
        // Toplevel exprs are rooted but because codegen assumes this is constant, it removes the write barriers for this code.
        // This means we have to globally root the value here. (The other option would be to change how we optimize toplevel code)
        jl_temporary_root(ctx, val);
        return mark_julia_const(ctx, val);
    }

    jl_expr_t *ex = (jl_expr_t*)expr;
    jl_value_t **args = jl_array_data(ex->args, jl_value_t*);
    size_t nargs = jl_array_nrows(ex->args);
    jl_sym_t *head = ex->head;
    // this is object-disoriented.
    // however, this is a good way to do it because it should *not* be easy
    // to add new node types.
    if (head == jl_isdefined_sym) {
        assert(nargs == 1 || nargs == 2);
        int allow_import = 1;
        if (nargs == 2) {
            assert(jl_is_bool(args[1]));
            allow_import = args[1] == jl_true;
        }
        return emit_isdefined(ctx, args[0], allow_import);
    }
    else if (head == jl_throw_undef_if_not_sym) {
        assert(nargs == 2 || nargs == 3);
        jl_sym_t *var = (jl_sym_t*)args[0];
        jl_value_t *scope = nargs == 3 ? args[2] : (jl_value_t*)jl_local_sym;
        Value *cond = emit_unbox(ctx, getInt1Ty(ctx.builder.getContext()), update_julia_type(ctx, emit_expr(ctx, args[1]), (jl_value_t*)jl_bool_type));
        if (var == jl_getfield_undefref_sym) {
            raise_exception_unless(ctx, cond,
                literal_pointer_val(ctx, jl_undefref_exception));
        }
        else {
            undef_var_error_ifnot(ctx, cond, var, scope);
        }
        return ghostValue(ctx, jl_nothing_type);
    }
    else if (head == jl_invoke_sym) {
        assert(ssaidx_0based >= 0);
        jl_value_t *expr_t = jl_is_long(ctx.source->ssavaluetypes) ? (jl_value_t*)jl_any_type :
            jl_array_ptr_ref(ctx.source->ssavaluetypes, ssaidx_0based);
        return emit_invoke(ctx, ex, expr_t);
    }
    else if (head == jl_invoke_modify_sym) {
        assert(ssaidx_0based >= 0);
        jl_value_t *expr_t = jl_is_long(ctx.source->ssavaluetypes) ? (jl_value_t*)jl_any_type :
            jl_array_ptr_ref(ctx.source->ssavaluetypes, ssaidx_0based);
        return emit_invoke_modify(ctx, ex, expr_t);
    }
    else if (head == jl_call_sym) {
        jl_value_t *expr_t;
        bool is_promotable = false;
        if (ssaidx_0based < 0)
            // TODO: this case is needed for the call to emit_expr in emit_llvmcall
            expr_t = (jl_value_t*)jl_any_type;
        else {
            expr_t = jl_is_long(ctx.source->ssavaluetypes) ? (jl_value_t*)jl_any_type : jl_array_ptr_ref(ctx.source->ssavaluetypes, ssaidx_0based);
            is_promotable = ctx.ssavalue_usecount[ssaidx_0based] == 1;
        }
        jl_cgval_t res = emit_call(ctx, ex, expr_t, is_promotable);
        // some intrinsics (e.g. typeassert) can return a wider type
        // than what's actually possible
        if (is_promotable && res.promotion_point && res.promotion_ssa == -1) {
            res.promotion_ssa = ssaidx_0based;
        }
        res = update_julia_type(ctx, res, expr_t);
        if (res.typ == jl_bottom_type || expr_t == jl_bottom_type) {
            CreateTrap(ctx.builder);
        }
        return res;
    }
    else if (head == jl_foreigncall_sym) {
        return emit_ccall(ctx, args, jl_array_dim0(ex->args));
    }
    else if (head == jl_foreignglobal_sym) {
        return emit_cglobal(ctx, args, jl_array_dim0(ex->args));
    }
    else if (head == jl_cfunction_sym) {
        assert(nargs == 5);
        jl_cgval_t fexpr_val = emit_expr(ctx, args[1]);
        return emit_cfunction(ctx, args[0], fexpr_val, args[2], (jl_svec_t*)args[3]);
    }
    else if (head == jl_assign_sym) {
        assert(nargs == 2);
        return emit_assignment(ctx, args[0], args[1], ssaidx_0based);
    }
    else if (head == jl_static_parameter_sym) {
        assert(nargs == 1);
        return emit_sparam(ctx, jl_unbox_long(args[0]) - 1);
    }
    else if (head == jl_method_sym) {
        if (nargs == 1) {
            jl_value_t *mn = args[0];
            assert(jl_is_symbol(mn) || jl_is_slotnumber(mn) || jl_is_globalref(mn));

            bool issym = jl_is_symbol(mn);
            bool isglobalref = !issym && jl_is_globalref(mn);
            jl_module_t *mod = ctx.module;
            if (issym || isglobalref) {
                if (isglobalref) {
                    mod = jl_globalref_mod(mn);
                    mn = (jl_value_t*)jl_globalref_name(mn);
                }
                jl_cgval_t gf = mark_julia_type(
                        ctx,
                        ctx.builder.CreateCall(prepare_call(jlgenericfunction_func), {
                            literal_pointer_val(ctx, (jl_value_t*)mod),
                            literal_pointer_val(ctx, (jl_value_t*)mn)
                        }),
                        true,
                        jl_function_type);
                return gf;
            }
            emit_error(ctx, "method: invalid declaration");
            return jl_cgval_t();
        }
        assert(nargs == 3);
        Value *a1 = boxed(ctx, emit_expr(ctx, args[1]));
        Value *a2 = boxed(ctx, emit_expr(ctx, args[2]));
        Value *mdargs[4] = {
            /*argdata*/a1,
            ConstantPointerNull::get(cast<PointerType>(ctx.types().T_prjlvalue)),
            /*code*/a2,
            /*module*/literal_pointer_val(ctx, (jl_value_t*)ctx.module)
        };
        jl_cgval_t meth = mark_julia_type(
            ctx,
            ctx.builder.CreateCall(prepare_call(jlmethod_func), ArrayRef<Value*>(mdargs)),
            true,
            jl_method_type);
        return meth;
    }
    else if (head == jl_new_sym) {
        bool is_promotable = false;
        if (ssaidx_0based >= 0) {
            is_promotable = ctx.ssavalue_usecount[ssaidx_0based] == 1;
        }
        assert(nargs > 0);
        SmallVector<jl_cgval_t, 0> argv(nargs);
        for (size_t i = 0; i < nargs; ++i) {
            argv[i] = emit_expr(ctx, args[i]);
        }
        jl_value_t *ty = argv[0].typ;
        // inline only for an egality-pinned type value (the instance must have
        // exactly the runtime type object, not an `==`-equal rep, #61323) and a
        // number of values that `new` accepts; leave anything else to the runtime
        // call, which checks them
        jl_value_t *tp0 = is_uniquerep_Type(ty) ? jl_some_Type_T(ty) : NULL;
        if (tp0 && jl_is_generic_new_type(tp0) &&
            jl_is_generic_new_nargs((jl_datatype_t*)tp0, nargs - 1)) {
            jl_cgval_t res = emit_new_struct(ctx, tp0, nargs - 1, ArrayRef<jl_cgval_t>(argv).drop_front(), is_promotable);
            if (is_promotable && res.promotion_point && res.promotion_ssa==-1)
                res.promotion_ssa = ssaidx_0based;
            return res;
        }
        Value *val = emit_jlcall(ctx, jlnew_func, nullptr, argv, nargs, julia_call);
        // temporarily mark as `Any`, expecting `emit_ssaval_assign` to update
        // it to the inferred type.
        return mark_julia_type(ctx, val, true, (jl_value_t*)jl_any_type);
    }
    else if (head == jl_splatnew_sym) {
        jl_cgval_t argv[2] = {jl_cgval_t(), jl_cgval_t()};
        assert(nargs == 2);
        argv[0] = emit_expr(ctx, args[0]);
        argv[1] = emit_expr(ctx, args[1]);
        Value *typ = boxed(ctx, argv[0]);
        Value *tup = boxed(ctx, argv[1]);
        Value *val = ctx.builder.CreateCall(prepare_call(jlsplatnew_func), { typ, tup });
        // temporarily mark as `Any`, expecting `emit_ssaval_assign` to update
        // it to the inferred type.
        return mark_julia_type(ctx, val, true, (jl_value_t*)jl_any_type);
    }
    else if (head == jl_new_opaque_closure_sym) {
        assert(nargs >= 5 && "Not enough arguments in new_opaque_closure");
        SmallVector<jl_cgval_t, 5> argv(nargs, jl_cgval_t());
        for (size_t i = 0; i < nargs; ++i) {
            argv[i] = emit_expr(ctx, args[i]);
        }
        const jl_cgval_t &argt = argv[0];
        const jl_cgval_t &lb = argv[1];
        const jl_cgval_t &ub = argv[2];
        // argv[3] - constprop marker not used here
        const jl_cgval_t &source = argv[4];
        if (source.constant == NULL) {
            // For now, we require non-constant source to be handled by using
            // eval. This should probably be a verifier error and an abort here.
            emit_error(ctx, "(INTERNAL ERROR - IR Validity): opaque closure source must be constant");
            return jl_cgval_t();
        }
        // The world can change while a top-level thunk runs (see `latestworld` below), so it
        // leaves finding the code for the world the closure is created in to the runtime.
        // The other conditions must match the checks in `new_opaque_closure`, which throws otherwise.
        bool can_optimize = jl_is_method(ctx.linfo->def.value) &&
            argt.constant != NULL && lb.constant != NULL && ub.constant != NULL &&
            jl_is_tuple_type(argt.constant) && !jl_has_free_typevars(argt.constant) &&
            jl_is_type(lb.constant) && jl_is_type(ub.constant) &&
            !jl_has_free_typevars(lb.constant) && !jl_has_free_typevars(ub.constant) &&
            jl_is_method(source.constant) &&
            ((jl_method_t*)source.constant)->nargs > 0 &&
            jl_is_valid_oc_argtype((jl_tupletype_t*)argt.constant, (jl_method_t*)source.constant);


        if (can_optimize) {
            jl_value_t *closure_t = NULL;
            jl_value_t *env_t = NULL;
            JL_GC_PUSH2(&closure_t, &env_t);

            size_t ncapture_args = nargs-5;
            SmallVector<jl_value_t *, 0> env_component_ts(ncapture_args);
            for (size_t i = 0; i < ncapture_args; ++i) {
                jl_value_t *typ = argv[nargs-ncapture_args+i].typ;
                if (typ == jl_bottom_type) {
                    JL_GC_POP();
                    return jl_cgval_t();
                }
                env_component_ts[i] = typ;
            }

            env_t = jl_apply_tuple_type_v(env_component_ts.data(), ncapture_args);
            // The optimizer sets args[3] (allow_partial) to false if this function has no edge to
            // the code of the closure. This function would then not be invalidated together with
            // that code, so it must not refer to it, and leaves the lookup to the runtime. Methods
            // without source were made from optimized IR, and their code is never invalidated.
            bool has_edge = args[3] == jl_true || ((jl_method_t*)source.constant)->source == NULL;
            // we also need to know the full env type to look up the right specialization
            if (has_edge && jl_is_concrete_type(env_t)) {
                jl_tupletype_t *argt_typ = (jl_tupletype_t*)argt.constant;
                Function *F, *specF;
                std::tie(F, specF) = get_oc_function(ctx, (jl_method_t*)source.constant, (jl_tupletype_t*)env_t, argt_typ, ub.constant);
                if (F) {
                    jl_cgval_t jlcall_ptr = mark_julia_type(ctx, F, false, jl_voidpointer_type);
                    jl_cgval_t world_age = mark_julia_type(ctx, get_tls_world_age(ctx), false, jl_long_type);
                    jl_cgval_t fptr;
                    if (specF)
                        fptr = mark_julia_type(ctx, specF, false, jl_voidpointer_type);
                    else
                        fptr = mark_julia_type(ctx, Constant::getNullValue(ctx.types().T_size), false, jl_voidpointer_type);

                    // TODO: Inline the env at the end of the opaque closure and generate a descriptor for GC
                    jl_cgval_t env = emit_new_struct(ctx, env_t, ncapture_args, ArrayRef<jl_cgval_t>(argv).drop_front(nargs-ncapture_args));

                    jl_cgval_t closure_fields[5] = {
                        env,
                        world_age,
                        source,
                        jlcall_ptr,
                        fptr
                    };

                    closure_t = jl_apply_type2((jl_value_t*)jl_opaque_closure_type, (jl_value_t*)argt_typ, ub.constant);
                    jl_cgval_t ret = emit_new_struct(ctx, closure_t, 5, closure_fields);

                    JL_GC_POP();
                    return ret;
                }
            }
            JL_GC_POP();
        }

        return mark_julia_type(ctx,
                emit_jlcall(ctx, jl_new_opaque_closure_jlcall_func, Constant::getNullValue(ctx.types().T_prjlvalue), argv, nargs, julia_call),
                true, jl_any_type);
    }
    else if (head == jl_exc_sym) {
        assert(nargs == 0);
        return mark_julia_type(ctx,
                ctx.builder.CreateCall(prepare_call(jl_current_exception_func), {get_current_task(ctx)}),
                true, jl_any_type);
    }
    else if (head == jl_copyast_sym) {
        assert(nargs == 1);
        jl_cgval_t ast = emit_expr(ctx, args[0]);
        if (ast.typ != (jl_value_t*)jl_expr_type && ast.typ != (jl_value_t*)jl_any_type) {
            // elide call to jl_copy_ast when possible
            return ast;
        }
        return mark_julia_type(ctx,
                ctx.builder.CreateCall(prepare_call(jlcopyast_func),
                                       boxed(ctx, ast)), true, jl_expr_type);
    }
    else if (head == jl_loopinfo_sym) {
        // parse Expr(:loopinfo, "julia.simdloop", ("llvm.loop.vectorize.width", 4))
        // to LLVM LoopID
        SmallVector<Metadata *, 8> MDs;

        // Reserve first location for self reference to the LoopID metadata node.
        TempMDTuple TempNode = MDNode::getTemporary(ctx.builder.getContext(), {});
        MDs.push_back(TempNode.get());

        for (int i = 0, ie = nargs; i < ie; ++i) {
            Metadata *MD = to_md_tree(args[i], ctx.builder.getContext());
            if (!MD)
                continue;
            // This allows LowerSIMDLoop to set fast-math flags on the reductions of the loop, so
            // ignore it in IEEE mode, as math_builder does for `@fastmath`. The pass can't check
            // the option itself: the object cache is keyed on the IR from before optimization.
            if (jl_options.fast_math == JL_OPTIONS_FAST_MATH_OFF && isa<MDString>(MD) &&
                cast<MDString>(MD)->getString() == "julia.simdloop")
                continue;
            MDs.push_back(MD);
        }

        ctx.LoopID = MDNode::getDistinct(ctx.builder.getContext(), MDs);
        // Replace the temporary node with a self-reference.
        ctx.LoopID->replaceOperandWith(0, ctx.LoopID);
        // Rewrite user-provided hints that LLVM no longer accepts, like the
        // two-operand `llvm.loop.vectorize.enable` form rejected since LLVM 24.
        ctx.LoopID = upgradeInstructionLoopAttachment(*ctx.LoopID);
        return jl_cgval_t();
    }
    else if (head == jl_leave_sym || head == jl_coverageeffect_sym
            || head == jl_pop_exception_sym || head == jl_inbounds_sym
            || head == jl_aliasscope_sym || head == jl_popaliasscope_sym || head == jl_inline_sym || head == jl_noinline_sym) {
        jl_errorf("Expr(:%s) in value position", jl_symbol_name(head));
    }
    else if (head == jl_boundscheck_sym) {
        jl_value_t *def = (nargs == 0) ? jl_true : args[0];
        return mark_julia_const(ctx, bounds_check_enabled(ctx, def) ? jl_true : jl_false);
    }
    else if (head == jl_gc_preserve_begin_sym) {
        SmallVector<jl_cgval_t, 0> argv(nargs);
        for (size_t i = 0; i < nargs; ++i) {
            argv[i] = emit_expr(ctx, args[i]);
        }
        SmallVector<Value*, 0> vals;
        for (size_t i = 0; i < nargs; ++i) {
            // nothing reads the preserved values themselves; only their lifetimes matter
            vals.append(get_gc_roots_for(ctx, argv[i], /*storage_used*/false));
        }
        Value *token = vals.empty()
            ? (Value*)ConstantTokenNone::get(ctx.builder.getContext())
            : emit_gc_preserve_begin(ctx, vals);
        jl_cgval_t tok(token, (jl_value_t*)jl_nothing_type, NULL);
        return tok;
    }
    else if (head == jl_gc_preserve_end_sym) {
        // We only support ssa values as the argument. Everything else will
        // fall back to the default behavior of preserving the argument value
        // until the end of the scope, which is correct, but not optimal.
        if (!jl_is_ssavalue(args[0])) {
            return jl_cgval_t((jl_value_t*)jl_nothing_type);
        }
        jl_cgval_t token = emit_expr(ctx, args[0]);
        assert(token.V->getType()->isTokenTy());
        if (!isa<ConstantTokenNone>(token.V))
            ctx.builder.CreateCall(prepare_call(gc_preserve_end_func), {token.V});
        return jl_cgval_t((jl_value_t*)jl_nothing_type);
    }
    else if (head == jl_latestworld_sym && !jl_is_method(ctx.linfo->def.method)) {
        emit_tls_world_age_store(ctx, emit_world_counter_load(ctx));
        return jl_cgval_t((jl_value_t*)jl_nothing_type);
    }
    else {
        if (jl_is_toplevel_only_expr(expr) &&
            !jl_is_method(ctx.linfo->def.method)) {
            // call interpreter to run a toplevel expr from inside a
            // compiled toplevel thunk.
            Value *args[2] = {
                literal_pointer_val(ctx, (jl_value_t*)ctx.module),
                literal_pointer_val(ctx, expr)
            };
            ctx.builder.CreateCall(prepare_call(jltopeval_func), args);
            return ghostValue(ctx, jl_nothing_type);
        }
        jl_errorf("unsupported or misplaced expression \"%s\" in function %s",
                  jl_symbol_name(head), ctx.name);
    }
    return jl_cgval_t();
}
JL_GCC_IGNORE_STOP

// --- generate function bodies ---

// gc frame emission
static void allocate_gc_frame(jl_codectx_t &ctx, BasicBlock *b0, bool or_new=false) JL_NOTSAFEPOINT
{
    // allocate a placeholder gc instruction
    // this will require the runtime, but it gets deleted later if unused
    ctx.topalloca = ctx.builder.CreateCall(prepare_call(or_new ? jladoptthread_func : jlpgcstack_func));
    ctx.topalloca->setName("pgcstack");
    if (ctx.pgcstack == nullptr)
        ctx.pgcstack = ctx.topalloca;
}

static Value *get_current_task(jl_codectx_t &ctx)
{
    return get_current_task_from_pgcstack(ctx.builder, ctx.pgcstack);
}

// Get PTLS through current task.
static Value *get_current_ptls(jl_codectx_t &ctx)
{
    return get_current_ptls_from_task(ctx.builder, get_current_task(ctx), ctx.tbaa().tbaa_gcframe);
}

// Load `ptls->in_pure_callback`
static LoadInst *emit_in_pure_callback_load(jl_codectx_t &ctx)
{
    Type *T_int16 = getInt16Ty(ctx.builder.getContext());
    Value *field_ptr = emit_ptrgep(ctx, get_current_ptls(ctx),
            offsetof(jl_tls_states_t, in_pure_callback), "in_pure_callback_ptr");
    jl_aliasinfo_t ai = ctx.alias().gcframe;
    return cast<LoadInst>(ai.decorateInst(ctx.builder.CreateAlignedLoad(
            T_int16, field_ptr, Align(sizeof(int16_t)), "in_pure_callback")));
}

// Get the address of the world age of the current task.
// All memory accesses to this field must be tagged tbaa_gcframe (or left untagged).
static Value *get_tls_world_age_field(jl_codectx_t &ctx)
{
    Value *ct = get_current_task(ctx);
    return emit_ptrgep(ctx, ct, offsetof(jl_task_t, world_age), "world_age");
}

// Load the world age of the current task at the current insert point.
static LoadInst *emit_tls_world_age_load(jl_codectx_t &ctx)
{
    jl_aliasinfo_t ai = ctx.alias().gcframe;
    return cast<LoadInst>(ai.decorateInst(ctx.builder.CreateAlignedLoad(
            ctx.types().T_size, get_tls_world_age_field(ctx), ctx.types().alignof_ptr)));
}

// Store the world age of the current task at the current insert point.
static StoreInst *emit_tls_world_age_store(jl_codectx_t &ctx, Value *world)
{
    jl_aliasinfo_t ai = ctx.alias().gcframe;
    return cast<StoreInst>(ai.decorateInst(ctx.builder.CreateAlignedStore(
            world, get_tls_world_age_field(ctx), ctx.types().alignof_ptr)));
}

// Load the global world counter `jl_world_counter` at the current insert point
static LoadInst *emit_world_counter_load(jl_codectx_t &ctx, AtomicOrdering order)
{
    LoadInst *world = ctx.builder.CreateAlignedLoad(ctx.types().T_size,
        prepare_global_in(jl_Module, jlgetworld_global), ctx.types().alignof_ptr);
    world->setOrdering(order);
    return world;
}

// Get the value of the world age of the current task
static Value *get_tls_world_age(jl_codectx_t &ctx)
{
    if (ctx.world_age_at_entry)
        return ctx.world_age_at_entry;
    IRBuilderBase::InsertPointGuard IP(ctx.builder);
    bool toplevel = !jl_is_method(ctx.linfo->def.method);
    if (!toplevel) {
        ctx.builder.SetInsertPoint(ctx.topalloca->getParent(), ++ctx.topalloca->getIterator());
        ctx.builder.SetCurrentDebugLocation(ctx.topalloca->getStableDebugLoc());
    }
    auto *world = emit_tls_world_age_load(ctx);
    if (!toplevel)
        ctx.world_age_at_entry = world;
    return world;
}

static Value *get_scope_field(jl_codectx_t &ctx)
{
    Value *ct = get_current_task(ctx);
    return emit_ptrgep(ctx, ct, offsetof(jl_task_t, scope), "scope");
}

static std::string get_function_name(bool specsig, bool needsparams, const char *unadorned_name, const Triple &TargetTriple)
{
    std::string _funcName;
    raw_string_ostream funcName(_funcName);
    // try to avoid conflicts in the global symbol table
    if (specsig)
        funcName << "julia_"; // api 5
    else if (needsparams)
        funcName << "japi3_";
    else
        funcName << "japi1_";
    if (TargetTriple.isOSLinux()) {
        if (unadorned_name[0] == '@')
            unadorned_name++;
    }
    funcName << unadorned_name << "_" << jl_atomic_fetch_add_relaxed(&globalUniqueGeneratedNames, 1);
    return funcName.str();
}

static void gen_invoke_wrapper(jl_method_instance_t *lam, jl_value_t *abi, jl_value_t *jlretty, jl_value_t *declrt, jl_returninfo_t &f, int retarg, bool is_opaque_closure, StringRef funcName,
        Module *M, jl_codegen_output_t &out) JL_CANSAFEPOINT;

Function *get_or_emit_fptr1(StringRef preal_decl, Module *M)
{
    return cast<Function>(M->getOrInsertFunction(preal_decl, get_func_sig(M->getContext()), get_func_attrs(M->getContext())).getCallee());
}

static Function *emit_modifyhelper(jl_codectx_t &ctx2, const jl_cgval_t &op, const jl_cgval_t &modifyop, jl_value_t *jltype, Type *elty, jl_cgval_t rhs, const Twine &fname, bool gcstack_arg)
{
    Module *M = ctx2.f->getParent();
    jl_codectx_t ctx(ctx2.emission_context);
    SmallVector<Type*> ArgTy;
    ArgTy.push_back(elty);
    if (rhs.V)
        ArgTy.push_back(rhs.V->getType());
    if (rhs.Vboxed && !rhs.isboxed) // `V` is the same value if `isboxed`
        ArgTy.push_back(rhs.Vboxed->getType());
    if (rhs.TIndex)
        ArgTy.push_back(rhs.TIndex->getType());
    for (size_t i = 0; i < rhs.inline_roots.size(); i++)
        ArgTy.push_back(rhs.inline_roots.get(ctx2, i)->getType());
    if (gcstack_arg)
        ArgTy.push_back(ctx.builder.getPtrTy());
    FunctionType *FT = FunctionType::get(elty, ArgTy, false);
    Function *w = Function::Create(FT, GlobalVariable::PrivateLinkage, "", M);
    jl_init_function(w, ctx.emission_context);
    w->addFnAttr(Attribute::AlwaysInline);
    w->setUnnamedAddr(GlobalValue::UnnamedAddr::Global);
    Function::arg_iterator AI = w->arg_begin();
    Argument *A = &*AI++;
    // rebuild a copy of rhs from the arguments
    if (rhs.V)
        rhs.V = &*AI++;
    if (rhs.Vboxed)
        rhs.Vboxed = rhs.isboxed ? rhs.V : &*AI++;
    if (rhs.TIndex)
        rhs.TIndex = &*AI++;
    if (!rhs.inline_roots.empty()) {
        SmallVector<Value*,0> new_roots(rhs.inline_roots.size());
        for (size_t i = 0; i < rhs.inline_roots.size(); i++)
            new_roots[i] = &*AI++;
        rhs.inline_roots = jl_gc_roots_t(std::move(new_roots));
    }
    rhs.promotion_point = nullptr;
    rhs.promotion_ssa = -1;
    rhs.typed_data = nullptr;
    if (gcstack_arg) {
        AttrBuilder param(ctx.builder.getContext());
        if (ctx.emission_context.use_swiftcc) {
            w->setCallingConv(CallingConv::Swift);
            param.addAttribute(Attribute::SwiftSelf);
        }
        param.addAttribute("gcstack");
        param.addAttribute(Attribute::NonNull);
        Argument *gcstackarg = &*AI++;
        gcstackarg->addAttrs(param);
        gcstackarg->setName("pgcstack_arg");
        ctx.pgcstack = gcstackarg;
    }
    assert(AI == w->arg_end());
    ctx.f = w;
    ctx.rettype = jltype;
    BasicBlock *b0 = BasicBlock::Create(ctx.builder.getContext(), "top", w);
    ctx.builder.SetInsertPoint(b0);
    DebugLoc noDbg;
    ctx.builder.SetCurrentDebugLocation(noDbg);
    allocate_gc_frame(ctx, b0);
    const jl_cgval_t argv[3] = { op, mark_julia_type(ctx, A, false, jltype), rhs };
    jl_cgval_t ret = emit_invoke(ctx, modifyop, argv, 3, (jl_value_t*)jl_any_type, true);
    emit_typecheck(ctx, ret, jltype, fname);
    ret = update_julia_type(ctx, ret, jltype);
    ctx.builder.CreateRet(emit_unbox(ctx, elty, ret));
    if (ctx.topalloca->use_empty()) {
      ctx.topalloca->eraseFromParent();
      ctx.topalloca = nullptr;
    }
    return w;
}


static Function *emit_tojlinvoke(jl_code_instance_t *codeinst, Value *theFunc, jl_codegen_output_t &out) JL_CANSAFEPOINT
{
    ++EmittedToJLInvokes;
    jl_codectx_t ctx(out);
    std::string name = out.make_name("tojlinvoke");
    Function *f = Function::Create(ctx.types().T_jlfunc,
            GlobalVariable::InternalLinkage,
            name, out.get_module());
    jl_init_jlfunc(f, out);
    jl_name_jlfunc_args(out, f);
    //f->setAlwaysInline();
    ctx.f = f; // for jl_Module
    BasicBlock *b0 = BasicBlock::Create(out.get_context(), "top", f);
    ctx.builder.SetInsertPoint(b0);
    Value *theFarg;

    if (theFunc) {
        theFarg = literal_pointer_val(ctx, (jl_value_t*)codeinst);
    }
    else if (codeinst->owner != jl_nothing) {
        // `jl_invoke` would run the native specialization; a foreign CI must be
        // compiled by its owner, otherwise `jl_invoke_target` errors
        theFunc = prepare_call(jlinvoketarget_func);
        theFarg = literal_pointer_val(ctx, (jl_value_t*)codeinst);
    }
    else {
        jl_method_instance_t *mi = jl_get_ci_mi(codeinst);
        bool is_opaque_closure = jl_is_method(mi->def.value) && mi->def.method->is_for_opaque_closure;
        theFunc = prepare_call(is_opaque_closure ? jlinvokeoc_func : jlinvoke_func);
        theFarg = literal_pointer_val(ctx, (jl_value_t*)mi);
    }
    theFarg = track_pjlvalue(ctx, theFarg);
    auto args = f->arg_begin();
    CallInst *r = ctx.builder.CreateCall(FunctionCallee(jlinvoke_func->_type(out.get_context()), theFunc), { &*args, &*++args, &*++args, theFarg });
    r->setAttributes(jlinvoke_func->_attrs(out.get_context()));
    ctx.builder.CreateRet(r);
    return f;
}

Function *emit_tojlinvoke(jl_code_instance_t *codeinst, StringRef theFptrName, jl_codegen_output_t &out)
{
    Value *theFunc = nullptr;
    auto &M = out.get_module();
    auto &Ctx = out.get_context();
    if (!theFptrName.empty())
        theFunc = M.getOrInsertFunction(theFptrName, jlinvoke_func->_type(Ctx), jlinvoke_func->_attrs(Ctx)).getCallee();
    return emit_tojlinvoke(codeinst, theFunc, out);
}

static jl_value_t *get_oc_type(jl_value_t *calltype, jl_value_t *rettype) JL_CANSAFEPOINT JL_ALWAYS_LEAFTYPE
{
    jl_value_t *argtype = jl_argtype_without_function((jl_value_t*)calltype);
    JL_GC_PUSH1(&argtype);
    jl_value_t *oc_type JL_ALWAYS_LEAFTYPE = jl_apply_type2((jl_value_t*)jl_opaque_closure_type, argtype, rettype);
    JL_GC_PROMISE_ROOTED(oc_type);
    JL_GC_POP();
    return oc_type;
}

static void emit_specsig_to_specsig(
        Function *gf_thunk, jl_returninfo_t::CallingConv cc, unsigned return_roots,
        jl_value_t *calltype, jl_value_t *rettype, bool is_for_opaque_closure,
        jl_codegen_output_t &out,
        Value *target,
        jl_value_t *targetsig,
        jl_value_t *targetrt,
        jl_returninfo_t *targetspec,
        jl_value_t *rettype_const) JL_CANSAFEPOINT
{
    ++EmittedCFuncInvalidates;
    jl_codectx_t ctx(out);
    ctx.f = gf_thunk;

    BasicBlock *b0 = BasicBlock::Create(ctx.builder.getContext(), "top", gf_thunk);
    ctx.builder.SetInsertPoint(b0);
    DebugLoc noDbg;
    ctx.builder.SetCurrentDebugLocation(noDbg);
    Function::arg_iterator AI = gf_thunk->arg_begin();
    size_t nargs = jl_nparams(calltype);
    SmallVector<jl_cgval_t, 0> myargs(nargs);
    if (cc == jl_returninfo_t::SRet || cc == jl_returninfo_t::Union)
        ++AI;
    if (return_roots)
        ++AI;
    if (JL_FEAT_TEST(ctx,gcstack_arg)) {
        ctx.pgcstack = AI;
        ++AI; // gcstack_arg
    }
    allocate_gc_frame(ctx, b0);
    for (size_t i = 0; i < nargs; i++) {
        if (i == 0 && is_for_opaque_closure) {
            // `jt` would be wrong here (it is the captures type), so is not used used for
            // the ABI decisions, but the argument actually will require boxing as its real type
            // which can be exactly recomputed from the specialization, as that defined the ABI
            jl_value_t *oc_type = get_oc_type(calltype, rettype);
            Value *arg_v = &*AI;
            ++AI;
            myargs[i] = mark_julia_slot(arg_v, (jl_value_t*)oc_type, NULL, ctx.alias().constant);
            continue;
        }
        // n.b. calltype is required to be a datatype by construction for specsig
        jl_value_t *jt = jl_nth_slot_type(calltype, i);
        bool isboxed = false;
        Type *et;
        if (deserves_argbox(jt)) {
            et = ctx.types().T_prjlvalue;
            isboxed = true;
        }
        else {
            et = julia_type_to_llvm(ctx, jt);
        }
        if (is_uniquerep_Type(jt)) {
            myargs[i] = mark_julia_const(ctx, jl_some_Type_T(jt));
        }
        else if (type_is_ghost(et)) {
            assert(jl_is_datatype(jt) && jl_is_datatype_singleton((jl_datatype_t*)jt));
            myargs[i] = mark_julia_const(ctx, ((jl_datatype_t*)jt)->instance);
        }
        else {
            Value *arg_v = &*AI;
            ++AI;
            if (!isboxed && deserves_byref(out, et)) {
                auto tracked = CountTrackedPointers(et);
                jl_gc_roots_t roots;
                if (tracked.count && !tracked.all) {
                    roots = make_lazy_gc_roots(&*AI, tracked.count, ctx.alias().constant);
                    ++AI;
                }
                myargs[i] = mark_julia_slot(arg_v, jt, NULL, ctx.alias().constant, std::move(roots));
            }
            else {
                assert(arg_v->getType() == et);
                myargs[i] = mark_julia_type(ctx, arg_v, isboxed, jt);
            }
        }
    }
    assert(AI == gf_thunk->arg_end());
    jl_cgval_t gf_retval;
    if (target || targetspec) {
        if (targetspec == nullptr)
            gf_retval = mark_julia_type(ctx, emit_jlcall(ctx, target, nullptr, myargs, nargs, julia_call), true, targetrt);
        else
            gf_retval = emit_call_specfun_other(ctx, is_for_opaque_closure, targetsig, targetrt, *targetspec, myargs, nargs);
    }
    if (rettype_const)
        gf_retval = mark_julia_const(ctx, rettype_const);
    if (targetrt != rettype) {
        emit_typecheck_cfunction(ctx, gf_retval, rettype, myargs[0]);
        gf_retval = update_julia_type(ctx, gf_retval, rettype);
    }

    switch (cc) {
    case jl_returninfo_t::Boxed:
        ctx.builder.CreateRet(boxed(ctx, gf_retval));
        break;
    case jl_returninfo_t::Register: {
        Type *gfrt = gf_thunk->getReturnType();
        if (gfrt->isVoidTy()) {
            ctx.builder.CreateRetVoid();
        }
        else {
            ctx.builder.CreateRet(emit_unbox(ctx, gfrt, gf_retval));
        }
        break;
    }
    case jl_returninfo_t::SRet: {
        Value *sret = &*gf_thunk->arg_begin();
        Align align(julia_alignment(rettype));
        Value *roots = return_roots ? gf_thunk->arg_begin() + 1 : nullptr; // root1 has type [n x {}*]*
        bool all_roots = return_roots == 0 && !jl_is_pointerfree(rettype);
        split_value_into(ctx, gf_retval, align, sret, align, sret_aliasinfo(ctx, rettype, all_roots), roots, ctx.alias().gcframe);
        ctx.builder.CreateRetVoid();
        break;
    }
    case jl_returninfo_t::Union: {
        Type *retty = gf_thunk->getReturnType();
        jl_cgval_t retvalinfo = convert_julia_type_to_union(ctx, gf_retval, rettype, false);
        if (retvalinfo.typ == jl_bottom_type) {
            CreateTrap(ctx.builder, false);
            break;
        }
        Value *tindex = retvalinfo.TIndex;
        Value *gf_ret = boxed(ctx, gf_retval); // TODO: this is not the most optimal way to emit this
        if (!retvalinfo.inline_roots.empty()) {
            auto roots_ai = ctx.alias().gcframe;
            Argument *roots;
            if (return_roots) {
                roots = gf_thunk->arg_begin() + 1; // root1 has type [n x {}*]*
                assert(retvalinfo.inline_roots.size() <= (size_t)return_roots);
            }
            else {
                roots = gf_thunk->arg_begin(); // root1 has type [n x {}*]*
            }
            store_all_roots(ctx, retvalinfo.inline_roots, roots, roots_ai, false);
        }
        Value *retval = Constant::getNullValue(retty);
        retval = ctx.builder.CreateInsertValue(retval, gf_ret, 0);
        retval = ctx.builder.CreateInsertValue(retval, tindex, 1);
        ctx.builder.CreateRet(retval);
        break;
    }
    case jl_returninfo_t::Ghosts: {
        gf_retval = convert_julia_type_to_union(ctx, gf_retval, rettype, false);
        Value *retval = compute_tindex_unboxed(ctx, gf_retval, rettype);
        ctx.builder.CreateRet(retval);
        break;
    }
    }
    if (ctx.topalloca != ctx.pgcstack && ctx.topalloca->use_empty()) {
       ctx.topalloca->eraseFromParent();
       ctx.topalloca = nullptr;
    }
}

void emit_specsig_to_fptr1(
        Function *gf_thunk, jl_returninfo_t::CallingConv cc, unsigned return_roots,
        jl_value_t *calltype, jl_value_t *rettype, bool is_for_opaque_closure,
        jl_codegen_output_t &out,
        Value *target)
{
    emit_specsig_to_specsig(gf_thunk, cc, return_roots, calltype, rettype, is_for_opaque_closure, out, target, calltype, rettype, nullptr, nullptr);
}

// Helper for JIT linking.
Function *emit_specsig_to_fptr1(jl_codegen_output_t &out, jl_code_instance_t *ci,
                                Value *func)
{
    jl_method_instance_t *mi = jl_get_ci_mi(ci);
    bool is_opaque_closure =
        jl_is_method(mi->def.value) && mi->def.method->is_for_opaque_closure;

    std::string gf_thunk_name =
        get_function_name(true, false, name_from_method_instance(mi), out.TargetTriple);
    gf_thunk_name += "_gfthunk";

    jl_value_t *specTypes = get_ci_abi(ci);
    jl_returninfo_t info =
        get_specsig_function(out, &out.get_module(), nullptr, gf_thunk_name, specTypes,
                             ci->rettype, is_opaque_closure);
    Function *spec_func = cast<Function>(info.decl.getCallee());
    // The reset region of the caller may be open (see mark_reset_safe). Let CancellationLowering drop
    // it before this enters the runtime, to box arguments and to compile `ci`.
    spec_func->addFnAttr("julia.ipo_reset_safe");
    emit_specsig_to_fptr1(spec_func, info.cc, info.return_roots, specTypes, ci->rettype,
                          is_opaque_closure, out, func);
    return spec_func;
}

static void emit_fptr1_wrapper(Module *M, StringRef gf_thunk_name, Value *target, jl_value_t *rettype_const, jl_value_t *declrt, jl_value_t *jlrettype, jl_codegen_output_t &out) JL_CANSAFEPOINT
{
    Function *w = Function::Create(get_func_sig(M->getContext()), GlobalVariable::ExternalLinkage, gf_thunk_name, M);
    jl_init_jlfunc(w, out);
    w->setAttributes(AttributeList::get(M->getContext(), {get_func_attrs(M->getContext()), w->getAttributes()}));
    w->addFnAttr(Attribute::OptimizeNone);
    w->addFnAttr(Attribute::NoInline);

    jl_codectx_t ctx(out);
    ctx.f = w;
    ctx.rettype = declrt;

    BasicBlock *b0 = BasicBlock::Create(ctx.builder.getContext(), "top", w);
    ctx.builder.SetInsertPoint(b0);
    DebugLoc noDbg;
    ctx.builder.SetCurrentDebugLocation(noDbg);
    allocate_gc_frame(ctx, b0);

    jl_cgval_t gf_retval;
    if (target) {
        FunctionCallee theFunc(w->getFunctionType(), target);
        auto args = w->arg_begin();
        CallInst *r = ctx.builder.CreateCall(theFunc, { &*args, &*++args, &*++args }); // cf emit_tojlinvoke
        assert(++args == w->arg_end());
        r->setAttributes(w->getAttributes());
        gf_retval = mark_julia_type(ctx, r, true, jlrettype);
    }
    if (rettype_const)
        gf_retval = mark_julia_const(ctx, rettype_const);
    if (jlrettype != declrt)
        emit_typecheck_cfunction(ctx, gf_retval, declrt, mark_julia_type(ctx, w->getArg(0), true, jl_any_type));
    ctx.builder.CreateRet(boxed(ctx, gf_retval));
}

static void emit_specsig_to_specsig(
        Module *M, StringRef gf_thunk_name,
        jl_value_t *calltype, jl_value_t *rettype, bool is_for_opaque_closure,
        jl_codegen_output_t &out,
        Value *target,
        jl_value_t *targetsig,
        jl_value_t *targetrt,
        jl_returninfo_t *targetspec,
        jl_value_t *rettype_const) JL_CANSAFEPOINT
{
    jl_returninfo_t returninfo = get_specsig_function(out, M, nullptr, gf_thunk_name, calltype, rettype, is_for_opaque_closure);
    Function *gf_thunk = cast<Function>(returninfo.decl.getCallee());
    jl_init_function(gf_thunk, out);
    gf_thunk->setAttributes(AttributeList::get(gf_thunk->getContext(), {returninfo.attrs, gf_thunk->getAttributes()}));
    emit_specsig_to_specsig(gf_thunk, returninfo.cc, returninfo.return_roots, calltype, rettype, is_for_opaque_closure, out, target, targetsig, targetrt, targetspec, rettype_const);
}

std::string emit_abi_converter(jl_codegen_output_t &out, jl_abi_t from_abi, jl_code_instance_t *codeinst, Value *target, bool target_specsig)
{
    // this builds a method that calls a method with the same arguments but a different specsig
    // build a specsig -> specsig converter thunk
    // build a specsig -> arg1 converter thunk
    // build a args1 -> specsig converter thunk (gen_invoke_wrapper)
    // build a args1 -> args1 converter thunk (to add typeassert on result)
    Module *M = &out.get_module();
    bool needsparams = false;
    bool target_is_opaque_closure = false;
    jl_method_instance_t *mi = jl_get_ci_mi(codeinst);
    std::string gf_thunk_name = get_function_name(from_abi.specsig, needsparams, name_from_method_instance(mi), out.TargetTriple);
    gf_thunk_name += "_gfthunk";
    if (target_specsig) {
        jl_value_t *abi = get_ci_abi(codeinst);
        jl_returninfo_t targetspec = get_specsig_function(out, M, target, "", abi, codeinst->rettype, target_is_opaque_closure);
        if (from_abi.specsig)
            emit_specsig_to_specsig(M, gf_thunk_name, from_abi.sigt, from_abi.rt, from_abi.is_opaque_closure, out,
                    target, mi->specTypes, codeinst->rettype, &targetspec, nullptr);
        else
            gen_invoke_wrapper(mi, abi, codeinst->rettype, from_abi.rt, targetspec, -1, from_abi.is_opaque_closure, gf_thunk_name, M, out);
    }
    else {
        if (from_abi.specsig)
            emit_specsig_to_specsig(M, gf_thunk_name, from_abi.sigt, from_abi.rt, from_abi.is_opaque_closure, out,
                    target, mi->specTypes, codeinst->rettype, nullptr, nullptr);
        else
            emit_fptr1_wrapper(M, gf_thunk_name, target, nullptr, from_abi.rt, codeinst->rettype, out);
    }
    return gf_thunk_name;
}

// TODO: Return LLVM function directly
std::string emit_abi_dispatcher(jl_codegen_output_t &out, jl_abi_t from_abi, jl_code_instance_t *codeinst, Value *invoke)
{
    // this builds a method that calls a method with the same arguments but a different specsig
    // build a specsig -> args1 (apply_generic) or invoke (emit_tojlinvoke) call
    // build a args1 -> args1 call (emit_fptr1_wrapper)
    // build a args1 -> invoke call (emit_tojlinvoke)
    Module *M = &out.get_module();
    Value *target;
    if (!codeinst)
        target = prepare_call_in(M, jlapplygeneric_func);
    else
        target = emit_tojlinvoke(codeinst, invoke, out); // TODO: inline this call?
    std::string gf_thunk_name;
    if (codeinst)
        raw_string_ostream(gf_thunk_name) << JL_SYM_INVOKE_SPECSIG << name_from_method_instance(jl_get_ci_mi(codeinst)) << "_";
    else
        raw_string_ostream(gf_thunk_name) << JL_SYM_PROTO_SPECSIG;
    raw_string_ostream(gf_thunk_name) << jl_atomic_fetch_add_relaxed(&globalUniqueGeneratedNames, 1) << "_gfthunk";
    if (from_abi.specsig)
        emit_specsig_to_specsig(M, gf_thunk_name, from_abi.sigt, from_abi.rt, from_abi.is_opaque_closure, out,
                target, from_abi.sigt, codeinst ? codeinst->rettype : (jl_value_t*)jl_any_type, nullptr, nullptr);
    else
        emit_fptr1_wrapper(M, gf_thunk_name, target, nullptr, from_abi.rt, codeinst ? codeinst->rettype : (jl_value_t*)jl_any_type, out);
    return gf_thunk_name;
}

std::string emit_abi_constreturn(jl_codegen_output_t &out, jl_abi_t from_abi, jl_value_t *rettype_const)
{
    Module *M = &out.get_module();
    std::string gf_thunk_name;
    raw_string_ostream(gf_thunk_name) << JL_SYM_SPECPTR_CONST << jl_atomic_fetch_add_relaxed(&globalUniqueGeneratedNames, 1);
    if (from_abi.specsig) {
        emit_specsig_to_specsig(M, gf_thunk_name, from_abi.sigt, from_abi.rt, from_abi.is_opaque_closure, out,
                nullptr, from_abi.sigt, jl_typeof(rettype_const), nullptr, rettype_const);
    }
    else {
        emit_fptr1_wrapper(M, gf_thunk_name, nullptr, rettype_const, from_abi.rt, jl_typeof(rettype_const), out);
    }
    return gf_thunk_name;
}

std::string emit_abi_constreturn(jl_codegen_output_t &out, bool specsig, jl_code_instance_t *codeinst)
{
    jl_value_t *sigt = get_ci_abi(codeinst);
    jl_value_t *rt = codeinst->rettype;

    jl_method_instance_t *mi = jl_get_ci_mi(codeinst);
    bool is_opaque_closure = jl_is_method(mi->def.value) && mi->def.method->is_for_opaque_closure;

    jl_abi_t abi = {sigt, rt, specsig, is_opaque_closure};

    return emit_abi_constreturn(out, abi, codeinst->rettype_const);
}

// (get_abi_converter / method table mutating thread)
// release jl_world_counter
// release theFptr
// release last_world_v
//
// (dispatch site)
// acquire last_world_v
// acquire theFptr
// read jl_world_counter
// if (last_world_v != jl_world_counter)
//   fptr = compute_new_fptr(&last_world_v)
// return fptr()
static jl_cgval_t emit_abi_call(jl_codectx_t &ctx, jl_value_t *declrt, jl_value_t *sigt, ArrayRef<jl_cgval_t> inputargs, size_t nargs) JL_CANSAFEPOINT
{
    jl_cgval_t retval;
    if (sigt) {
        jl_temporary_root(ctx, declrt);
        jl_temporary_root(ctx, sigt);
        assert(nargs == jl_nparams(sigt));
        bool needsparams = false;
        bool is_opaque_closure = false;
        bool specsig = uses_specsig(sigt, needsparams, declrt, ctx.params->prefer_specsig);
        PointerType *T_ptr = ctx.types().T_ptr;
        Type *T_size = ctx.types().T_size;
        Constant *Vnull = ConstantPointerNull::get(T_ptr);
        Module *M = jl_Module;
        ArrayType *T_cfuncdata = ArrayType::get(T_ptr, 8);
        size_t flags = specsig;
        GlobalVariable *cfuncdata = new GlobalVariable(*M, T_cfuncdata, false,
                GlobalVariable::PrivateLinkage,
                ConstantArray::get(T_cfuncdata, {
                    Vnull,
                    Vnull,
                    Vnull,
                    Vnull,
                    Vnull,
                    generic_global_ptr(literal_pointer_val_slot(ctx.emission_context, declrt)),
                    generic_global_ptr(literal_pointer_val_slot(ctx.emission_context, sigt)),
                    literal_static_pointer_val((void*)flags, T_ptr)}));
        Value *last_world_p = ctx.builder.CreateConstInBoundsGEP1_32(ctx.types().T_size, cfuncdata, 1);
        LoadInst *last_world_v = ctx.builder.CreateAlignedLoad(T_size, last_world_p, ctx.types().alignof_ptr);
        last_world_v->setOrdering(AtomicOrdering::Acquire);
        LoadInst *callee = ctx.builder.CreateAlignedLoad(T_ptr, cfuncdata, ctx.types().alignof_ptr);
        callee->setOrdering(AtomicOrdering::Acquire);
        LoadInst *world_v = emit_world_counter_load(ctx, AtomicOrdering::Monotonic);
        emit_tls_world_age_store(ctx, world_v);
        Value *age_not_ok = ctx.builder.CreateICmpNE(last_world_v, world_v);
        Value *target = emit_guarded_test(ctx, age_not_ok, callee, [&] () {
                Function *getcaller = prepare_call(jlgetabiconverter_func);
                CallInst *cw = ctx.builder.CreateCall(getcaller, {get_current_task(ctx), generic_global_ptr(cfuncdata)});
                cw->setAttributes(getcaller->getAttributes());
                return cw;
            });
        jl_abi_t cfuncabi = {sigt, declrt, specsig, is_opaque_closure};
        ctx.emission_context.cfuncs.push_back({cfuncabi, cfuncdata});
        if (specsig) {
            // TODO: could we force this to guarantee passing a box for `f` here (since we
            // know we had it here) and on the receiver end (emit_abi_converter /
            // emit_abi_dispatcher), force it to know that it can simply use this pointer
            // instead of re-boxing it if it needs to the boxed copy of it. This comes up
            // very rarely since usually the ABI calls are concrete and match exactly and
            // aren't closures, but sometimes there are cases like that because of
            // `::Function` de-specialization heuristics, such as for the `Returns` callable
            // given that it is `@nospecialize`.
            jl_returninfo_t targetspec = get_specsig_function(ctx.emission_context, M, target, "", sigt, declrt, is_opaque_closure);
            retval = emit_call_specfun_other(ctx, is_opaque_closure, sigt, declrt, targetspec, inputargs, nargs);
        }
        else {
            retval = mark_julia_type(ctx, emit_jlcall(ctx, target, nullptr, inputargs, nargs, julia_call), true, declrt);
        }
    }
    else {
        // emit a dispatch, in the latest world like above (the world age of the calling task
        // may be older, and is not set at all if the runtime just adopted this thread)
        emit_tls_world_age_store(ctx, emit_world_counter_load(ctx));
        Value *ret = emit_jlcall(ctx, jlapplygeneric_func, NULL, inputargs, nargs, julia_call);
        retval = mark_julia_type(ctx, ret, true, jl_any_type);
        // inline a call to typeassert here
        emit_typecheck_cfunction(ctx, retval, declrt, inputargs[0]);
        retval = update_julia_type(ctx, retval, declrt);
    }
    return retval;
}

static Function *gen_cfun_wrapper(
    Module *into, jl_codegen_output_t &out,
    const function_sig_t &sig, jl_value_t *ff, const char *aliasname,
    jl_value_t *declrt, jl_value_t *sigt,
    jl_unionall_t *unionall_env, jl_svec_t *sparam_vals, jl_array_t **closure_types) JL_CANSAFEPOINT
{
    ++GeneratedCFuncWrappers;
    // Generate a c-callable wrapper
    assert(into);
    size_t nargs = sig.nccallargs;
    const char *name = aliasname ? aliasname : "cfunction";
    bool nest = (!ff || unionall_env);

    std::string funcName = out.make_name(JL_SYM_CFUNCTION, name);

    Module *M = into; // Safe because ctx lock is held by params
    AttributeList attributes = sig.attributes;
    FunctionType *functype;
    if (nest) {
        // add nest parameter (pointer to jl_value_t* data array) after sret arg
        assert(closure_types);
        SmallVector<Type*, 0> fargt_sig(sig.fargt_sig.begin(), sig.fargt_sig.end());

        fargt_sig.insert(fargt_sig.begin() + sig.sret, JuliaType::get_pprjlvalue_ty(M->getContext()));

        // Insert the nest attribute likewise.
        SmallVector<AttributeSet, 0> paramattrs;
        for (size_t i = 0; i < sig.fargt_sig.size(); i++)
            paramattrs.push_back(attributes.getParamAttrs(i));
        paramattrs.insert(paramattrs.begin() + sig.sret, Attributes(M->getContext(), {Attribute::Nest, Attribute::NoUndef}));
        attributes = AttributeList::get(M->getContext(), attributes.getFnAttrs(), attributes.getRetAttrs(), paramattrs);
        functype = FunctionType::get(sig.sret ? getVoidTy(M->getContext()) : sig.prt, fargt_sig, /*isVa*/false);
    }
    else {
        functype = sig.functype(M->getContext());
    }
    Function *cw = Function::Create(functype,
            out.imaging_mode ? GlobalVariable::ExternalLinkage : GlobalVariable::InternalLinkage,
            funcName, M);
    jl_init_function(cw, out);
    cw->setAttributes(AttributeList::get(M->getContext(), {attributes, cw->getAttributes()}));

    jl_codectx_t ctx(out);
    ctx.f = cw;
    ctx.name = name;
    ctx.funcName = name;

    BasicBlock *b0 = BasicBlock::Create(ctx.builder.getContext(), "top", cw);
    ctx.builder.SetInsertPoint(b0);
    DebugLoc noDbg;
    ctx.builder.SetCurrentDebugLocation(noDbg);
    allocate_gc_frame(ctx, b0, true);

    ctx.world_age_at_entry = emit_tls_world_age_load(ctx);

    // first emit code to record the arguments
    Function::arg_iterator AI = cw->arg_begin();
    Value *sretPtr = sig.sret ? &*AI++ : NULL;
    Value *nestPtr = nest ? &*AI++ : NULL;
    SmallVector<jl_cgval_t, 0> inputargs(nargs + 1);
    if (ff) {
        // we need to pass the function object even if (even though) it is a singleton
        inputargs[0] = mark_julia_const(ctx, ff);
    }
    else {
        assert(nest && nestPtr);
        Value *ff = ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue, nestPtr, Align(sizeof(void*)));
        inputargs[0] = mark_julia_type(ctx, ff, true, jl_any_type);
    }
    // XXX: these values may need to be rooted until the end of the function
    jl_value_t *rt1 = NULL;
    jl_value_t *rt2 = NULL;
    JL_GC_PUSH2(&rt1, &rt2);
    for (size_t i = 0; i < nargs; ++i, ++AI) {
        // figure out how to unpack this argument type
        Value *val = &*AI;
        assert(sig.fargt_sig[i + sig.sret] == val->getType());
        jl_cgval_t &inputarg = inputargs[i + 1];
        jl_value_t *jargty = jl_svecref(sig.at, i);
        bool aref = jl_is_abstract_ref_type(jargty);
        if (aref) // a pointer to a value
            jargty = jl_tparam0(jargty);

        // if we know the outer function sparams, try to fill those in now
        // so that the julia_to_native type checks are more likely to be doable (e.g. concrete types) at compile-time
        jl_value_t *jargty_proper = jargty;
        bool static_at = !(unionall_env && jl_has_typevar_from_unionall(jargty, unionall_env));
        if (!static_at) {
            if (sparam_vals) {
                jargty_proper = rt1 = jl_instantiate_type_in_env(jargty, unionall_env, jl_svec_data(sparam_vals));
                assert(jargty_proper != jargty);
                jargty = jargty_proper;
                static_at = true;
            }
            else {
                jargty_proper = rt1 = jl_rewrap_unionall(jargty, (jl_value_t*)unionall_env);
            }
        }

        if (aref) {
            if (jargty == (jl_value_t*)jl_any_type) {
                inputarg = mark_julia_type(ctx,
                        ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue, val, Align(sizeof(void*))),
                        true, jl_any_type);
            }
            else if (static_at && jl_is_concrete_immutable(jargty)) { // anything that could be stored unboxed
                bool isboxed;
                Type *T = julia_type_to_llvm(ctx, jargty, &isboxed);
                assert(!isboxed);
                // a T* (of unknown origin)
                if (type_is_ghost(T)) {
                    inputarg = ghostValue(ctx, jargty);
                }
                else {
                    // make no alignment assumption about pointer from C
                    val = ctx.builder.CreateAlignedLoad(zext_struct_type(T), val, Align(1));
                    inputarg = mark_julia_type(ctx, trunc_struct_helper(ctx, val, T), false, jargty);
                }
            }
            else if (static_at || (!jl_is_typevar(jargty) && (!jl_is_datatype(jargty) || jl_is_abstracttype(jargty) || jl_is_mutable_datatype(jargty)))) {
                // must be a jl_value_t* (because it is mutable or abstract)
                inputarg = mark_julia_type(ctx, maybe_decay_untracked(ctx, val), true, jargty_proper);
            }
            else {
                // allocate val into a new box, if it might not be boxed
                // otherwise preserve / reuse the existing box identity
                // TODO: could inspect `jargty` and eliminate some of these cases
                if (!*closure_types)
                    *closure_types = jl_alloc_vec_any(0);
                jl_array_ptr_1d_push(*closure_types, jargty);
                Value *runtime_dt = ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue,
                        emit_ptrgep(ctx, nestPtr, jl_array_nrows(*closure_types) * ctx.types().sizeof_ptr),
                        Align(sizeof(void*)));
                BasicBlock *boxedBB = BasicBlock::Create(ctx.builder.getContext(), "isboxed", cw);
                BasicBlock *notanyBB = BasicBlock::Create(ctx.builder.getContext(), "not-any", cw);
                BasicBlock *unboxedBB = BasicBlock::Create(ctx.builder.getContext(), "maybe-unboxed", cw);
                BasicBlock *isanyBB = BasicBlock::Create(ctx.builder.getContext(), "any", cw);
                BasicBlock *afterBB = BasicBlock::Create(ctx.builder.getContext(), "after", cw);
                Value *isrtany = ctx.builder.CreateICmpEQ(
                        track_pjlvalue(ctx,literal_pointer_val(ctx, (jl_value_t*)jl_any_type)), runtime_dt);
                ctx.builder.CreateCondBr(isrtany, isanyBB, notanyBB);
                ctx.builder.SetInsertPoint(isanyBB);
                Value *p1 = ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue, val, Align(sizeof(void*)));
                ctx.builder.CreateBr(afterBB);
                isanyBB = ctx.builder.GetInsertBlock(); // could have changed
                ctx.builder.SetInsertPoint(notanyBB);
                Value *isrtboxed = ctx.builder.CreateIsNull(runtime_dt);
                ctx.builder.CreateCondBr(isrtboxed, boxedBB, unboxedBB);
                ctx.builder.SetInsertPoint(boxedBB);
                Value *p2 = track_pjlvalue(ctx, val);
                ctx.builder.CreateBr(afterBB);
                boxedBB = ctx.builder.GetInsertBlock(); // could have changed
                ctx.builder.SetInsertPoint(unboxedBB);
                Value *p3 = emit_new_bits(ctx, runtime_dt, val);
                unboxedBB = ctx.builder.GetInsertBlock(); // could have changed
                ctx.builder.CreateBr(afterBB);
                ctx.builder.SetInsertPoint(afterBB);
                PHINode *p = ctx.builder.CreatePHI(ctx.types().T_prjlvalue, 3);
                p->addIncoming(p1, isanyBB);
                p->addIncoming(p2, boxedBB);
                p->addIncoming(p3, unboxedBB);
                inputarg = mark_julia_type(ctx, p, true, jargty_proper);
            }
        }
        else {
            bool argboxed = sig.fargt_isboxed[i];
            if (argboxed) {
                // a jl_value_t*, even when represented as a struct
                inputarg = mark_julia_type(ctx, val, true, jargty_proper);
            }
            else {
                // something of type T
                // undo whatever we might have done to this poor argument
                assert(jl_is_datatype(jargty));
                if (sig.byRefList[i]) {
                    // unknown alignment from C
                    val = ctx.builder.CreateAlignedLoad(zext_struct_type(sig.fargt[i]), val, Align(1));
                    val = trunc_struct_helper(ctx, val, sig.fargt[i]);
                }
                else {
                    bool issigned = jl_signed_type && jl_subtype(jargty_proper, (jl_value_t*)jl_signed_type);
                    val = llvm_type_rewrite(ctx, val, sig.fargt[i], issigned);
                }
                // passed an unboxed T, but may need something boxed (not valid to be unboxed)
                if (static_at) {
                    bool isboxed;
                    assert(jargty == jargty_proper);
                    (void)julia_type_to_llvm(ctx, jargty, &isboxed);
                    if (isboxed)
                        inputarg = mark_julia_type(ctx,
                                box_ccall_result(ctx, val, literal_pointer_val(ctx, jargty), jargty),
                                true, jargty_proper);
                    else
                        inputarg = mark_julia_type(ctx, val, false, jargty);
                }
                else {
                    if (!*closure_types)
                        *closure_types = jl_alloc_vec_any(0);
                    jl_array_ptr_1d_push(*closure_types, jargty);
                    Value *runtime_dt = ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue,
                            emit_ptrgep(ctx, nestPtr, jl_array_nrows(*closure_types) * ctx.types().sizeof_ptr),
                            Align(sizeof(void*)));
                    Value *strct = box_ccall_result(ctx, val, runtime_dt, jargty);
                    inputarg = mark_julia_type(ctx, strct, true, jargty_proper);
                }
            }
        }
    }
    JL_GC_POP();
    assert(AI == cw->arg_end());

    // Create the call
    jl_cgval_t retval = emit_abi_call(ctx, declrt, sigt, inputargs, nargs + 1);
    bool jlfunc_sret = retval.V && isa<AllocaInst>(retval.V) && !retval.TIndex && retval.inline_roots.empty();
    // The Julia callee writes all of `sizeof`, but a C caller sizes the buffer
    // by the C ABI, which can leave out the padding of a primitive.
    bool fuse_sret = sig.sret && jlfunc_sret &&
        !(jl_is_primitivetype(declrt) && ((jl_datatype_t*)declrt)->layout->flags.haspadding);

    // Prepare the return value
    Value *r;
    if (sig.retboxed) {
        assert(!sig.sret);
        // return a jl_value_t*
        r = boxed(ctx, retval);
    }
    else if (fuse_sret) {
        // fuse the two sret together
        assert(retval.ispointer());
        AllocaInst *result = cast<AllocaInst>(retval.V);
        retval.V = sretPtr;
        result->replaceAllUsesWith(sretPtr);
        result->eraseFromParent();
        r = NULL;
    }
    else if (!type_is_ghost(sig.lrt)) {
        Type *prt = sig.prt;
        bool issigned = jl_signed_type && jl_subtype(declrt, (jl_value_t*)jl_signed_type);
        Value *v = emit_unbox(ctx, sig.lrt, retval);
        r = llvm_type_rewrite(ctx, v, prt, issigned);
        if (sig.sret) {
            ctx.builder.CreateStore(zext_struct(ctx, r), sretPtr);
            r = NULL;
        }
    }
    else {
        r = NULL;
    }

    emit_tls_world_age_store(ctx, ctx.world_age_at_entry);
    ctx.builder.CreateRet(r);

    ctx.builder.SetCurrentDebugLocation(noDbg);
    ctx.builder.ClearInsertionPoint();

    if (nest) {
        funcName += "make";
        Function *cw_make = Function::Create(
                FunctionType::get(getPointerTy(ctx.builder.getContext()), { getPointerTy(ctx.builder.getContext()), ctx.types().T_ppjlvalue }, false),
                out.imaging_mode ? GlobalVariable::ExternalLinkage : GlobalVariable::InternalLinkage,
                funcName, M);
        jl_init_function(cw_make, ctx.emission_context);
        cw_make->getArg(0)->setName("wrapper");
        cw_make->getArg(1)->setName("newval");
        BasicBlock *b0 = BasicBlock::Create(ctx.builder.getContext(), "top", cw_make);
        IRBuilder<> cwbuilder(b0);
        Function::arg_iterator AI = cw_make->arg_begin();
        Argument *Tramp = &*AI; ++AI;
        Argument *NVal = &*AI; ++AI;
        Function *init_trampoline = Intrinsic::getOrInsertDeclaration(cw_make->getParent(), Intrinsic::init_trampoline);
        Function *adjust_trampoline = Intrinsic::getOrInsertDeclaration(cw_make->getParent(), Intrinsic::adjust_trampoline);
        cwbuilder.CreateCall(init_trampoline, {
                Tramp,
                cw,
                NVal,
            });
        cwbuilder.CreateRet(cwbuilder.CreateCall(adjust_trampoline, { Tramp }));
        cw = cw_make;
    }

    return cw;
}

static const char *derive_sigt_name(jl_value_t *jargty)
{
    jl_value_t *tn = jl_argument_datatypename(jargty);
    if (tn == jl_nothing)
        return NULL;
    jl_sym_t *name = ((jl_typename_t*)tn)->singletonname;
    return jl_symbol_name(name);
}

// Get the LLVM Function* for the C-callable entry point for a certain function
// and argument types.
// here argt does not include the leading function type argument
static jl_cgval_t emit_cfunction(jl_codectx_t &ctx, jl_value_t *output_type, const jl_cgval_t &fexpr_val, jl_value_t *declrt, jl_svec_t *argt)
{
    jl_unionall_t *unionall_env = (jl_is_method(ctx.linfo->def.method) && jl_is_unionall(ctx.linfo->def.method->sig))
        ? (jl_unionall_t*)ctx.linfo->def.method->sig
        : NULL;
    jl_svec_t *sparam_vals = NULL;
    if (ctx.spvals_ptr == NULL && jl_svec_len(ctx.linfo->sparam_vals) > 0)
        sparam_vals = ctx.linfo->sparam_vals;

    jl_value_t *rt = declrt;
    if (jl_is_abstract_ref_type(declrt)) {
        declrt = jl_tparam0(declrt);
        if (!verify_ref_type(ctx, declrt, unionall_env, 0, "cfunction")) {
            return jl_cgval_t();
        }
        rt = (jl_value_t*)jl_any_type; // convert return type to jl_value_t*
    }

    // some sanity checking and check whether there's a vararg
    size_t nargt = jl_svec_len(argt);
    bool isVa = (nargt > 0 && jl_is_vararg(jl_svecref(argt, nargt - 1)));
    assert(!isVa); (void)isVa;

    jl_array_t *closure_types = NULL;
    jl_value_t *sigt = NULL; // dispatch-sig = type signature with Ref{} annotations removed and applied to the env
    jl_svec_t *argt_inst = NULL;
    JL_GC_PUSH5(&declrt, &sigt, &rt, &closure_types, &argt_inst);
    // The returned value is checked against `declrt`, which must not contain the
    // static parameters themselves. If their values are not known here, check only
    // the rest of the type.
    if (unionall_env && jl_has_typevar_from_unionall(declrt, unionall_env)) {
        jl_value_t *inst = sparam_vals ?
            jl_instantiate_type_in_env(declrt, unionall_env, jl_svec_data(sparam_vals)) :
            jl_rewrap_unionall(declrt, (jl_value_t*)unionall_env);
        if (sparam_vals && rt == declrt) // not a `Ref`
            rt = inst;
        declrt = inst;
    }
    // Substitute known static-parameter values into the declared argument
    // types up front: the ABI and argument-unpacking decisions below must be
    // made on the same types the call sites use, and `gen_cfun_wrapper` cannot
    // substitute them itself when `unionall_env` is dropped for the
    // non-closure case. (A raw `Ref{S}` element would be unpacked as a plain
    // `jl_value_t*`, while a call site with `S = Any` passes a `jl_value_t**`.)
    if (unionall_env && sparam_vals) {
        for (size_t i = 0; i < nargt; i++) {
            jl_value_t *jargty = jl_svecref(argt, i);
            if (jl_has_typevar_from_unionall(jargty, unionall_env)) {
                if (!argt_inst)
                    argt_inst = jl_svec_copy(argt);
                jl_svecset(argt_inst, i, jl_instantiate_type_in_env(jargty, unionall_env, jl_svec_data(sparam_vals)));
            }
        }
        if (argt_inst)
            argt = argt_inst;
    }
    Type *lrt;
    bool retboxed;
    bool static_rt;
    const std::string err = verify_ccall_sig(
            /* inputs:  */
            rt, (jl_value_t*)argt, unionall_env,
            sparam_vals,
            &ctx.emission_context,
            /* outputs: */
            lrt, ctx.builder.getContext(),
            retboxed, static_rt);
    if (!err.empty()) {
        emit_error(ctx, "cfunction " + err);
        JL_GC_POP();
        return jl_cgval_t();
    }
    if (rt != declrt && rt != (jl_value_t*)jl_any_type)
        jl_temporary_root(ctx, rt);

    function_sig_t sig(lrt, rt, retboxed, false, argt, unionall_env, false, CallingConv::C, false, /*cfunction*/true, &ctx.emission_context);
    assert(sig.fargt.size() + sig.sret == sig.fargt_sig.size());
    if (!sig.err_msg.empty()) {
        emit_error(ctx, sig.err_msg);
        JL_GC_POP();
        return jl_cgval_t();
    }

    // compute+verify the dispatch signature, and see if it depends on the environment sparams
    bool approx = false;
    sigt = (jl_value_t*)jl_alloc_svec(nargt + 1);
    jl_svecset(sigt, 0, fexpr_val.typ);
    if (!fexpr_val.constant && (!jl_is_concrete_type(fexpr_val.typ) || jl_is_kind(fexpr_val.typ)))
        approx = true;
    for (size_t i = 0; i < nargt; i++) {
        jl_value_t *jargty = jl_svecref(argt, i);
        if (jl_is_abstract_ref_type(jargty)) {
            jargty = jl_tparam0(jargty);
            if (!verify_ref_type(ctx, jargty, unionall_env, i + 1, "cfunction")) {
                JL_GC_POP();
                return jl_cgval_t();
            }
        }
        if (unionall_env && jl_has_typevar_from_unionall(jargty, unionall_env)) {
            if (sparam_vals)
                jargty = jl_instantiate_type_in_env(jargty, unionall_env, jl_svec_data(sparam_vals));
            else
                approx = true;
        }
        jl_svecset(sigt, i + 1, jargty);
    }
    if (approx) {
        sigt = NULL;
    }
    else {
        sigt = jl_apply_tuple_type((jl_svec_t*)sigt, 1);
    }
    if (sigt && !(unionall_env && jl_has_typevar_from_unionall(rt, unionall_env))) {
        unionall_env = NULL;
    }

    bool nest = (!fexpr_val.constant || unionall_env);
    if (ctx.emission_context.TargetTriple.isAArch64() || ctx.emission_context.TargetTriple.isARM() || ctx.emission_context.TargetTriple.isPPC64()) {
        if (nest) {
            emit_error(ctx, "cfunction: closures are not supported on this platform");
            JL_GC_POP();
            return jl_cgval_t();
        }
    }
    const char *name = derive_sigt_name(fexpr_val.typ);
    Value *F = gen_cfun_wrapper(
            jl_Module, ctx.emission_context,
            sig, fexpr_val.constant, name,
            declrt, sigt,
            unionall_env, sparam_vals, &closure_types);
    bool outboxed;
    if (nest) {
        // F is actually an init_trampoline function that returns the real address
        // Now fill in the nest parameters
        Value *fobj = boxed(ctx, fexpr_val);
        jl_svec_t *fill = jl_emptysvec;
        if (closure_types) {
            assert(ctx.spvals_ptr);
            size_t n = jl_array_nrows(closure_types);
            fill = jl_alloc_svec_uninit(n);
            for (size_t i = 0; i < n; i++) {
                jl_svecset(fill, i, jl_array_ptr_ref(closure_types, i));
            }
            JL_GC_PUSH1(&fill);
            jl_temporary_root(ctx, (jl_value_t*)fill);
            JL_GC_POP();
        }
        Type *T_htable = ArrayType::get(ctx.types().T_size, sizeof(htable_t) / sizeof(void*));
        GlobalVariable *cache = new GlobalVariable(*jl_Module, T_htable, false,
                               GlobalVariable::PrivateLinkage,
                               ConstantAggregateZero::get(T_htable));
        F = ctx.builder.CreateCall(prepare_call(jlgetcfunctiontrampoline_func), {
                 fobj,
                 literal_pointer_val(ctx, output_type),
                 generic_global_ptr(cache),
                 literal_pointer_val(ctx, (jl_value_t*)fill),
                 F,
                 closure_types ? literal_pointer_val(ctx, (jl_value_t*)unionall_env) : Constant::getNullValue(ctx.types().T_pjlvalue),
                 closure_types ? emit_ptrgep(ctx, decay_derived(ctx, ctx.spvals_ptr), sizeof(jl_svec_t)) : ConstantPointerNull::get(ctx.builder.getPtrTy(AddressSpace::Derived))
             });
        outboxed = true;
    }
    else {
        F = ctx.builder.CreatePtrToInt(F, ctx.types().T_size);
        outboxed = (output_type != (jl_value_t*)jl_voidpointer_type);
        if (outboxed) {
            assert(jl_datatype_size(output_type) == sizeof(void*) * 4);
            Value *strct = emit_allocobj(ctx, (jl_datatype_t*)output_type, true);
            setName(ctx.emission_context, strct, "cfun_result");
            Value *derived_strct = decay_derived(ctx, strct);
            jl_aliasinfo_t ai = best_aliasinfo(ctx, output_type);
            ai.decorateInst(ctx.builder.CreateStore(F, derived_strct));
            ai.decorateInst(ctx.builder.CreateStore(
                ctx.builder.CreatePtrToInt(literal_pointer_val(ctx, fexpr_val.constant), ctx.types().T_size),
                ctx.builder.CreateConstInBoundsGEP1_32(ctx.types().T_size, derived_strct, 1)));
            ai.decorateInst(ctx.builder.CreateStore(Constant::getNullValue(ctx.types().T_size),
                    ctx.builder.CreateConstInBoundsGEP1_32(ctx.types().T_size, derived_strct, 2)));
            ai.decorateInst(ctx.builder.CreateStore(Constant::getNullValue(ctx.types().T_size),
                    ctx.builder.CreateConstInBoundsGEP1_32(ctx.types().T_size, derived_strct, 3)));
            F = strct;
        }
    }
    JL_GC_POP();
    return mark_julia_type(ctx, F, outboxed, output_type);
}

// do codegen to create a C-callable alias/wrapper, or if sysimg_handle is set,
// restore one from a loaded system image.
const char *jl_generate_ccallable(jl_codegen_output_t &out, jl_value_t *nameval, jl_value_t *declrt, jl_value_t *sigt)
{
    ++GeneratedCCallables;
    jl_datatype_t *ft = (jl_datatype_t*)jl_tparam0(sigt);
    assert(jl_is_datatype(ft));
    jl_value_t *ff = ft->instance;
    assert(ff);
    const char *name = !jl_is_string(nameval) ? jl_symbol_name(ft->name->singletonname) : jl_string_data(nameval);
    // The caller is expected to reject duplicate names with a better message. LLVM would
    // rename the second definition (to `name.1`) instead of failing, exporting whichever
    // one happened to come first.
    if (out.get_module().getNamedValue(name))
        jl_errorf("@ccallable: cannot export `%s` as \"%s\": the output already defines a symbol with that name",
                  jl_symbol_name(ft->name->singletonname), name);
    jl_value_t *crt = declrt;
    if (jl_is_abstract_ref_type(declrt)) {
        declrt = jl_tparam0(declrt);
        crt = (jl_value_t*)jl_any_type;
    }
    bool toboxed;
    Type *lcrt = _julia_struct_to_llvm(&out, out.get_context(), crt, &toboxed);
    if (toboxed)
        lcrt = JuliaType::get_prjlvalue_ty(lcrt->getContext());
    size_t nargs = jl_nparams(sigt)-1;
    jl_svec_t *argtypes = NULL;
    JL_GC_PUSH1(&argtypes);
    argtypes = jl_alloc_svec(nargs);
    for (size_t i = 0; i < nargs; i++) {
        jl_svecset(argtypes, i, jl_tparam(sigt, i+1));
    }
    jl_value_t *err;
    { // scope block for sig
        function_sig_t sig(lcrt, crt, toboxed, false,
                           argtypes, NULL, false, CallingConv::C, false, /*cfunction*/true, &out);
        if (sig.err_msg.empty()) {
            //Safe b/c out holds context lock
            Function *cw = gen_cfun_wrapper(&out.get_module(), out, sig, ff, name, declrt, sigt, NULL, NULL, NULL);
            auto alias =
                GlobalAlias::create(cw->getValueType(), cw->getType()->getAddressSpace(),
                                    GlobalValue::ExternalLinkage, name, cw,
                                    &out.get_module());
            if (out.TargetTriple.isOSBinFormatCOFF()) {
                alias->setDLLStorageClass(GlobalValue::DLLStorageClassTypes::DLLExportStorageClass);
            }
            JL_GC_POP();
            return name;
        }
        err = jl_get_exceptionf(jl_errorexception_type, "%s", sig.err_msg.c_str());
    }
    jl_throw(err);
}

// generate a julia-callable function that calls f (AKA lam)
// if is_opaque_closure, then generate the OC invoke, rather than a real invoke
static void gen_invoke_wrapper(jl_method_instance_t *lam, jl_value_t *abi, jl_value_t *jlretty, jl_value_t *declrt, jl_returninfo_t &f, int retarg, bool is_opaque_closure, StringRef funcName,
        Module *M, jl_codegen_output_t &out)
{
    ++GeneratedInvokeWrappers;
    Function *w = Function::Create(get_func_sig(M->getContext()), GlobalVariable::ExternalLinkage, funcName, M);
    jl_init_jlfunc(w, out);
    jl_name_jlfunc_args(out, w);
    w->setAttributes(AttributeList::get(M->getContext(), {get_func_attrs(M->getContext()), w->getAttributes()}));
    w->addFnAttr(Attribute::OptimizeNone);
    w->addFnAttr(Attribute::NoInline);
    Function::arg_iterator AI = w->arg_begin();
    Value *funcArg = &*AI++;
    Value *argArray = &*AI++;
    Value *argCount = &*AI++; (void)argCount; // unused
    //Value *mfunc = &*AI++; (void)mfunc; // unused
    assert(AI == w->arg_end());

    jl_codectx_t ctx(out);
    ctx.f = w;
    ctx.linfo = lam;
    ctx.rettype = jlretty;

    BasicBlock *b0 = BasicBlock::Create(ctx.builder.getContext(), "top", w);
    ctx.builder.SetInsertPoint(b0);
    DebugLoc noDbg;
    ctx.builder.SetCurrentDebugLocation(noDbg);
    allocate_gc_frame(ctx, b0);

    size_t nargs = jl_nparams(abi);
    SmallVector<jl_cgval_t, 0> argv(nargs);
    jl_aliasinfo_t ai = ctx.alias().constant;
    for (size_t i = 0; i < nargs; ++i) {
        if (i == 0 && is_opaque_closure) {
            jl_value_t *oc_type = (jl_value_t*)jl_any_type; // more accurately: get_oc_type(lam->specTypes, jlretty)
            argv[i] = mark_julia_slot(funcArg, oc_type, NULL, ctx.alias().constant);
            continue;
        }
        jl_value_t *ty = jl_nth_slot_type(abi, i);
        Value *theArg;
        if (i == 0) {
            theArg = funcArg;
        }
        else {
            Value *argPtr = emit_ptrgep(ctx, argArray, (i - 1) * ctx.types().sizeof_ptr);
            theArg = ai.decorateInst(maybe_mark_load_dereferenceable(
                    ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue, argPtr, Align(sizeof(void*))),
                    false,
                    ty));
        }
        argv[i] = mark_julia_type(ctx, theArg, true, ty);
    }
    jl_cgval_t retval = emit_call_specfun_other(ctx, is_opaque_closure, abi, jlretty, f, argv, nargs);
    if (declrt != jlretty) {
        emit_typecheck_cfunction(ctx, retval, declrt, argv[0]);
        retval = update_julia_type(ctx, retval, declrt);
    }
    if (retarg != -1) {
        Value *theArg;
        if (retarg == 0)
            theArg = funcArg;
        else
            theArg = ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue,
                    emit_ptrgep(ctx, argArray, (retarg - 1) * ctx.types().sizeof_ptr),
                    Align(sizeof(void*)));
        retval = mark_julia_type(ctx, theArg, true, jl_any_type);
    }
    if (retval.typ == jl_bottom_type)
        CreateTrap(ctx.builder, false);
    else
        ctx.builder.CreateRet(boxed(ctx, retval));
    if (ctx.topalloca != ctx.pgcstack && ctx.topalloca->use_empty()) {
       ctx.topalloca->eraseFromParent();
       ctx.topalloca = nullptr;
    }
}

jl_returninfo_t get_specsig_function(jl_codegen_output_t &out, Module *M, Value *fval, StringRef name, jl_value_t *sig, jl_value_t *jlrettype, bool is_opaque_closure,
        ArrayRef<const char*> ArgNames, unsigned nreq)
{
    bool gcstack_arg = out.params->gcstack_arg;
    jl_returninfo_t props = {};
    SmallVector<Type*,8> fsig;
    SmallVector<std::string,4> argnames;
    Type *rt = NULL;
    Type *srt = NULL;
    Type *T_prjlvalue = PointerType::get(M->getContext(), AddressSpace::Tracked);
    uint64_t tracked_count = 0;
    if (jlrettype == (jl_value_t*)jl_bottom_type) {
        rt = getVoidTy(M->getContext());
        props.cc = jl_returninfo_t::Register;
    }
    else if (jl_is_structtype(jlrettype) && jl_is_datatype_singleton((jl_datatype_t*)jlrettype)) {
        rt = getVoidTy(M->getContext());
        props.cc = jl_returninfo_t::Register;
    }
    else if (jl_is_uniontype(jlrettype)) {
        bool allunbox;
        size_t return_roots;
        union_alloca_type((jl_uniontype_t*)jlrettype, allunbox, props.union_bytes, props.union_align,
                props.union_minalign, return_roots);
        tracked_count = return_roots;
        if (props.union_bytes == 0 && return_roots > 0) {
            // convert all_roots to only union_bytes
            props.union_bytes = return_roots * sizeof(void*);
            props.union_minalign = props.union_align = sizeof(void*);
            //props.all_roots = true;
            //return_roots = 0;
        }
        props.return_roots = (int) return_roots;
        if (props.union_bytes) {
            props.cc = jl_returninfo_t::Union;
            fsig.push_back(PointerType::getUnqual(M->getContext()));
            argnames.push_back("union_bytes_return");
            Type *pair[] = { T_prjlvalue, getInt8Ty(M->getContext()) };
            rt = StructType::get(M->getContext(), ArrayRef<Type*>(pair));
        }
        else if (allunbox) {
            props.cc = jl_returninfo_t::Ghosts;
            rt = getInt8Ty(M->getContext());
        }
        else {
            rt = T_prjlvalue;
        }
    }
    else if (!deserves_retbox(jlrettype)) {
        bool retboxed;
        rt = _julia_type_to_llvm(&out, M->getContext(), jlrettype, &retboxed, /*noboxing*/false);
        assert(!retboxed);
        if (rt != getVoidTy(M->getContext()) && deserves_sret(out, jlrettype, rt)) {
            auto tracked = CountTrackedPointers(rt, true);
            assert(!tracked.derived);
            tracked_count = tracked.count;
            if (tracked.count && !tracked.all) {
                props.return_roots = tracked.count;
                assert(props.return_roots == ((jl_datatype_t*)jlrettype)->layout->npointers);
            }
            props.cc = jl_returninfo_t::SRet;
            props.union_bytes = jl_datatype_size(jlrettype);
            props.union_align = props.union_minalign = julia_alignment(jlrettype);
            props.all_roots = tracked.all;
            // sret is always passed from alloca
            assert(M);
            fsig.push_back(PointerType::get(M->getContext(), M->getDataLayout().getAllocaAddrSpace()));
            argnames.push_back("sret_return");
            srt = rt;
            rt = getVoidTy(M->getContext());
        }
        else {
            props.cc = jl_returninfo_t::Register;
        }
    }
    else {
        rt = T_prjlvalue;
    }

    SmallVector<AttributeSet, 8> attrs; // function declaration attributes
    if (props.cc == jl_returninfo_t::SRet) {
        assert(srt);
        AttrBuilder param(M->getContext());
        param.addStructRetAttr(srt);
        if (props.all_roots) {
            assert(!props.return_roots);
            param.addAttribute("julia.return_roots", std::to_string(tracked_count));
        }
        param.addAttribute(Attribute::NoAlias);
        addNoCaptureAttr(param);
        param.addAttribute(Attribute::NoUndef);
        param.addAlignmentAttr(Align(props.union_align));
        attrs.push_back(AttributeSet::get(M->getContext(), param));
        assert(fsig.size() == 1);
    }
    if (props.cc == jl_returninfo_t::Union) {
        AttrBuilder param(M->getContext());
        if (props.all_roots) {
            assert(!props.return_roots);
            param.addAttribute("julia.return_roots", std::to_string(tracked_count));
        }
        param.addAttribute("julia.return_union");
        param.addAttribute(Attribute::NoAlias);
        addNoCaptureAttr(param);
        param.addAttribute(Attribute::NoUndef);
        attrs.push_back(AttributeSet::get(M->getContext(), param));
        assert(fsig.size() == 1);
    }

    if (props.return_roots) {
        AttrBuilder param(M->getContext());
        param.addAttribute(Attribute::NoAlias);
        addNoCaptureAttr(param);
        param.addAttribute(Attribute::NoUndef);
        param.addAttribute("julia.return_roots", std::to_string(props.return_roots));
        attrs.push_back(AttributeSet::get(M->getContext(), param));
        fsig.push_back(getPointerTy(M->getContext()));
        argnames.push_back("return_roots");
    }

    if (gcstack_arg) {
        AttrBuilder param(M->getContext());
        if (out.use_swiftcc)
            param.addAttribute(Attribute::SwiftSelf);
        param.addAttribute("gcstack");
        param.addAttribute(Attribute::NonNull);
        attrs.push_back(AttributeSet::get(M->getContext(), param));
        fsig.push_back(PointerType::get(M->getContext(), 0));
        argnames.push_back("pgcstack_arg");
    }

    size_t nparams = jl_nparams(sig);
    for (size_t i = 0; i < nparams; i++) {
        jl_value_t *jt = jl_tparam(sig, i);
        bool isboxed = false;
        Type *et = nullptr;
        if (i != 0 || !is_opaque_closure) { // special token for OC argument
            if (is_uniquerep_Type(jt))
                continue;
            isboxed = deserves_argbox(jt);
            et = isboxed ? T_prjlvalue : _julia_type_to_llvm(&out, M->getContext(), jt, nullptr, /*noboxing*/false);
            if (type_is_ghost(et))
                continue;
        }
        AttrBuilder param(M->getContext());
        Type *ty = et;
        if (et == nullptr || deserves_byref(out, et)) {
            addNoCaptureAttr(param);
            param.addAttribute(Attribute::ReadOnly);
            ty = PointerType::get(M->getContext(), AddressSpace::Derived);
        }
        else if (isboxed && jl_may_be_immutable_datatype(jt) && !jl_is_abstracttype(jt)) {
            param.addAttribute(Attribute::ReadOnly);
        }
        else if (jl_is_primitivetype(jt) && ty->isIntegerTy()) {
            bool issigned = jl_signed_type && jl_subtype(jt, (jl_value_t*)jl_signed_type);
            Attribute::AttrKind attr = issigned ? Attribute::SExt : Attribute::ZExt;
            param.addAttribute(attr);
        }
        attrs.push_back(AttributeSet::get(M->getContext(), param));
        fsig.push_back(ty);
        size_t argno = i < nreq ? i : nreq;
        std::string genname;
        if (!ArgNames.empty()) {
            genname = ArgNames[argno];
            if (genname.empty())
                genname = (StringRef("#") + Twine(argno + 1)).str();
            if (i >= nreq)
                genname += (StringRef("[") + Twine(i - nreq + 1) + StringRef("]")).str();
            const char *arg_typename = jl_is_datatype(jt) ? jl_symbol_name(((jl_datatype_t*)jt)->name->name) : "<unknown type>";
            argnames.push_back((genname + StringRef("::") + arg_typename).str());
        }
        if (et && deserves_byref(out, et)) {
            auto tracked = CountTrackedPointers(et);
            if (tracked.count && !tracked.all) {
                attrs.push_back(AttributeSet::get(M->getContext(), param));
                fsig.push_back(PointerType::get(M->getContext(), M->getDataLayout().getAllocaAddrSpace()));
                if (!genname.empty())
                    argnames.push_back((Twine(".roots.") + genname).str());
            }
        }
    }

    AttributeSet FnAttrs;
    AttributeSet RetAttrs;
    if (jlrettype == (jl_value_t*)jl_bottom_type)
        FnAttrs = FnAttrs.addAttribute(M->getContext(), Attribute::NoReturn);
    else if (rt == T_prjlvalue)
        RetAttrs = RetAttrs.addAttribute(M->getContext(), Attribute::NonNull);
    AttributeList attributes = AttributeList::get(M->getContext(), FnAttrs, RetAttrs, attrs);

    FunctionType *ftype = FunctionType::get(rt, fsig, false);
    if (fval == NULL) {
        Function *f = M ? cast_or_null<Function>(M->getNamedValue(name)) : NULL;
        if (f == NULL) {
            f = Function::Create(ftype, GlobalVariable::ExternalLinkage, name, M);
            jl_init_function(f, out);
            if (out.params->debug_info_level >= 2) {
                ios_t sigbuf;
                ios_mem(&sigbuf, 0);
                jl_static_show_func_sig((JL_STREAM*) &sigbuf, sig);
                f->setAttributes(AttributeList::get(f->getContext(), {attributes.addFnAttribute(M->getContext(),"julia.fsig", StringRef(sigbuf.buf, sigbuf.size)), f->getAttributes()}));
                ios_close(&sigbuf);
            } else {
                f->setAttributes(AttributeList::get(f->getContext(), {attributes, f->getAttributes()}));
            }
        }
        else {
            assert(f->getFunctionType() == ftype);
        }
        fval = f;
    }
    else {
        assert(fval->getType()->isPointerTy());
    }
    if (auto F = dyn_cast<Function>(fval)) {
        if (gcstack_arg && out.use_swiftcc)
            F->setCallingConv(CallingConv::Swift);
        assert(F->arg_size() >= argnames.size());
        for (size_t i = 0; i < argnames.size(); i++) {
            F->getArg(i)->setName(argnames[i]);
        }
    }
    props.decl = FunctionCallee(ftype, fval);
    props.attrs = attributes;
    return props;
}

static DISubroutineType *
get_specsig_di(jl_codectx_t &ctx, jl_debugcache_t &debuginfo, jl_value_t *rt, jl_value_t *sig, DIBuilder &dbuilder)
{
    size_t nargs = jl_nparams(sig); // TODO: if this is a Varargs function, our debug info for the `...` var may be misleading
    SmallVector<Metadata*, 0> ditypes(nargs + 1);
    ditypes[0] = julia_type_to_di(ctx, debuginfo, rt, &dbuilder, false);
    for (size_t i = 0; i < nargs; i++) {
        jl_value_t *jt = jl_tparam(sig, i);
        ditypes[i + 1] = julia_type_to_di(ctx, debuginfo, jt, &dbuilder, false);
    }
    return dbuilder.createSubroutineType(dbuilder.getOrCreateTypeArray(ditypes));
}

/* aka Core.Compiler.tuple_tfunc */
static jl_datatype_t *compute_va_type(jl_value_t *sig, size_t nreq) JL_CANSAFEPOINT
{
    size_t nvargs = jl_nparams(sig)-nreq;
    jl_svec_t *tupargs = jl_alloc_svec(nvargs);
    JL_GC_PUSH1(&tupargs);
    for (size_t i = nreq; i < jl_nparams(sig); ++i) {
        jl_value_t *argType = jl_nth_slot_type(sig, i);
        // n.b. specTypes is required to be a datatype by construction for specsig
        if (jl_is_typeegal(argType))
            argType = jl_typeof(jl_typeegal_T(argType));
        else if (jl_has_intersect_type_not_kind(argType)) {
            jl_value_t *ts[2] = {argType, (jl_value_t*)jl_type_type};
            argType = jl_type_union(ts, 2);
        }
        jl_svecset(tupargs, i-nreq, argType);
    }
    jl_value_t *typ = jl_apply_tuple_type(tupargs, 1);
    JL_GC_POP();
    return (jl_datatype_t*)typ;
}

// Code that is JIT-compiled can refer to the installed sources by absolute path.
// Images keep the recorded paths, as they may be relocated or used on another machine.
// Only Base and Core record paths relative to `base`; a relative name in user code
// (e.g. from `include_string`) must not be resolved to an unrelated Base file.
static DIFile *get_difile(jl_codectx_t &ctx, DIBuilder &dbuilder, StringRef file, bool is_user_code)
{
    if (!ctx.emission_context.imaging_mode && (!is_user_code || sys::path::is_absolute(file))) {
        auto [dir, name] = resolve_source_path(file);
        if (!dir.empty())
            return dbuilder.createFile(name, dir);
    }
    return dbuilder.createFile(file, ".");
}

// An exception in the body of a `try` carries every write made there to the handler, but LLVM
// sees no edge from the call that throws to the second return of `setjmp`. While it can prove
// that nobody else knows an object allocated in this function, it therefore deletes such a
// write, moves it down past the call, or splits the object into registers. To prevent that, let
// everything that is live into a handler escape at the handler's `setjmp`: a call captures and
// may access the operands of an operand bundle that LLVM does not know. (Except for arguments:
// the caller has them too, so LLVM assumes anyway that a call may access them.)
//
// Naming a pointer that already escaped (a loaded value) can cost a slot in the GC frame, but
// the optimizer may yet find out that it is one of our objects, so do not try to tell them
// apart. An object that is only reachable through another one escapes with it, and what is live
// through a PhiC node was stored by a volatile store, which is an escape too. The GC pointers
// of a tuple that is indexed by a variable are in a stack slot, and are loaded only where they
// are used. So name such a slot, too: what was stored in it escapes with it.
//
// LateLowerGCFrame drops the bundle. By then, an object that the handler uses has a root in the
// GC frame, because it is live at a call that returns twice, and is captured there.
static void escape_live_into_handlers(jl_codectx_t &ctx)
{
    SmallVector<SmallSetVector<Value*, 8>, 0> escapes(ctx.eh_setjmps.size());
    auto has_gc_pointer = [](Value *V) {
        if (isa<Constant>(V))
            return false;
        if (CountTrackedPointers(V->getType()).count != 0)
            return true;
        auto *slot = V->getType()->isPointerTy() ?
            dyn_cast<AllocaInst>(getUnderlyingObject(V, /*MaxLookup*/0)) : nullptr;
        return slot && CountTrackedPointers(slot->getAllocatedType()).count != 0;
    };
    DominatorTree DT(*ctx.f);
    // `emit_static_roots` and `value_to_pointer` fill a slot with null in the entry block.
    auto is_null_init = [&](Instruction *I) {
        if (I->getParent() != &ctx.f->getEntryBlock())
            return false;
        auto stores_null = [](User *U) {
            auto *SI = dyn_cast<StoreInst>(U);
            return SI && isa<ConstantPointerNull>(SI->getValueOperand());
        };
        return isa<MemSetInst>(I) || stores_null(I) ||
            (isa<GetElementPtrInst>(I) && all_of(I->users(), stores_null));
    };
    // The block from which on `I` is needed. A stack slot is allocated in the entry block, but
    // filled by the statement that computes its value, and only read after that statement. So
    // what it holds at the start of the nearest common dominator of its users is never read,
    // even if that block is in a loop: the statement fills the slot again first. Only the slot of
    // a variable or a PhiC node can be read without that, but then it is volatile (see
    // `mark_volatile_vars`), and what is stored there escapes anyway.
    auto def_block = [&](Instruction *I) -> BasicBlock* {
        if (!isa<AllocaInst>(I))
            return I->getParent();
        BasicBlock *def = nullptr;
        for (User *U : I->users()) {
            auto *user = cast<Instruction>(U);
            BasicBlock *BB = user->getParent();
            if (user->isLifetimeStartOrEnd() || is_null_init(user) || !DT.isReachableFromEntry(BB))
                continue;
            def = def ? DT.findNearestCommonDominator(def, BB) : BB;
        }
        return def ? def : I->getParent();
    };
    SmallVector<CallInst*, 0> preserves;
    SmallPtrSet<BasicBlock*, 32> live_in;
    SmallVector<BasicBlock*, 32> worklist;
    for (BasicBlock &BB : *ctx.f) {
        for (Instruction &I : BB) {
            if (I.getType()->isTokenTy())
                preserves.push_back(cast<CallInst>(&I));
            if (!has_gc_pointer(&I))
                continue;
            // Find the blocks that `I` is live into, going backwards from its uses.
            live_in.clear();
            BasicBlock *def = def_block(&I);
            for (Use &U : I.uses()) {
                auto *user = cast<Instruction>(U.getUser());
                auto *phi = dyn_cast<PHINode>(user);
                worklist.push_back(phi ? phi->getIncomingBlock(U) : user->getParent());
            }
            while (!worklist.empty()) {
                BasicBlock *live = worklist.pop_back_val();
                if (live != def && live_in.insert(live).second)
                    append_range(worklist, predecessors(live));
            }
            if (live_in.empty())
                continue;
            // The result of `julia.objref_slot` may only be used for loads. Name its argument instead:
            // AllocOpt looks through the call, so the object has to escape here.
            Value *V = &I;
            if (auto *CI = dyn_cast<CallInst>(&I)) {
                Function *Callee = CI->getCalledFunction();
                if (Callee && Callee->getName().starts_with("julia.objref_slot."))
                    V = CI->getArgOperand(0);
            }
            for (size_t i = 0; i < escapes.size(); i++) {
                if (live_in.contains(ctx.eh_setjmps[i].second))
                    escapes[i].insert(V);
            }
        }
    }
    // Between a `gc_preserve_begin` and its ends, objects can be used through raw pointers.
    // As in AllocOpt and LateLowerGCFrame, it holds wherever it dominates and no end does:
    // there need not be any end, for instance if the preserved code returns.
    if (!preserves.empty()) {
        for (CallInst *begin : preserves) {
            for (size_t i = 0; i < escapes.size(); i++) {
                CallInst *sj = ctx.eh_setjmps[i].first;
                if (!DT.dominates(begin, sj) ||
                        any_of(begin->users(), [&](User *end) { return DT.dominates(cast<Instruction>(end), sj); }))
                    continue;
                for (Value *arg : begin->args()) {
                    if (has_gc_pointer(arg))
                        escapes[i].insert(arg);
                }
            }
        }
    }
    for (size_t i = 0; i < escapes.size(); i++) {
        if (escapes[i].empty())
            continue;
        CallInst *sj = ctx.eh_setjmps[i].first;
        OperandBundleDef bundle("julia.live_into_handler", escapes[i].getArrayRef());
        CallInst *newsj = CallInst::Create(sj, bundle, sj->getIterator());
        newsj->copyMetadata(*sj);
        newsj->takeName(sj);
        sj->replaceAllUsesWith(newsj);
        sj->eraseFromParent();
    }
}

// Compile to LLVM IR, using a specialized signature if applicable.
static jl_llvm_functions_t
    emit_function(
        jl_codegen_output_t &out,
        jl_method_instance_t *lam,
        jl_code_info_t *src,
        jl_value_t *abi,
        jl_value_t *jlrettype,
        jl_code_instance_t *codeinst)
{
    ++EmittedFunctions;
    // step 1. unpack AST and allocate codegen context for this function
    jl_llvm_functions_t declarations{};
    jl_codectx_t ctx(out);
    jl_datatype_t *vatyp = NULL;
    JL_GC_PUSH2(&ctx.code, &vatyp);
    ctx.code = src->code;
    ctx.source = src;

    ctx.module = jl_is_method(lam->def.method) ? lam->def.method->module : lam->def.module;
    ctx.linfo = lam;
    ctx.name = name_from_method_instance(lam);
    size_t nreq = src->nargs;
    int va = src->isva;
    ctx.nargs = nreq;
    if (va) {
        assert(nreq > 0);
        nreq--;
    }
    if (jl_is_method(lam->def.value)) {
        ctx.is_opaque_closure = lam->def.method->is_for_opaque_closure;
    }
    ctx.nReqArgs = nreq;
    if (va) {
        jl_sym_t *vn = slot_symbol(ctx, ctx.nargs-1);
        if (vn != jl_unused_sym)
            ctx.vaSlot = ctx.nargs - 1;
    }
    ctx.rettype = jlrettype;
    ctx.funcName = ctx.name;
    ctx.spvals_ptr = NULL;
    jl_array_t *stmts = ctx.code;
    size_t stmtslen = jl_array_dim0(stmts);

    // step 1b. unpack debug information
    int coverage_mode = jl_options.code_coverage;
    int malloc_log_mode = jl_options.malloc_log;
    if (!JL_FEAT_TEST(ctx, code_coverage))
        coverage_mode = JL_LOG_NONE;
    if (!JL_FEAT_TEST(ctx, track_allocations))
        malloc_log_mode = JL_LOG_NONE;
    if (ctx.emission_context.imaging_mode) {
        // An image is instrumented for every scope or not at all
        // (jl_image_coverage_config); the loader applies the scope of the
        // process that uses the image when it registers the counters.
        if (jl_image_coverage_config() == 0)
            coverage_mode = JL_LOG_NONE;
        else if (coverage_mode != JL_LOG_NONE)
            coverage_mode = JL_LOG_ALL;
    }
    else if (jl_generating_output()) {
        // the generating process itself is not tracked
        coverage_mode = JL_LOG_NONE;
    }

    StringRef dbgFuncName = ctx.name;
    int toplineno = -1;
    if (lam && jl_is_method(lam->def.method)) {
        toplineno = lam->def.method->line;
        ctx.file = jl_symbol_name(lam->def.method->file);
        ctx.line = lam->def.method->line;
    }
    else if ((jl_value_t*)src->debuginfo != jl_nothing) {
        // look for the file and line info of the original start of this block, as reported by lowering
        ctx.file = jl_cdi_file(src->debuginfo);
        toplineno = std::max(0, jl_cdi_firstline_all(src->debuginfo));
    }
    if (ctx.file.empty())
        ctx.file = "<missing>";
    // jl_printf(JL_STDERR, "\n*** compiling %s at %s:%d\n\n",
    //           jl_symbol_name(ctx.name), ctx.file.str().c_str(), toplineno);

    bool debug_enabled = ctx.emission_context.params->debug_info_level != 0;
    if (dbgFuncName.empty()) // Should never happen anymore?
        debug_enabled = false;

    // First go through and collect all branch targets, so we know where to
    // split basic blocks.
    std::set<int> branch_targets; // 1-indexed, sorted
    // 1-indexed, with only phi nodes and statements that may precede them from here to `i`
    size_t phis_start = 1;
    for (size_t i = 0; i < stmtslen; ++i) {
        jl_value_t *stmt = jl_array_ptr_ref(stmts, i);
        if (jl_is_gotoifnot(stmt)) {
            int dest = jl_gotoifnot_label(stmt);
            branch_targets.insert(dest);
            // The next 1-indexed statement
            branch_targets.insert(i + 2);
        }
        else if (jl_is_returnnode(stmt)) {
            // We don't do dead branch elimination before codegen
            // so we need to make sure to start a BB after any
            // return node, even if they aren't otherwise branch
            // targets.
            if (i + 2 <= stmtslen)
                branch_targets.insert(i + 2);
        }
        else if (jl_is_enternode(stmt)) {
            branch_targets.insert(i + 1);
            if (i + 2 <= stmtslen)
                branch_targets.insert(i + 2);
            size_t catch_dest = jl_enternode_catch_dest(stmt);
            if (catch_dest)
                branch_targets.insert(catch_dest);
        }
        else if (jl_is_gotonode(stmt)) {
            int dest = jl_gotonode_label(stmt);
            branch_targets.insert(dest);
            if (i + 2 <= stmtslen)
                branch_targets.insert(i + 2);
        }
        else if (jl_is_phinode(stmt)) {
            // An edge names the last statement of its block. If that block falls through,
            // nothing else shows where the block of the phi node starts.
            jl_array_t *edges = (jl_array_t*)jl_fieldref_noalloc(stmt, 0);
            for (size_t j = 0; j < jl_array_nrows(edges); ++j) {
                size_t edge = jl_array_data(edges, int32_t)[j];
                if (phis_start <= edge + 1 && edge <= i)
                    branch_targets.insert(edge + 1);
            }
        }
        // Values may precede a phi node (see `is_valid_phiblock_stmt`), e.g. `nothing` for a
        // deleted statement.
        if (jl_is_expr(stmt) || jl_is_ssavalue(stmt) || jl_is_upsilonnode(stmt) || jl_is_phicnode(stmt) ||
            jl_is_gotoifnot(stmt) || jl_is_gotonode(stmt) || jl_is_returnnode(stmt) || jl_is_enternode(stmt))
            phis_start = i + 2;
    }

    // step 2. process var-info lists to see what vars need boxing
    int n_ssavalues = jl_is_long(src->ssavaluetypes) ? jl_unbox_long(src->ssavaluetypes) : jl_array_nrows(src->ssavaluetypes);
    size_t vinfoslen = jl_array_dim0(src->slotflags);
    ctx.slots.resize(vinfoslen, jl_varinfo_t(ctx.builder.getContext()));
    assert(abi); // the specTypes field should always be assigned


    // create SAvalue locations for SSAValue objects
    ctx.ssavalue_assigned.assign(n_ssavalues, false);
    ctx.SAvalues.assign(n_ssavalues, jl_cgval_t());
    ctx.ssavalue_usecount.assign(n_ssavalues, 0);

    bool specsig, needsparams;
    std::tie(specsig, needsparams) = uses_specsig(abi, lam, jlrettype, out.params->prefer_specsig);

    // step 3. some variable analysis
    size_t i;
    for (i = 0; i < nreq && i < vinfoslen; i++) {
        jl_varinfo_t &varinfo = ctx.slots[i];
        varinfo.isArgument = true;
        jl_sym_t *argname = slot_symbol(ctx, i);
        if (argname == jl_unused_sym)
            continue;
        jl_value_t *ty = jl_nth_slot_type(abi, i);
        // TODO: jl_nth_slot_type should call jl_rewrap_unionall
        //  specTypes is required to be a datatype by construction for specsig, but maybe not otherwise
        // OpaqueClosure implicitly loads the env
        if (i == 0 && ctx.is_opaque_closure) {
            // n.b. this is not really needed, because ty was already supposed to be correct
            if (jl_is_array(src->slottypes)) {
                ty = jl_array_ptr_ref((jl_array_t*)src->slottypes, i);
            }
            else {
                ty = (jl_value_t*)jl_any_type;
            }
        }
        varinfo.value = mark_julia_type(ctx, (Value*)NULL, false, ty);
    }
    if (va && ctx.vaSlot != -1) {
        jl_varinfo_t &varinfo = ctx.slots[ctx.vaSlot];
        varinfo.isArgument = true;
        vatyp = specsig ? compute_va_type(abi, nreq) : (jl_tuple_type);
        varinfo.value = mark_julia_type(ctx, (Value*)NULL, false, vatyp);
    }

    for (i = 0; i < vinfoslen; i++) {
        jl_varinfo_t &varinfo = ctx.slots[i];
        uint8_t flags = jl_array_uint8_ref(src->slotflags, i);
        varinfo.isSA = (jl_vinfo_sa(flags) != 0) || varinfo.isArgument;
        varinfo.usedUndef = !varinfo.isArgument;
        if (!varinfo.isArgument) {
            varinfo.value = mark_julia_type(ctx, (Value*)NULL, false, (jl_value_t*)jl_any_type);
        }
    }

    // finish recording variable use info
    for (i = 0; i < stmtslen; i++)
        simple_use_analysis(ctx, jl_array_ptr_ref(stmts, i));

    // determine which vars need to be volatile
    mark_volatile_vars(stmts, ctx.slots, branch_targets);

    // Record the PhiC nodes of each catch block, so that `Expr(:leave, ...)` can
    // drop the gc roots they hold. They sit in the phi block at the top of the
    // catch block; bound the scan there so it cannot run into a following block.
    for (i = 0; i < stmtslen; i++) {
        jl_value_t *stmt = jl_array_ptr_ref(stmts, i);
        if (!jl_is_enternode(stmt))
            continue;
        intptr_t catch_dest = jl_enternode_catch_dest(stmt);
        if (!catch_dest)
            continue;
        // Clearing at a `leave` is only sound if this is the sole handler using
        // the block; otherwise an outer region could still read the slots.
        auto prev = ctx.phic_slots_for_catch.find(catch_dest);
        if (prev != ctx.phic_slots_for_catch.end()) {
            assert(false && "catch block shared between handlers");
            prev->second.clear(); // give up rather than clear while still readable
            continue;
        }
        SmallVector<int, 0> &phics = ctx.phic_slots_for_catch[catch_dest];
        for (intptr_t j = catch_dest - 1; j < (intptr_t)stmtslen; j++) {
            if (j != catch_dest - 1 && branch_targets.count(j + 1))
                break; // start of the next basic block
            jl_value_t *cstmt = jl_array_ptr_ref(stmts, j);
            if (jl_is_phicnode(cstmt))
                phics.push_back(j);
            else if (cstmt != jl_nothing && !jl_is_phinode(cstmt))
                break; // end of the phi block
        }
    }

    // step 4. determine function signature
    if (!specsig)
        ctx.nReqArgs--;  // function not part of argArray in jlcall

    auto specptr_name = out.make_name(JL_SYMBOL_SPECPTR_DEF,
                                      needsparams ? JL_INVOKE_SPARAM :
                                      specsig     ? JL_INVOKE_SPECSIG :
                                                    JL_INVOKE_ARGS,
                                      ctx.name);

    // allocate Function declarations and wrapper objects
    //Safe because params holds ctx lock
    Module *M = &out.get_module();
    jl_debugcache_t debugcache;
    debugcache.initialize(M);
    jl_returninfo_t returninfo = {};
    Function *f = NULL;
    bool has_sret = false;
    if (specsig) { // assumes !va and !needsparams
        SmallVector<const char*,0> ArgNames(0);
        if (!M->getContext().shouldDiscardValueNames()) {
            ArgNames.resize(ctx.nargs, "");
            for (int i = 0; i < ctx.nargs; i++) {
                jl_sym_t *argname = slot_symbol(ctx, i);
                if (argname == jl_unused_sym)
                    continue;
                const char *name = jl_symbol_name(argname);
                if (name[0] == '\0' && ctx.vaSlot == i)
                    ArgNames[i] = "...";
                else
                    ArgNames[i] = name;
            }
        }
        returninfo =
            get_specsig_function(out, M, NULL, specptr_name, abi,
                                 jlrettype, ctx.is_opaque_closure, ArgNames, nreq);
        f = cast<Function>(returninfo.decl.getCallee());
        declarations.specptr = f;
        has_sret = (returninfo.cc == jl_returninfo_t::SRet || returninfo.cc == jl_returninfo_t::Union);
        jl_init_function(f, ctx.emission_context);

        // common pattern: see if all return statements are an argument in that
        // case the apply-generic call can re-use the original box for the return
        int retarg = [stmts, nreq]() {
            int retarg = -1;
            for (size_t i = 0; i < jl_array_nrows(stmts); ++i) {
                jl_value_t *stmt = jl_array_ptr_ref(stmts, i);
                if (jl_is_returnnode(stmt)) {
                    stmt = jl_returnnode_value(stmt);
                    if (stmt == NULL)
                        continue;
                    if (!jl_is_argument(stmt))
                        return -1;
                    unsigned sl = jl_slot_number(stmt) - 1;
                    if (sl >= nreq)
                        return -1;
                    if (retarg == -1)
                        retarg = sl;
                    else if ((unsigned)retarg != sl)
                        return -1;
                }
            }
            return retarg;
        }();

        declarations.invoke_api = JL_INVOKE_SPECSIG;
        auto invoke_name = out.make_name(JL_SYMBOL_INVOKE_DEF, JL_INVOKE_SPECSIG, ctx.name);
        gen_invoke_wrapper(lam, abi, jlrettype, jlrettype, returninfo, retarg,
                           ctx.is_opaque_closure, invoke_name, M,
                           ctx.emission_context);
        declarations.invoke = M->getFunction(invoke_name);
        // TODO: add attributes: maybe_mark_argument_dereferenceable(Arg, argType)
        // TODO: add attributes: dereferenceable<sizeof(void*) * nreq>
        // TODO: (if needsparams) add attributes: dereferenceable<sizeof(void*) * length(sp)>, readonly, nocapture
    }
    else {
        f = Function::Create(
            needsparams ? ctx.types().T_jlfuncparams : ctx.types().T_jlfunc,
            GlobalVariable::ExternalLinkage, specptr_name, M);
        jl_init_jlfunc(f, ctx.emission_context);
        if (needsparams)
            jl_name_jlfuncparams_args(ctx.emission_context, f);
        else
            jl_name_jlfunc_args(ctx.emission_context, f);
        f->setAttributes(AttributeList::get(ctx.builder.getContext(), {get_func_attrs(ctx.builder.getContext()), f->getAttributes()}));
        returninfo.decl = f;
        declarations.specptr = f;
        declarations.invoke_api = needsparams ? JL_INVOKE_SPARAM : JL_INVOKE_ARGS;
    }

    if (!out.get_context().shouldDiscardValueNames() && ctx.emission_context.params->debug_info_level >= 2 && lam->def.method && jl_is_method(lam->def.method) && lam->specTypes != (jl_value_t*)jl_emptytuple_type) {
        ios_t sigbuf;
        ios_mem(&sigbuf, 0);
        jl_static_show_func_sig((JL_STREAM*) &sigbuf, (jl_value_t*)abi);
        f->addFnAttr("julia.fsig", StringRef(sigbuf.buf, sigbuf.size));
        ios_close(&sigbuf);
    }

    AttrBuilder FnAttrs(ctx.builder.getContext(), f->getAttributes().getFnAttrs());
    AttrBuilder RetAttrs(ctx.builder.getContext(), f->getAttributes().getRetAttrs());

    if (jlrettype == (jl_value_t*)jl_bottom_type)
        FnAttrs.addAttribute(Attribute::NoReturn);

#ifdef USE_POLLY
    if (!jl_has_meta(stmts, jl_polly_sym) || jl_options.polly == JL_OPTIONS_POLLY_OFF)
        FnAttrs.addAttribute(polly::PollySkipFnAttr);
#endif

    if (src->inlining == 2)
        FnAttrs.addAttribute(Attribute::NoInline);

    // Add strong stack protection for debug builds only when using the large code model,
    // otherwise LLVM might try to relocate the stack canary out of range (see e.g. #59303)
#if defined(JL_DEBUG_BUILD) && !defined(_CPU_AARCH64_)
    FnAttrs.addAttribute(Attribute::StackProtectStrong);
#endif

    // TODO: add a macro for no_sanitize_thread
    if (JL_FEAT_TEST(ctx, sanitize_thread))
        FnAttrs.addAttribute(llvm::Attribute::SanitizeThread);

    // add the optimization level specified for this module, if any
    int optlevel = jl_get_module_optlevel(ctx.module);
    if (optlevel >= 0 && optlevel <= 3) {
        static const char* const optLevelStrings[] = { "0", "1", "2", "3" };
        FnAttrs.addAttribute("julia-optimization-level", optLevelStrings[optlevel]);
    }

    // A function whose own IPO effects are reset_safe (the same condition
    // under which call sites to it may carry the julia.reset_safe tag) can
    // execute inside a caller's still-published compiled reset region. Mark
    // it so CancellationLowering instruments its implicitly-inserted runtime
    // machinery (allocation, write barriers, runtime library calls) to
    // eagerly drop that region; all other functions need no instrumentation.
    if (codeinst && effects_ipo_reset_safe(jl_atomic_load_relaxed(&codeinst->ipo_purity_bits)))
        FnAttrs.addAttribute("julia.ipo_reset_safe");

    ctx.f = f;

    auto in_user_mod = [] (jl_module_t *mod) {
        return (!jl_is_submodule(mod, jl_base_module) &&
                !jl_is_submodule(mod, jl_core_module));
    };
    bool mod_is_user_mod = in_user_mod(ctx.module);

    // Step 4b. determine debug info signature and other type info for locals
    DICompileUnit::DebugEmissionKind emissionKind = (DICompileUnit::DebugEmissionKind) ctx.params->debug_info_kind;
    DICompileUnit::DebugNameTableKind tableKind;
    if (JL_FEAT_TEST(ctx, gnu_pubnames))
        tableKind = DICompileUnit::DebugNameTableKind::GNU;
    else
        tableKind = DICompileUnit::DebugNameTableKind::None;
    DIBuilder dbuilder(*M, true, debug_enabled ? getOrCreateJuliaCU(*M, emissionKind, tableKind) : NULL);
    DIFile *topfile = NULL;
    DISubprogram *SP = NULL;
    DebugLoc noDbg, topdebugloc;
    if (debug_enabled) {
        topfile = get_difile(ctx, dbuilder, ctx.file, mod_is_user_mod);
        DISubroutineType *subrty;
        if (ctx.emission_context.params->debug_info_level <= 1)
            subrty = debugcache.jl_di_func_null_sig;
        else if (!specsig)
            subrty = debugcache.jl_di_func_sig;
        else
            subrty = get_specsig_di(ctx, debugcache, jlrettype, abi, dbuilder);
        SP = dbuilder.createFunction(nullptr
                                     ,dbgFuncName      // Name
                                     ,f->getName()     // LinkageName
                                     ,topfile          // File
                                     ,toplineno        // LineNo
                                     ,subrty           // Ty
                                     ,toplineno        // ScopeLine
                                     ,DINode::FlagZero // Flags
                                     ,DISubprogram::SPFlagDefinition | DISubprogram::SPFlagOptimized // SPFlags
                                     ,nullptr          // Template Parameters
                                     ,nullptr          // Template Declaration
                                     ,nullptr          // ThrownTypes
                                     );
        topdebugloc = DILocation::get(ctx.builder.getContext(), toplineno, 0, SP, NULL);
        f->setSubprogram(SP);
        if (ctx.emission_context.params->debug_info_level >= 2) {
            const bool AlwaysPreserve = true;
            // Go over all arguments and local variables and initialize their debug information
            for (i = 0; i < nreq; i++) {
                jl_sym_t *argname = slot_symbol(ctx, i);
                if (argname == jl_unused_sym)
                    continue;
                jl_varinfo_t &varinfo = ctx.slots[i];
                varinfo.dinfo = dbuilder.createParameterVariable(
                    SP,                                 // Scope (current function will be fill in later)
                    jl_symbol_name(argname),            // Variable name
                    has_sret + i + 1,                   // Argument number (1-based)
                    topfile,                            // File
                    toplineno == -1 ? 0 : toplineno,    // Line
                    // Variable type
                    julia_type_to_di(ctx, debugcache, varinfo.value.typ, &dbuilder, false),
                    AlwaysPreserve,                     // May be deleted if optimized out
                    DINode::FlagZero);                  // Flags (TODO: Do we need any)
            }
            if (va && ctx.vaSlot != -1) {
                ctx.slots[ctx.vaSlot].dinfo = dbuilder.createParameterVariable(
                    SP,                                 // Scope (current function will be fill in later)
                    std::string(jl_symbol_name(slot_symbol(ctx, ctx.vaSlot))) + "...",  // Variable name
                    has_sret + nreq + 1,                // Argument number (1-based)
                    topfile,                            // File
                    toplineno == -1 ? 0 : toplineno,    // Line (for now, use lineno of the function)
                    julia_type_to_di(ctx, debugcache, ctx.slots[ctx.vaSlot].value.typ, &dbuilder, false),
                    AlwaysPreserve,                     // May be deleted if optimized out
                    DINode::FlagZero);                  // Flags (TODO: Do we need any)
            }
            for (i = 0; i < vinfoslen; i++) {
                jl_sym_t *s = slot_symbol(ctx, i);
                jl_varinfo_t &varinfo = ctx.slots[i];
                if (varinfo.isArgument || s == jl_empty_sym || s == jl_unused_sym)
                    continue;
                // LLVM 4.0: Assume the variable has default alignment
                varinfo.dinfo = dbuilder.createAutoVariable(
                    SP,                      // Scope (current function will be fill in later)
                    jl_symbol_name(s),       // Variable name
                    topfile,                 // File
                    toplineno == -1 ? 0 : toplineno, // Line (for now, use lineno of the function)
                    julia_type_to_di(ctx, debugcache, varinfo.value.typ, &dbuilder, false), // Variable type
                    AlwaysPreserve,          // May be deleted if optimized out
                    DINode::FlagZero         // Flags (TODO: Do we need any)
                    );
            }
        }
    }

    // step 5. create first basic block
    BasicBlock *b0 = BasicBlock::Create(ctx.builder.getContext(), "top", f);
    ctx.builder.SetInsertPoint(b0);
    ctx.builder.SetCurrentDebugLocation(noDbg);

    // spill arguments into stack slots
    // so it is more likely to be possible to find them when debugging
    Value *fArg=NULL, *argArray=NULL, *pargArray=NULL, *argCount=NULL;
    if (!specsig) {
        Function::arg_iterator AI = f->arg_begin();
        fArg = &*AI++;
        argArray = &*AI++;
        pargArray = ctx.builder.CreateAlloca(argArray->getType());
        setName(ctx.emission_context, pargArray, "stackargs");
        ctx.builder.CreateStore(argArray, pargArray, true/*volatile store to prevent removal of this alloca*/);
        argCount = &*AI++;
        ctx.argArray = argArray;
        ctx.argCount = argCount;
        if (needsparams) {
            ctx.spvals_ptr = &*AI++;
        }
    }
    // step 6a. set up special arguments and attributes
    Function::arg_iterator AI = f->arg_begin();
    SmallVector<AttributeSet, 0> attrs(f->arg_size()); // function declaration attributes

    if (has_sret) {
        Argument *Arg = &*AI;
        ++AI;
        AttrBuilder param(ctx.builder.getContext(), f->getAttributes().getParamAttrs(Arg->getArgNo()));
        if (returninfo.cc == jl_returninfo_t::Union) {
            param.addAttribute(Attribute::NonNull);
            // The `dereferenceable` below does not imply `nonnull` for non addrspace(0) pointers.
            param.addDereferenceableAttr(returninfo.union_bytes);
            param.addAlignmentAttr(returninfo.union_align);
        }
        else {
            const DataLayout &DL = jl_Module->getDataLayout();
            Type *RT = Arg->getParamStructRetType();
            TypeSize sz = DL.getTypeAllocSize(RT);
            param.addAttribute(Attribute::NonNull);
            // The `dereferenceable` below does not imply `nonnull` for non addrspace(0) pointers.
            param.addDereferenceableAttr(sz);
            // Alignment is already set by get_specsig_function.
        }
        attrs[Arg->getArgNo()] = AttributeSet::get(Arg->getContext(), param); // function declaration attributes
    }
    if (returninfo.return_roots) {
        Argument *Arg = &*AI;
        ++AI;
        AttrBuilder param(ctx.builder.getContext(), f->getAttributes().getParamAttrs(Arg->getArgNo()));
        param.addAttribute(Attribute::NonNull);
        // The `dereferenceable` below does not imply `nonnull` for non addrspace(0) pointers.
        size_t size = returninfo.return_roots * sizeof(jl_value_t*);
        param.addDereferenceableAttr(size);
        param.addAlignmentAttr(Align(sizeof(jl_value_t*)));
        attrs[Arg->getArgNo()] = AttributeSet::get(Arg->getContext(), param); // function declaration attributes
    }
    if (specsig && JL_FEAT_TEST(ctx, gcstack_arg)) {
        Argument *Arg = &*AI;
        ctx.pgcstack = Arg;
        ++AI;
        AttrBuilder param(ctx.builder.getContext());
        attrs[Arg->getArgNo()] = AttributeSet::get(Arg->getContext(), param);
    }

    // step 6b. Setup the GC frame and entry safepoint before any loads
    allocate_gc_frame(ctx, b0);
    if (out.safepoint_on_entry && JL_FEAT_TEST(ctx, safepoint_on_entry))
        emit_gc_safepoint(ctx.builder, ctx.types().T_size, get_current_ptls(ctx), ctx.tbaa().tbaa_const);

    Value *last_age = NULL;
    if (ctx.is_opaque_closure) {
        last_age = emit_tls_world_age_load(ctx);
    }

    // step 7. allocate local variables slots
    // must be in the first basic block for the llvm mem2reg pass to work
    auto allocate_local = [&ctx, &dbuilder, &debugcache, topdebugloc, va, debug_enabled](jl_varinfo_t &varinfo, jl_sym_t *s, int i) JL_CANSAFEPOINT {
        jl_value_t *jt = varinfo.value.typ;
        assert(!varinfo.boxroot); // variables shouldn't have memory locs already
        if (varinfo.value.constant) {
            // no need to explicitly load/store a constant/ghost value
            alloc_def_flag(ctx, varinfo);
            return;
        }
        else if (varinfo.isArgument && (!va || ctx.vaSlot == -1 || i != ctx.vaSlot)) {
            // just use the input pointer, if we have it
            // (we will need to attach debuginfo later to it)
            return;
        }
        else if (jl_is_uniontype(jt)) {
            bool allunbox;
            size_t align, nbytes, inline_roots;
            Value *lv = try_emit_union_alloca(ctx, (jl_uniontype_t*)jt, allunbox, align, nbytes, inline_roots);
            if (lv) {
                lv->setName(jl_symbol_name(s));
                varinfo.value = mark_julia_slot(lv, jt, NULL, union_slot_aliasinfo(ctx, jt));
                varinfo.pTIndex = emit_static_alloca(ctx, 1, Align(1));
                setName(ctx.emission_context, varinfo.pTIndex, "tindex");
                // TODO: attach debug metadata to this variable
            }
            else if (allunbox) {
                // all ghost values just need a selector allocated
                AllocaInst *lv = emit_static_alloca(ctx, 1, Align(1));
                lv->setName(jl_symbol_name(s));
                varinfo.pTIndex = lv;
                varinfo.value.aliasinfo = jl_aliasinfo_t();
                varinfo.value.isboxed = false;
                // TODO: attach debug metadata to this variable
            }
            if (lv || allunbox)
                alloc_def_flag(ctx, varinfo);
            if (inline_roots) {
                AllocaInst *roots = emit_static_roots(ctx, inline_roots);
                varinfo.inline_roots = roots;
                varinfo.inline_roots_count = inline_roots;
            }
            if (allunbox)
                return;
        }
        else if (deserves_stack(jt)) {
            auto sizes = split_value_size((jl_datatype_t*)jt);
            AllocaInst *bits = sizes.first > 0 ? emit_static_alloca(ctx, sizes.first, Align(julia_alignment(jt))) : nullptr;
            AllocaInst *roots = sizes.second > 0 ? emit_static_roots(ctx, sizes.second) : nullptr;
            if (bits) bits->setName(jl_symbol_name(s));
            if (roots) roots->setName(StringRef(".roots.") + jl_symbol_name(s));
            varinfo.value = mark_julia_slot(bits, jt, NULL, best_aliasinfo(ctx, jt), jl_gc_roots_t());
            varinfo.inline_roots = roots;
            varinfo.inline_roots_count = sizes.second;
            alloc_def_flag(ctx, varinfo);
            if (debug_enabled && varinfo.dinfo) {
                assert((Metadata*)varinfo.dinfo->getType() != debugcache.jl_pvalue_dillvmt);
                dbuilder.insertDeclare(bits ? bits : roots, varinfo.dinfo, dbuilder.createExpression(),
                                       topdebugloc,
                                       ctx.builder.GetInsertBlock());
            }
            return;
        }
        // otherwise give it a boxroot in this function
        AllocaInst *av = emit_static_roots(ctx, 1);
        av->setName(jl_symbol_name(s));
        varinfo.boxroot = av;
        if (debug_enabled && varinfo.dinfo) {
            SmallVector<uint64_t, 1> addr;
            DIExpression *expr;
            if ((Metadata*)varinfo.dinfo->getType() != debugcache.jl_pvalue_dillvmt)
                addr.push_back(llvm::dwarf::DW_OP_deref);
            expr = dbuilder.createExpression(addr);
            dbuilder.insertDeclare(av, varinfo.dinfo, expr,
                                        topdebugloc,
                            ctx.builder.GetInsertBlock());
        }
    };

    // get pointers for locals stored in the gc frame array (argTemp)
    for (i = 0; i < vinfoslen; i++) {
        jl_sym_t *s = slot_symbol(ctx, i);
        if (s == jl_unused_sym)
            continue;
        jl_varinfo_t &varinfo = ctx.slots[i];
        if (!varinfo.used) {
            varinfo.usedUndef = false;
            continue;
        }
        allocate_local(varinfo, s, (int)i);
    }

    std::map<int, int> upsilon_to_phic;

    // Scan for PhiC nodes, emit their slots and record which upsilon nodes
    // yield to them.
    // Also count ssavalue uses.
    {
        for (size_t i = 0; i < jl_array_nrows(stmts); ++i) {
            jl_value_t *stmt = jl_array_ptr_ref(stmts, i);

            auto scan_ssavalue = [&](jl_value_t *val) {
                if (jl_is_ssavalue(val)) {
                    size_t ssa_idx = ((jl_ssavalue_t*)val)->id-1;
                    /*
                     * We technically allow out of bounds SSAValues in dead IR, so make
                     * sure to bounds check this here. It's still not *good* to leave
                     * dead code in the IR, because this will conservatively overcount
                     * it, but let's at least make it not crash.
                     */
                    if (ssa_idx < ctx.ssavalue_usecount.size()) {
                        ctx.ssavalue_usecount[ssa_idx] += 1;
                    }
                    return true;
                }
                return false;
            };
            general_use_analysis(ctx, stmt, scan_ssavalue);

            if (jl_is_phicnode(stmt)) {
                jl_array_t *values = (jl_array_t*)jl_fieldref_noalloc(stmt, 0);
                for (size_t j = 0; j < jl_array_nrows(values); ++j) {
                    jl_value_t *val = jl_array_ptr_ref(values, j);
                    assert(jl_is_ssavalue(val));
                    upsilon_to_phic[((jl_ssavalue_t*)val)->id] = i;
                }
                jl_varinfo_t &vi = (ctx.phic_slots.emplace(i, jl_varinfo_t(ctx.builder.getContext())).first->second =
                                    jl_varinfo_t(ctx.builder.getContext()));
                jl_value_t *typ = jl_array_ptr_ref(src->ssavaluetypes, i);
                vi.used = true;
                vi.isVolatile = true;
                vi.value = mark_julia_type(ctx, (Value*)NULL, false, typ);
                allocate_local(vi, jl_symbol("phic"), -1);
            }
        }
    }

    // step 8. move args into local variables
    auto get_specsig_arg = [&](jl_value_t *argType, Type *llvmArgType, bool isboxed) JL_CANSAFEPOINT {
        if (type_is_ghost(llvmArgType)) { // this argument is not actually passed
            return ghostValue(ctx, argType);
        }
        else if (is_uniquerep_Type(argType)) {
            return mark_julia_const(ctx, jl_some_Type_T(argType));
        }
        Argument *Arg = &*AI;
        ++AI;
        AttrBuilder param(ctx.builder.getContext(), f->getAttributes().getParamAttrs(Arg->getArgNo()));
        jl_cgval_t theArg;
        if (!isboxed && deserves_byref(ctx.emission_context, llvmArgType)) {
            maybe_mark_argument_dereferenceable(param, argType);
            jl_gc_roots_t roots;
            auto tracked = CountTrackedPointers(llvmArgType);
            if (tracked.count && !tracked.all) {
                Argument *RootArg = &*AI;
                roots = make_lazy_gc_roots(RootArg, tracked.count, ctx.alias().constant);
                AttrBuilder param(ctx.builder.getContext(), f->getAttributes().getParamAttrs(Arg->getArgNo()));
                param.addAttribute(Attribute::NonNull);
                param.addAttribute(Attribute::NoUndef);
                param.addDereferenceableAttr(tracked.count * sizeof(void*));
                param.addAlignmentAttr(alignof(void*));
                attrs[RootArg->getArgNo()] = AttributeSet::get(Arg->getContext(), param);
                ++AI;
            }
            theArg = mark_julia_slot(Arg, argType, NULL, ctx.alias().constant, std::move(roots)); // this argument is by-pointer
        }
        else {
            if (isboxed)
                maybe_mark_argument_dereferenceable(param, argType);
            theArg = mark_julia_type(ctx, Arg, isboxed, argType);
            // The caller roots an immutable argument for the whole call and nothing
            // may write its payload while we hold it, so the callee may read it as
            // constant memory.
            if (theArg.aliasinfo.region == jl_aliasinfo_t::Region::immutdata)
                theArg.aliasinfo = ctx.alias().constant;
        }
        attrs[Arg->getArgNo()] = AttributeSet::get(Arg->getContext(), param); // function declaration attributes
        theArg.known_typ = true;
        return theArg;
    };

    for (i = 0; i < nreq && i < vinfoslen; i++) {
        jl_sym_t *s = slot_symbol(ctx, i);
        jl_varinfo_t &vi = ctx.slots[i];
        jl_cgval_t theArg;
        if (i == 0 && ctx.is_opaque_closure) {
            // If this is an opaque closure, implicitly load the env and switch
            // the world age. The specTypes value is wrong for this field, so
            // this needs to be handled first.
            // jl_value_t *oc_type = get_oc_type(calltype, rettype);
            Value *oc_this = decay_derived(ctx, &*AI);
            ++AI; // both specsig (derived) and fptr1 (box) pass this argument as a distinct argument
            // Load closure world
            Value *worldaddr = emit_ptrgep(ctx, oc_this, offsetof(jl_opaque_closure_t, world));
            Align alignof_ptr(ctx.types().alignof_ptr);
            jl_cgval_t closure_world = typed_load(ctx, worldaddr, NULL, (jl_value_t*)jl_long_type,
                jl_aliasinfo_t(), nullptr, false, AtomicOrdering::NotAtomic, false, alignof_ptr.value());
            assert(ctx.world_age_at_entry == nullptr);
            ctx.world_age_at_entry = closure_world.V; // The tls world in a OC is the world of the closure
            emit_unbox_store(ctx, closure_world, get_tls_world_age_field(ctx), ctx.alias().gcframe, alignof_ptr, alignof_ptr);

            if (s == jl_unused_sym || vi.value.constant)
                continue;

            // Load closure env, which is always a boxed value (usually some Tuple) currently
            Value *envaddr = emit_ptrgep(ctx, oc_this, offsetof(jl_opaque_closure_t, captures));
            theArg = typed_load(ctx, envaddr, NULL, (jl_value_t*)vi.value.typ,
                jl_aliasinfo_t(), nullptr, /*isboxed*/true, AtomicOrdering::NotAtomic, false, sizeof(void*));
        }
        else {
            jl_value_t *argType = jl_nth_slot_type(abi, i);
            // TODO: jl_nth_slot_type should call jl_rewrap_unionall?
            //  specTypes is required to be a datatype by construction for specsig, but maybe not otherwise
            bool isboxed = deserves_argbox(argType);
            Type *llvmArgType = NULL;
            llvmArgType = isboxed ? ctx.types().T_prjlvalue : julia_type_to_llvm(ctx, argType);
            if (s == jl_unused_sym || vi.value.constant) {
                assert(vi.boxroot == NULL);
                if (specsig && !type_is_ghost(llvmArgType) && !is_uniquerep_Type(argType)) {
                    ++AI;
                    auto tracked = CountTrackedPointers(llvmArgType);
                    if (tracked.count && !tracked.all)
                        ++AI;
                }
                continue;
            }
            if (specsig) {
                theArg = get_specsig_arg(argType, llvmArgType, isboxed);
            }
            else {
                if (i == 0) {
                    // first (function) arg is separate in jlcall
                    theArg = mark_julia_type(ctx, fArg, true, vi.value.typ);
                    theArg.known_typ = true;
                }
                else {
                    Value *argPtr = emit_ptrgep(ctx, argArray, (i - 1) * ctx.types().sizeof_ptr);
                    jl_aliasinfo_t ai = ctx.alias().constant;
                    Value *load = ai.decorateInst(maybe_mark_load_dereferenceable(
                            ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue, argPtr, Align(sizeof(void*))),
                            false, vi.value.typ));
                    theArg = mark_julia_type(ctx, load, true, vi.value.typ);
                    theArg.known_typ = true;
                    if (debug_enabled && vi.dinfo && !vi.boxroot) {
                        SmallVector<uint64_t, 8> addr;
                        addr.push_back(llvm::dwarf::DW_OP_deref);
                        addr.push_back(llvm::dwarf::DW_OP_plus_uconst);
                        addr.push_back((i - 1) * sizeof(void*));
                        if ((Metadata*)vi.dinfo->getType() != debugcache.jl_pvalue_dillvmt)
                            addr.push_back(llvm::dwarf::DW_OP_deref);
                        dbuilder.insertDeclare(pargArray, vi.dinfo, dbuilder.createExpression(addr),
                                        topdebugloc,
                                        ctx.builder.GetInsertBlock());
                    }
                }
            }
        }

        if (vi.boxroot == nullptr) {
            assert(vi.value.V == nullptr && vi.inline_roots == nullptr && "unexpected variable slot created for argument");
            // keep track of original (possibly boxed) value to avoid re-boxing or moving
            vi.value = theArg;
            if (debug_enabled && vi.dinfo && theArg.V) {
                if (!theArg.inline_roots.empty() || theArg.ispointer()) {
                    dbuilder.insertDeclare(theArg.V, vi.dinfo, dbuilder.createExpression(),
                                            topdebugloc, ctx.builder.GetInsertBlock());
                }
                else {
#if JL_LLVM_VERSION >= 240000
                    dbuilder.insertDbgValue(theArg.V, vi.dinfo, dbuilder.createExpression(),
                                            topdebugloc, ctx.builder.GetInsertBlock());
#else
                    dbuilder.insertDbgValueIntrinsic(theArg.V, vi.dinfo, dbuilder.createExpression(),
                                                        topdebugloc, ctx.builder.GetInsertBlock());
#endif
                }
            }
        }
        else {
            Value *argp = boxed(ctx, theArg);
            ctx.builder.CreateStore(argp, vi.boxroot);
        }
    }
    // step 9. allocate rest argument
    CallInst *restTuple = NULL;
    if (va && ctx.vaSlot != -1) {
        jl_varinfo_t &vi = ctx.slots[ctx.vaSlot];
        if (vi.value.constant || !vi.used) {
            assert(vi.boxroot == NULL);
        }
        else if (specsig) {
            ctx.nvargs = jl_nparams(abi) - nreq;
            SmallVector<jl_cgval_t, 0> vargs(ctx.nvargs);
            for (size_t i = nreq; i < jl_nparams(abi); ++i) {
                jl_value_t *argType = jl_nth_slot_type(abi, i);
                // n.b. specTypes is required to be a datatype by construction for specsig
                bool isboxed = deserves_argbox(argType);
                Type *llvmArgType = isboxed ?  ctx.types().T_prjlvalue : julia_type_to_llvm(ctx, argType);
                vargs[i - nreq] = get_specsig_arg(argType, llvmArgType, isboxed);
            }
            if (jl_is_concrete_type(vi.value.typ)) {
                jl_cgval_t tuple = emit_new_struct(ctx, vi.value.typ, ctx.nvargs, vargs);
                emit_varinfo_assign(ctx, vi, tuple);
            }
            else {
                restTuple = emit_jlcall(ctx, jltuple_func, Constant::getNullValue(ctx.types().T_prjlvalue),
                    vargs, ctx.nvargs, julia_call);
                jl_cgval_t tuple = mark_julia_type(ctx, restTuple, true, vi.value.typ);
                tuple.known_typ = true;
                emit_varinfo_assign(ctx, vi, tuple);
            }
        }
        else {
            // restarg = jl_f_tuple(NULL, &args[nreq], nargs - nreq)
            Function *F = prepare_call(jltuple_func);
            restTuple =
                ctx.builder.CreateCall(F,
                        { Constant::getNullValue(ctx.types().T_prjlvalue),
                          emit_ptrgep(ctx, argArray, (nreq - 1) * sizeof(jl_value_t*)),
                          ctx.builder.CreateSub(argCount, ctx.builder.getInt32(nreq - 1)) });
            restTuple->setAttributes(F->getAttributes());
            ctx.builder.CreateStore(restTuple, vi.boxroot);
        }
    }

    AttributeList attributes = AttributeList::get(ctx.builder.getContext(), AttributeSet::get(f->getContext(), FnAttrs), AttributeSet::get(f->getContext(), RetAttrs), attrs);
    // attributes should be a superset of f->getAttributes() based on how we constructed it, but we merge just in case it isn't
    f->setAttributes(AttributeList::get(ctx.builder.getContext(), {attributes, f->getAttributes()}));

    // step 10. Compute properties for each statements
    //     This needs to be computed by iterating in the IR order
    //     instead of control flow order.
    auto in_tracked_path = [] (StringRef file) {
        // Symbol names and literals are NUL-terminated.
        return jl_path_is_malloc_tracked(file.data());
    };
    bool mod_is_tracked = in_tracked_path(ctx.file);
    // A frame without a module (a macro expansion or generated code) belongs to the
    // method around it, which may be inlined into a function of another module.
    // Sysimage sources, such as those of Base's macros, have relative paths.
    auto frame_is_user_code = [&] (jl_module_t *modu, jl_module_t *enclosing, StringRef file) {
        if (modu == NULL) {
            if (!jl_isabspath(file.data()))
                return false;
            modu = enclosing;
        }
        if (modu == ctx.module)
            return mod_is_user_mod;
        return in_user_mod(modu);
    };
    struct DebugLineTable {
        DebugLoc loc;
        StringRef file;
        ssize_t line;
        ssize_t line0; // if this represents pc=1, then also cover the entry to the function (pc=0)
        StringRef deffile;
        ssize_t defline; // for an inlined frame, the definition line of its method, covered on entry to the frame
        jl_value_t *func; // rooted by src->debuginfo
        bool is_user_code;
        int32_t edgeid;
        bool sameframe(const DebugLineTable &other) const {
            // detect if the line info for this frame is unchanged (equivalent to loc == other.loc ignoring the inlined_at field)
            return other.edgeid == edgeid && other.line == line;
        };
    };
    DebugLineTable topinfo;
    topinfo.file = ctx.file;
    topinfo.line = toplineno;
    topinfo.line0 = 0;
    topinfo.defline = 0;
    topinfo.func = (jl_value_t*)lam;
    topinfo.is_user_code = mod_is_user_mod;
    topinfo.loc = topdebugloc;
    topinfo.edgeid = 0;
    SmallVector<DebugLineTable, 0> prev_lineinfo, new_lineinfo;
    // toplevel code has no CodeInstance for a backtrace to rebuild its frames from
    const bool inline_scopes = ctx.params->debug_info_inline_scopes || !jl_is_method(ctx.linfo->def.method);
    // Without inline scopes, backtraces find the inlined frames by the statement number in the
    // DWARF column. LLVM drops the column when it merges two statements, but it keeps their
    // nearest common scope. So put a statement with inlined frames in nested scopes, which
    // stand for the functions of these frames, from the outermost to the innermost, and then
    // for their lines. The discriminator of such a scope says which frames it stands for.
    // The line table only has the discriminator of the innermost scope, so give each statement
    // its own innermost scope without one: then only merged code takes more space.
    // To save compile time, do this only for statements that an error can come from.
    auto can_show_in_backtrace = [&](size_t i) {
        jl_value_t *stmt = jl_array_ptr_ref(stmts, i);
        if (jl_is_expr(stmt) && ((jl_expr_t*)stmt)->head == jl_invoke_sym)
            return true;
        return i >= jl_array_dim0(src->ssaflags) ||
            (jl_array_data(src->ssaflags, uint32_t)[i] & IR_FLAG_NOTHROW) == 0;
    };
    std::map<std::pair<DIScope*, SmallVector<uintptr_t, 4>>, DIScope*> frame_scopes;
    auto nest_in_frame_scopes = [&](DILocation *loc, size_t outerpc) -> DILocation* {
        DIScope *scope = loc->getScope();
        DIFile *difile = scope->getFile();
        uint32_t depth = 0;
        auto nest = [&](ArrayRef<uintptr_t> key, jl_shared_lines_t lines) {
            DIScope *&inner = frame_scopes[{scope, SmallVector<uintptr_t, 4>(key)}];
            if (!inner)
                inner = dbuilder.createLexicalBlockFile(scope, difile,
                    jl_encode_shared_frames(outerpc, depth, lines));
            scope = inner;
        };
        SmallVector<uintptr_t, 8> all_lines;
        for (const DebugLineTable &info : ArrayRef(new_lineinfo).drop_front()) {
            if (depth == JL_SHARED_FRAMES_MAX_DEPTH)
                break;
            depth++;
            // `outerpc` stands for all statements in this scope, so they need the same outermost line
            nest({(uintptr_t)info.func, (uintptr_t)info.file.data(), loc->getLine()}, JL_SHARED_FUNCTIONS);
            all_lines.push_back(info.line);
        }
        nest(all_lines.back(), JL_SHARED_INNERMOST_LINE);
        nest(all_lines, JL_SHARED_ALL_LINES);
        // if the statement number doesn't fit into the column, keep the discriminator instead
        if (loc->getColumn() != 0)
            scope = DILexicalBlockFile::getDistinct(ctx.builder.getContext(), scope, difile, 0);
        return DILocation::get(ctx.builder.getContext(), loc->getLine(), loc->getColumn(), scope, NULL);
    };
    auto update_lineinfo = [&](size_t outerpc) {
        jl_module_t *enclosing = ctx.module; // of the innermost frame so far that has a module
        std::function<bool(jl_debuginfo_t *, jl_value_t *, size_t, size_t, bool)>
            append_lineinfo = [&](jl_debuginfo_t *debuginfo, jl_value_t *func, size_t to,
                                  size_t pc, bool innermost) -> bool {
            while (1) {
                if (!jl_is_symbol(debuginfo->def)) // this is a path
                    func = debuginfo->def; // this is inlined
                struct jl_codeloc_t lineidx = jl_uncompress1_codeloc(debuginfo, pc);
                size_t i = lineidx.loc;
                if (i < 0) // pc out of range: broken debuginfo?
                    return false;
                if (i == 0 && lineidx.to == 0) // no update
                    return false;
                if (pc > 0 && jl_is_debuginfo(debuginfo->linetable)) {
                    // indirection node
                    if (!append_lineinfo((jl_debuginfo_t *)debuginfo->linetable,
                                         func, to, i, lineidx.to == 0))
                        return false; // no update
                }
                else {
                    // actual node
                    DebugLineTable info;
                    info.edgeid = to;
                    jl_module_t *modu = func ? jl_debuginfo_module1(func) : NULL;
                    if (modu != NULL)
                        enclosing = modu;
                    info.file = jl_cdi_file(debuginfo);
                    info.line = i;
                    if (pc > 0 && jl_is_string(debuginfo->linetable))
                        info.line = std::max(0, jl_cdi_firstxy(debuginfo, pc).first);
                    info.defline = to != 0 ? coverageDefLine(func, info.deffile) : 0;
                    info.func = func;
                    info.line0 = 0;
                    if (pc == 1) {
                        int32_t line0 = jl_cdi_external_firstline(debuginfo);
                        if (line0 > 0 && info.line != line0 && !(info.defline == line0 && info.deffile == info.file))
                            info.line0 = line0;
                    }
                    if (info.file.empty())
                        info.file = "<missing>";
                    info.is_user_code = frame_is_user_code(modu, enclosing, info.file);
                    if (debug_enabled && !inline_scopes) {
                        if (new_lineinfo.empty()) {
                            DIScope *scope = SP;
                            if (info.file != ctx.file)
                                scope = dbuilder.createLexicalBlockFile(SP, get_difile(ctx, dbuilder, info.file, info.is_user_code));
                            unsigned col = outerpc <= UINT16_MAX ? (unsigned)outerpc : 0;
                            info.loc = DILocation::get(ctx.builder.getContext(), info.line, col, scope, NULL);
                        }
                        else {
                            info.loc = new_lineinfo.front().loc;
                        }
                    }
                    else if (debug_enabled) {
                        StringRef fname = jl_debuginfo_name(func);
                        // Encode outermost (codeinstance) debuginfo PC on
                        // innermost frame's DWARF column.  Note "innermost" is
                        // fuzzy given that debuginfo is a tree, but as long as
                        // it appears on at least one frame, stacktraces can
                        // pick it up.
                        //
                        // DILocation has inlinee locs point to their inliners
                        // (and DWARF is not dissimilar), so putting this
                        // information on the outermost frame causes performance
                        // issues (see #61699).
                        //
                        // FIXME: `col` is limited to 16 bits in DILocation, so
                        // we should find a better place to put this.
                        unsigned col = (lineidx.to == 0 && innermost &&
                                        outerpc <= UINT16_MAX) ?
                            (unsigned)outerpc : 0;
                        if (new_lineinfo.empty() && info.file == ctx.file) {
                            // if everything matches, emit a toplevel line number
                            info.loc = DILocation::get(ctx.builder.getContext(), info.line, col, SP, NULL);
                        }
                        else { // otherwise, describe this as an inlining frame
                            DebugLoc inl_loc = new_lineinfo.empty() ? DebugLoc(DILocation::get(ctx.builder.getContext(), 0, 0, SP, NULL)) : new_lineinfo.back().loc;
                            DISubprogram *&inl_SP = ctx.emission_context.inlined_subprograms[{fname, info.file}];
                            if (inl_SP == NULL) {
                                DIFile *difile = get_difile(ctx, dbuilder, info.file, info.is_user_code);
                                inl_SP = dbuilder.createFunction(difile
                                                             ,std::string(fname) + ";" // Name
                                                             ,fname            // LinkageName
                                                             ,difile           // File
                                                             ,0                // LineNo
                                                             ,debugcache.jl_di_func_null_sig // Ty
                                                             ,0                // ScopeLine
                                                             ,DINode::FlagZero // Flags
                                                             ,DISubprogram::SPFlagDefinition | DISubprogram::SPFlagOptimized // SPFlags
                                                             ,nullptr          // Template Parameters
                                                             ,nullptr          // Template Declaration
                                                             ,nullptr          // ThrownTypes
                                                             );
                            }
                            info.loc = DILocation::get(ctx.builder.getContext(), info.line, col, inl_SP, inl_loc);
                        }
                    }
                    new_lineinfo.push_back(info);
                }
                to = lineidx.to;
                if (to == 0)
                    return true;
                pc = lineidx.pc;
                debuginfo = (jl_debuginfo_t*)jl_svecref(debuginfo->edges, to - 1);
                func = NULL;
            }
        };
        prev_lineinfo.truncate(0);
        std::swap(prev_lineinfo, new_lineinfo);
        bool updated = append_lineinfo(src->debuginfo, (jl_value_t*)lam, 0, outerpc, true);
        if (!updated) {
            std::swap(prev_lineinfo, new_lineinfo);
            return false;
        }
        assert(new_lineinfo.size() > 0);
        if (debug_enabled && !inline_scopes && new_lineinfo.size() > 1 &&
            outerpc <= JL_SHARED_FRAMES_MAX_PC && can_show_in_backtrace(outerpc - 1))
            new_lineinfo.back().loc = nest_in_frame_scopes(new_lineinfo.front().loc, outerpc);
        return true;
    };

    SmallVector<MDNode*, 0> aliasscopes;
    MDNode* current_aliasscope = nullptr;
    SmallVector<Metadata*, 0> scope_stack;
    SmallVector<MDNode*, 0> scope_list_stack;
    {
        size_t nstmts = jl_array_nrows(stmts);
        aliasscopes.resize(nstmts + 1, nullptr);
        MDBuilder mbuilder(ctx.builder.getContext());
        MDNode *alias_domain = mbuilder.createAliasScopeDomain(ctx.name);
        for (i = 0; i < nstmts; i++) {
            jl_value_t *stmt = jl_array_ptr_ref(stmts, i);
            jl_expr_t *expr = jl_is_expr(stmt) ? (jl_expr_t*)stmt : nullptr;
            if (expr) {
                if (expr->head == jl_aliasscope_sym) {
                    MDNode *scope = mbuilder.createAliasScope("aliasscope", alias_domain);
                    scope_stack.push_back(scope);
                    MDNode *scope_list = MDNode::get(ctx.builder.getContext(), ArrayRef<Metadata*>(scope_stack));
                    scope_list_stack.push_back(scope_list);
                    current_aliasscope = scope_list;
                } else if (expr->head == jl_popaliasscope_sym) {
                    scope_stack.pop_back();
                    scope_list_stack.pop_back();
                    if (scope_list_stack.empty()) {
                        current_aliasscope = NULL;
                    } else {
                        current_aliasscope = scope_list_stack.back();
                    }
                }
            }
            aliasscopes[i+1] = current_aliasscope;
        }
    }

    Instruction &prologue_end = ctx.builder.GetInsertBlock()->back();

    // step 11. Do codegen in control flow order
    SmallVector<int, 0> workstack;
    DenseMap<size_t, BasicBlock*> BB;
    DenseMap<size_t, BasicBlock*> come_from_bb;
    int cursor = 0;
    int current_label = 0;
    // To count lines for code coverage: the statements that may run before each branch target
    const bool count_lines = coverage_mode != JL_LOG_NONE && jl_options.code_coverage_mode != JL_COVERAGE_MODE_HIT;
    DenseMap<size_t, SmallVector<size_t, 2>> branches_to;
    auto find_next_stmt = [&] (int seq_next) {
        // new style ir is always in dominance order, but frontend IR might not be
        // `seq_next` is the next statement we want to emit
        // i.e. if it exists, it's the next one following control flow and
        // should be emitted into the current insert point.
        if (seq_next >= 0 && (unsigned)seq_next < stmtslen) {
            workstack.push_back(seq_next);
        }
        else if (ctx.builder.GetInsertBlock() && !getTerminatorOrNull(ctx.builder.GetInsertBlock())) {
            CreateTrap(ctx.builder, false);
        }
        while (!workstack.empty()) {
            int item = workstack.back();
            workstack.pop_back();
            auto nextbb = BB.find(item + 1);
            if (nextbb == BB.end()) {
                // Not a BB
                cursor = item;
                return;
            }
            if (seq_next != -1 && ctx.builder.GetInsertBlock() && !getTerminatorOrNull(ctx.builder.GetInsertBlock())) {
                come_from_bb[cursor + 1] = ctx.builder.GetInsertBlock();
                ctx.builder.CreateBr(nextbb->second);
            }
            seq_next = -1;
            // if this BB is non-empty, we've visited it before so skip it
            if (!getTerminatorOrNull(nextbb->second)) {
                // New BB
                ctx.builder.SetInsertPoint(nextbb->second);
                // Coverage visits a line if the statement before it is on another one. At the
                // start of a block that is the branch to it, not the last statement emitted.
                // There may be several, so if only hits are recorded, always visit the line.
                // To count, take the branch that has the least in common with the block: it
                // is better to count a line twice than to miss one that ran.
                if (count_lines && update_lineinfo(item + 1)) {
                    SmallVector<DebugLineTable, 0> target(new_lineinfo), least;
                    size_t least_common = SIZE_MAX;
                    for (size_t pc : branches_to[item + 1]) {
                        while (pc > 0 && !update_lineinfo(pc))
                            pc--;
                        if (pc == 0) // the entry of the function
                            new_lineinfo.assign(1, topinfo);
                        size_t common = 0;
                        while (common < target.size() && common < new_lineinfo.size() &&
                               target[common].sameframe(new_lineinfo[common]))
                            common++;
                        if (common < least_common) {
                            least_common = common;
                            least = new_lineinfo;
                        }
                    }
                    new_lineinfo = least;
                }
                else if (coverage_mode != JL_LOG_NONE) {
                    new_lineinfo.clear();
                }
                cursor = item;
                current_label = item;
                // `Expr(:loopinfo)` only applies to the jump at the end of its own BB
                ctx.LoopID = NULL;
                return;
            }
        }
        cursor = -1;
    };

    auto do_coverage = [&] (bool in_user_code, StringRef file) {
        // Images are instrumented for every path, so exclusions do not apply to them.
        if (!ctx.emission_context.imaging_mode && jl_path_is_coverage_excluded(file.data()))
            return false;
        return (coverage_mode == JL_LOG_ALL ||
                (in_user_code && (coverage_mode == JL_LOG_USER || coverage_mode == JL_LOG_PATH)));
    };
    auto do_malloc_log = [&] (bool in_user_code, bool is_tracked) {
        return (jl_generating_output() == 0 &&
                (malloc_log_mode == JL_LOG_ALL ||
                (in_user_code && malloc_log_mode == JL_LOG_USER) ||
                (is_tracked && malloc_log_mode == JL_LOG_PATH)));
    };
    auto coverageVisitStmt = [&] () {
        // Visit frames which differ from previous statement as tracked in
        // prev_lineinfo (tracked outer frame first).
        size_t dbg;
        for (dbg = 0; dbg < new_lineinfo.size(); dbg++) {
            if (dbg >= prev_lineinfo.size() || !new_lineinfo[dbg].sameframe(prev_lineinfo[dbg]))
                break;
        }
        size_t first_changed = dbg;
        for (; dbg < new_lineinfo.size(); dbg++) {
            const auto &newdbg = new_lineinfo[dbg];
            if (do_coverage(newdbg.is_user_code, newdbg.file)) {
                if (newdbg.line0 != 0 && (dbg >= prev_lineinfo.size() || newdbg.edgeid != prev_lineinfo[dbg].edgeid || newdbg.line0 != prev_lineinfo[dbg].line))
                    coverageVisitLine(ctx, newdbg.file, newdbg.line0, newdbg.is_user_code);
                // a standalone call covers its definition line on entry, so an inlined call does too
                bool entered = dbg > first_changed || dbg >= prev_lineinfo.size() || newdbg.edgeid != prev_lineinfo[dbg].edgeid;
                if (entered && newdbg.defline > 0 && !(newdbg.defline == newdbg.line && newdbg.deffile == newdbg.file))
                    coverageVisitLine(ctx, newdbg.deffile, newdbg.defline, newdbg.is_user_code);
                coverageVisitLine(ctx, newdbg.file, newdbg.line, newdbg.is_user_code);
            }
        }
    };
    auto mallocVisitStmt = [&] (Value *sync, bool have_dbg_update) {
        if (!do_malloc_log(mod_is_user_mod, mod_is_tracked) || !have_dbg_update) {
            // TODO: add || new_lineinfo[0].sameframe(prev_lineinfo[0])) above, but currently this breaks the test for it (by making an optimization better)
            if (do_malloc_log(true, mod_is_tracked) && sync)
                ctx.builder.CreateCall(prepare_call(sync_gc_total_bytes_func), {sync});
            return;
        }
        mallocVisitLine(ctx, new_lineinfo[0].file, new_lineinfo[0].line, sync);
    };
    if (coverage_mode != JL_LOG_NONE) {
        // record all lines that could be covered
        std::function<void(jl_debuginfo_t *debuginfo, jl_value_t *func, jl_module_t *enclosing)>
            record_line_exists = [&](jl_debuginfo_t *debuginfo, jl_value_t *func, jl_module_t *enclosing) {
            if (!jl_is_symbol(debuginfo->def)) // this is a path
                func = debuginfo->def; // this is inlined
            jl_module_t *modu = func ? jl_debuginfo_module1(func) : NULL;
            if (modu != NULL)
                enclosing = modu;
            if (jl_is_debuginfo(debuginfo->linetable)) {
                // from the optimizer: the edges are inlined functions
                for (size_t i = 0; i < jl_svec_len(debuginfo->edges); i++) {
                    jl_debuginfo_t *edge = (jl_debuginfo_t*)jl_svecref(debuginfo->edges, i);
                    record_line_exists(edge, NULL, enclosing);
                }
            }
            while (jl_is_debuginfo(debuginfo->linetable))
                debuginfo = (jl_debuginfo_t*)debuginfo->linetable;
            StringRef file = jl_cdi_file(debuginfo);
            if (file.empty())
                file = "<missing>";
            bool is_user_code = frame_is_user_code(modu, enclosing, file);
            bool file_covered = do_coverage(is_user_code, file);
            if (file_covered) {
                int32_t extraline = jl_cdi_external_firstline(debuginfo);
                if (extraline != -1)
                    coverageAllocLine(ctx, file, extraline, is_user_code);
                StringRef deffile;
                int32_t defline = coverageDefLine(func, deffile);
                if (defline > 0)
                    coverageAllocLine(ctx, deffile, defline, is_user_code);
            }
            for (size_t pc = 1; 1; pc++) {
                struct jl_codeloc_t lineidx = jl_uncompress1_codeloc(debuginfo, pc);
                if (lineidx.loc == -1)
                    break;
                int32_t line = lineidx.loc;
                if (line > 0 && jl_is_string(debuginfo->linetable))
                    line = jl_cdi_firstxy(debuginfo, pc).first;
                if (line > 0 && file_covered)
                    coverageAllocLine(ctx, file, line, is_user_code);
                // From lowering: the edges have the lines of macro expansions, including those of the
                // macro's arguments. Other functions and top-level code from the same expression can
                // share them, so record only the lines of this statement.
                jl_debuginfo_t *expansion = debuginfo;
                jl_module_t *exp_enclosing = enclosing;
                while (lineidx.to > 0 && lineidx.pc > 0) {
                    expansion = (jl_debuginfo_t*)jl_svecref(expansion->edges, lineidx.to - 1);
                    line = jl_cdi_firstxy(expansion, lineidx.pc).first;
                    lineidx = jl_uncompress1_codeloc(expansion, lineidx.pc);
                    StringRef expfile = jl_cdi_file(expansion);
                    jl_module_t *exp_modu = jl_debuginfo_module1(expansion->def);
                    if (exp_modu != NULL)
                        exp_enclosing = exp_modu;
                    bool exp_is_user_code = frame_is_user_code(exp_modu, exp_enclosing, expfile);
                    if (line > 0 && do_coverage(exp_is_user_code, expfile))
                        coverageAllocLine(ctx, expfile, line, exp_is_user_code);
                }
            }
        };
        record_line_exists(src->debuginfo, (jl_value_t*)lam, ctx.module);
    }

    come_from_bb[0] = ctx.builder.GetInsertBlock();

    for (int label : branch_targets) {
        BasicBlock *bb = BasicBlock::Create(ctx.builder.getContext(),
            "L" + std::to_string(label), f);
        BB[label] = bb;
    }
    if (count_lines) {
        if (BB.count(1)) // a loop can start at the first statement
            branches_to[1].push_back(0);
        for (size_t i = 0; i < stmtslen; i++) {
            jl_value_t *stmt = jl_array_ptr_ref(stmts, i);
            size_t label = jl_is_gotonode(stmt) ? jl_gotonode_label(stmt) :
                           jl_is_gotoifnot(stmt) ? jl_gotoifnot_label(stmt) :
                           jl_is_enternode(stmt) ? jl_enternode_catch_dest(stmt) : 0;
            if (label != 0)
                branches_to[label].push_back(i + 1);
            if (!jl_is_gotonode(stmt) && !jl_is_returnnode(stmt) && BB.count(i + 2))
                branches_to[i + 2].push_back(i + 1);
        }
    }

    new_lineinfo.push_back(topinfo);
    Value *sync_bytes = nullptr;
    if (do_malloc_log(true, mod_is_tracked))
        sync_bytes = ctx.builder.CreateCall(prepare_call(diff_gc_total_bytes_func), {});
    // coverage for the function definition line number (topinfo)
    coverageVisitStmt();

    find_next_stmt(0);
    while (cursor != -1) {
        bool have_dbg_update = update_lineinfo(cursor + 1);
        if (have_dbg_update) {
            if (debug_enabled)
                ctx.builder.SetCurrentDebugLocation(new_lineinfo.back().loc);
            coverageVisitStmt();
        }
        ctx.noalias().aliasscope.current = aliasscopes[cursor];
        jl_value_t *stmt = jl_array_ptr_ref(stmts, cursor);
        if (jl_is_returnnode(stmt)) {
            jl_value_t *retexpr = jl_returnnode_value(stmt);
            if (retexpr == NULL) {
                CreateTrap(ctx.builder, false);
                find_next_stmt(-1);
                continue;
            }
            // this is basically a copy of emit_assignment,
            // but where the assignment slot is the retval
            jl_cgval_t retvalinfo = emit_expr(ctx, retexpr);

            if (ctx.is_opaque_closure) {
                emit_typecheck(ctx, retvalinfo, jlrettype, "OpaqueClosure");
            }

            retvalinfo = update_julia_type(ctx, retvalinfo, jlrettype);
            if (retvalinfo.typ == jl_bottom_type) {
                CreateTrap(ctx.builder, false);
                find_next_stmt(-1);
                continue;
            }

            Value *isboxed_union = NULL;
            Value *retval = NULL;
            Value *sret = has_sret ? f->arg_begin() : NULL;
            jl_gc_roots_t inline_roots;
            Type *retty = f->getReturnType();
            switch (returninfo.cc) {
            case jl_returninfo_t::Boxed:
                retval = boxed(ctx, retvalinfo); // skip the gcroot on the return path
                break;
            case jl_returninfo_t::Register:
                if (type_is_ghost(retty))
                    retval = NULL;
                else
                    retval = emit_unbox(ctx, retty, retvalinfo);
                break;
            case jl_returninfo_t::SRet: {
                retval = NULL;
                jl_datatype_t *jt = (jl_datatype_t*)jlrettype;
                assert(jl_is_concrete_type(jlrettype) && jlrettype == retvalinfo.typ);
                auto npointers = jl_datatype_layout(jt)->npointers;
                if (npointers)
                    inline_roots = jl_gc_roots_t(extract_gc_roots(ctx, retvalinfo, npointers));
                break;
            }
            case jl_returninfo_t::Union: {
                retvalinfo = convert_julia_type_to_union(ctx, retvalinfo, jlrettype, false);
                if (retvalinfo.typ == jl_bottom_type) {
                    CreateTrap(ctx.builder, false);
                    find_next_stmt(-1);
                    continue;
                }
                inline_roots = retvalinfo.inline_roots;
                Value *tindex = retvalinfo.TIndex;
                if (retvalinfo.isboxed || retvalinfo.V == NULL) { // includes isboxed || isconstant || isghost
                    sret = NULL; // skip copy
                }
                else if (retvalinfo.Vboxed) {
                    // also need to account for the possibility the return object is boxed
                    // and avoid / skip attempting to copy it to the stack
                    isboxed_union = ctx.builder.CreateIsNotNull(retvalinfo.Vboxed);
                }
                Value *data = retvalinfo.isboxed ? boxed(ctx, retvalinfo) : retvalinfo.Vboxed;
                retval = Constant::getNullValue(retty);
                if (data)
                    retval = ctx.builder.CreateInsertValue(retval, data, 0);
                retval = ctx.builder.CreateInsertValue(retval, tindex, 1);
                break;
            }
            case jl_returninfo_t::Ghosts:
                retvalinfo = convert_julia_type_to_union(ctx, retvalinfo, jlrettype, false);
                retval = compute_tindex_unboxed(ctx, retvalinfo, jlrettype);
                break;
            }
            auto roots_ai = ctx.alias().gcframe;
            if (sret) {
                jl_aliasinfo_t sret_ai = sret_aliasinfo(ctx, jlrettype, returninfo.all_roots);
                if (returninfo.return_roots || !inline_roots.empty() || retvalinfo.ispointer()) {
                    emit_unionmove(ctx, sret, jlrettype, sret_ai, retvalinfo, retvalinfo.TIndex, /*skip*/isboxed_union);
                }
                else if (retvalinfo.V) {
                    Align align(returninfo.union_align);
                    Value *unboxed = zext_struct_helper(ctx, retvalinfo.V, julia_memory_access_type(retvalinfo.V->getType(), jlrettype));
                    sret_ai.decorateInst(ctx.builder.CreateAlignedStore(unboxed, sret, align));
                    assert(retvalinfo.TIndex == NULL && "unreachable"); // unimplemented representation
                }
            }
            // If we have consecutive roots in `V`, should we use a memcpy instead?
            if (returninfo.return_roots) {
                assert(inline_roots.size() <= returninfo.return_roots);
                Value *return_roots = f->arg_begin() + 1;
                store_all_roots(ctx, inline_roots, return_roots, roots_ai, false);
            }
            else if (!inline_roots.empty()) {
                assert(inline_roots.size() <= (size_t)returninfo.union_bytes / sizeof(void*));
                Value *return_roots = f->arg_begin();
                store_all_roots(ctx, inline_roots, return_roots, roots_ai, false);
            }

            mallocVisitStmt(sync_bytes, have_dbg_update);
            // N.B.: For toplevel thunks, we expect world age restore to be handled
            // by the interpreter which invokes us.
            if (ctx.is_opaque_closure)
                emit_tls_world_age_store(ctx, last_age);
            assert(type_is_ghost(retty) || returninfo.cc == jl_returninfo_t::SRet ||
                retval->getType() == ctx.f->getReturnType());
            ctx.builder.CreateRet(retval);
            find_next_stmt(-1);
            continue;
        }
        if (jl_is_gotonode(stmt)) {
            int lname = jl_gotonode_label(stmt);
            come_from_bb[cursor+1] = ctx.builder.GetInsertBlock();
            auto br = ctx.builder.CreateBr(BB[lname]);
            // Check if backwards branch
            if (ctx.LoopID && lname <= current_label) {
                br->setMetadata(LLVMContext::MD_loop, ctx.LoopID);
                ctx.LoopID = NULL;
            }
            find_next_stmt(lname - 1);
            continue;
        }
        if (jl_is_upsilonnode(stmt)) {
            emit_upsilonnode(ctx, upsilon_to_phic[cursor + 1], jl_fieldref_noalloc(stmt, 0));
            find_next_stmt(cursor + 1);
            continue;
        }
        if (jl_is_gotoifnot(stmt)) {
            jl_value_t *cond = jl_gotoifnot_cond(stmt);
            int lname = jl_gotoifnot_label(stmt);
            Value *isfalse = emit_condition(ctx, cond, "if");
            mallocVisitStmt(nullptr, have_dbg_update);
            come_from_bb[cursor+1] = ctx.builder.GetInsertBlock();
            BasicBlock *ifnot = BB[lname];
            BasicBlock *ifso = BB[cursor+2];
            Instruction *br;
            int next = cursor + 1;
            auto *constcond = ifnot == ifso ? nullptr : dyn_cast<ConstantInt>(isfalse);
            if (constcond) {
                // statically known condition (e.g. `:boundscheck`): only emit the taken side
                if (constcond->isZero()) {
                    br = ctx.builder.CreateBr(ifso);
                }
                else {
                    br = ctx.builder.CreateBr(ifnot);
                    next = lname - 1;
                }
            }
            else {
                workstack.push_back(lname - 1);
                if (ifnot == ifso)
                    br = ctx.builder.CreateBr(ifnot);
                else
                    br = ctx.builder.CreateCondBr(isfalse, ifnot, ifso);
            }

            // Check if backwards branch
            if (ctx.LoopID && lname <= current_label && (!constcond || next != cursor + 1)) {
                br->setMetadata(LLVMContext::MD_loop, ctx.LoopID);
                ctx.LoopID = NULL;
            }
            find_next_stmt(next);
            continue;
        }
        else if (jl_is_enternode(stmt)) {
            int lname = jl_enternode_catch_dest(stmt);
            if (lname) {
                // Save exception stack depth at enter for use in pop_exception
                Value *excstack_state =
                    ctx.builder.CreateCall(prepare_call(jl_excstack_state_func), {get_current_task(ctx)});
                setName(ctx.emission_context, excstack_state, "excstack_state");
                assert(!ctx.ssavalue_assigned[cursor]);
                ctx.SAvalues[cursor] = jl_cgval_t(excstack_state, (jl_value_t*)jl_ulong_type, NULL);
                ctx.ssavalue_assigned[cursor] = true;
                // Actually enter the exception frame
                auto ct = get_current_task(ctx);
                bool _mark_lifetime = false; // lifetime markers emitted below
                AllocaInst* ehbuff = emit_static_alloca(ctx, sizeof(jl_handler_t), Align(16), _mark_lifetime);
                setName(ctx.emission_context, ehbuff, "exception_handler");
                ctx.eh_buffers[stmt] = ehbuff;
                ctx.builder.CreateLifetimeStart(ehbuff);
                ctx.builder.CreateCall(prepare_call(jlenter_func), {ct, ehbuff});
                CallInst *sj;
                if (ctx.emission_context.TargetTriple.isOSWindows())
                    sj = ctx.builder.CreateCall(prepare_call(setjmp_func), {ehbuff});
                else
                    sj = ctx.builder.CreateCall(prepare_call(setjmp_func), {ehbuff, ConstantInt::get(Type::getInt32Ty(ctx.builder.getContext()), 0)});
                // We need to mark this on the call site as well. See issue #6757
                sj->setCanReturnTwice();
                sj->setCannotDuplicate();
                Value *isz = ctx.builder.CreateICmpEQ(sj, ConstantInt::get(getInt32Ty(ctx.builder.getContext()), 0));
                BasicBlock *tryblk = BasicBlock::Create(ctx.builder.getContext(), "try", f);
                BasicBlock *catchpop = BasicBlock::Create(ctx.builder.getContext(), "catch_enter", f);
                BasicBlock *handlr = NULL;
                handlr = BB[lname];
                workstack.push_back(lname - 1);
                come_from_bb[cursor + 1] = ctx.builder.GetInsertBlock();
                ctx.builder.CreateCondBr(isz, tryblk, catchpop);
                ctx.eh_setjmps.push_back({sj, catchpop});
                ctx.builder.SetInsertPoint(catchpop);
                {
                    ctx.builder.CreateCall(prepare_call(jlleave_func), {get_current_task(ctx), ConstantInt::get(getInt32Ty(ctx.builder.getContext()), 1)});
                    ctx.builder.CreateLifetimeEnd(ehbuff);
                    ctx.builder.CreateBr(handlr);
                }
                ctx.builder.SetInsertPoint(tryblk);
                auto ehptr = emit_ptrgep(ctx, ct, offsetof(jl_task_t, eh));
                ctx.builder.CreateAlignedStore(ehbuff, ehptr, ctx.types().alignof_ptr);
            }
            // For the two-arg version of :enter, twiddle the scope
            if (jl_enternode_scope(stmt)) {
                jl_cgval_t scope = emit_expr(ctx, jl_enternode_scope(stmt));
                if (scope.typ == jl_bottom_type) {
                    // Probably dead code, but let's be loud about it in case it isn't, so we fail
                    // at the point of the miscompile, rather than later when something attempts to
                    // read the scope.
                    emit_error(ctx, "(INTERNAL ERROR - IR Validity): Attempted to execute EnterNode with bad scope");
                    find_next_stmt(-1);
                    continue;
                }
                Value *scope_boxed = boxed(ctx, scope);
                Value *scope_ptr = get_scope_field(ctx);
                LoadInst *current_scope = ctx.builder.CreateAlignedLoad(ctx.types().T_prjlvalue, scope_ptr, ctx.types().alignof_ptr);
#ifdef GC_BARRIER_SNAPSHOT
                // Barrier is needed to snapshot scope value before replacement
                emit_write_barrier(ctx, get_current_task(ctx), scope_ptr, scope_boxed);
#else
                // No barrier required: old Tasks are implicitly in the GC remset
#endif
                StoreInst *scope_store = ctx.builder.CreateAlignedStore(scope_boxed, scope_ptr, ctx.types().alignof_ptr);
                ctx.alias().mutab_nonconst.decorateInst(current_scope);
                ctx.alias().mutab_nonconst.decorateInst(scope_store);
                // Installing a new scope invalidates the task's cached
                // scoped-default cancellation token (see bound_cancel_default
                // in julia_threads.h).
                Value *bcd_ptr = emit_ptrgep(ctx, get_current_task(ctx), offsetof(jl_task_t, bound_cancel_default), "bound_cancel_default");
                ctx.alias().mutab_nonconst.decorateInst(
                    ctx.builder.CreateAlignedStore(ConstantInt::get(getInt8Ty(ctx.builder.getContext()), 0), bcd_ptr, Align(1)));
                // GC preserve the current_scope, since it is not rooted in the `jl_handler_t *`,
                // the newly entered scope is preserved through the current_task.
                Value *scope_token = emit_gc_preserve_begin(ctx, {current_scope});
                ctx.scope_restore[cursor] = std::make_pair(scope_token, current_scope);
            }
        }
        else {
            // statement-scoped context for mark_reset_safe (see its
            // declaration); cleared like the debug location below
            ctx.current_stmt_idx = cursor;
            emit_stmtpos(ctx, stmt, cursor);
            ctx.current_stmt_idx = -1;
            mallocVisitStmt(nullptr, have_dbg_update);
        }
        find_next_stmt(cursor + 1);
    }

    // Delete any unreachable blocks
    for (auto &item : BB) {
        if (!getTerminatorOrNull(item.second))
            item.second->eraseFromParent();
    }

    ctx.builder.SetCurrentDebugLocation(noDbg);
    ctx.builder.ClearInsertionPoint();

    // Codegen Phi nodes
    std::map<std::pair<BasicBlock*, BasicBlock*>, BasicBlock*> BB_rewrite_map;
    SmallVector<llvm::PHINode*, 0> ToDelete;
    for (auto &tup : ctx.PhiNodes) {
        jl_cgval_t phi_result;
        PHINode *VN;
        jl_value_t *r;
        AllocaInst *dest;
        SmallVector<PHINode*,0> roots;
        BasicBlock *PhiBB;
        std::tie(phi_result, PhiBB, dest, VN, roots, r) = tup;
        jl_value_t *phiType = phi_result.typ;
        jl_array_t *edges = (jl_array_t*)jl_fieldref_noalloc(r, 0);
        jl_array_t *values = (jl_array_t*)jl_fieldref_noalloc(r, 1);
        PHINode *TindexN = cast_or_null<PHINode>(phi_result.TIndex);
        DenseSet<BasicBlock*> preds;
        for (size_t i = 0; i < jl_array_nrows(edges); ++i) {
            size_t edge = jl_array_data(edges, int32_t)[i];
            jl_value_t *value = jl_array_ptr_ref(values, i);
            // This edge value is undef, handle it the same as if the edge wasn't listed at all
            if (!value)
                continue;
            BasicBlock *FromBB = come_from_bb[edge];
            // This edge was statically unreachable. Don't codegen it.
            if (!FromBB)
                continue;
            // see if this edge has already been rewritten
            // (we'll continue appending blocks to the current end)
            std::pair<BasicBlock*, BasicBlock*> LookupKey(FromBB, PhiBB);
            if (BB_rewrite_map.count(LookupKey)) {
                FromBB = BB_rewrite_map[LookupKey];
            }
            // The branch out of FromBB had a statically known condition and did not go here.
            if (std::find(pred_begin(PhiBB), pred_end(PhiBB), FromBB) == pred_end(PhiBB))
                continue;
            if (!preds.insert(FromBB).second) {
                // Only codegen this branch once for each PHI (the expression must be the same on all branches)
#ifndef NDEBUG
                for (size_t j = 0; j < i; ++j) {
                    size_t j_edge = jl_array_data(edges, int32_t)[j];
                    if (j_edge == edge) {
                        assert(jl_egal(value, jl_array_ptr_ref(values, j)));
                    }
                }
#endif
                continue;
            }
            TerminatorInst *terminator = FromBB->getTerminator();
            if (!terminator->getParent()->getUniqueSuccessor()) {
                // Can't use `llvm::SplitCriticalEdge` here because
                // we may have invalid phi nodes in the destination.
                BasicBlock *NewBB = BasicBlock::Create(terminator->getContext(),
                   FromBB->getName() + "." + PhiBB->getName() + "_crit_edge", FromBB->getParent(), FromBB->getNextNode()); // insert after existing block
                terminator->replaceSuccessorWith(PhiBB, NewBB);
                DebugLoc Loc = terminator->getDebugLoc();
                terminator = UncondBrInst::Create(PhiBB);
                terminator->setDebugLoc(Loc);
                ctx.builder.SetInsertPoint(NewBB);
            }
            else {
                terminator->removeFromParent();
                ctx.builder.SetInsertPoint(FromBB);
            }
            if (dest)
                ctx.builder.CreateLifetimeStart(dest);
            jl_cgval_t val = emit_expr(ctx, value);
            if (val.constant)
                val = mark_julia_const(ctx, val.constant); // be over-conservative at making sure `.typ` is set concretely, not tindex
            if (!TindexN) {
                if (VN) {
                    assert(roots.empty() && !dest);
                    Value *V;
                    if (val.typ == (jl_value_t*)jl_bottom_type) {
                        V = undef_value_for_type(VN->getType());
                    }
                    else if (VN->getType() == ctx.types().T_prjlvalue) {
                        // TODO: if emit_isa_and_defined says it is wasted effort and to skip it, is it worth using Constant::getNullValue(ctx.types().T_prjlvalue) (dynamically)?
                        V = boxed(ctx, val);
                    }
                    else {
                        // must be careful to emit undef here (rather than a bitcast or
                        // load of val) if the runtime type of val isn't phiType
                        Value *isvalid = emit_isa_and_defined(ctx, val, phiType);
                        V = emit_guarded_test(ctx, isvalid, undef_value_for_type(VN->getType()), [&] () JL_CANSAFEPOINT {
                            return emit_unbox(ctx, VN->getType(), update_julia_type(ctx, val, phiType));
                        });
                    }
                    VN->addIncoming(V, ctx.builder.GetInsertBlock());
                }
                else if ((dest || !roots.empty()) && val.typ != (jl_value_t*)jl_bottom_type) {
                    // must be careful to emit undef here (rather than a bitcast or
                    // load of val) if the runtime type of val isn't phiType
                    assert(jl_is_concrete_type(phiType));
                    auto tracked = split_value_size((jl_datatype_t*)phiType).second;
                    Value *isvalid = emit_isa_and_defined(ctx, val, phiType);
                    assert(roots.size() == tracked && isvalid != nullptr);
                    SmallVector<Value*,0> incomingroots(0);
                    if (tracked)
                        incomingroots.resize(tracked, Constant::getNullValue(ctx.types().T_prjlvalue));
                    emit_guarded_test(ctx, isvalid, incomingroots, [&] () JL_CANSAFEPOINT {
                        jl_cgval_t typedval = update_julia_type(ctx, val, phiType);
                        SmallVector<Value*,0> mayberoots;
                        if (typedval.typ != jl_bottom_type) {
                            Align align(julia_alignment(phiType));
                            assert(typedval.typ == phiType);
                            split_value_into(ctx, typedval, align, dest, align, best_aliasinfo(ctx, phiType), false);
                            if (tracked) {
                                mayberoots = extract_gc_roots(ctx, typedval, tracked);
                            }
                        }
                        mayberoots.resize(tracked, Constant::getNullValue(ctx.types().T_prjlvalue));
                        return mayberoots;
                    });
                    for (size_t nr = 0; nr < tracked; nr++)
                        roots[nr]->addIncoming(incomingroots[nr], ctx.builder.GetInsertBlock());
                }
                else if (!roots.empty()) {
                    Value *Vnull = Constant::getNullValue(ctx.types().T_prjlvalue);
                    for (size_t nr = 0; nr < roots.size(); nr++)
                        roots[nr]->addIncoming(Vnull, ctx.builder.GetInsertBlock());
                }
            }
            else { // TIndexN union
                assert(jl_is_uniontype(phiType));
                // must compute skip here, since the runtime type of val might not be in phiType
                // caution: only Phi and PhiC are allowed to do this (and maybe sometimes Pi)
                jl_cgval_t new_union = convert_julia_type_to_union(ctx, val, phiType, true);
                Value *Vnull = Constant::getNullValue(ctx.types().T_prjlvalue);
                SmallVector<Value*,0> lroots(roots.size(), Vnull);
                Value *RTindex = new_union.TIndex;
                Value *V = nullptr;
                if (VN) {
                    if (new_union.Vboxed)
                        V = new_union.Vboxed;
                    else if (new_union.isboxed) {
                        // Without roots, the `emit_unionmove` below puts this value in the slot
                        // as well; otherwise it lives only in this box.
                        assert(new_union.constant); // its box is made on demand
                        V = boxed(ctx, new_union);
                    }
                    else
                        V = Constant::getNullValue(ctx.types().T_prjlvalue);
                }
                if (new_union.typ == (jl_value_t*)jl_bottom_type) {
                    RTindex = ConstantInt::get(getInt8Ty(ctx.builder.getContext()), 0);
                }
                else if (jl_is_concrete_type(val.typ) || val.constant) {
                    size_t tindex = get_box_tindex((jl_datatype_t*)(val.constant ? jl_typeof(val.constant) : val.typ), phiType);
                    if (tindex && dest && (!VN || !val.isboxed || roots.empty())) {
                        emit_unionmove(ctx, dest, phiType, union_slot_aliasinfo(ctx, phiType), val, RTindex, nullptr);
                    }
                }
                else {
                    if (dest && (!VN || !val.isboxed || roots.empty())) {
                        Value *skip = ctx.builder.CreateIsNull(RTindex); // skip entirely if old value isn't part of the new union
                        emit_unionmove(ctx, dest, phiType, union_slot_aliasinfo(ctx, phiType), val, RTindex, skip);
                    }
                }
                assert(new_union.inline_roots.size() <= lroots.size());
                for (size_t i = 0; i < new_union.inline_roots.size(); ++i)
                    lroots[i] = new_union.inline_roots.get(ctx, i);
                for (size_t nr = 0; nr < roots.size(); nr++)
                    roots[nr]->addIncoming(lroots[nr], ctx.builder.GetInsertBlock());
                if (VN)
                    VN->addIncoming(V, ctx.builder.GetInsertBlock());
                else if (RTindex != val.TIndex)
                    RTindex = inbounds_tindex(ctx, RTindex);
                TindexN->addIncoming(RTindex, ctx.builder.GetInsertBlock());
            }
            // put the branch back at the end of our current basic block
            ctx.builder.Insert(terminator);
            // Record the current tail of this Phi edge in the rewrite map and
            // check any phi nodes in the Phi block to see if by emitting on the edges
            // we made things inconsistent.
            BasicBlock *NewBB = ctx.builder.GetInsertBlock();
            if (FromBB != NewBB) {
                BB_rewrite_map[LookupKey] = NewBB;
                preds.insert(NewBB);
                PhiBB->replacePhiUsesWith(FromBB, NewBB);
            }
            ctx.builder.ClearInsertionPoint();
        }
        // In LLVM IR it is illegal to have phi nodes without incoming values, even if
        // there are no operands (no incoming branches), so delete any such phi nodes
        if (pred_empty(PhiBB)) {
            if (VN)
                ToDelete.push_back(VN);
            if (TindexN)
                ToDelete.push_back(TindexN);
            continue;
        }
        // Julia PHINodes may be incomplete with respect to predecessors, LLVM's may not
        for (auto *FromBB : predecessors(PhiBB)) {
            if (preds.count(FromBB))
                continue;
            ctx.builder.SetInsertPoint(FromBB->getTerminator());
            // PHI is undef on this branch. But still may need to put a valid pointer in place.
            if (VN)
                VN->addIncoming(undef_value_for_type(VN->getType()), FromBB);
            // With a (null) box, 0 means that there is no value, so that nothing is copied or boxed later.
            // Without a box, 0 is not valid (see `inbounds_tindex`).
            if (TindexN)
                TindexN->addIncoming(ConstantInt::get(getInt8Ty(ctx.builder.getContext()), VN ? 0x00 : 0x01), FromBB);
            if (dest)
                ctx.builder.CreateLifetimeStart(dest);
            for (size_t nr = 0; nr < roots.size(); nr++)
                roots[nr]->addIncoming(Constant::getNullValue(ctx.types().T_prjlvalue), FromBB);
            ctx.builder.ClearInsertionPoint();
        }
    }

    for (PHINode *PN : ToDelete) {
        // This basic block is statically unreachable, thus so is this PHINode
        PN->replaceAllUsesWith(PoisonValue::get(PN->getType()));
        PN->eraseFromParent();
    }

    // step 12. Perform any delayed instantiations

    // Lifetime markers must be emitted late so that SSA promotion has happened
    // already, which deletes the `AllocaInst *` and does an RAUW on all users.
    SmallPtrSet<AllocaInst *, 32> lifetime_seen;
    for (auto &VH : ctx.stack_temporaries) {
        if (auto *AI = dyn_cast_or_null<AllocaInst>(VH)) {
            // Surprisingly, marking an `alloca` as immediately live and never dead is
            // enough to opt-in to significant stack size optimization, since LLVM's
            // StackColoring will infer a more precise lifetime from the actual uses.
            // (see "Implementation Notes" in StackColoring.cpp)
            if (!lifetime_seen.insert(AI).second)
                continue;
            IRBuilder<> lifetime_builder(AI->getParent(), std::next(AI->getIterator()));
            lifetime_builder.CreateLifetimeStart(AI);
        }
    }

    bool in_prologue = true;
    for (auto &BB : *ctx.f) {
        for (auto &I : BB) {
            CallBase *call = dyn_cast<CallBase>(&I);
            if (call) {
                if (debug_enabled && !I.getDebugLoc()) {
                    // LLVM Verifier: inlinable function call in a function with debug info must have a !dbg location
                    // make sure that anything we attempt to call has some inlining info, just in case optimization messed up
                    // (except if we know that it is an intrinsic used in our prologue, which should never have its own debug subprogram)
                    Function *F = call->getCalledFunction();
                    if (!in_prologue || !F || !(F->isIntrinsic() || F->getName().starts_with("julia.") || &I == restTuple)) {
                        I.setDebugLoc(topdebugloc);
                    }
                }
            }
            if (&I == &prologue_end)
                in_prologue = false;
        }
    }
    if (debug_enabled)
        dbuilder.finalize();

    if (ctx.vaSlot > 0) {
        // remove VA allocation if we never referenced it
        assert(ctx.slots[ctx.vaSlot].isSA && ctx.slots[ctx.vaSlot].isArgument);
        Instruction *root = cast_or_null<Instruction>(ctx.slots[ctx.vaSlot].boxroot);
        if (root) {
            bool have_real_use = false;
            for (User *RU : root->users()) {
                if (StoreInst *SRU = dyn_cast<StoreInst>(RU)) {
                    assert(isa<ConstantPointerNull>(SRU->getValueOperand()) || SRU->getValueOperand() == restTuple);
                    (void)SRU;
                }
                else if (MemSetInst *MSI = dyn_cast<MemSetInst>(RU)) {
                    assert(MSI->getValue() == ctx.builder.getInt8(0));
                    (void)MSI;
                }
                else if (isa<DbgInfoIntrinsic>(RU)) {
                }
                else if (isa<LoadInst>(RU) && RU->use_empty()) {
                }
                else {
                    have_real_use = true;
                    break;
                }
            }
            if (!have_real_use) {
                for (User *RU : make_early_inc_range(root->users())) {
                    // This is safe because it checked above that each User is known and has at most one Use of root
                    cast<Instruction>(RU)->eraseFromParent();
                }
                root->eraseFromParent();
                if (restTuple)
                    restTuple->eraseFromParent();
            }
        }
    }

    if (ctx.topalloca != ctx.pgcstack && ctx.topalloca->use_empty()) {
        ctx.topalloca->eraseFromParent();
        ctx.topalloca = nullptr;
    }

    if (!ctx.gc_preserve_begins.empty())
        emit_gc_preserve_uses(ctx);
    if (!ctx.eh_setjmps.empty())
        escape_live_into_handlers(ctx);

    JL_GC_POP();
    return declarations;
}

// --- entry point ---

jl_llvm_functions_t jl_emit_codedecls(jl_codegen_output_t &out,
                                      jl_code_instance_t *codeinst)
{
    jl_llvm_functions_t decls{};
    jl_method_instance_t *mi = jl_get_ci_mi(codeinst);
    bool specsig, needsparams;
    std::tie(specsig, needsparams) = uses_specsig(
        get_ci_abi(codeinst), mi, codeinst->rettype, out.params->prefer_specsig);
    if (jl_atomic_load_relaxed(&codeinst->invoke) == jl_fptr_const_return_addr) {
        decls.invoke_api = JL_INVOKE_CONST;
    }
    else  {
        decls.invoke_api = specsig     ? JL_INVOKE_SPECSIG :
                           needsparams ? JL_INVOKE_SPARAM :
                           JL_INVOKE_ARGS;
        StringRef specname = out.get_call_target(codeinst, specsig, false);
        decls.specptr = out.get_module().getFunction(specname);
    }
    out.ci_funcs[codeinst] = decls;
    return decls;
}

std::optional<jl_llvm_functions_t> jl_emit_code(
        jl_codegen_output_t &out,
        jl_method_instance_t *li,
        jl_code_info_t *src,
        jl_value_t *abi_at,
        jl_value_t *abi_rt,
        jl_code_instance_t *codeinst)
{
    std::optional<jl_llvm_functions_t> ret;
    JL_TIMING(CODEGEN, CODEGEN_LLVM);
    jl_timing_show_func_sig((jl_value_t *)li->specTypes, JL_TIMING_DEFAULT_BLOCK);
    JL_TRY {
        jl_llvm_functions_t decls = emit_function(out, li, src, abi_at, abi_rt, codeinst);
        auto stream = *jl_ExecutionEngine->get_dump_emitted_mi_name_stream();
        if (stream) {
            ios_printf(stream, "%s\t", decls.specptr->getName().str().c_str());
            // NOTE: We print the Type Tuple without surrounding quotes, because the quotes
            // break CSV parsing if there are any internal quotes in the Type name (e.g. in
            // Symbol("...")). The \t delineator should be enough to ensure whitespace is
            // handled correctly. (And we don't need to worry about any tabs in the printed
            // string, because tabs are printed as "\t" by `show`.)
            jl_static_show(stream, li->specTypes);
            ios_printf(stream, "\n");
        }
        ret = decls;
    }
    JL_CATCH {
        // Something failed! This is very, very bad.
        // Try to pretend that it isn't and attempt to recover.
        std::string mname = out.get_module().getModuleIdentifier();
        ios_printf(ios_stderr, "Internal error: encountered unexpected error during compilation of %s:\n", mname.c_str());
        jl_static_show((JL_STREAM*)ios_stderr, jl_current_exception(jl_current_task));
        ios_printf(ios_stderr, "\n");
        jl_fprint_backtrace(ios_stderr);
    }

    return ret;
}

static jl_llvm_functions_t jl_emit_oc_wrapper(jl_codegen_output_t &out, jl_method_instance_t *mi, jl_value_t *rettype) JL_CANSAFEPOINT
{
    jl_llvm_functions_t declarations{JL_INVOKE_ARGS};
    if (uses_specsig(mi->specTypes, false, rettype, true)) {
        Module *M = &out.get_module();
        jl_codectx_t ctx(out);
        ctx.name = M->getModuleIdentifier().data();
        std::string funcName = out.make_name(JL_SYMBOL_SPECPTR_DEF, JL_INVOKE_SPECSIG, ctx.name);
        jl_returninfo_t returninfo = get_specsig_function(out, M, NULL, funcName, mi->specTypes, rettype, true);
        Function *gf_thunk = cast<Function>(returninfo.decl.getCallee());
        jl_init_function(gf_thunk, ctx.emission_context);
        emit_specsig_to_fptr1(gf_thunk, returninfo.cc, returninfo.return_roots,
                mi->specTypes, rettype, true, ctx.emission_context,
                prepare_call_in(gf_thunk->getParent(), jlopaque_closure_call_func)); // TODO: this could call emit_oc_call directly
        declarations.specptr = gf_thunk;
    }
    return declarations;
}


std::optional<jl_llvm_functions_t> jl_emit_codeinst(
        jl_codegen_output_t &out,
        jl_code_instance_t *codeinst,
        jl_code_info_t *src)
{
    JL_TIMING(CODEGEN, CODEGEN_Codeinst);
    jl_timing_show_method_instance(jl_get_ci_mi(codeinst), JL_TIMING_DEFAULT_BLOCK);
    jl_method_instance_t *mi = jl_get_ci_mi(codeinst);
    std::optional<jl_llvm_functions_t> decls;
    if (!src) {
        // Assert that this this is the generic method for opaque closure wrappers:
        // this signals to instead compile specptr such that it holds the specptr -> invoke wrapper
        // to satisfy the dispatching implementation requirements of jl_f_opaque_closure_call
        if (mi->def.method != jl_opaque_closure_method)
            return {}; // user error
        decls = jl_emit_oc_wrapper(out, mi, codeinst->rettype);
    } else {
        //assert(jl_egal((jl_value_t*)jl_atomic_load_relaxed(&codeinst->debuginfo), (jl_value_t*)src->debuginfo) && "trying to generate code for a codeinst for an incompatible src");
        jl_ci_replace_nulldebuginfo(codeinst, src->debuginfo);
        decls = jl_emit_code(out, mi, src, get_ci_abi(codeinst), codeinst->rettype, codeinst);
    }
    if (!decls)
        return {};
    out.ci_funcs[codeinst] = *decls;
    return decls;
}

jl_code_info_t *jl_get_method_ir(jl_code_instance_t *ci)
{
    uint16_t max_cost = UINT16_MAX;
    jl_value_t *src = jl_atomic_load_relaxed(&ci->inferred);
    jl_method_instance_t *mi = jl_get_ci_mi(ci);
    if (!src)
        return nullptr;
    if (jl_is_code_info(src) && (max_cost == 0 || jl_ir_inlining_cost(src) < max_cost))
        return (jl_code_info_t *)src;
    if (jl_is_string(src) && jl_is_method(mi->def.method) &&
        (max_cost == 0 || jl_ir_inlining_cost(src) < max_cost))
        return jl_uncompress_ir(mi->def.method, ci, src);
    return nullptr;
}

void emit_always_inline(jl_codegen_output_t &out,
                        unique_function<jl_code_info_t *(jl_code_instance_t *)> get_src)
{
    SmallVector<std::pair<jl_code_instance_t *, std::underlying_type_t<jl_invoke_api_t>>> queue;
    // We don't want to define externally-visible functions for CodeInstances
    // that are here for inlining only, so we'll restore the original ci_funcs
    // map after emitting everything necessary for inlining.
    auto orig_ci_funcs = out.ci_funcs;
    bool safepoint_on_entry = out.safepoint_on_entry;
    while (true) {
        for (auto &[call, target] : out.call_targets) {
            auto [ci, api] = call;
            if (target.private_linkage && target.decl->isDeclaration())
                queue.push_back({ci, api});
        }
        if (queue.empty()) {
            out.ci_funcs = std::move(orig_ci_funcs);
            out.safepoint_on_entry = safepoint_on_entry;
            return;
        }

        jl_code_info_t *src = nullptr;
        // codegen may contain safepoints (such as jl_subtype calls)
        out.safepoint_on_entry = false;
        JL_GC_PUSH1(&src);
        for (auto &[ci, api] : queue) {
            // Emitting code may insert into call_targets and invalidate
            // references, so we must look it up each time.
            assert(out.call_targets.contains({ci, api}));
            auto &target = out.call_targets[{ci, api}];
            bool external_linkage = target.external_linkage;
            Function *old_decl = target.decl;

            if (!target.decl->isDeclaration())
                continue;
            auto it = out.ci_funcs.find(ci);
            jl_llvm_functions_t decls;
            if (it != out.ci_funcs.end()) {
                decls = it->second;
            } else {
                target.private_linkage = false;
                src = get_src(ci);
                if (!src)
                    continue;
                // Invalidates references to out.call_targets
                auto decls_opt = jl_emit_codeinst(out, ci, src); // contains safepoints
                if (!decls_opt)
                    break;
                decls = *decls_opt;
                auto linkage = external_linkage ?
                                   GlobalValue::AvailableExternallyLinkage :
                                   GlobalValue::PrivateLinkage;
                if (decls.invoke)
                    decls.invoke->setLinkage(linkage);
                decls.specptr->setLinkage(linkage);
            }

            // TODO: jl_promote_method_roots?
            assert(api == decls.invoke_api);
            old_decl->replaceAllUsesWith(decls.specptr);
            old_decl->eraseFromParent();
            decls.specptr->addFnAttr(Attribute::InlineHint);
            out.call_targets[{ci, api}].decl = decls.specptr;
        }
        JL_GC_POP();
        queue.clear();
    }
}

// Creating an llvm::Linker is very expensive, and the cost grows with the size
// of the module being linked into; do it only once and link every llvmcall
// module at once.
void emit_llvmcall_modules(jl_codegen_output_t &out)
{
    // link the dependent llvmcall modules, but switch their function's linkage to internal
    // so that they don't conflict when they show up in the execution engine.
    if (!out.llvmcall_modules.empty()) {
        auto &M = out.get_module();
        Linker L{M};
        for (auto &Entry : out.llvmcall_modules) {
            SmallVector<std::string, 1> Exports;
            for (const auto &F : Entry.M->functions())
                if (!F.isDeclaration())
                    Exports.push_back(F.getName().str());
            bool error = L.linkInModule(std::move(Entry.M));
            assert(!error && "linking llvmcall modules failed");
            (void)error;
            // local definitions may be gone (the linker drops those that nothing
            // references) or unnamed, and those are internal already
            for (auto FN : Exports)
                if (Function *F = M.getFunction(FN))
                    F->setLinkage(GlobalVariable::InternalLinkage);
            for (size_t i = 0; i < Entry.globals.size(); ++i) {
                if (!Entry.globals[i])
                    continue;
                GlobalVariable *GV = M.getNamedGlobal("llvmcall_jl_global_" + std::to_string(i));
                if (!GV)
                    continue;
                Constant *Slot = cast<Constant>((Value *)Entry.globals[i]);
                GV->replaceAllUsesWith(Slot);
                GV->eraseFromParent();
            }
        }
        out.llvmcall_modules.clear();
    }
}

// --- initialization ---
static auto gv_for_global = new SmallVector<std::pair<jl_value_t**, JuliaVariable*>, 0>();
static void global_jlvalue_to_llvm(JuliaVariable *var, jl_value_t **addr)
{
    gv_for_global->push_back(std::make_pair(addr, var));
}
static JuliaVariable *julia_const_gv(jl_value_t *val)
{
    for (auto &kv : *gv_for_global) {
        if (*kv.first == val)
            return kv.second;
    }
    return nullptr;
}

static void init_jit_functions(void)
{
    add_named_global("jl_fptr_args", jl_fptr_args_addr);
    add_named_global("jl_fptr_sparam", jl_fptr_sparam_addr);
    add_named_global(jl_small_typeof_var, &jl_small_typeof);
    add_named_global(jlRTLD_DEFAULT_var, &jl_RTLD_DEFAULT_handle);
    add_named_global(jlexe_var, &jl_exe_handle);
    add_named_global(jldll_var, &jl_libjulia_handle);
    add_named_global(jldlli_var, &jl_libjulia_internal_handle);
    auto size2pjlvalue = [](Type *T_size) -> Type * {
        return get_pjlvalue(T_size->getContext());
    };
    global_jlvalue_to_llvm(new JuliaVariable{"jl_true", true, size2pjlvalue}, &jl_true);
    global_jlvalue_to_llvm(new JuliaVariable{"jl_false", true, size2pjlvalue}, &jl_false);
    global_jlvalue_to_llvm(new JuliaVariable{"jl_nothing", true, size2pjlvalue}, &jl_nothing);
    global_jlvalue_to_llvm(new JuliaVariable{"jl_emptysvec", true, size2pjlvalue}, (jl_value_t**)&jl_emptysvec);
    global_jlvalue_to_llvm(new JuliaVariable{"jl_emptytuple", true, size2pjlvalue}, &jl_emptytuple);
    global_jlvalue_to_llvm(new JuliaVariable{"jl_diverror_exception", true, size2pjlvalue}, &jl_diverror_exception);
    global_jlvalue_to_llvm(new JuliaVariable{"jl_undefref_exception", true, size2pjlvalue}, &jl_undefref_exception);
    add_named_global(jlgetworld_global, &jl_world_counter);
    add_named_global(jlpgcstack_func, (void*)NULL);
    add_named_global(jlerror_func, &jl_error);
    add_named_global(jlatomicerror_func, &jl_atomic_error);
    add_named_global(jlthrow_func, &jl_throw);
    add_named_global(jlundefvarerror_func, &jl_undefined_var_error);
    add_named_global(jlhasnofield_func, &jl_has_no_field_error);
    add_named_global(jlboundserrorv_func, &jl_bounds_error_ints);
    add_named_global(jlboundserror_func, &jl_bounds_error_int);
    add_named_global(jlvboundserror_func, &jl_bounds_error_tuple_int);
    add_named_global(jluboundserror_func, &jl_bounds_error_unboxed_int);
    add_named_global(jlnew_func, &jl_new_structv);
    add_named_global(jlsplatnew_func, &jl_new_structt);
    add_named_global(setjmp_func, &jl_setjmp_f);
    add_named_global(memcmp_func, &memcmp);
    add_named_global(jltypeerror_func, &jl_type_error);
    add_named_global(jltypeerror_cfunction_func, &jl_type_error_cfunction);
    add_named_global(jltypeerror_global_func, &jl_type_error_global);
    add_named_global(jlcheckassign_func, &jl_checked_assignment);
    add_named_global(jlcheckbpwritable_func, &jl_check_binding_currently_writable);
    add_named_global(jlboundp_func, &jl_boundp);
    for (int i = 0; i < jl_n_builtins; i++)
        add_named_global(jl_builtin_f_names[i], jl_builtin_f_addrs[i]);
    add_named_global(jlapplygeneric_func, &jl_apply_generic);
    add_named_global(jlinvoke_func, &jl_invoke);
    add_named_global(jlinvokemodify_func, &jl_invoke_modify);
    add_named_global(jlinvoketarget_func, &jl_invoke_target);
    add_named_global(jltopeval_func, &jl_toplevel_eval);
    add_named_global(jlcopyast_func, &jl_copy_ast);
    //add_named_global(jlnsvec_func, &jl_svec);
    add_named_global(jlmethod_func, &jl_method_def);
    add_named_global(jlgenericfunction_func, &jl_declare_const_gf);
    add_named_global(jlenter_func, &jl_enter_handler);
    add_named_global(jl_current_exception_func, &jl_current_exception);
    add_named_global(jlleave_noexcept_func, &jl_pop_handler_noexcept);
    add_named_global(jlleave_func, &jl_pop_handler);
    add_named_global(jl_restore_excstack_func, &jl_restore_excstack);
    add_named_global(jl_excstack_state_func, &jl_excstack_state);
    add_named_global(jlegalx_func, &jl_egal__unboxed);
    add_named_global(jlisa_func, &jl_isa);
    add_named_global(jlsubtype_func, &jl_subtype);
    add_named_global(jltypeassert_func, &jl_typeassert);
    add_named_global(jlapplytype_func, &jl_instantiate_type_in_env);
    add_named_global(jl_object_id__func, &jl_object_id_);
    add_named_global(XSTR(jl_alloc_genericmemory_unchecked), &jl_alloc_genericmemory_unchecked);
    add_named_global(jl_alloc_obj_func, (void*)NULL);
    add_named_global(jl_alloc_memory_func, (void*)NULL);
    add_named_global(jl_newbits_func, (void*)jl_new_bits);
    add_named_global(jl_typeof_func, (void*)NULL);
    add_named_global(jl_field_write_barrier_p11_func, (void*)NULL);
    add_named_global(jl_field_write_barrier_p13_func, (void*)NULL);
    add_named_global(jldlsym_func, &jl_load_and_lookup);
    add_named_global("jl_adopt_thread", &jl_adopt_thread);
    add_named_global(jlgetcfunctiontrampoline_func, &jl_get_cfunction_trampoline);
    add_named_global(jlgetnthfieldchecked_func, &jl_get_nth_field_checked);
    add_named_global(jlfieldindex_func, &jl_field_index);
    add_named_global(diff_gc_total_bytes_func, &jl_gc_diff_total_bytes);
    add_named_global(sync_gc_total_bytes_func, &jl_gc_sync_total_bytes);
    add_named_global(jl_allocgenericmemory, &jl_alloc_genericmemory);
    add_named_global(gcroot_flush_func, (void*)NULL);
    add_named_global(gc_preserve_begin_func, (void*)NULL);
    add_named_global(gc_preserve_end_func, (void*)NULL);
    add_named_global(pointer_from_objref_func, (void*)NULL);
    add_named_global(pointer_to_objref_func, (void*)NULL);
    add_named_global(objref_slot_p11_func, (void*)NULL);
    add_named_global(objref_slot_p13_func, (void*)NULL);
    add_named_global(julia_call, (void*)NULL);
    add_named_global(julia_call2, (void*)NULL);
    add_named_global(jllockvalue_func, &jl_lock_value);
    add_named_global(jlunlockvalue_func, &jl_unlock_value);
    add_named_global(jllockfield_func, &jl_lock_field);
    add_named_global(jlunlockfield_func, &jl_unlock_field);
    add_named_global(jlgetabiconverter_func, &jl_get_abi_converter);

    // the JIT's counterpart of an image's `jl_ptls_table`
    static jl_get_pgcstack_func_t pgcstack_func_slot;
    static uintptr_t pgcstack_key_slot;
    static_assert(sizeof(jl_pgcstack_key_t) <= sizeof(pgcstack_key_slot), "TLS key doesn't fit its slot");
    jl_pgcstack_getkey(&pgcstack_func_slot, (jl_pgcstack_key_t*)&pgcstack_key_slot);
    add_shared_named_global("jl_pgcstack_func_slot", (void*)&pgcstack_func_slot);
    add_shared_named_global("jl_pgcstack_key_slot", (void*)&pgcstack_key_slot);
    add_shared_named_global("jl_image_tls_offset", (void*)&jl_tls_offset);

#if defined(_OS_WINDOWS_) && defined(_CPU_X86_64_)
    add_named_global("__julia_personality", &__julia_personality);
#endif

    // referenced by LLVM itself (stack protector, stack probes)
    add_shared_named_global(jlstack_chk_guard_var->name, &__stack_chk_guard);
    add_shared_named_global("__stack_chk_fail", &__stack_chk_fail);
#ifdef _OS_WINDOWS_
#if defined(_CPU_X86_64_)
#if defined(__MINGW32__)
    add_shared_named_global("___chkstk_ms", &___chkstk_ms);
#else
    add_shared_named_global("__chkstk", &__chkstk);
#endif
#else
#if defined(__MINGW32__)
    add_shared_named_global("_alloca", &_alloca);
#else
    add_shared_named_global("_chkstk", &_chkstk);
#endif
#endif
#endif

#define BOX_F(ct) add_named_global(XSTR(jl_box_##ct), &jl_box_##ct);
    BOX_F(int8); BOX_F(uint8);
    BOX_F(int16); BOX_F(uint16);
    BOX_F(int32); BOX_F(uint32);
    BOX_F(int64); BOX_F(uint64);
    BOX_F(float32); BOX_F(float64);
    BOX_F(char); BOX_F(ssavalue);
#undef BOX_F
}

#ifdef JL_USE_INTEL_JITEVENTS
char jl_using_intel_jitevents = 0; // Non-zero if running under Intel VTune Amplifier
#endif

#ifdef JL_USE_OPROFILE_JITEVENTS
char jl_using_oprofile_jitevents = 0; // Non-zero if running under OProfile
#endif

#ifdef JL_USE_PERF_JITEVENTS
char jl_using_perf_jitevents = 0;
#endif

#ifdef _OS_WINDOWS_
#include <psapi.h>
#else
#include <sys/resource.h>
#endif
#ifdef _OS_LINUX_
#include <sys/sysinfo.h>
#endif

// Called by LLVM when an allocation inside it fails (report_bad_alloc_error).
// Reproduce LLVM's default output, then append the system and process memory
// state so that a genuine out-of-memory abort can be told apart from other
// allocation failures, e.g. commit-charge exhaustion on Windows (which has no
// overcommit, so malloc fails while physical memory is still available) or an
// absurdly-sized request. Allocation just failed: this must not allocate, and
// it must not return.
static void jl_report_llvm_bad_alloc(void *user_data, const char *reason, bool gen_crash_diag) JL_NOTSAFEPOINT
{
    (void)user_data; (void)gen_crash_diag;
    jl_safe_printf("LLVM ERROR: out of memory\n%s\n", reason);
#if defined(_OS_WINDOWS_)
    MEMORYSTATUSEX mstat;
    mstat.dwLength = sizeof(mstat);
    if (GlobalMemoryStatusEx(&mstat))
        jl_safe_printf("system memory: %" PRIu64 " MiB of %" PRIu64 " MiB physical available, "
                       "%" PRIu64 " MiB of %" PRIu64 " MiB commit limit available\n",
                       (uint64_t)(mstat.ullAvailPhys >> 20), (uint64_t)(mstat.ullTotalPhys >> 20),
                       (uint64_t)(mstat.ullAvailPageFile >> 20), (uint64_t)(mstat.ullTotalPageFile >> 20));
    PROCESS_MEMORY_COUNTERS_EX pmc;
    pmc.cb = sizeof(pmc);
    if (GetProcessMemoryInfo(GetCurrentProcess(), (PROCESS_MEMORY_COUNTERS*)&pmc, sizeof(pmc)))
        jl_safe_printf("this process: %" PRIu64 " MiB working set, %" PRIu64 " MiB commit charge\n",
                       (uint64_t)(pmc.WorkingSetSize >> 20), (uint64_t)(pmc.PrivateUsage >> 20));
#else
#if defined(_OS_LINUX_)
    struct sysinfo sinfo;
    if (sysinfo(&sinfo) == 0)
        jl_safe_printf("system memory: %" PRIu64 " MiB of %" PRIu64 " MiB physical available, "
                       "%" PRIu64 " MiB of %" PRIu64 " MiB swap available\n",
                       (uint64_t)(sinfo.freeram * sinfo.mem_unit >> 20),
                       (uint64_t)(sinfo.totalram * sinfo.mem_unit >> 20),
                       (uint64_t)(sinfo.freeswap * sinfo.mem_unit >> 20),
                       (uint64_t)(sinfo.totalswap * sinfo.mem_unit >> 20));
#endif
    struct rusage rusage;
    if (getrusage(RUSAGE_SELF, &rusage) == 0)
#if defined(_OS_DARWIN_)
        jl_safe_printf("this process: %" PRIu64 " MiB peak resident set size\n",
                       (uint64_t)rusage.ru_maxrss >> 20); // bytes on Darwin
#else
        jl_safe_printf("this process: %" PRIu64 " MiB peak resident set size\n",
                       (uint64_t)rusage.ru_maxrss >> 10); // KiB elsewhere
#endif
#endif
    abort();
}

extern "C" void jl_init_llvm(void)
{
    jl_page_size = jl_getpagesize();
    // LLVM has one handler per process and asserts that none is installed yet, but another
    // runtime that shares our libLLVM may have installed its own.
    remove_bad_alloc_error_handler();
    install_bad_alloc_error_handler(jl_report_llvm_bad_alloc);
    jl_default_debug_info_kind = jl_default_cgparams.debug_info_kind = (int) DICompileUnit::DebugEmissionKind::FullDebug;
    jl_default_cgparams.debug_info_level = (int) jl_options.debug_level;
    // Backtraces rebuild inlined frames from the CodeInstance debuginfo, using the
    // statement index in the DWARF column, so code only needs a line table for the
    // outermost frame, which saves most of its DWARF. Assert builds keep the inline
    // scopes, and so does the JIT when a debugger or profiler listens to it.
#ifdef JL_NDEBUG
    jl_default_cgparams.debug_info_inline_scopes = 0;
#else
    jl_default_cgparams.debug_info_inline_scopes = 1;
#endif
    InitializeNativeTarget();
    InitializeNativeTargetAsmPrinter();
    InitializeNativeTargetAsmParser();
    InitializeNativeTargetDisassembler();

    // Initialize passes
    PassRegistry &Registry = *PassRegistry::getPassRegistry();
    initializeCore(Registry);
    initializeScalarOpts(Registry);
    initializeVectorization(Registry);
    initializeAnalysis(Registry);
    initializeTransformUtils(Registry);
    initializeInstCombine(Registry);
    // TODO: initializeAggressiveInstCombine(Registry);
    // TODO: initializeInstrumentation(Registry);
    initializeTarget(Registry);
#ifdef USE_POLLY
    polly::initializePollyPasses(Registry);
#endif

    // Parse command line flags after initialization
    auto &llvmopts = cl::getRegisteredOptions();

    // Register time-trace options if not already present (e.g., when loaded as plugin by opt)
    if (!llvmopts.lookup("time-trace")) {
        new cl::opt<bool>("time-trace", cl::desc("Record time trace"));
        new cl::opt<unsigned>(
            "time-trace-granularity",
            cl::desc("Minimum time granularity (in microseconds) traced by time profiler"),
            cl::init(500), cl::Hidden);
        new cl::opt<std::string>(
            "time-trace-file",
            cl::desc("Specify time trace file destination"),
            cl::value_desc("filename"));
    }

    const char *const argv[1] = {"julia"};
    cl::ParseCommandLineOptions(1, argv, "",
                                /*Errs=*/nullptr,
                                /*VFS=*/nullptr,
                                "JULIA_LLVM_ARGS");
    const char *llvm_args = getenv("JULIA_LLVM_ARGS");
    jl_has_llvm_args = llvm_args && *llvm_args;

    // Set preferred non-default options
    cl::Option *clopt;
    clopt = llvmopts.lookup("enable-tail-merge"); // NOO TOUCHIE; NO TOUCH! See #922
    if (clopt->getNumOccurrences() == 0)
        cl::ProvidePositionalOption(clopt, "0", 1);
    // For parity with LoopUnswitch
    clopt = llvmopts.lookup("unswitch-threshold");
    if (clopt->getNumOccurrences() == 0)
        cl::ProvidePositionalOption(clopt, "100", 1);
    // if the patch adding this option has been applied, lower its limit to provide
    // better DAGCombiner performance.
    clopt = llvmopts.lookup("combiner-store-merge-dependence-limit");
    if (clopt && clopt->getNumOccurrences() == 0)
        cl::ProvidePositionalOption(clopt, "4", 1);

    // compiler-rt/libgcc only provide FP conversion libcalls (e.g. __floattidf,
    // __fixdfti) up to the widest integer type the platform supports natively
    // in C (_BitInt excluded). Wider FP conversions must be expanded inline.
    clopt = llvmopts.lookup("expand-fp-convert-bits");
    if (clopt && clopt->getNumOccurrences() == 0) {
#ifdef _HAS_INT128_
        cl::ProvidePositionalOption(clopt, "128", 1);
#else
        cl::ProvidePositionalOption(clopt, "64", 1);
#endif
    }

    // LLVM 23 enabled at-point dereferenceability (llvm/llvm-project#204795).
    // Keep the previous behavior until LLVM can account for Julia's GC lifetimes.
    clopt = llvmopts.lookup("use-dereferenceable-at-point-semantics");
    if (clopt && clopt->getNumOccurrences() == 0)
        cl::ProvidePositionalOption(clopt, "0", 1);

    // Below debug level 2 no variable locations are emitted, so there is nothing for
    // the instruction-referencing LiveDebugValues analysis (the x86-64 default) to
    // track, but it still solves its dataflow problem for every function.
    clopt = llvmopts.lookup("experimental-debug-variable-locations");
    if (clopt && clopt->getNumOccurrences() == 0 && jl_options.debug_level < 2)
        cl::ProvidePositionalOption(clopt, "false", 1);

    clopt = llvmopts.lookup("time-passes");
    if (clopt && clopt->getNumOccurrences() > 0)
        jl_is_timing_passes = 1;

    clopt = llvmopts.lookup("time-trace");
    if (clopt && clopt->getNumOccurrences() > 0) {
        jl_is_timing_trace = 1;
        clopt = llvmopts.lookup("time-trace-granularity");
        if (clopt)
            jl_timing_trace_granularity = static_cast<cl::opt<unsigned>*>(clopt)->getValue();
        clopt = llvmopts.lookup("time-trace-file");
        if (clopt && clopt->getNumOccurrences() > 0)
            jl_timing_trace_file = static_cast<cl::opt<std::string>*>(clopt)->getValue();
        timeTraceProfilerInitialize(jl_timing_trace_granularity, "julia");
    }

    jl_ExecutionEngine = new JuliaOJIT();

    bool jl_using_gdb_jitevents = false;
    // Register GDB event listener
#if defined(JL_DEBUG_BUILD)
    jl_using_gdb_jitevents = true;
#endif
    const char *jit_gdb = getenv("ENABLE_GDBLISTENER");
    if (jit_gdb) {
        jl_using_gdb_jitevents = !!atoi(jit_gdb);
    }
    bool jit_listener = jl_using_gdb_jitevents;
    if (jl_using_gdb_jitevents)
        jl_ExecutionEngine->enableJITDebuggingSupport();

#if defined(JL_USE_INTEL_JITEVENTS) || \
    defined(JL_USE_OPROFILE_JITEVENTS) || \
    defined(JL_USE_PERF_JITEVENTS)
    const char *jit_profiling = getenv("ENABLE_JITPROFILING");

#if defined(JL_USE_INTEL_JITEVENTS)
    if (jit_profiling) {
        if (atoi(jit_profiling)) {
            jl_using_intel_jitevents = 1;
        }
    } else {
#ifdef USE_ITTAPI
        __itt_collection_state state = __itt_get_collection_state();
        jl_using_intel_jitevents = state == __itt_collection_init_successful ||
                                   state == __itt_collection_collector_exists;
#endif
    }
#endif

#if defined(JL_USE_OPROFILE_JITEVENTS)
    if (jit_profiling && atoi(jit_profiling)) {
        jl_using_oprofile_jitevents = 1;
    }
#endif

#if defined(JL_USE_PERF_JITEVENTS)
    if (jit_profiling && atoi(jit_profiling)) {
        jl_using_perf_jitevents = 1;
    }
#endif

#ifdef JL_USE_INTEL_JITEVENTS
    if (jl_using_intel_jitevents) {
        jl_ExecutionEngine->enableIntelJITEventListener();
        jit_listener = true;
    }
#endif

#ifdef JL_USE_OPROFILE_JITEVENTS
    if (jl_using_oprofile_jitevents) {
        jl_ExecutionEngine->enableOProfileJITEventListener();
        jit_listener = true;
    }
#endif

#ifdef JL_USE_PERF_JITEVENTS
    if (jl_using_perf_jitevents) {
        jl_ExecutionEngine->enablePerfJITEventListener();
        jit_listener = true;
    }
#endif
#endif
    if (jit_listener && !jl_generating_output())
        jl_default_cgparams.debug_info_inline_scopes = 1;

    cl::PrintOptionValues();
}

extern "C" JL_DLLEXPORT_CODEGEN void jl_init_codegen_impl(void)
{
    jl_init_llvm();
    // Now that the execution engine exists, initialize all modules
    init_jit_functions();
}

extern "C" JL_DLLEXPORT_CODEGEN void jl_teardown_codegen_impl() JL_NOTSAFEPOINT
{
    if (jl_ExecutionEngine) {
        jl_ExecutionEngine->shutdown();
        // output LLVM timings and statistics
        // Guard against exits before we have initialized the ExecutionEngine
        jl_ExecutionEngine->printTimers();
    }
    PrintStatistics();
}

// the rest of this file are convenience functions
// that are exported for assisting with debugging from gdb
extern "C" JL_DLLEXPORT_CODEGEN void jl_dump_llvm_value(void *v)
{
    llvm_dump((Value*)v);
}

extern "C" JL_DLLEXPORT_CODEGEN void jl_dump_llvm_inst_function(void *v)
{
    llvm_dump(cast<Instruction>(((Value*)v))->getParent()->getParent());
}

extern "C" JL_DLLEXPORT_CODEGEN void jl_dump_llvm_type(void *v)
{
    llvm_dump((Type*)v);
}

extern "C" JL_DLLEXPORT_CODEGEN void jl_dump_llvm_module(void *v)
{
    llvm_dump((Module*)v);
}

extern "C" JL_DLLEXPORT_CODEGEN void jl_dump_llvm_metadata(void *v)
{
    llvm_dump((Metadata*)v);
}

extern "C" JL_DLLEXPORT_CODEGEN void jl_dump_llvm_debugloc(void *v)
{
    llvm_dump((DebugLoc*)v);
}

extern "C" JL_DLLEXPORT_CODEGEN void jl_dump_llvm_mbb(void *v)
{
    errs() << *(llvm::MachineBasicBlock*)v;
}
extern "C" JL_DLLEXPORT_CODEGEN void jl_dump_llvm_mfunction(void *m, void *v)
{
    llvm::printMIR(errs(), *(llvm::MachineModuleInfo*)v,
                *(llvm::MachineFunction*)v);
}

extern "C" JL_DLLEXPORT_CODEGEN void jl_write_bitcode_func(void *F, char *fname) {
    std::error_code EC;
    raw_fd_ostream OS(fname, EC, sys::fs::OF_None);
    llvm::WriteBitcodeToFile(*((llvm::Function*)F)->getParent(), OS);
}

extern "C" JL_DLLEXPORT_CODEGEN void jl_write_bitcode_module(void *M, char *fname) {
    std::error_code EC;
    raw_fd_ostream OS(fname, EC, sys::fs::OF_None);
    llvm::WriteBitcodeToFile(*(llvm::Module*)M, OS);
}

#ifdef _OS_WINDOWS_
#include <psapi.h>
#else
#include <dlfcn.h>
#endif

#include <llvm-c/Core.h>

extern "C" JL_DLLEXPORT_CODEGEN jl_value_t *jl_get_libllvm_impl(void) JL_NOTSAFEPOINT
{
#if defined(_OS_WINDOWS_)
    HMODULE mod;
    if (!GetModuleHandleEx(GET_MODULE_HANDLE_EX_FLAG_FROM_ADDRESS, (LPCSTR)&llvm::DebugFlag, &mod))
        return jl_nothing;
    wchar_t path16[MAX_PATH];
    DWORD n16 = GetModuleFileNameW(mod, path16, MAX_PATH);
    if (n16 <= 0)
        return jl_nothing;
    char path8[MAX_PATH * 3];
    char *path8_ptr = path8;
    size_t path8_len = sizeof(path8) - 1;
    if (uv_utf16_to_wtf8((uint16_t*)path16, n16, &path8_ptr, &path8_len))
        return jl_nothing;
    return (jl_value_t*) jl_symbol(path8);
#else
    Dl_info dli;
    if (!dladdr((void*)LLVMContextCreate, &dli))
        return jl_nothing;
    return (jl_value_t*) jl_symbol(dli.dli_fname);
#endif
}

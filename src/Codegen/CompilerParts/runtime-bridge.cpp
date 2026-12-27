#include "runtime-bridge.h"
#include "../../Runtime/value.h"
#include "../../Runtime/ConcurrentGC/TCB.h"
#include "../../Includes/fmt/core.h"
#include "bridge-objects.h"

#include "llvm/IR/IntrinsicInst.h"
#include "llvm/IR/MDBuilder.h"
#include "llvm/IR/Verifier.h"
#include "llvm/Support/Alignment.h"

#include <iostream>
#include <llvm-23/llvm/IR/Attributes.h>
#include <llvm-23/llvm/IR/CallingConv.h>

namespace {

// ---------------------------------------------------------------------------------------------
// Offsets into the runtime's thread control block, which the write barrier and the safepoint poll
// reach through r15
// If the structure of TCB, mark_buf or mark_info changed this will need to be updated
// ---------------------------------------------------------------------------------------------
constexpr size_t align_to(size_t off, size_t align) { return (off + align - 1) & ~(align - 1); }

using thd_state_t = std::atomic<gc::detail::thd_state>;

// gc::detail::tcb derives from gc::tcb_handle, empty so it takes no space, and declares _thd_state first, then _mark_info.
static_assert(std::is_empty_v<gc::tcb_handle>);
constexpr size_t tcb_state_off = 0;
constexpr size_t tcb_mark_info_off = align_to(tcb_state_off + sizeof(thd_state_t), alignof(gc::detail::thd_mark_info));
// _wbbuf is thd_mark_info's first member, so the buffer pointer sits at the start of _mark_info.
constexpr size_t tcb_wbbuf_off = tcb_mark_info_off;

// gc::detail::mark_buf derives from tnode<mark_buf> which puts the intrusive pointer first
// and then declares _cnt and _data.
constexpr size_t markbuf_cnt_off = align_to(sizeof(gc::detail::tnode<gc::detail::mark_buf>), alignof(size_t));
constexpr size_t markbuf_data_off = markbuf_cnt_off + sizeof(size_t);
constexpr size_t markbuf_capacity = (sizeof(gc::detail::mark_buf) - markbuf_data_off) / sizeof(gc::managed*);

static_assert(
    tcb_state_off == 0 && tcb_wbbuf_off == 16,
    "TCB layout moved; the IR emitted by safepoint_poll/gc_write_barrier follows automatically, "
    "but check that nothing else assumed the old offsets"
);
static_assert(
    tcb_state_off % 8 == 0,
    "safepoint_poll loads the thread state assuming 8 byte alignment, which is much better for the "
    "cpu than the natural alignment of the single byte it actually reads"
);
static_assert(
    markbuf_data_off == 16 && markbuf_capacity > 0,
    "mark_buf layout moved; gc_write_barrier follows automatically"
);

static_assert(sizeof(object::rt_obj) == 1, "the object header must stay 1 byte");
static_assert(
    sizeof(object::comp_class) % 16 == 0,
    "comp_class must be a multiple of 16 bytes: the method array sits directly behind it and those "
    "closures get NaN-boxed, which needs the low 4 bits of the pointer free"
);

// ---------------------------------------------------------------------------------------------
// Attribute bundles
// Runtime functions have no body in this module, so their attributes are the only thing the
// optimizer knows about them
// ---------------------------------------------------------------------------------------------

// A call that always returns, touches nothing the caller can observe beyond its stated memory
// effects, and can't reenter the module. Memory effects are always stated separately
// The NoCallback is important when we start adding native functions that take callbacks
constexpr auto total_fn = std::array {
    llvm::Attribute::NoUnwind,  llvm::Attribute::WillReturn, llvm::Attribute::MustProgress,
    llvm::Attribute::NoRecurse, llvm::Attribute::NoSync,     llvm::Attribute::NoFree,
    llvm::Attribute::NoCallback,
};

// A call that can allocate, and so can reach a safepoint. Deliberately says nothing about memory:
// the collector moves objects and rewrites the heap slots referring to them, and jitted code has no
// read barrier, so a field load is not valid across one of these. No nofree (the collector frees)
// and no nosync (the safepoint handshake is synchronization)
constexpr auto may_gc_fn = std::array {
    llvm::Attribute::NoUnwind, llvm::Attribute::WillReturn, llvm::Attribute::MustProgress,
    llvm::Attribute::NoCallback,
};

void add_attrs(llvm::Function* f, llvm::ArrayRef<llvm::Attribute::AttrKind> attrs) {
    for (auto attr : attrs) f->addFnAttr(attr);
}

llvm::Attribute no_capture(llvm::LLVMContext& c) {
    return llvm::Attribute::getWithCaptureInfo(c, llvm::CaptureInfo::none());
}

[[noreturn]] void bridge_abort(const std::string& msg) {
    std::cerr << fmt::format("Runtime bridge: {}\n", msg);
    exit(64);
}

} // namespace

runtime_bridge::runtime_bridge(llvm::IRBuilder<>& b, llvm::Module& mod, const llvm::DataLayout& DL)
    : _b(b), _mod(mod), _DL(DL) {
    create_types();
    verify_layouts();
    declare_runtime_functions();
    build_ir_helpers();
}

llvm::Type* runtime_bridge::esl_val_type(llvm::LLVMContext& ctx) {
    return llvm::PointerType::get(ctx, 1);
}

// -------------------------------------------------------------------------------------------------
// Layouts
// -------------------------------------------------------------------------------------------------

void runtime_bridge::create_types() {
    auto& c = ctx();
    auto i8 = llvm::Type::getInt8Ty(c);
    auto i16 = llvm::Type::getInt16Ty(c);
    auto i32 = llvm::Type::getInt32Ty(c);
    auto i64 = llvm::Type::getInt64Ty(c);
    auto ptr = llvm::PointerType::getUnqual(c);

    auto make = [&](bridge_ty ty, const char* name, std::initializer_list<llvm::Type*> body) {
        _types[+ty] = llvm::StructType::create(c, body, name);
    };

    make(bridge_ty::rt_obj, "rt_obj",
        { i8 }
    );
    auto obj = _types[+bridge_ty::rt_obj];

    make(bridge_ty::rt_string, "rt_string",
        { obj, i32 }
    );
    make(bridge_ty::rt_arr, "rt_arr",
        { obj, i32, ptr }
    );
    make(bridge_ty::rt_arr_store, "rt_arr_store",
        { obj, i8, i32 }
    );
    make(bridge_ty::rt_closure, "rt_closure",
        { obj, i8, i8, ptr, ptr }
    );
    make(bridge_ty::rt_inst, "rt_inst",
        { obj, ptr }
    );

    // compiler-only: rt_closure padded out so an array of them keeps every element 16 byte aligned
    make(bridge_ty::rt_closure_aligned, "rt_closure_aligned",
        { _types[+bridge_ty::rt_closure], i64 }
    );

    // object::comp_class. The trailing i64 is the tail padding alignas(16) adds
    make(bridge_ty::comp_class, "comp_class",
        { i16, i16, i32, i32, ptr, ptr, ptr, i64 }
    );
}

uint64_t runtime_bridge::field_off(bridge_ty ty, unsigned idx) const {
    return _DL.getStructLayout(_types[+ty])->getElementOffset(idx);
}

llvm::Align runtime_bridge::field_align(bridge_ty ty, unsigned idx) const {
    return llvm::commonAlignment(_DL.getABITypeAlign(_types[+ty]), field_off(ty, idx));
}

uint64_t runtime_bridge::trailing_off(bridge_ty ty) const {
    return _DL.getTypeAllocSize(_types[+ty]);
}

llvm::MDNode* runtime_bridge::fixed_slot(bridge_ty owner) const {
    std::optional<object::rt_type> tag;
    if (owner == rt_string_ref::layout) tag = rt_string_ref::tag;
    else if (owner == rt_arr_ref::layout) tag = rt_arr_ref::tag;
    else if (owner == rt_closure_ref::layout) tag = rt_closure_ref::tag;
    else if (owner == rt_inst_ref::layout) tag = rt_inst_ref::tag;
    if (!tag) return nullptr;
    auto masks = obj_type_masks(*tag);
    auto md = [&](uint64_t v) { return llvm::ConstantAsMetadata::get(_b.getInt64(v)); };
    return llvm::MDNode::get(ctx(), { md(std::get<0>(masks)), md(std::get<1>(masks)) });
}

llvm::Value* runtime_bridge::decoded_from(llvm::Value* ptr) {
    // decode_obj once inlined
    auto mask = llvm::dyn_cast<llvm::IntrinsicInst>(ptr->stripInBoundsConstantOffsets());
    if (!mask || mask->getIntrinsicID() != llvm::Intrinsic::ptrmask) return nullptr;
    auto bits = llvm::dyn_cast<llvm::ConstantInt>(mask->getArgOperand(1));
    if (!bits || bits->getZExtValue() != mask_addr) return nullptr;
    return mask->getArgOperand(0)->stripPointerCasts();
}

void runtime_bridge::verify_layouts() const {
    struct entry { bridge_ty ty; const char* name; size_t cpp_size; size_t cpp_align; };
    const entry entries[] = {
        { bridge_ty::rt_obj,       "rt_obj",       sizeof(object::rt_obj),       alignof(object::rt_obj) },
        { bridge_ty::rt_string,    "rt_string",    sizeof(object::rt_string),    alignof(object::rt_string) },
        { bridge_ty::rt_arr,       "rt_arr",       sizeof(object::rt_arr),       alignof(object::rt_arr) },
        { bridge_ty::rt_arr_store, "rt_arr_store", sizeof(object::rt_arr_store), alignof(object::rt_arr_store) },
        { bridge_ty::rt_closure,   "rt_closure",   sizeof(object::rt_closure),   alignof(object::rt_closure) },
        { bridge_ty::rt_closure_aligned, "rt_closure_aligned", sizeof(object::comp_class::method_slot), alignof(object::comp_class::method_slot) },
        { bridge_ty::rt_inst,      "rt_inst",      sizeof(object::rt_inst),      alignof(object::rt_inst) },
        { bridge_ty::comp_class,   "comp_class",   sizeof(object::comp_class),   alignof(object::comp_class) },
    };

    for (const auto& e : entries) {
        auto llvm_size = _DL.getTypeAllocSize(_types[+e.ty]);
        if (llvm_size != e.cpp_size)
            bridge_abort(fmt::format(
                "layout drift in {}: the mirror is {} bytes, C++ says {}. ", e.name, llvm_size, e.cpp_size
            ));
        // The mirror may be *less* strictly aligned than the C++ type (comp_class is alignas(16)
        // while LLVM only infers 8 from its members)
        auto llvm_align = _DL.getABITypeAlign(_types[+e.ty]).value();
        if (llvm_align <= e.cpp_align) continue;

        bridge_abort(fmt::format(
            "alignment drift in {}: the mirror wants {}, C++ only guarantees {}.", e.name, llvm_align, e.cpp_align
        ));
    }

    struct class_field { unsigned idx; const char* name; size_t cpp_off; };
    const class_field class_fields[] = {
        { 0, "method_arr_len",        offsetof(object::comp_class, method_arr_len) },
        { 1, "fields_arr_len",        offsetof(object::comp_class, fields_arr_len) },
        { 2, "class_hierarchy_start", offsetof(object::comp_class, class_hierarchy_start) },
        { 3, "class_hierarchy_end",   offsetof(object::comp_class, class_hierarchy_end) },
        { 4, "name",                  offsetof(object::comp_class, name) },
        { 5, "get_method",            offsetof(object::comp_class, get_method) },
        { 6, "get_field",             offsetof(object::comp_class, get_field) },
    };
    for (const auto& f : class_fields) {
        auto off = field_off(bridge_ty::comp_class, f.idx);
        if (off == f.cpp_off) continue;

        bridge_abort(fmt::format(
            "layout drift in comp_class::{}: the mirror puts it at {}, C++ at {}.", f.name, off, f.cpp_off
        ));
    }

    if (trailing_off(bridge_ty::comp_class) % 16 != 0) {
        bridge_abort(
            "comp_class does not end on a 16 byte boundary, so tagged method pointers would collide with the type tag"
        );
    }
    if (_DL.getTypeAllocSize(_types[+bridge_ty::rt_closure_aligned]) % 16 != 0) {
        bridge_abort(
            "rt_closure_aligned is not a multiple of 16 bytes, so method array elements would not all be 16 byte aligned"
        );
    }
}

llvm::Constant* runtime_bridge::const_header(object::rt_type type) const {
    return llvm::ConstantStruct::get(_types[+bridge_ty::rt_obj], { _b.getInt8(+type) });
}

// -------------------------------------------------------------------------------------------------
// Functions
// -------------------------------------------------------------------------------------------------

llvm::Function* runtime_bridge::fn(const std::string& name) const {
    auto f = _mod.getFunction(name);
    if (!f) bridge_abort(fmt::format("no runtime function named '{}'", name));
    return f;
}

llvm::CallInst* runtime_bridge::call(const std::string& name, llvm::ArrayRef<llvm::Value*> args,
    const llvm::Twine& val_name) const {
    return _b.CreateCall(fn(name), args, val_name);
}

llvm::Function* runtime_bridge::define_fn(
    const std::string& name, llvm::FunctionType* ty, llvm::GlobalValue::LinkageTypes linkage,
    const std::function<void(llvm::Function*)>& body
) {
    auto F = llvm::Function::Create(ty, linkage, name, _mod);
    _b.SetInsertPoint(llvm::BasicBlock::Create(ctx(), "entry", F));
    body(F);
    llvm::verifyFunction(*F);
    return F;
}

void runtime_bridge::declare_runtime_functions() {
    auto& c = ctx();
    auto val = esl_val_type();
    auto void_ty = llvm::Type::getVoidTy(c);
    auto i8 = llvm::Type::getInt8Ty(c);
    auto i32 = llvm::Type::getInt32Ty(c);
    auto i64 = llvm::Type::getInt64Ty(c);
    auto ptr = llvm::PointerType::getUnqual(c);

    // Anything returning a Value hands back a NaN boxed pointer
    auto boxed_ret = [](llvm::Function* f) {
        f->addRetAttr(llvm::Attribute::NonNull);
        f->addRetAttr(llvm::Attribute::NoUndef);
    };

    auto fresh_ret = [&](llvm::Function* f, uint64_t size) {
        llvm::AttrBuilder ab(c);
        ab.addAlignmentAttr(16);
        ab.addDereferenceableAttr(size);
        ab.addAttribute(llvm::Attribute::NoAlias);
        ab.addAttribute(llvm::Attribute::NonNull);
        ab.addAttribute(llvm::Attribute::NoUndef);
        f->addRetAttrs(ab);
    };

    // TODO: dllimport is only meaningful on windows
    auto declare = [&](
        const char* name, llvm::Type* ret, std::initializer_list<llvm::Type*> args,
        llvm::ArrayRef<llvm::Attribute::AttrKind> attrs = {}, bool is_var_arg = false
    ) {
        auto* f = llvm::Function::Create(
            llvm::FunctionType::get(ret, args, is_var_arg),
            llvm::Function::ExternalLinkage, name, _mod
        );
        f->setDLLStorageClass(llvm::GlobalValue::DLLImportStorageClass);
        add_attrs(f, attrs);
        return f;
    };

    auto err = declare("rt_error", void_ty, { ptr, i8, i64, i64, i64 }, {
        llvm::Attribute::NoReturn, llvm::Attribute::Cold,      llvm::Attribute::NoUnwind,
        llvm::Attribute::NoFree,   llvm::Attribute::NoRecurse, llvm::Attribute::MustProgress,
        llvm::Attribute::NoCallback
    });
    // Everything it needs beyond the format string is passed by value
    err->setMemoryEffects(llvm::MemoryEffects::argMemOnly(llvm::ModRefInfo::Ref));
    err->addParamAttr(0, llvm::Attribute::NonNull);
    err->addParamAttr(0, llvm::Attribute::ReadOnly);
    err->addParamAttr(0, no_capture(c));

    // From the C standard library
    declare("printf", i32, { ptr }, { llvm::Attribute::NoUnwind }, true);
    declare("exit", void_ty, { i32 },
        { llvm::Attribute::NoReturn, llvm::Attribute::NoUnwind, llvm::Attribute::Cold }
    );

    boxed_ret(declare("str_add", val, { val, val }, may_gc_fn));

    auto str_cmp = declare("str_cmp", val, { val, val }, total_fn);
    // Strings are immutable, so two compares of the same pair can be folded into one
    str_cmp->setMemoryEffects(llvm::MemoryEffects::argMemOnly(llvm::ModRefInfo::Ref));
    boxed_ret(str_cmp);

    // Invoked from safepoint_poll once the thread has been asked to stop. Cold so the taken branch
    // gets laid out out of line even if the llvm.expect metadata gets dropped along the way
    declare("safepoint", void_ty, {}, {
        llvm::Attribute::NoUnwind, llvm::Attribute::Cold, llvm::Attribute::WillReturn,
        llvm::Attribute::MustProgress
    });

    auto alloc_arr = declare("alloc_arr", val, { i32 }, may_gc_fn);
    alloc_arr->addParamAttr(0, llvm::Attribute::NoUndef);
    boxed_ret(alloc_arr);

    auto gc_init = declare("gc_init", ptr, { ptr }, { llvm::Attribute::NoUnwind });
    gc_init->addParamAttr(0, llvm::Attribute::NonNull);
    gc_init->addRetAttr(llvm::Attribute::NonNull);
    gc_init->addRetAttr(llvm::Attribute::NoUndef);

    declare("intern_str", void_ty, { val }, may_gc_fn);

    declare("gc_add_root", void_ty, { ptr }, may_gc_fn)
        ->addParamAttr(0, llvm::Attribute::NonNull);

    auto* mk_inst = declare("create_inst", ptr, { ptr, ptr }, may_gc_fn);
    mk_inst->addFnAttr(llvm::Attribute::NoRecurse);
    fresh_ret(mk_inst, sizeof(object::rt_inst));
    // The class is stored into the instance, so it is captured. The field template is only copied out of
    mk_inst->addParamAttr(0, llvm::Attribute::NonNull);
    mk_inst->addParamAttr(0, llvm::Attribute::ReadOnly);
    mk_inst->addParamAttr(1, llvm::Attribute::NonNull);
    mk_inst->addParamAttr(1, llvm::Attribute::ReadOnly);
    mk_inst->addParamAttr(1, no_capture(c));

    // fn ptr, arity, name, freevar count. The env comes back zeroed
    fresh_ret(declare("create_closure", ptr, { ptr, i8, ptr, i32 }, may_gc_fn), sizeof(object::rt_closure));

    // First arg is the field count, followed by that many {Value(string), Value} pairs
    boxed_ret(declare("create_hashmap", val, { i32 }, may_gc_fn, true));
    // Only probes the table and reads the value out with read_ref, it never allocates
    declare("hashmap_get", val, { ptr, ptr }, total_fn)->setOnlyReadsMemory();
    declare("hashmap_set", void_ty, { ptr, ptr, val }, may_gc_fn);

    // wrapper fn ptr, alloca holding the args, argc. No nocallback and no nosync: the wrapper is a
    // function from this module and this starts it running on another thread
    auto* new_thd = declare("create_new_thd", void_ty, { ptr, ptr, i64 }, { llvm::Attribute::NoUnwind });
    // The args are copied out rather than kept
    new_thd->addParamAttr(1, llvm::Attribute::ReadOnly);
    new_thd->addParamAttr(1, no_capture(c));

    // frame address, the tcb handle handed over by create_new_thd, the slots it copies the start args to
    declare("thd_init", void_ty, { ptr, ptr, ptr }, { llvm::Attribute::NoUnwind });
    declare("thd_destruct", void_ty, {}, { llvm::Attribute::NoUnwind });

    // Only reached once the write barrier's buffer is full
    declare("flush_wb", void_ty, {}, {
        llvm::Attribute::NoUnwind, llvm::Attribute::Cold, llvm::Attribute::WillReturn,
        llvm::Attribute::MustProgress
    });
    declare("end_program", void_ty, {}, { llvm::Attribute::NoUnwind });

    // Slow paths of gc_read_val/gc_read_ptr: (slot, what was in it), return the fixed reference.
    // Declared as only reading, although they CAS the fixed reference into the slot: that write
    // never changes which object the slot refers to, and a read that reuses the stale word just
    // heals again with the same result. Admitting it would make every later load of the slot
    // wait for this one, and stop CSE across barriers
    for (auto [name, ty] : { std::pair<const char*, llvm::Type*> { "gc_heal_val", val }, { "gc_heal_ptr", ptr } }) {
        auto heal = declare(name, ty, { ptr, ty }, total_fn);
        // Must match the call sites and the definitions in llvm-helper-exports.h
        heal->setCallingConv(llvm::CallingConv::PreserveAll);
        heal->addFnAttr(llvm::Attribute::Cold);
        heal->setMemoryEffects(llvm::MemoryEffects::inaccessibleMemOnly(llvm::ModRefInfo::Ref));
        heal->addParamAttr(0, llvm::Attribute::NonNull);
        heal->addParamAttr(0, no_capture(c));
    }

    _mod.getOrInsertGlobal("gc_flag", _b.getInt8Ty());
    _gc_flag = _mod.getNamedGlobal("gc_flag");
    _gc_flag->setLinkage(llvm::GlobalVariable::PrivateLinkage);
    _gc_flag->setInitializer(_b.getInt8(0));
    _gc_flag->setAlignment(llvm::Align::Of<uint64_t>());
}

// -------------------------------------------------------------------------------------------------
// IR level helpers
// -------------------------------------------------------------------------------------------------

void runtime_bridge::build_ir_helpers() {
    auto& c = ctx();
    auto val = esl_val_type();
    auto void_ty = llvm::Type::getVoidTy(c);
    auto i1 = llvm::Type::getInt1Ty(c);
    auto i8 = llvm::Type::getInt8Ty(c);
    auto i64 = llvm::Type::getInt64Ty(c);
    auto ptr = llvm::PointerType::getUnqual(c);
    const auto priv = llvm::Function::PrivateLinkage;

    // ESL val to int
    auto to_i64 = [&](llvm::Value* v) { return _b.CreatePtrToInt(v, _b.getInt64Ty()); };
    auto ft = [&](llvm::Type* ret, std::initializer_list<llvm::Type*> args) {
        return llvm::FunctionType::get(ret, args, false);
    };

    define_fn("encode_bool", ft(val, { i1 }), priv, [&](llvm::Function* f) {
        // tag_bool | x
        auto arg = _b.CreateZExt(f->getArg(0), _b.getInt64Ty());
        _b.CreateRet(_b.CreateIntToPtr(_b.CreateOr(_b.getInt64(tag_bool), arg), val));
    });
    define_fn("encode_null", ft(val, {}), priv, [&](llvm::Function*) {
        _b.CreateRet(_b.CreateIntToPtr(_b.getInt64(val_null), val));
    });
    define_fn("decode_bool", ft(i1, { val }), priv, [&](llvm::Function* f) {
        // Known to be either val_true or val_false, so a compare is enough
        _b.CreateRet(_b.CreateICmpEQ(to_i64(f->getArg(0)), _b.getInt64(val_true)));
    });
    define_fn("is_num", ft(i1, { val }), priv, [&](llvm::Function* f) {
        // (x & mask_qnan) != mask_qnan
        auto qnan = _b.getInt64(mask_qnan);
        _b.CreateRet(_b.CreateICmpNE(_b.CreateAnd(to_i64(f->getArg(0)), qnan), qnan));
    });
    define_fn("is_bool", ft(i1, { val }), priv, [&](llvm::Function* f) {
        // (x & mask_tag) == tag_bool, like is_bool. Every non-number has tag_bool's bits
        auto masked = _b.CreateAnd(to_i64(f->getArg(0)), _b.getInt64(mask_tag));
        _b.CreateRet(_b.CreateICmpEQ(masked, _b.getInt64(tag_bool)));
    });
    define_fn("is_null", ft(i1, { val }), priv, [&](llvm::Function* f) {
        _b.CreateRet(_b.CreateICmpEQ(to_i64(f->getArg(0)), _b.getInt64(val_null)));
    });
    define_fn("is_obj", ft(i1, { val }), priv, [&](llvm::Function* f) {
        // (x & mask_tag) == tag_obj
        auto masked = _b.CreateAnd(to_i64(f->getArg(0)), _b.getInt64(mask_tag));
        _b.CreateRet(_b.CreateICmpEQ(masked, _b.getInt64(tag_obj)));
    });
    define_fn("is_truthy", ft(i1, { val }), priv, [&](llvm::Function* f) {
        // !((is_bool(x) && !decode_bool(x)) || is_null(x))
        // x might not be a bool, but decoding it as one is just an icmp so that's fine
        auto arg = f->getArg(0);
        auto c1 = call("is_bool", arg);
        auto c2 = _b.CreateNot(call("decode_bool", arg));
        auto c3 = call("is_null", arg);
        _b.CreateRet(_b.CreateNot(_b.CreateOr(_b.CreateAnd(c1, c2), c3)));
    });
    // Encoding and decoding keep the pointer's provenance, so AA can still tell which object a decoded
    // pointer belongs to
    // Through ptrtoint/inttoptr every decoded pointer could alias any other
    define_fn("encode_obj", ft(val, { ptr, i64 }), priv, [&](llvm::Function* f) {
        // tag_obj | type | (Int64)x, as a GEP: the tag bits never overlap the pointer's
        auto tag = _b.CreateOr(_b.getInt64(tag_obj), f->getArg(1));
        _b.CreateRet(_b.CreateAddrSpaceCast(_b.CreateGEP(_b.getInt8Ty(), f->getArg(0), tag), val));
    });
    define_fn("decode_obj", ft(ptr, { val }), priv, [&](llvm::Function* f) {
        // (rt_obj*)(x & mask_addr)
        auto p = _b.CreateAddrSpaceCast(f->getArg(0), ptr);
        _b.CreateRet(_b.CreateIntrinsic(llvm::Intrinsic::ptrmask, { ptr, i64 }, { p, _b.getInt64(mask_addr) }));
    });
    define_fn("is_rt_type", ft(i1, { val, i8 }), priv, [&](llvm::Function* f) {
        // (x & (mask_tag | mask_rt_type)) == (tag_obj | expected_type)
        auto arg = to_i64(f->getArg(0));
        auto mask = _b.getInt64(mask_tag | mask_rt_type);
        auto res = _b.CreateAnd(arg, mask, "val.type");
        auto expected = _b.CreateOr(
            _b.getInt64(tag_obj), _b.CreateZExt(f->getArg(1), _b.getInt64Ty()), "expected"
        );
        _b.CreateRet(_b.CreateICmpEQ(res, expected, "is.obj"));
    });

    // Even though the inliner can figure out that these functions can be inlined and have no effects
    // not having attributes prevents earlier optimizations from getting the most out of their passes
    for (const char* name : { "encode_bool", "encode_null", "decode_bool", "is_num", "is_bool",
             "is_null", "is_obj", "is_truthy", "encode_obj", "decode_obj",
             "is_rt_type" }) {
        auto* helper = fn(name);
        add_attrs(helper, total_fn);
        // Since this is just arithmetic it can be speculatable
        helper->addFnAttr(llvm::Attribute::Speculatable);
        helper->addFnAttr(llvm::Attribute::AlwaysInline);
        helper->setMemoryEffects(llvm::MemoryEffects::none());
    }

    // Accesses to reference slots (see Runtime/ConcurrentGC/ref-slot.h). Every load and store
    // jitted code does of memory that can hold a reference to a managed object is a call to one
    // of these
    //   gc_read_val / gc_store_val  slot holds a Value: instance field, array element, captured variable, global
    //   gc_read_ptr / gc_store_ptr  slot holds a raw pointer to a managed object: an array's storage
    auto read_reg = [&](const char* reg, const llvm::Twine& name = "") {
        auto md = llvm::MetadataAsValue::get(c, llvm::MDNode::get(c, { llvm::MDString::get(c, reg) }));
        return _b.CreateIntrinsic(i64, llvm::Intrinsic::read_register, { md }, nullptr, name);
    };
    // Carries on when cond holds, otherwise runs exit, which has to end in a ret
    auto guard = [&](llvm::Value* cond, const char* label, auto exit, llvm::MDNode* weights = nullptr) {
        auto F = _b.GetInsertBlock()->getParent();
        auto out = llvm::BasicBlock::Create(c, label, F);
        auto rest = llvm::BasicBlock::Create(c, "", F);
        _b.CreateCondBr(cond, rest, out, weights);
        _b.SetInsertPoint(out);
        exit();
        _b.SetInsertPoint(rest);
    };
    // A Value below ref_floor is not a reference
    auto is_ref = [&](llvm::Value* bits) { return _b.CreateICmpSGE(bits, _b.getInt64(gc::ref_floor)); };

    // r14 holds the color a good reference carries
    auto define_read = [&](const char* name, llvm::Type* ty) {
        auto* read = define_fn(name, ft(ty, { ptr }), priv, [&](llvm::Function* F) {
            auto slot = F->getArg(0);
            auto loaded = _b.CreateAlignedLoad(ty, slot, ref_slot_align, "ref");
            loaded->setAtomic(ref_slot_ordering);
            auto bits = to_i64(loaded);
            // Anything but a reference comes back as loaded, after one compare
            if (ty == val) guard(is_ref(bits), "not.ref", [&] { _b.CreateRet(loaded); });
            auto uncolored = _b.CreateXor(bits, read_reg("r14", "good.color"));
            auto ok = _b.CreateIsNull(_b.CreateAnd(uncolored, gc::config::color_bit));
            guard(ok, "bad.color", [&] {
                auto c = call(ty == val ? "gc_heal_val" : "gc_heal_ptr", { slot, loaded });
                c->setCallingConv(llvm::CallingConv::PreserveAll);
                _b.CreateRet(c);
            }, llvm::MDBuilder(c).createLikelyBranchWeights());
            _b.CreateRet(_b.CreateIntToPtr(uncolored, ty));
        });
        add_attrs(read, total_fn);
        // Stays a call until the end of the pipeline (expand_gc_barriers), so GVN/LICM can merge
        // and move whole barriers. The result only depends on what's in the slot, not on r14,
        // and slot_read_aa tells AA it reads just the slot
        read->addFnAttr(llvm::Attribute::NoInline);
        read->addFnAttr(late_inline_attr);
        read->addFnAttr(slot_read_attr);
        read->setMemoryEffects(llvm::MemoryEffects::argMemOnly(llvm::ModRefInfo::Ref));
        read->addParamAttr(0, llvm::Attribute::NonNull);
        read->addParamAttr(0, no_capture(c));
        read->addParamAttr(0, llvm::Attribute::ReadOnly);
    };

    auto define_store = [&](const char* name, llvm::Type* ty) {
        auto* access = define_fn(name, ft(void_ty, { ptr, ty }), priv, [&](llvm::Function* F) {
            auto store = [&](llvm::Value* v) {
                _b.CreateAlignedStore(v, F->getArg(0), ref_slot_align)->setAtomic(ref_slot_ordering);
                _b.CreateRetVoid();
            };
            auto bits = to_i64(F->getArg(1));
            // A branch, not a select, so the stored value doesn't wait on the check. The
            // weights keep simplifycfg from sinking the two stores into one select
            auto rare = llvm::MDBuilder(c).createBranchWeights(1, 1000);
            if (ty == val) guard(is_ref(bits), "not.ref", [&] { store(bits); }, rare);
            store(_b.CreateOr(bits, read_reg("r14", "good.color")));
        });
        add_attrs(access, total_fn);
        access->addFnAttr(llvm::Attribute::AlwaysInline);
        access->setMemoryEffects(
            llvm::MemoryEffects::argMemOnly(llvm::ModRefInfo::Mod) |
            llvm::MemoryEffects::inaccessibleMemOnly(llvm::ModRefInfo::Ref)
        );
        // Only the slot: storing the value is what captures it
        access->addParamAttr(0, llvm::Attribute::NonNull);
        access->addParamAttr(0, no_capture(c));
        access->addParamAttr(0, llvm::Attribute::WriteOnly);
    };

    define_read("gc_read_val", val);
    define_read("gc_read_ptr", ptr);
    define_store("gc_store_val", val);
    define_store("gc_store_ptr", ptr);

    // Memory effects stay unknown on purpose: a safepoint is where the collector gets to move
    // objects and rewrite the heap slots pointing at them, so no heap load survives across one
    auto* poll = define_fn("safepoint_poll", ft(void_ty, {}), llvm::Function::ExternalLinkage,
        [&](llvm::Function* F) {
            auto run_gcbb = llvm::BasicBlock::Create(c, "runGC", F);
            auto merge_bb = llvm::BasicBlock::Create(c, "merge", F);

            auto tcb = _b.CreateIntToPtr(read_reg("r15"), ptr);

            auto gep = _b.CreateConstInBoundsGEP1_64(i8, tcb, tcb_state_off, "tcb.state");
            // TODO: can we have some static check that the offset is 8?
            // its much better for the cpu to assume 8 byte alignment for atomic loads
            auto load = _b.CreateAlignedLoad(i8, gep, llvm::Align(8), "thd.state");
            load->setAtomic(llvm::AtomicOrdering::Monotonic);

            // A thread in RUNNING(=0) only leaves it involuntarily, so any nonzero state means stop
            auto cond = _b.CreateICmpNE(load, _b.getInt8(0));
            cond = _b.CreateIntrinsic(
                _b.getInt1Ty(), llvm::Intrinsic::expect, { cond, _b.getInt1(false) }
            );
            _b.CreateCondBr(cond, run_gcbb, merge_bb);

            _b.SetInsertPoint(run_gcbb);
            call("safepoint", {});
            _b.CreateRetVoid();

            _b.SetInsertPoint(merge_bb);
            _b.CreateRetVoid();
        });
    poll->addFnAttr(llvm::Attribute::NoUnwind);
    // Calls to it only appear after O3 (place_safepoints in optimizer.cpp)
    poll->addFnAttr(late_inline_attr);

    auto* is_inst_of = define_fn("is_inst_of_class",
        ft(i1, { val, llvm::Type::getInt32Ty(c), llvm::Type::getInt32Ty(c) }),
        priv, [&](llvm::Function* F) {
            auto inst_val = F->getArg(0);
            auto subclass_idx_start = F->getArg(1);
            auto subclass_idx_end = F->getArg(2);

            llvm::Value* cond1 = call(
                "is_rt_type", { inst_val, _b.getInt8(+object::rt_type::INSTANCE) }
            );

            auto check_type_bb = llvm::BasicBlock::Create(c, "checkClassType", F);
            auto not_obj_bb = llvm::BasicBlock::Create(c, "notObj", F);
            cond1 = _b.CreateIntrinsic(
                _b.getInt1Ty(), llvm::Intrinsic::expect, { cond1, _b.getInt1(true) });
            _b.CreateCondBr(cond1, check_type_bb, not_obj_bb);

            _b.SetInsertPoint(check_type_bb);
            auto klass = inst(inst_val).klass();

            _b.CreateRet(_b.CreateAnd(
                _b.CreateICmpUGE(klass.hierarchy_start().load(), subclass_idx_start),
                _b.CreateICmpULE(klass.hierarchy_end().load(), subclass_idx_end)
            ));

            _b.SetInsertPoint(not_obj_bb);
            _b.CreateRet(_b.getInt1(false));
        });
    add_attrs(is_inst_of, total_fn);
    // Reads the instance's class pointer and that class' hierarchy range, neither of which is ever
    // written after the object is built, so `x is Animal` can be hoisted out of a loop
    is_inst_of->setMemoryEffects(llvm::MemoryEffects::readOnly());

    auto* write_barrier = define_fn("gc_write_barrier", ft(void_ty, { val }), priv, [&](llvm::Function* F) {
        auto flag = _b.CreateAlignedLoad(i8, _gc_flag, llvm::Align(8));
        flag->setAtomic(llvm::AtomicOrdering::Acquire);
        auto flag_set = _b.CreateICmpNE(flag, _b.getInt8(0));
        auto is_obj_v = call("is_obj", F->getArg(0));

        auto inactive_wb = llvm::BasicBlock::Create(c, "inactive", F);
        auto active_wb = llvm::BasicBlock::Create(c, "active", F);

        auto cond = _b.CreateAnd(flag_set, is_obj_v);
        cond = _b.CreateIntrinsic(_b.getInt1Ty(), llvm::Intrinsic::expect, { cond, _b.getInt1(false) });
        _b.CreateCondBr(cond, active_wb, inactive_wb);

        _b.SetInsertPoint(inactive_wb);
        _b.CreateRetVoid();

        _b.SetInsertPoint(active_wb);

        auto tcb = _b.CreateIntToPtr(read_reg("r15"), ptr);

        auto buf_slot = _b.CreateConstInBoundsGEP1_64(i8, tcb, tcb_wbbuf_off, "tcb.wbbuf");
        auto buf = _b.CreateAlignedLoad(ptr, buf_slot, llvm::Align(8), "wbbuf");

        auto cnt_ptr = _b.CreateConstInBoundsGEP1_64(i8, buf, markbuf_cnt_off, "wbbuf.cnt");
        auto cnt = _b.CreateAlignedLoad(i64, cnt_ptr, llvm::Align(8));
        auto data_ptr = _b.CreateConstInBoundsGEP1_64(i8, buf, markbuf_data_off, "wbbuf.data");
        auto slot = _b.CreateInBoundsGEP(ptr, data_ptr, cnt);

        // mark_buf::push, `_data[_cnt++] = value`. Must push the same way as gc::write_barrier,
        // the full check only fires on an exact match
        _b.CreateAlignedStore(call("decode_obj", { F->getArg(0) }), slot, llvm::Align(8));
        auto next = _b.CreateAdd(cnt, _b.getInt64(1));
        _b.CreateAlignedStore(next, cnt_ptr, llvm::Align(8));

        auto full = _b.CreateICmpEQ(next, _b.getInt64(markbuf_capacity));
        full = _b.CreateIntrinsic(_b.getInt1Ty(), llvm::Intrinsic::expect, { full, _b.getInt1(false) });

        auto full_buf = llvm::BasicBlock::Create(c, "full_buf", F);
        auto partial_buf = llvm::BasicBlock::Create(c, "partial_buf", F);
        _b.CreateCondBr(full, full_buf, partial_buf);

        _b.SetInsertPoint(partial_buf);
        _b.CreateRetVoid();

        _b.SetInsertPoint(full_buf);
        call("flush_wb", {});
        _b.CreateRetVoid();
    });
    write_barrier->addFnAttr(llvm::Attribute::NoUnwind);
    write_barrier->addFnAttr(llvm::Attribute::NoInline);
    write_barrier->addFnAttr(late_inline_attr);
    write_barrier->addFnAttr(llvm::Attribute::WillReturn);
    write_barrier->addFnAttr(llvm::Attribute::NoCallback);
    write_barrier->setMemoryEffects(llvm::MemoryEffects::inaccessibleMemOnly());

    auto* arr_barrier = define_fn("arr_write_barrier", ft(void_ty, { ptr, val }), priv, [&](llvm::Function* F) {
        auto is_obj_v = call("is_obj", F->getArg(1));

        auto is_obj_bb = llvm::BasicBlock::Create(c, "is.obj");
        auto no_obj_bb = llvm::BasicBlock::Create(c, "no.obj", F);
        _b.CreateCondBr(is_obj_v, is_obj_bb, no_obj_bb);

        _b.SetInsertPoint(no_obj_bb);
        _b.CreateRetVoid();
        F->insert(F->end(), is_obj_bb);
        _b.SetInsertPoint(is_obj_bb);

        auto storage = rt_arr_ref::from_raw(*this, F->getArg(0)).storage();
        storage.set_has_obj();
        call("gc_write_barrier", { F->getArg(1) });
        _b.CreateRetVoid();
    });
    arr_barrier->addFnAttr(llvm::Attribute::NoUnwind);
    arr_barrier->addParamAttr(0, llvm::Attribute::NonNull);
}

// -------------------------------------------------------------------------------------------------
// Handle factories
// -------------------------------------------------------------------------------------------------
// TODO: can we remove the const cast somehow? its very ugly
rt_string_ref runtime_bridge::str(llvm::Value* val) const {
    return rt_string_ref::from_raw(const_cast<runtime_bridge&>(*this), call("decode_obj", val, "str.ptr"));
}
rt_arr_ref runtime_bridge::arr(llvm::Value* val) const {
    return rt_arr_ref::from_raw(const_cast<runtime_bridge&>(*this), call("decode_obj", val, "arr.ptr"));
}
rt_closure_ref runtime_bridge::closure(llvm::Value* val) const {
    return rt_closure_ref::from_raw(const_cast<runtime_bridge&>(*this), call("decode_obj", val, "closure.ptr"));
}
rt_inst_ref runtime_bridge::inst(llvm::Value* val) const {
    return rt_inst_ref::from_raw(const_cast<runtime_bridge&>(*this), call("decode_obj", val, "inst.ptr"));
}
comp_class_ref runtime_bridge::klass(llvm::Value* raw_ptr) const {
    return comp_class_ref::from_raw(const_cast<runtime_bridge&>(*this), raw_ptr);
}
rt_arr_store_ref runtime_bridge::arr_store(llvm::Value* raw_ptr) const {
    return rt_arr_store_ref::from_raw(const_cast<runtime_bridge&>(*this), raw_ptr);
}

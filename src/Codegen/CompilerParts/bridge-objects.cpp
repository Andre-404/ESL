#include "bridge-objects.h"
#include "runtime-bridge.h"
#include "../../Runtime/value.h"

// ---------------------------------------------------------------------------------------------
// field_ref
// ---------------------------------------------------------------------------------------------

field_ref::field_ref(runtime_bridge& br, llvm::Type* ty, llvm::Value* ptr, llvm::Align align,
    const char* name, slot_kind kind, llvm::MDNode* fixed)
    : _br(&br), _ty(ty), _ptr(ptr), _align(align), _name(name), _kind(kind), _fixed(fixed) {
    assert((kind == slot_kind::plain || align >= runtime_bridge::ref_slot_align)
           && "a reference slot is pointer aligned");
}

llvm::Value* field_ref::load() const {
    switch (_kind) {
        case slot_kind::plain: return _br->b().CreateAlignedLoad(_ty, _ptr, _align, _name);
        case slot_kind::val:   return read("gc_read_val");
        case slot_kind::ptr:   return read("gc_read_ptr");
        case slot_kind::non_ref_val: {
            auto ld = _br->b().CreateAlignedLoad(_ty, _ptr, _align, _name);
            ld->setAtomic(runtime_bridge::ref_slot_ordering);
            return ld;
        }
    }
    __builtin_unreachable();
}
llvm::CallInst* field_ref::read(const char* helper) const {
    auto call = _br->call(helper, { _ptr }, _name);
    if (_fixed) call->setMetadata(runtime_bridge::fixed_slot_md, _fixed);
    return call;
}
llvm::Instruction* field_ref::store(llvm::Value* val) const {
    switch (_kind) {
        case slot_kind::plain: return _br->b().CreateAlignedStore(val, _ptr, _align);
        case slot_kind::val:   return _br->call("gc_store_val", { _ptr, val });
        case slot_kind::ptr:   return _br->call("gc_store_ptr", { _ptr, val });
        case slot_kind::non_ref_val: {
            auto st = _br->b().CreateAlignedStore(val, _ptr, _align);
            st->setAtomic(runtime_bridge::ref_slot_ordering);
            return st;
        }
    }
    __builtin_unreachable();
}
llvm::LoadInst* field_ref::load(llvm::AtomicOrdering ordering) const {
    assert(_kind == slot_kind::plain && "the ordering of a reference slot access is its helper's call");
    auto ld = _br->b().CreateAlignedLoad(_ty, _ptr, _align, _name);
    ld->setAtomic(ordering);
    return ld;
}
llvm::StoreInst* field_ref::store(llvm::Value* val, llvm::AtomicOrdering ordering) const {
    assert(_kind == slot_kind::plain && "the ordering of a reference slot access is its helper's call");
    auto st = _br->b().CreateAlignedStore(val, _ptr, _align);
    st->setAtomic(ordering);
    return st;
}

// ---------------------------------------------------------------------------------------------
// rt_ref
// ---------------------------------------------------------------------------------------------

llvm::IRBuilder<>& rt_ref::b() const { return _br->b(); }

field_ref rt_ref::at(bridge_ty ty, unsigned idx, const char* name, slot_kind kind) const {
    auto st = _br->sty(ty);
    auto field_ty = st->getElementType(idx);
    auto ptr = b().CreateStructGEP(st, _ptr, idx, name);
    return { *_br, field_ty, ptr, _br->field_align(ty, idx), name, kind,
             kind == slot_kind::plain ? nullptr : _br->fixed_slot(ty) };
}

field_ref rt_ref::trailing(bridge_ty ty, llvm::Type* elem, llvm::Value* idx, const char* name,
    slot_kind kind) const {
    // The flexible array member starts at the end of the struct proper. Getting there with a byte
    // offset rather than `GEP <ty>, p, 1` keeps it correct even if the struct grows tail padding.
    auto base = b().CreateConstInBoundsGEP1_64(b().getInt8Ty(), _ptr, _br->trailing_off(ty));
    auto ptr = b().CreateInBoundsGEP(elem, base, idx, name);
    auto align = _br->dl().getABITypeAlign(elem);
    return { *_br, elem, ptr, align, name, kind };
}

// ---------------------------------------------------------------------------------------------
// gc_obj_ref
// ---------------------------------------------------------------------------------------------

field_ref gc_obj_ref::type_id() const { return at(bridge_ty::rt_obj, 0, "obj.type"); }

llvm::Value* gc_obj_ref::encode(object::rt_type tag) const {
    return br().call("encode_obj", { ptr(), b().getInt64(+tag) }, "encoded.obj");
}

std::tuple<uint64_t, uint64_t, bool> obj_type_masks(object::rt_type tag) {
    return { tag_obj | +tag, mask_tag | mask_rt_type, false };
}

// ---------------------------------------------------------------------------------------------
// rt_string_ref
// ---------------------------------------------------------------------------------------------

field_ref rt_string_ref::sz() const { return at(layout, 1, "str.size"); }

llvm::Value* rt_string_ref::str() const {
    return b().CreateConstInBoundsGEP1_64(
        b().getInt8Ty(), ptr(), br().trailing_off(layout), "str.chars"
    );
}

llvm::Constant* rt_string_ref::const_build(runtime_bridge& br, const std::string& str) {
    auto obj = llvm::ConstantStruct::get(br.sty(layout), {
        br.const_header(tag),
        br.b().getInt32(str.size())
    });
    // String is stored directly after the header
    return llvm::ConstantStruct::getAnon(
        { obj, llvm::ConstantDataArray::getString(br.ctx(), str) }
    );
}

// ---------------------------------------------------------------------------------------------
// rt_arr_ref / rt_arr_store_ref
// ---------------------------------------------------------------------------------------------

field_ref rt_arr_ref::size() const { return at(layout, 1, "arr.size"); }
field_ref rt_arr_ref::storage_ref() const { return at(layout, 2, "arr.storage", slot_kind::ptr); }

rt_arr_store_ref rt_arr_ref::storage() const {
    return rt_arr_store_ref::from_raw(br(), storage_ref().load());
}

field_ref rt_arr_store_ref::contains_obj() const { return at(layout, 1, "store.contains.obj"); }
field_ref rt_arr_store_ref::capacity() const { return at(layout, 2, "store.capacity"); }

llvm::Value* rt_arr_store_ref::data_ptr() const {
    return b().CreateConstInBoundsGEP1_64(
        b().getInt8Ty(), ptr(), br().trailing_off(layout), "store.data"
    );
}
field_ref rt_arr_store_ref::data(llvm::Value* idx, slot_kind kind) const {
    return trailing(layout, br().esl_val_type(), idx, "arr.elem", kind);
}
field_ref rt_arr_store_ref::data(unsigned idx, slot_kind kind) const {
    return data(b().getInt32(idx), kind);
}

void rt_arr_store_ref::set_has_obj() const {
    // Release pairs with the acquire in rt_arr_store::has_obj, which is what the GC reads
    // before deciding whether the elements are worth tracing.
    contains_obj().store(b().getInt8(1), llvm::AtomicOrdering::Release);
}

// ---------------------------------------------------------------------------------------------
// rt_closure_ref
// ---------------------------------------------------------------------------------------------

field_ref rt_closure_ref::arity() const { return at(layout, 1, "closure.arity"); }
field_ref rt_closure_ref::env_cnt() const { return at(layout, 2, "closure.env.cnt"); }
field_ref rt_closure_ref::func() const { return at(layout, 3, "closure.fn"); }
field_ref rt_closure_ref::name() const { return at(layout, 4, "closure.name"); }

field_ref rt_closure_ref::env(llvm::Value* idx) const {
    return trailing(layout, br().esl_val_type(), idx, "closure.capvar", slot_kind::val);
}
field_ref rt_closure_ref::env(unsigned idx) const { return env(b().getInt32(idx)); }

llvm::Constant* rt_closure_ref::const_build(
    runtime_bridge& br, uint8_t arity, uint8_t env_cnt, llvm::Constant* fn, llvm::Constant* name
) {
    return llvm::ConstantStruct::get(br.sty(layout), {
        br.const_header(tag),
        br.b().getInt8(arity),
        br.b().getInt8(env_cnt),
        fn,
        name
    });
}

llvm::Constant* rt_closure_ref::const_build_aligned(
    runtime_bridge& br, uint8_t arity, uint8_t env_cnt, llvm::Constant* fn, llvm::Constant* name
) {
    return llvm::ConstantStruct::get(br.sty(bridge_ty::rt_closure_aligned),
        { const_build(br, arity, env_cnt, fn, name), br.b().getInt64(0) }
    );
}

// ---------------------------------------------------------------------------------------------
// rt_inst_ref
// ---------------------------------------------------------------------------------------------

field_ref rt_inst_ref::klass_ref() const { return at(layout, 1, "inst.class"); }

comp_class_ref rt_inst_ref::klass() const {
    return comp_class_ref::from_raw(br(), klass_ref().load());
}

field_ref rt_inst_ref::fields(llvm::Value* idx, slot_kind kind) const {
    return trailing(layout, br().esl_val_type(), idx, "inst.field", kind);
}
field_ref rt_inst_ref::fields(unsigned idx, slot_kind kind) const { return fields(b().getInt32(idx), kind); }

// ---------------------------------------------------------------------------------------------
// comp_class_ref
// ---------------------------------------------------------------------------------------------

field_ref comp_class_ref::method_arr_len() const { return at(layout, 0, "class.method.len"); }
field_ref comp_class_ref::fields_arr_len() const { return at(layout, 1, "class.field.len"); }
field_ref comp_class_ref::hierarchy_start() const { return at(layout, 2, "class.hierarchy.start"); }
field_ref comp_class_ref::hierarchy_end() const { return at(layout, 3, "class.hierarchy.end"); }
field_ref comp_class_ref::name() const { return at(layout, 4, "class.name"); }
field_ref comp_class_ref::get_method_fn() const { return at(layout, 5, "class.get.method"); }
field_ref comp_class_ref::get_field_fn() const { return at(layout, 6, "class.get.field"); }

rt_closure_ref comp_class_ref::method(llvm::Value* idx) const {
    // Methods are stored inline behind the class, so the pointer to a slot *is* the closure.
    // This is why comp_class must stay 16 byte aligned: these get tagged as objects.
    auto slot = trailing(layout, br().sty(bridge_ty::rt_closure_aligned), idx, "class.method");
    return rt_closure_ref::from_raw(br(), slot.ptr());
}

llvm::FunctionType* comp_class_ref::lookup_fn_ty(runtime_bridge& br) {
    return llvm::FunctionType::get(br.b().getInt32Ty(), { br.esl_val_type() }, false);
}

// The callee is always a create_str_to_idx_func lookup, a pure chain of selects, but called through a
// pointer LLVM can't see that. Without this every dynamic field access looks like it writes memory
static llvm::CallInst* pure_lookup(llvm::CallInst* call) {
    call->setDoesNotAccessMemory();
    call->setDoesNotThrow();
    call->addFnAttr(llvm::Attribute::WillReturn);
    return call;
}
llvm::Value* comp_class_ref::lookup_field(llvm::Constant* field_name) const {
    return pure_lookup(b().CreateCall(lookup_fn_ty(br()), get_field_fn().load(), field_name, "field.idx"));
}
llvm::Value* comp_class_ref::lookup_method(llvm::Constant* field_name) const {
    return pure_lookup(b().CreateCall(lookup_fn_ty(br()), get_method_fn().load(), field_name, "method.idx"));
}

llvm::Constant* comp_class_ref::const_build(
    runtime_bridge& br, uint16_t method_len, uint16_t field_len,
    uint32_t hierarchy_start, uint32_t hierarchy_end, llvm::Constant* name,
    llvm::Constant* get_method, llvm::Constant* get_field, llvm::ArrayRef<llvm::Constant*> methods
) {
    auto& b = br.b();
    llvm::Constant* klass = llvm::ConstantStruct::get(br.sty(layout), {
        b.getInt16(method_len), b.getInt16(field_len),
        b.getInt32(hierarchy_start), b.getInt32(hierarchy_end),
        name, get_method, get_field,
        b.getInt64(0)  // tail padding, so sizeof matches alignas(16) comp_class
    });
    // Always wrapped, even with no methods: callers reach the array as element 1 of the result,
    // and a zero length array keeps that index valid.
    auto method_arr = llvm::ConstantArray::get(
        llvm::ArrayType::get(br.sty(bridge_ty::rt_closure_aligned), methods.size()), methods
    );
    return llvm::ConstantStruct::getAnon({ klass, method_arr });
}

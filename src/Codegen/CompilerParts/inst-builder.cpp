#include "inst-builder.h"
#include "ir-utils.h"
#include "../../Runtime/value.h"
#include "../../TypedAST/type-rules.h"

// create_inst memcpys this over the fresh instance's field array, so every field starts nulled and
// instantiation doesn't have to write them one by one.
// TODO: memoize this so that we don0t create unnecessary copies of arrays of same length
llvm::GlobalVariable* inst_builder::create_field_template(int field_n) const {
    vector<llvm::Constant*> fields(field_n);
    std::ranges::fill(fields, _tyhelp.const_cast_to_esl_val(_b.getInt64(val_null)));
    auto field_arr = llvm::ConstantArray::get(
        llvm::ArrayType::get(_tyhelp.get_esl_val_type(), field_n), fields
    );
    return _ct.store_const_obj(field_arr);
}

// Slot of the member if it's the same in all classes the instance can have, otherwise empty.
// members is &class_type::fields or &class_type::methods
template<class Members>
static std::optional<uint32_t> common_slot(const types::type& instance, const std::string& name, Members members) {
    std::optional<uint32_t> slot;
    for (auto klass : types::classes(instance)) {
        auto member = (klass->*members).find(name);
        if (member == (klass->*members).end() || slot.value_or(member->second.slot) != member->second.slot) return {};
        slot = member->second.slot;
    }
    return slot;
}

rt_inst_ref inst_builder::decode(llvm::Value* inst, const types::type& type) const {
    return type.subset_of(types::INSTANCE) ? _bridge.inst(inst) : _rt.checked_inst("Expected an instance, got '{}'.", inst);
}

llvm::Value* inst_builder::method_at(rt_inst_ref inst, uint32_t slot, const types::type& methods) const {
    if (auto method = types::single_function(methods)) return _tyhelp.method_closure(*method);
    return inst.klass().method(_b.getInt32(slot)).to_val();
}

llvm::Value* inst_builder::inst_get(llvm::Value* possible_inst, const types::type& type, const std::string& field) const {
    auto inst = decode(possible_inst, type);
    auto member = types::member_type(type, field);
    if (auto slot = common_slot(type, field, &types::class_type::fields)) return inst.fields(*slot, value_slot(member)).load();
    if (auto slot = common_slot(type, field, &types::class_type::methods)) return method_at(inst, *slot, member);

    auto klass = inst.klass();
    auto [field_idx, method_idx] = inst_get_unopt_idx(klass, field);

    auto F = _b.GetInsertBlock()->getParent();

    auto error_bb = llvm::BasicBlock::Create(_b.getContext(), "error", F);
    auto field_bb = llvm::BasicBlock::Create(_b.getContext(), "fields", F);
    auto method_bb = llvm::BasicBlock::Create(_b.getContext(), "methods", F);
    auto merge_bb = llvm::BasicBlock::Create(_b.getContext(), "merge", F);

    _rt.create_weighted_switch(inst_get_idx_type(field_idx, method_idx), {
        { 0, error_bb, 0 }, { 1, field_bb, 1 << 31 }, { 2, method_bb, 1 << 31 }
    });

    _b.SetInsertPoint(field_bb);
    auto loaded_field = inst.fields(field_idx).load();
    _b.CreateBr(merge_bb);

    _b.SetInsertPoint(method_bb);
    // The slot address is the closure, so it just needs tagging
    auto method = klass.method(method_idx).to_val();
    _b.CreateBr(merge_bb);

    _b.SetInsertPoint(error_bb);
    _rt.create_inst_no_field("Instance of type '{}' doesn't contain field or method '{}'", field, possible_inst);
    _b.CreateUnreachable();

    _b.SetInsertPoint(merge_bb);
    auto phi = _b.CreatePHI(_tyhelp.get_esl_val_type(), 2);
    phi->addIncoming(loaded_field, field_bb);
    phi->addIncoming(method, method_bb);
    return phi;
}

// first el: field index, second el: method index
// Atleast one of these 2 is guaranteed to be -1 since methods and fields can't share names
std::pair<llvm::Value*, llvm::Value*> inst_builder::inst_get_unopt_idx(comp_class_ref klass, const std::string& field) const {
    auto field_const = _ct.create_esl_string(field);
    return { klass.lookup_field(field_const), klass.lookup_method(field_const) };
}

llvm::Value* inst_builder::inst_get_idx_type(llvm::Value* field_idx, llvm::Value* method_idx) const {
    auto cmp1 = _b.CreateAnd(field_idx, _b.getInt32(1u << 31u));
    auto cmp2 = _b.CreateAnd(method_idx, _b.getInt32(1u << 30u));
    auto dest = _b.CreateOr(cmp1, cmp2);
    return _b.CreateTrunc(_b.CreateLShr(dest, 30, "res"), _b.getInt8Ty());
}

llvm::Value* inst_builder::inst_field_ptr(llvm::Value* possible_inst, const types::type& type, const std::string& field) const {
    auto inst = decode(possible_inst, type);
    if (auto slot = common_slot(type, field, &types::class_type::fields)) return inst.fields(*slot).ptr();

    auto field_idx = inst.klass().lookup_field(_ct.create_esl_string(field));

    create_if(_b, _b.CreateICmpEQ(field_idx, _b.getInt32(-1)),
        [&]() {
            _rt.create_inst_no_field("Instance of type '{}' doesn't contain field or method '{}'", field, possible_inst);
            _b.CreateUnreachable();
        },
        []() {}
    );
    return inst.fields(field_idx).ptr();
}

// cb gets the arguments that go in front of the ones from the call
llvm::Value* inst_builder::invoke(
    llvm::Value* possible_inst, const types::type& type, const std::string& field_name, uint8_t argc, const callback& cb
) const {
    auto inst = decode(possible_inst, type);
    auto member = types::member_type(type, field_name);
    if (auto slot = common_slot(type, field_name, &types::class_type::fields)) {
        std::array<llvm::Value*, 1> closure = { inst.fields(*slot).load() };
        return cb(_rt.create_fun_call(closure[0], member, argc), closure);
    }
    if (auto slot = common_slot(type, field_name, &types::class_type::methods)) {
        std::array<llvm::Value*, 2> prepend = { method_at(inst, *slot, member), possible_inst };
        // The class is known, so `this` needs no check
        if (auto method = types::single_function(member); method && method->params.size() == argc + 1)
            return cb(_tyhelp.function(*method), prepend);
        return cb(_rt.create_fun_call(prepend[0], member, argc + 1), prepend);
    }

    auto klass = inst.klass();
    auto [field_idx, method_idx] = inst_get_unopt_idx(klass, field_name);

    auto F = _b.GetInsertBlock()->getParent();

    auto error_bb = llvm::BasicBlock::Create(_b.getContext(), "error");
    auto field_bb = llvm::BasicBlock::Create(_b.getContext(), "fields");
    auto method_bb = llvm::BasicBlock::Create(_b.getContext(), "methods");
    auto merge_bb = llvm::BasicBlock::Create(_b.getContext(), "merge");

    _rt.create_weighted_switch(inst_get_idx_type(field_idx, method_idx),
        { { 0, error_bb, 0 }, { 1, field_bb, 1 << 31 }, { 2, method_bb, 1 << 31 } }
    );

    F->insert(F->end(), field_bb);
    _b.SetInsertPoint(field_bb);
    auto field = inst.fields(field_idx).load();
    std::array<llvm::Value*, 1> prepend = { field };
    auto callres1 = cb(_rt.create_fun_call(field, types::ANY, argc), prepend);
    field_bb = _b.GetInsertBlock();
    _b.CreateBr(merge_bb);

    F->insert(F->end(), method_bb);
    _b.SetInsertPoint(method_bb);
    // The slot address is the closure, so it just needs tagging
    auto method = klass.method(method_idx).to_val();
    std::array<llvm::Value*, 2> prepend2 = { method, possible_inst };
    // 'this' is prepended too, and a method's recorded arity counts it, so it's one more than the
    // number of arguments written at the call site
    auto callres2 = cb(_rt.create_fun_call(method, types::FUNCTION, argc + 1), prepend2);

    method_bb = _b.GetInsertBlock();
    _b.CreateBr(merge_bb);

    F->insert(F->end(), error_bb);
    _b.SetInsertPoint(error_bb);
    _rt.create_inst_no_field("Instance of type '{}' doesn't contain field or method '{}'", field_name, possible_inst);
    _b.CreateUnreachable();

    F->insert(F->end(), merge_bb);
    _b.SetInsertPoint(merge_bb);
    auto phi = _b.CreatePHI(callres1->getType(), 2);
    phi->addIncoming(callres1, field_bb);
    phi->addIncoming(callres2, method_bb);
    return phi;
}

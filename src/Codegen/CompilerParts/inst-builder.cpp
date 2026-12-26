#include "inst-builder.h"
#include "IRUtils.h"
#include "../../Runtime/value.h"
#include "../../TypedAST/type-rules.h"


// create_inst memcpys this over the fresh instance's field array, so every field starts nulled and
// instantiation doesn't have to write them one by one.
// TODO: memoize this so that we don0t create unnecessary copies of arrays of same length
llvm::GlobalVariable* InstBuilder::createFieldTemplate(int fieldN) const {
    vector<llvm::Constant*> fields(fieldN);
    std::ranges::fill(fields, _tyhelp.ConstCastToESLVal(_b.getInt64(val_null)));
    auto fieldArr = llvm::ConstantArray::get(
        llvm::ArrayType::get(_tyhelp.getESLValType(), fieldN), fields
    );
    return _ct.storeConstObj(fieldArr);
}

// Slot of the member if it's the same in all classes the instance can have, otherwise empty.
// members is &ClassType::fields or &ClassType::methods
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

RtInst InstBuilder::decode(llvm::Value* inst, const types::type& type) const {
    return type.subset_of(types::INSTANCE) ? _bridge.inst(inst) : _rt.checked_inst("Expected an instance, got '{}'.", inst);
}

llvm::Value* InstBuilder::methodAt(RtInst inst, uint32_t slot, const types::type& methods) const {
    if (auto method = types::single_function(methods)) return _tyhelp.method_closure(*method);
    return inst.klass().method(_b.getInt32(slot)).to_val();
}

llvm::Value* InstBuilder::instGet(llvm::Value* possible_inst, const types::type& type, const std::string& field) const {
    auto inst = decode(possible_inst, type);
    auto member = types::member_type(type, field);
    if (auto slot = common_slot(type, field, &types::ClassType::fields)) return inst.fields(*slot, value_slot(member)).load();
    if (auto slot = common_slot(type, field, &types::ClassType::methods)) return methodAt(inst, *slot, member);

    auto klass = inst.klass();
    auto [fieldIdx, methodIdx] = instGetUnoptIdx(klass, field);

    auto F = _b.GetInsertBlock()->getParent();

    auto errorBB = llvm::BasicBlock::Create(_b.getContext(), "error", F);
    auto fieldBB = llvm::BasicBlock::Create(_b.getContext(), "fields", F);
    auto methodBB = llvm::BasicBlock::Create(_b.getContext(), "methods", F);
    auto mergeBB = llvm::BasicBlock::Create(_b.getContext(), "merge", F);

    _rt.createWeightedSwitch(instGetIdxType(fieldIdx, methodIdx), {
        { 0, errorBB, 0 }, { 1, fieldBB, 1<<31 }, { 2, methodBB, 1<<31 }
    });

    _b.SetInsertPoint(fieldBB);
    auto loaded_field = inst.fields(fieldIdx).load();
    _b.CreateBr(mergeBB);

    _b.SetInsertPoint(methodBB);
    // The slot address is the closure, so it just needs tagging
    auto method = klass.method(methodIdx).to_val();
    _b.CreateBr(mergeBB);

    _b.SetInsertPoint(errorBB);
    _rt.createInstNoField("Instance of type '{}' doesn't contain field or method '{}'", field, possible_inst);
    _b.CreateUnreachable();

    _b.SetInsertPoint(mergeBB);
    auto phi = _b.CreatePHI(_tyhelp.getESLValType(), 2);
    phi->addIncoming(loaded_field, fieldBB);
    phi->addIncoming(method, methodBB);
    return phi;
}

// first el: field index, second el: method index
// Atleast one of these 2 is guaranteed to be -1 since methods and fields can't share names
std::pair<llvm::Value*, llvm::Value*> InstBuilder::instGetUnoptIdx(CompClass klass, const std::string &field) const {
    auto fieldConst = _ct.createESLString(field);
    return { klass.lookup_field(fieldConst), klass.lookup_method(fieldConst) };
}

llvm::Value* InstBuilder::instGetIdxType(llvm::Value* fieldIdx, llvm::Value* methodIdx) const {
    auto cmp1 = _b.CreateAnd(fieldIdx, _b.getInt32(1u << 31u));
    auto cmp2 = _b.CreateAnd(methodIdx, _b.getInt32(1u << 30u));
    auto dest = _b.CreateOr(cmp1, cmp2);
    return _b.CreateTrunc(_b.CreateLShr(dest, 30, "res"), _b.getInt8Ty());
}

llvm::Value* InstBuilder::instFieldPtr(llvm::Value* possible_inst, const types::type& type, const std::string& field) const {
    auto inst = decode(possible_inst, type);
    if (auto slot = common_slot(type, field, &types::ClassType::fields)) return inst.fields(*slot).ptr();

    auto fieldIdx = inst.klass().lookup_field(_ct.createESLString(field));

    create_if(_b, _b.CreateICmpEQ(fieldIdx, _b.getInt32(-1)),
        [&]() {
            _rt.createInstNoField("Instance of type '{}' doesn't contain field or method '{}'", field, possible_inst);
            _b.CreateUnreachable();
        },
        [](){}
    );
    return inst.fields(fieldIdx).ptr();
}

// Modifies callArgs to have correct args
llvm::Value* InstBuilder::invoke(
    llvm::Value* possible_inst, const types::type& type, const std::string& field_name, uint8_t argc, const callback& cb
) const {
    auto inst = decode(possible_inst, type);
    auto member = types::member_type(type, field_name);
    if (auto slot = common_slot(type, field_name, &types::ClassType::fields)) {
        std::array<llvm::Value*, 1> closure = { inst.fields(*slot).load() };
        return cb(_rt.createFunCall(closure[0], member, argc), closure);
    }
    if (auto slot = common_slot(type, field_name, &types::ClassType::methods)) {
        std::array<llvm::Value*, 2> prepend = { methodAt(inst, *slot, member), possible_inst };
        // The class is known, so `this` needs no check
        if (auto method = types::single_function(member); method && method->params.size() == argc + 1)
            return cb(_tyhelp.function(*method), prepend);
        return cb(_rt.createFunCall(prepend[0], member, argc + 1), prepend);
    }

    auto klass = inst.klass();
    auto [fieldIdx, methodIdx] = instGetUnoptIdx(klass, field_name);

    auto F = _b.GetInsertBlock()->getParent();

    auto errorBB = llvm::BasicBlock::Create(_b.getContext(), "error");
    auto fieldBB = llvm::BasicBlock::Create(_b.getContext(), "fields");
    auto methodBB = llvm::BasicBlock::Create(_b.getContext(), "methods");
    auto mergeBB = llvm::BasicBlock::Create(_b.getContext(), "merge");

    _rt.createWeightedSwitch(instGetIdxType(fieldIdx, methodIdx),
        { { 0, errorBB, 0 }, { 1, fieldBB, 1<<31 }, { 2, methodBB, 1<<31 }}
    );

    F->insert(F->end(), fieldBB);
    _b.SetInsertPoint(fieldBB);
    auto field = inst.fields(fieldIdx).load();
    std::array<llvm::Value*, 1> prepend = { field };
    auto callres1 = cb(_rt.createFunCall(field, types::ANY, argc), prepend);
    fieldBB = _b.GetInsertBlock();
    _b.CreateBr(mergeBB);

    F->insert(F->end(), methodBB);
    _b.SetInsertPoint(methodBB);
    // The slot address is the closure, so it just needs tagging
    auto method = klass.method(methodIdx).to_val();
    std::array<llvm::Value*, 2> prepend2 = { method, possible_inst };
    // 'this' is prepended too, and a method's recorded arity counts it, so it's one more than the
    // number of arguments written at the call site
    auto callres2 = cb(_rt.createFunCall(method, types::FUNCTION, argc + 1), prepend2);

    methodBB = _b.GetInsertBlock();
    _b.CreateBr(mergeBB);

    F->insert(F->end(), errorBB);
    _b.SetInsertPoint(errorBB);
    _rt.createInstNoField("Instance of type '{}' doesn't contain field or method '{}'", field_name, possible_inst);
    _b.CreateUnreachable();

    F->insert(F->end(), mergeBB);
    _b.SetInsertPoint(mergeBB);
    auto phi = _b.CreatePHI(callres1->getType(), 2);
    phi->addIncoming(callres1, fieldBB);
    phi->addIncoming(callres2, methodBB);
    return phi;
}

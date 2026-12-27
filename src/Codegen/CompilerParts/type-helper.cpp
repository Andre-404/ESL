#include "type-helper.h"
#include "runtime-bridge.h"

type_helper::type_helper(llvm::IRBuilder<>& b, runtime_bridge& bridge)
    : _b(b), _bridge(bridge) {
    _func_attrs.push_back(llvm::Attribute::get(_b.getContext(), "uwtable", "sync"));
    _func_attrs.push_back(llvm::Attribute::get(_b.getContext(), "no-trapping-math", "true"));
}

// All of these functions are noops but are needed because of llvms type system
llvm::Value* type_helper::esl_val_to(llvm::Value* val, llvm::Type* ty) const {
    if (ty->isPointerTy())
        return _b.CreateBitCast(val, ty);
    return _b.CreateBitCast(_b.CreatePtrToInt(val, _b.getInt64Ty()), ty);
}
llvm::Constant* type_helper::esl_const_to(llvm::Constant* constant, llvm::Type* ty) const {
    if (ty->isPointerTy())
        return llvm::ConstantExpr::getBitCast(constant, ty);
    auto i64_representation = llvm::ConstantExpr::getPtrToInt(constant, _b.getInt64Ty());
    return llvm::ConstantExpr::getBitCast(i64_representation, ty);
}

llvm::Value* type_helper::cast_to_esl_val(llvm::Value* val) const {
    if (val->getType()->isPointerTy())
        return _b.CreateBitCast(val, get_esl_val_type());
    auto i64_representation = _b.CreateBitCast(val, _b.getInt64Ty());
    return _b.CreateIntToPtr(i64_representation, get_esl_val_type());
}

llvm::Constant* type_helper::const_cast_to_esl_val(llvm::Constant* constant) const {
    if (constant->getType()->isPointerTy())
        return llvm::ConstantExpr::getBitCast(constant, get_esl_val_type());
    return llvm::ConstantExpr::getIntToPtr(constant, get_esl_val_type());
}

llvm::Type* type_helper::get_esl_val_type() const {
    return runtime_bridge::esl_val_type(_b.getContext());
}

llvm::FunctionType* type_helper::get_func_type(int arg_count) const {
    // First argument is always the closure structure which is an ESL val
    vector params = { get_esl_val_type() };
    for (int i = 0; i < arg_count; i++) params.push_back(get_esl_val_type());
    llvm::FunctionType* fty = llvm::FunctionType::get(get_esl_val_type(), params, false);
    return fty;
}

void type_helper::set_fn_attrs(llvm::Function* fn) const {
    for (const auto& attr : _func_attrs) fn->addFnAttr(attr);
}

llvm::Function* type_helper::function(const types::function_type& ty) {
    auto& fn = _functions[&ty];
    if (fn) return fn;
    fn = llvm::Function::Create(get_func_type(ty.params.size()), llvm::Function::PrivateLinkage, ty.name, _bridge.mod());
    set_fn_attrs(fn);
    fn->setGC("statepoint-example");
    return fn;
}

llvm::Function* type_helper::closure_entry(const types::function_type& ty) {
    auto method = _methods.find(&ty);
    return method == _methods.end() ? function(ty) : method->second.checked;
}

void type_helper::add_method(const types::function_type& ty, llvm::Function* checked, llvm::Constant* closure) {
    _methods.insert_or_assign(&ty, method { checked, closure });
}

#include "checked-compiler.h"

// Type ids that check_type computes for values of these kinds
static constexpr std::pair<types::kind, uint64_t> tags[] = {
    { types::NUMBER, 0 },
    { types::FALSE, val_false },
    { types::TRUE, val_true },
    { types::NIL, val_null },
    { types::STRING, tag_obj | +object::rt_type::STRING },
    { types::MUTEX, tag_obj | +object::rt_type::MUTEX },
    { types::ARRAY, tag_obj | +object::rt_type::ARRAY },
    { types::HASHMAP, tag_obj | +object::rt_type::HASH_MAP }
};

llvm::Value* compile_core::checked_compiler::check(CFG::typed_expr& expr, llvm::Value* value) {
    auto& type = expr.expr_type;
    auto address = [&](llvm::Constant* ptr) { return llvm::ConstantExpr::getPtrToInt(ptr, _builder.getInt64Ty()); };
    vector<llvm::Constant*> type_ids;
    for (auto [kind, tag] : tags) if (type.intersects(kind)) type_ids.push_back(_builder.getInt64(tag));
    for (auto func : types::functions(type)) type_ids.push_back(address(_tyhelp.closure_entry(*func)));
    for (auto klass : types::classes(type)) type_ids.push_back(address(_classes.at(klass->name).class_ptr));

    auto array = llvm::ConstantArray::get(llvm::ArrayType::get(_builder.getInt64Ty(), type_ids.size()), type_ids);
    auto func = _cur_module->getOrInsertFunction(
        "check_type", _builder.getVoidTy(), value->getType(), _builder.getPtrTy(), _builder.getInt32Ty());
    _builder.CreateCall(func, { value, _ct.store_const_obj(array), _builder.getInt32(type_ids.size()) });
    return value;
}

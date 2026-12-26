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

llvm::Value* compileCore::checked_compiler::check(CFG::TypedExpr* expr, llvm::Value* value) {
    auto& type = expr->exprType;
    auto address = [&](llvm::Constant* ptr) { return llvm::ConstantExpr::getPtrToInt(ptr, builder.getInt64Ty()); };
    vector<llvm::Constant*> type_ids;
    for (auto [kind, tag] : tags) if (type.intersects(kind)) type_ids.push_back(builder.getInt64(tag));
    for (auto func : types::functions(type)) type_ids.push_back(address(_tyhelp.closure_entry(*func)));
    for (auto klass : types::classes(type)) type_ids.push_back(address(classes.at(klass->name).classPtr));

    auto array = llvm::ConstantArray::get(llvm::ArrayType::get(builder.getInt64Ty(), type_ids.size()), type_ids);
    auto func = curModule->getOrInsertFunction(
        "check_type", builder.getVoidTy(), value->getType(), builder.getPtrTy(), builder.getInt32Ty());
    builder.CreateCall(func, { value, _ct.storeConstObj(array), builder.getInt32(type_ids.size()) });
    return value;
}

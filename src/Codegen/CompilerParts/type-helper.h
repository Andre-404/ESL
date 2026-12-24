#pragma once
#include "llvm/IR/IRBuilder.h"
#include "../../Includes/unorderedDense.h"
#include "../../TypedAST/types.h"
#include "../../Runtime/value.h"
#include "RuntimeBridge.h"


class TypeHelper {
    template<class T, class K>
    using ankerl_map = ankerl::unordered_dense::map<T, K>;

    llvm::IRBuilder<>& _b;
    runtime_bridge& _bridge;

    vector<llvm::Attribute> _func_attrs;
    ankerl_map<const types::FunctionType*, llvm::Function*> _functions;

    struct method {
        // Checks the class of `this`, then calls the method
        llvm::Function* checked;
        // Points to checked
        llvm::Constant* closure;
    };
    ankerl_map<const types::FunctionType*, method> _methods;
public:
    TypeHelper(llvm::IRBuilder<>& b, runtime_bridge& bridge);
    llvm::Value* ESLValTo(llvm::Value* val, llvm::Type* ty) const;
    llvm::Constant* ESLConstTo(llvm::Constant* constant, llvm::Type* ty) const;
    llvm::Value* CastToESLVal(llvm::Value* val) const;
    llvm::Constant* ConstCastToESLVal(llvm::Constant* constant) const;
    llvm::Type* getESLValType() const;

    // Functions
    llvm::FunctionType* getFuncType(int argCount) const;
    void set_fn_attrs(llvm::Function* fn) const;
    // Declares the function on first use
    llvm::Function* function(const types::FunctionType& ty);
    // Function that its closures point to, for methods the one that checks `this`
    llvm::Function* closure_entry(const types::FunctionType& ty);
    void add_method(const types::FunctionType& ty, llvm::Function* checked, llvm::Constant* closure);
    llvm::Constant* method_closure(const types::FunctionType& ty) const { return _methods.at(&ty).closure; }

    // For objects use obj_type_masks(rt_type) from bridge-objects.h, which lives next to
    // the tag definitions.
    static std::tuple<uint64_t, uint64_t, bool> getNumberTypeMasks(){
        return { mask_qnan, mask_qnan, true };
    }
    static std::tuple<uint64_t, uint64_t, bool> getBoolTypeMasks(){
        return { tag_bool, mask_tag, false };
    }
    static std::tuple<uint64_t, uint64_t, bool> getNullTypeMasks(){
        return { val_null, val_null, false };
    }
};
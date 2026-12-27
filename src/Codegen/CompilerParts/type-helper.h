#pragma once
#include "llvm/IR/IRBuilder.h"
#include "../../Includes/unorderedDense.h"
#include "../../TypedAST/types.h"
#include "../../Runtime/value.h"
#include "runtime-bridge.h"

class type_helper {
    template<class T, class K>
    using ankerl_map = ankerl::unordered_dense::map<T, K>;

    llvm::IRBuilder<>& _b;
    runtime_bridge& _bridge;

    vector<llvm::Attribute> _func_attrs;
    ankerl_map<const types::function_type*, llvm::Function*> _functions;

    struct method {
        // Checks the class of `this`, then calls the method
        llvm::Function* checked;
        // Points to checked
        llvm::Constant* closure;
    };
    ankerl_map<const types::function_type*, method> _methods;
public:
    type_helper(llvm::IRBuilder<>& b, runtime_bridge& bridge);
    llvm::Value* esl_val_to(llvm::Value* val, llvm::Type* ty) const;
    llvm::Constant* esl_const_to(llvm::Constant* constant, llvm::Type* ty) const;
    llvm::Value* cast_to_esl_val(llvm::Value* val) const;
    llvm::Constant* const_cast_to_esl_val(llvm::Constant* constant) const;
    llvm::Type* get_esl_val_type() const;

    // Functions
    llvm::FunctionType* get_func_type(int arg_count) const;
    void set_fn_attrs(llvm::Function* fn) const;
    // Declares the function on first use
    llvm::Function* function(const types::function_type& ty);
    // Function that its closures point to, for methods the one that checks `this`
    llvm::Function* closure_entry(const types::function_type& ty);
    void add_method(const types::function_type& ty, llvm::Function* checked, llvm::Constant* closure);
    llvm::Constant* method_closure(const types::function_type& ty) const { return _methods.at(&ty).closure; }

    // For objects use obj_type_masks(rt_type) from bridge-objects.h, which lives next to
    // the tag definitions.
    static std::tuple<uint64_t, uint64_t, bool> get_number_type_masks() {
        return { mask_qnan, mask_qnan, true };
    }
    static std::tuple<uint64_t, uint64_t, bool> get_bool_type_masks() {
        return { tag_bool, mask_tag, false };
    }
    static std::tuple<uint64_t, uint64_t, bool> get_null_type_masks() {
        return { val_null, val_null, false };
    }
};

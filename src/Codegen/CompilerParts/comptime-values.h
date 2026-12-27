#pragma once
#include "llvm/IR/IRBuilder.h"
#include "../../Includes/unorderedDense.h"
#include "type-helper.h"

#include <ranges>
#include <variant>

class comptime_values {
    template<class T, class K>
    using ankerl_map = ankerl::unordered_dense::map<T, K>;

    llvm::IRBuilder<>& _b;
    type_helper& _tyhelper;
    runtime_bridge& _bridge;

    ankerl_map<string, llvm::Constant*> _c_strings;
    ankerl_map<string, llvm::Constant*> _esl_strings;

public:
    comptime_values(
        llvm::IRBuilder<>& b, type_helper& tyhelper, runtime_bridge& bridge
    ) : _b(b), _tyhelper(tyhelper), _bridge(bridge) {}
    // Const objects. The layouts themselves live on the bridge classes' const_build; what's left
    // here is the interning and the placing into globals.
    llvm::Constant* create_method_obj(const std::string& name, uint8_t arity, llvm::Function* method_ptr);
    llvm::Constant* create_esl_string(const std::string& str);
    llvm::Constant* const_obj_to_val(llvm::Constant* obj, object::rt_type type) const;
    llvm::GlobalVariable* store_const_obj(llvm::Constant* obj) const;
    auto esl_strings() { return _esl_strings | std::views::values; }

    // Constants that aren't ESL objects
    llvm::Constant* create_const_str(const std::string& str);
    llvm::Constant* create_constant(const std::variant<double, bool, void*, std::string>& constant);
};

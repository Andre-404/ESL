#pragma once
#include "llvm/IR/IRBuilder.h"
#include "comptime-values.h"
#include "runtime-typecheck.h"

class inst_builder {
    using callback = std::function<llvm::Value*(llvm::FunctionCallee, std::span<llvm::Value*>)>;

    llvm::IRBuilder<>& _b;
    type_helper& _tyhelp;
    comptime_values& _ct;
    runtime_typecheck& _rt;
    runtime_bridge& _bridge;
public:
    inst_builder(
        llvm::IRBuilder<>& b, type_helper& tyhelp, comptime_values& ct, runtime_typecheck& rt,
        runtime_bridge& bridge
    ) : _b(b), _tyhelp(tyhelp), _ct(ct), _rt(rt), _bridge(bridge) {}

    // Nulled [N x Value] that create_inst copies into each new instance
    llvm::GlobalVariable* create_field_template(int field_n) const;
    llvm::Value* inst_get(llvm::Value* possible_inst, const types::type& type, const std::string& field) const;
    llvm::Value* inst_field_ptr(llvm::Value* possible_inst, const types::type& type, const std::string& field) const;
    llvm::Value* invoke(
        llvm::Value* possible_inst, const types::type& type, const std::string& field_name, uint8_t argc, const callback& cb
    ) const;
private:
    // Emits a check that it's an instance if the type doesn't guarantee it
    rt_inst_ref decode(llvm::Value* inst, const types::type& type) const;
    // Closure of the method in this slot, a constant if the type has only one method
    llvm::Value* method_at(rt_inst_ref inst, uint32_t slot, const types::type& methods) const;
    std::pair<llvm::Value*, llvm::Value*> inst_get_unopt_idx(comp_class_ref klass, const std::string& field) const;
    llvm::Value* inst_get_idx_type(llvm::Value* field_idx, llvm::Value* method_idx) const;
};

#pragma once
#include "llvm/IR/IRBuilder.h"
#include "comptime-values.h"

class runtime_typecheck {
    llvm::IRBuilder<>& _b;
    type_helper& _tyhelp;
    comptime_values& _ct;
    runtime_bridge& _bridge;
public:
    runtime_typecheck(llvm::IRBuilder<>& b, type_helper& tyhelp, comptime_values& ct, runtime_bridge& bridge)
        : _b(b), _tyhelp(tyhelp), _ct(ct), _bridge(bridge) {}

    // Typechecks the value, then hands back the decoded handle
    rt_inst_ref checked_inst(const string& err, llvm::Value* val) const;
    rt_arr_ref checked_arr(const string& err, llvm::Value* val) const;

    void create_type_check_fail(const string& err, llvm::Value* val) const;
    void create_type_check_unary(const string& err, llvm::Value* val, std::tuple<uint64_t, uint64_t, bool> masks) const;
    // A side whose type is known at compile time can skip its check, the error still reports both
    void create_type_check_binary(
        const string& err, llvm::Value* lhs, llvm::Value* rhs, std::tuple<uint64_t, uint64_t, bool> masks,
        bool check_lhs = true, bool check_rhs = true
    ) const;
    void create_arr_bounds_check(const string& err, llvm::Value* arr, llvm::Value* index) const;
    void create_inst_no_field(const string& err, const string& field, llvm::Value* inst) const;
    void create_inst_class_check(
        const string& err, llvm::Value* inst, llvm::Constant* subclass_idx_start, llvm::Constant* subclass_idx_end
    ) const;
    // Returns the function to call, emits checks for the callee and argument count if the type doesn't guarantee them
    llvm::FunctionCallee create_fun_call(llvm::Value* closure_val, const types::type& ty, int argc) const;

    // First block is default, doesn't technically belong here but seems like the best place to put it
    void create_weighted_switch(llvm::Value* cond, vector<std::tuple<int, llvm::BasicBlock*, int>> cases) const;
private:
    void create_arg_count_check(const string& err, llvm::Value* closure, uint8_t expected_arity) const;
};

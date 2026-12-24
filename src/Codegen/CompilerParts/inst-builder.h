#pragma once
#include "llvm/IR/IRBuilder.h"
#include "ComptimeValues.h"
#include "runtime-typecheck.h"


class InstBuilder {
    using callback = std::function<llvm::Value*(llvm::FunctionCallee, std::span<llvm::Value*>)>;

    llvm::IRBuilder<>& _b;
    TypeHelper& _tyhelp;
    ComptimeValues& _ct;
    RuntimeTypecheck& _rt;
    runtime_bridge& _bridge;
public:
    InstBuilder(
        llvm::IRBuilder<>& b, TypeHelper& tyhelp, ComptimeValues& ct, RuntimeTypecheck& rt,
        runtime_bridge& bridge
    ) : _b(b), _tyhelp(tyhelp), _ct(ct), _rt(rt), _bridge(bridge) {};

    // Nulled [N x Value] that create_inst copies into each new instance
    llvm::GlobalVariable* createFieldTemplate(int fieldN) const;
    llvm::Value* instGet(llvm::Value* possible_inst, const types::type& type, const std::string& field) const;
    llvm::Value* instFieldPtr(llvm::Value* possible_inst, const types::type& type, const std::string& field) const;
    llvm::Value* invoke(
        llvm::Value* possible_inst, const types::type& type, const std::string& field_name, uint8_t argc, const callback& cb
    ) const;
private:
    // Emits a check that it's an instance if the type doesn't guarantee it
    RtInst decode(llvm::Value* inst, const types::type& type) const;
    // Closure of the method in this slot, a constant if the type has only one method
    llvm::Value* methodAt(RtInst inst, uint32_t slot, const types::type& methods) const;
    std::pair<llvm::Value*, llvm::Value*> instGetUnoptIdx(CompClass klass, const std::string& field) const;
    llvm::Value* instGetIdxType(llvm::Value* fieldIdx, llvm::Value* methodIdx) const;
};

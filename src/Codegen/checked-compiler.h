#pragma once
#include "compiler.h"

namespace compile_core {
    // For -check-types: generates code that checks the value of every expression against its inferred type
    class checked_compiler : public compiler {
        llvm::Value* check(CFG::typed_expr& expr, llvm::Value* value);
    public:
        using compiler::compiler;

        llvm::Value* visit(CFG::var_read& expr) override { return check(expr, compiler::visit(expr)); }
        llvm::Value* visit(CFG::var_store& expr) override { return check(expr, compiler::visit(expr)); }
        llvm::Value* visit(CFG::var_read_native& expr) override { return check(expr, compiler::visit(expr)); }
        llvm::Value* visit(CFG::arithmetic_expr& expr) override { return check(expr, compiler::visit(expr)); }
        llvm::Value* visit(CFG::comparison_expr& expr) override { return check(expr, compiler::visit(expr)); }
        llvm::Value* visit(CFG::instanceof_expr& expr) override { return check(expr, compiler::visit(expr)); }
        llvm::Value* visit(CFG::unary_expr& expr) override { return check(expr, compiler::visit(expr)); }
        llvm::Value* visit(CFG::literal_expr& expr) override { return check(expr, compiler::visit(expr)); }
        llvm::Value* visit(CFG::hashmap_expr& expr) override { return check(expr, compiler::visit(expr)); }
        llvm::Value* visit(CFG::array_expr& expr) override { return check(expr, compiler::visit(expr)); }
        llvm::Value* visit(CFG::collection_get& expr) override { return check(expr, compiler::visit(expr)); }
        llvm::Value* visit(CFG::collection_set& expr) override { return check(expr, compiler::visit(expr)); }
        llvm::Value* visit(CFG::conditional_expr& expr) override { return check(expr, compiler::visit(expr)); }
        llvm::Value* visit(CFG::call_expr& expr) override { return check(expr, compiler::visit(expr)); }
        llvm::Value* visit(CFG::invoke_expr& expr) override { return check(expr, compiler::visit(expr)); }
        llvm::Value* visit(CFG::new_expr& expr) override { return check(expr, compiler::visit(expr)); }
        llvm::Value* visit(CFG::create_closure_expr& expr) override { return check(expr, compiler::visit(expr)); }
        llvm::Value* visit(CFG::inst_get& expr) override { return check(expr, compiler::visit(expr)); }
        llvm::Value* visit(CFG::inst_set& expr) override { return check(expr, compiler::visit(expr)); }
    };
}

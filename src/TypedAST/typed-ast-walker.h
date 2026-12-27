#pragma once
#include "typed-ast-defs.h"
#include <ranges>

namespace CFG {
    // Visits a whole tree in execution order, a pass overrides the visits of the nodes it handles
    class typed_ast_walker : public visitor {
    protected:
        // Every expression goes through this
        virtual void walk(const expr_ptr& expr) { if (expr) expr->accept(*this); }
        void walk(const vector<expr_ptr>& exprs) { for (auto& expr : exprs) walk(expr); }
        virtual void walk(const typed_block& block) { for (auto& stmt : block.stmts) stmt->accept(*this); }
    public:
        void walk(const typed_module& module) {
            for (auto& decl : module.declarations) decl->accept(*this);
            walk(module.init->block);
        }
        void visit(var_decl&) override {}
        void visit(var_read&) override {}
        void visit(var_store& expr) override { walk(expr.to_store); }
        void visit(var_read_native&) override {}
        void visit(arithmetic_expr& expr) override { walk(expr.lhs); walk(expr.rhs); }
        void visit(comparison_expr& expr) override { walk(expr.lhs); walk(expr.rhs); }
        void visit(instanceof_expr& expr) override { walk(expr.lhs); }
        void visit(unary_expr& expr) override { walk(expr.rhs); }
        void visit(literal_expr&) override {}
        void visit(hashmap_expr& expr) override { for (auto& value : expr.fields | std::views::values) walk(value); }
        void visit(array_expr& expr) override { walk(expr.fields); }
        void visit(collection_get& expr) override { walk(expr.collection); walk(expr.field); }
        void visit(collection_set& expr) override { walk(expr.collection); walk(expr.field); walk(expr.to_store); }
        void visit(conditional_expr& expr) override { walk(expr.cond); walk(expr.then_expr); walk(expr.else_expr); }
        void visit(call_expr& expr) override { walk(expr.callee); walk(expr.args); }
        void visit(invoke_expr& expr) override { walk(expr.inst); walk(expr.args); }
        void visit(new_expr& expr) override { walk(expr.args); }
        void visit(create_closure_expr& expr) override { walk(expr.fn->block); }
        void visit(inst_get& expr) override { walk(expr.instance); }
        void visit(inst_set& expr) override { walk(expr.instance); walk(expr.to_store); }

        void visit(expr_stmt& stmt) override { walk(stmt.expr); }
        void visit(spawn_stmt& stmt) override { walk(stmt.call); }
        void visit(return_stmt& stmt) override { walk(stmt.expr); }
        void visit(uncond_jump&) override {}
        void visit(if_stmt& stmt) override { walk(stmt.cond); walk(stmt.then_block); walk(stmt.else_block); }
        void visit(while_stmt& stmt) override { walk(stmt.cond); walk(stmt.loop_body); walk(stmt.after_loop_expr); }
        void visit(switch_stmt& stmt) override { walk(stmt.cond); for (auto& body : stmt.cases) walk(body); }
        void visit(scope_edge&) override {}
        void visit(func_decl& decl) override { walk(decl.fn->block); }
        void visit(class_decl& decl) override {
            for (auto& [method, slot] : decl.methods | std::views::values) walk(method.code->block);
        }
    };
}

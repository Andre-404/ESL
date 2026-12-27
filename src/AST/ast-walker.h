#pragma once
#include <concepts>
#include "ast-defs.h"

namespace AST {
    // Visits a whole tree, a pass overrides the visits of the nodes it handles
    class ast_walker : public visitor {
    protected:
        virtual void child(ast_node_ptr& node) { if (node) node->accept(*this); }

        void walk(std::same_as<ast_node_ptr> auto&... nodes) { (child(nodes), ...); }
        void walk(vector<ast_node_ptr>& nodes) { for (auto& node : nodes) child(node); }
    public:
        void visit(assignment_expr& expr) override { walk(expr.value); }
        void visit(set_field_expr& expr) override { walk(expr.value, expr.callee); }
        void visit(set_index_expr& expr) override { walk(expr.value, expr.callee, expr.index); }
        void visit(conditional_expr& expr) override { walk(expr.condition, expr.mhs, expr.rhs); }
        void visit(binary_expr& expr) override { walk(expr.left, expr.right); }
        void visit(instanceof_expr& expr) override { walk(expr.value); }
        void visit(unary_expr& expr) override { walk(expr.right); }
        void visit(call_expr& expr) override { walk(expr.callee); walk(expr.args); }
        void visit(new_expr& expr) override { walk(expr.args); }
        void visit(field_access_expr& expr) override { walk(expr.callee); }
        void visit(index_expr& expr) override { walk(expr.callee, expr.index); }
        void visit(array_literal_expr& expr) override { walk(expr.members); }
        void visit(struct_literal& expr) override { for (auto& entry : expr.fields) walk(entry.expr); }
        void visit(literal_expr& expr) override {}
        void visit(name_expr& expr) override {}
        void visit(func_literal& expr) override { visit(*expr.body); }
        void visit(macro_expr& expr) override {}

        void visit(var_decl& decl) override { walk(decl.value); }
        void visit(func_decl& decl) override { visit(*decl.body); }
        void visit(class_decl& decl) override { for (auto& method : decl.methods) visit(*method.method); }

        void visit(spawn_stmt& stmt) override { walk(stmt.call); }
        void visit(expr_stmt& stmt) override { walk(stmt.expr); }
        void visit(block_stmt& stmt) override { walk(stmt.statements); }
        void visit(if_stmt& stmt) override { walk(stmt.condition, stmt.then_branch, stmt.else_branch); }
        void visit(while_stmt& stmt) override { walk(stmt.condition, stmt.body); }
        void visit(for_stmt& stmt) override { walk(stmt.init, stmt.condition, stmt.body, stmt.increment); }
        void visit(jump_stmt& stmt) override {}
        void visit(switch_stmt& stmt) override { walk(stmt.expr); for (auto& _case : stmt.cases) visit(*_case); }
        void visit(case_stmt& _case) override { walk(_case.stmts); }
        void visit(return_stmt& stmt) override { walk(stmt.expr); }
    };
}

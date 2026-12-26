#pragma once
#include "typed-ast-defs.h"
#include <ranges>

namespace CFG {
    // Visits a whole tree in execution order, a pass overrides the visits of the nodes it handles
    class typed_ast_walker : public CFGVisitor {
    protected:
        // Every expression goes through this
        virtual void walk(const exprPtr& expr) { if (expr) expr->accept(this); }
        void walk(const vector<exprPtr>& exprs) { for (auto& expr : exprs) walk(expr); }
        virtual void walk(const Block& block) { for (auto& stmt : block.stmts) stmt->accept(this); }
    public:
        void walk(const typed_module& module) {
            for (auto& decl : module.declarations) decl->accept(this);
            walk(module.init->block);
        }
        void visitVarDecl(VarDecl*) override {}
        void visitVarRead(VarRead*) override {}
        void visitVarStore(VarStore* expr) override { walk(expr->toStore); }
        void visitVarReadNative(VarReadNative*) override {}
        void visitArithmeticExpr(ArithmeticExpr* expr) override { walk(expr->lhs); walk(expr->rhs); }
        void visitComparisonExpr(ComparisonExpr* expr) override { walk(expr->lhs); walk(expr->rhs); }
        void visitInstanceofExpr(InstanceofExpr* expr) override { walk(expr->lhs); }
        void visitUnaryExpr(UnaryExpr* expr) override { walk(expr->rhs); }
        void visitLiteralExpr(LiteralExpr*) override {}
        void visitHashmapExpr(HashmapExpr* expr) override { for (auto& value : expr->fields | std::views::values) walk(value); }
        void visitArrayExpr(ArrayExpr* expr) override { walk(expr->fields); }
        void visitCollectionGet(CollectionGet* expr) override { walk(expr->collection); walk(expr->field); }
        void visitCollectionSet(CollectionSet* expr) override { walk(expr->collection); walk(expr->field); walk(expr->toStore); }
        void visitConditionalExpr(ConditionalExpr* expr) override { walk(expr->cond); walk(expr->thenExpr); walk(expr->elseExpr); }
        void visitCallExpr(CallExpr* expr) override { walk(expr->callee); walk(expr->args); }
        void visitInvokeExpr(InvokeExpr* expr) override { walk(expr->inst); walk(expr->args); }
        void visitNewExpr(NewExpr* expr) override { walk(expr->args); }
        void visitCreateClosureExpr(CreateClosureExpr* expr) override { walk(expr->fn->block); }
        void visitInstGet(InstGet* expr) override { walk(expr->instance); }
        void visitInstSet(InstSet* expr) override { walk(expr->instance); walk(expr->toStore); }

        void visitExprStmt(ExprStmt* stmt) override { walk(stmt->expr); }
        void visitSpawnStmt(SpawnStmt* stmt) override { walk(stmt->call); }
        void visitReturnStmt(ReturnStmt* stmt) override { walk(stmt->expr); }
        void visitUncondJump(UncondJump*) override {}
        void visitIfStmt(IfStmt* stmt) override { walk(stmt->cond); walk(stmt->thenBlock); walk(stmt->elseBlock); }
        void visitWhileStmt(WhileStmt* stmt) override { walk(stmt->cond); walk(stmt->loopBody); walk(stmt->afterLoopExpr); }
        void visitSwitchStmt(SwitchStmt* stmt) override { walk(stmt->cond); for (auto& body : stmt->cases) walk(body); }
        void visitScopeBlock(ScopeEdge*) override {}
        void visitFuncDecl(FuncDecl* decl) override { walk(decl->fn->block); }
        void visitClassDecl(ClassDecl* decl) override {
            for (auto& [method, slot] : decl->methods | std::views::values) walk(method.code->block);
        }
    };
}

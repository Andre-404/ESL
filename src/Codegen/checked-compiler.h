#pragma once
#include "compiler.h"

namespace compileCore {
    // For -check-types: generates code that checks the value of every expression against its inferred type
    class checked_compiler : public Compiler {
        llvm::Value* check(CFG::TypedExpr* expr, llvm::Value* value);
    public:
        using Compiler::Compiler;

        llvm::Value* visitVarRead(CFG::VarRead* expr) override { return check(expr, Compiler::visitVarRead(expr)); }
        llvm::Value* visitVarStore(CFG::VarStore* expr) override { return check(expr, Compiler::visitVarStore(expr)); }
        llvm::Value* visitVarReadNative(CFG::VarReadNative* expr) override { return check(expr, Compiler::visitVarReadNative(expr)); }
        llvm::Value* visitArithmeticExpr(CFG::ArithmeticExpr* expr) override { return check(expr, Compiler::visitArithmeticExpr(expr)); }
        llvm::Value* visitComparisonExpr(CFG::ComparisonExpr* expr) override { return check(expr, Compiler::visitComparisonExpr(expr)); }
        llvm::Value* visitInstanceofExpr(CFG::InstanceofExpr* expr) override { return check(expr, Compiler::visitInstanceofExpr(expr)); }
        llvm::Value* visitUnaryExpr(CFG::UnaryExpr* expr) override { return check(expr, Compiler::visitUnaryExpr(expr)); }
        llvm::Value* visitLiteralExpr(CFG::LiteralExpr* expr) override { return check(expr, Compiler::visitLiteralExpr(expr)); }
        llvm::Value* visitHashmapExpr(CFG::HashmapExpr* expr) override { return check(expr, Compiler::visitHashmapExpr(expr)); }
        llvm::Value* visitArrayExpr(CFG::ArrayExpr* expr) override { return check(expr, Compiler::visitArrayExpr(expr)); }
        llvm::Value* visitCollectionGet(CFG::CollectionGet* expr) override { return check(expr, Compiler::visitCollectionGet(expr)); }
        llvm::Value* visitCollectionSet(CFG::CollectionSet* expr) override { return check(expr, Compiler::visitCollectionSet(expr)); }
        llvm::Value* visitConditionalExpr(CFG::ConditionalExpr* expr) override { return check(expr, Compiler::visitConditionalExpr(expr)); }
        llvm::Value* visitCallExpr(CFG::CallExpr* expr) override { return check(expr, Compiler::visitCallExpr(expr)); }
        llvm::Value* visitInvokeExpr(CFG::InvokeExpr* expr) override { return check(expr, Compiler::visitInvokeExpr(expr)); }
        llvm::Value* visitNewExpr(CFG::NewExpr* expr) override { return check(expr, Compiler::visitNewExpr(expr)); }
        llvm::Value* visitCreateClosureExpr(CFG::CreateClosureExpr* expr) override { return check(expr, Compiler::visitCreateClosureExpr(expr)); }
        llvm::Value* visitInstGet(CFG::InstGet* expr) override { return check(expr, Compiler::visitInstGet(expr)); }
        llvm::Value* visitInstSet(CFG::InstSet* expr) override { return check(expr, Compiler::visitInstSet(expr)); }
    };
}

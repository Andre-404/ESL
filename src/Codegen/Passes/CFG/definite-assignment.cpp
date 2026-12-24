#include "definite-assignment.h"
#include "../../../TypedAST/typed-ast-walker.h"
#include <set>
#include <utility>

using namespace CFG;
using field_set = std::set<string>;

static bool is_this(const VarDecl& var) { return var.dbgInfo.varName.getLexeme() == "this"; }
static bool is_this(const exprPtr& expr) {
    return expr->type == NodeType::VAR_READ && is_this(*static_cast<VarRead&>(*expr).varPtr);
}

namespace {
    class constructor_walker : typed_ast_walker {
        field_set _maybe_unassigned;
        // At the end of the constructor these never need a nil
        field_set _definitely_assigned;

        void read_field(const string& name) {
            if (_maybe_unassigned.contains(name)) _definitely_assigned.erase(name);
        }
        // For code that gets `this`, it can read any field
        void read_all_fields() { for (auto& name : _maybe_unassigned) _definitely_assigned.erase(name); }

        // For code that may not run, the fields it assigns still count as unassigned after it
        void walk_optional(const auto& code) {
            auto before = _maybe_unassigned;
            walk(code);
            _maybe_unassigned = std::move(before);
        }
        // Only one of them runs, a field is assigned after it if both assign it
        void walk_either(const auto& first, const auto& second) {
            auto other = _maybe_unassigned;
            walk(first);
            std::swap(_maybe_unassigned, other);
            walk(second);
            _maybe_unassigned.insert(other.begin(), other.end());
        }

        void visitVarRead(VarRead* expr) override { if (is_this(*expr->varPtr)) read_all_fields(); }
        void visitCreateClosureExpr(CreateClosureExpr* expr) override {
            for (auto& [outer, inner] : expr->fn->freevars) if (is_this(*outer)) read_all_fields();
        }
        // Whoever called `new` gets the instance
        void visitReturnStmt(ReturnStmt*) override { read_all_fields(); }
        void visitInstGet(InstGet* expr) override {
            if (is_this(expr->instance)) read_field(expr->field);
            else walk(expr->instance);
        }
        void visitInstSet(InstSet* expr) override {
            if (!is_this(expr->instance)) return typed_ast_walker::visitInstSet(expr);
            // this.x += 1 reads x too
            if (expr->operationType != SetType::SET) read_field(expr->field);
            walk(expr->toStore);
            _maybe_unassigned.erase(expr->field);
        }

        void visitComparisonExpr(ComparisonExpr* expr) override {
            walk(expr->lhs);
            if (expr->opType == ComparisonOp::AND || expr->opType == ComparisonOp::OR) walk_optional(expr->rhs);
            else walk(expr->rhs);
        }
        void visitConditionalExpr(ConditionalExpr* expr) override {
            walk(expr->cond);
            walk_either(expr->thenExpr, expr->elseExpr);
        }
        void visitIfStmt(IfStmt* stmt) override {
            walk(stmt->cond);
            walk_either(stmt->thenBlock, stmt->elseBlock);
        }
        void visitWhileStmt(WhileStmt* stmt) override {
            walk(stmt->cond);
            walk_optional(stmt->loopBody);
            // Also runs after a `continue`, which skips the rest of the body
            walk_optional(stmt->afterLoopExpr);
        }
        void visitSwitchStmt(SwitchStmt* stmt) override {
            walk(stmt->cond);
            for (auto& body : stmt->cases) walk_optional(body);
        }
    public:
        constructor_walker(const Function& constructor, const types::ClassType& klass) {
            for (auto& name : klass.fields | std::views::keys) _maybe_unassigned.insert(name);
            _definitely_assigned = _maybe_unassigned;
            walk(constructor.block);
        }
        const field_set& definitely_assigned() const { return _definitely_assigned; }
    };
}

void CFG::add_nil_to_unassigned_fields(const vector<typed_module_ptr>& modules) {
    // A class without a constructor inherits from its parent
    unordered_map<const types::FunctionType*, field_set> definitely_assigned;
    for (auto& module : modules) {
        for (auto& decl : module->declarations) {
            if (decl->type != NodeType::CLASS_DECL) continue;
            auto& class_decl = static_cast<ClassDecl&>(*decl);
            auto& klass = *class_decl.classType;
            auto constructor = klass.constructor();
            for (auto& [method, slot] : class_decl.methods | std::views::values)
                if (method.code->fnTy.get() == constructor)
                    definitely_assigned[constructor] = constructor_walker(*method.code, klass).definitely_assigned();
            for (auto& [name, field] : klass.fields)
                if (!definitely_assigned[constructor].contains(name)) field.values.unite(types::NIL);
        }
    }
}

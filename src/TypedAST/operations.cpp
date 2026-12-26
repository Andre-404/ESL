#include "operations.h"
#include "typed-ast-walker.h"

using namespace CFG;
using namespace types;

vector<type> operation::operand_types() const {
    return operands | std::views::transform(&TypedExpr::exprType) | std::ranges::to<vector>();
}

namespace {
    struct operation_finder : typed_ast_walker {
        vector<operation> found;

        void add(vector<rule> rules, vector<TypedExpr*> operands, const Token& token) {
            found.emplace_back(std::move(rules), std::move(operands), token);
        }
        void add_call(vector<rule> rules, TypedExpr* first, const vector<exprPtr>& args, const Token& token) {
            add(std::move(rules), { first }, token);
            for (auto& arg : args) found.back().operands.push_back(arg.get());
        }
        void add_literal(auto& expr, const auto& values, const Token& token) {
            add(table::make(expr.site), {}, token);
            for (auto& value : values) add(table::insert, { &expr, value.get() }, token);
        }
        // target = value, target += value, ...
        void add_store(auto& expr, vector<TypedExpr*> target, const Token& token, const vector<rule>& read_rules, const vector<rule>& store_rules) {
            if (expr.operationType == SetType::SET) target.push_back(expr.toStore.get());
            else {
                add(read_rules, target, token);
                add(expr.operationType == SetType::ADD_SET ? table::add : table::arithmetic, { &expr, expr.toStore.get() }, expr.dbgInfo.op);
                target.push_back(&expr);
            }
            add(store_rules, std::move(target), token);
        }

        void visitArithmeticExpr(ArithmeticExpr* expr) override {
            add(expr->opType == ArithmeticOp::ADD ? table::add : table::arithmetic, { expr->lhs.get(), expr->rhs.get() }, expr->dbgInfo.op);
        }
        void visitComparisonExpr(ComparisonExpr* expr) override {
            using enum ComparisonOp;
            // The right side of && and || doesn't always run
            if (expr->opType == AND || expr->opType == OR) return;
            add(expr->opType == EQUAL ? table::equal : expr->opType == NOT_EQUAL ? table::not_equal : table::order,
                { expr->lhs.get(), expr->rhs.get() }, expr->dbgInfo.op);
        }
        void visitInstanceofExpr(InstanceofExpr* expr) override {
            add(table::is(*expr->classType), { expr->lhs.get() }, expr->dbgInfo.op);
        }
        void visitUnaryExpr(UnaryExpr* expr) override {
            add(expr->opType == UnaryOp::NEG ? table::logical_not : table::negate, { expr->rhs.get() }, expr->dbgInfo.op);
        }

        void visitCollectionGet(CollectionGet* expr) override {
            add(table::index, { expr->collection.get(), expr->field.get() }, expr->dbgInfo.accessor);
        }
        void visitCollectionSet(CollectionSet* expr) override {
            add_store(*expr, { expr->collection.get(), expr->field.get() }, expr->dbgInfo.accessor, table::index, table::set_index);
        }
        void visitInstGet(InstGet* expr) override {
            add(table::member(expr->field), { expr->instance.get() }, expr->dbgInfo.field);
        }
        void visitInstSet(InstSet* expr) override {
            add_store(*expr, { expr->instance.get() }, expr->dbgInfo.field, table::member(expr->field), table::set_member(expr->field));
        }

        void visitCallExpr(CallExpr* expr) override { add_call(table::call, expr->callee.get(), expr->args, expr->dbgInfo.paren1); }
        void visitInvokeExpr(InvokeExpr* expr) override {
            add(table::member(expr->field), { expr->inst.get() }, expr->dbgInfo.method);
            add_call(table::call_method(expr->field), expr->inst.get(), expr->args, expr->dbgInfo.paren1);
        }
        void visitNewExpr(NewExpr* expr) override {
            auto& token = expr->dbgInfo.paren1;
            add(table::make(expr->site), {}, token);
            if (!expr->klass->constructor()) return;
            add_call(table::call_method(expr->klass->ctor), expr, expr->args, token);
            // The value is the instance, no matter what the constructor returns
            add(table::make(expr->site), {}, token);
        }
        void visitArrayExpr(ArrayExpr* expr) override {
            add_literal(*expr, expr->fields, expr->dbgInfo.bracket1);
        }
        void visitHashmapExpr(HashmapExpr* expr) override {
            add_literal(*expr, expr->fields | std::views::values, expr->dbgInfo.brace1);
        }

        // These have no operations. Without an override the walker would add the operations of the expressions in them
        void visitVarStore(VarStore*) override {}
        void visitConditionalExpr(ConditionalExpr*) override {}
        void visitCreateClosureExpr(CreateClosureExpr*) override {}
    };
}

vector<operation> CFG::operations(TypedExpr& expr) {
    operation_finder finder;
    expr.accept(&finder);
    return std::move(finder.found);
}

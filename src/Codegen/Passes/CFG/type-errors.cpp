#include "type-errors.h"
#include "outside-code.h"
#include "../TypedAST/build-modules.h"
#include "../../../ErrorHandling/errorHandler.h"
#include "../../../Includes/fmt/format.h"
#include "../../../TypedAST/typed-ast-walker.h"
#include <set>

using namespace CFG;
using namespace types;

static bool never_works(const type& ty, kind_set expected) {
    return !ty.empty() && !ty.intersects(expected);
}

namespace {
    class type_checker : public typed_ast_walker {
        errorHandler::ErrorHandler& _errors;

        void report(TypedExpr& expr, const Token& token, const string& message);

        void check_operands(TypedExpr& expr, const Token& op, const type& lhs, const type& rhs, kind_set expected);
        // For `old op= value`
        void check_compound(TypedExpr& expr, SetType operation, const Token& op, const type& old, const type& value);
        void check_index(TypedExpr& expr, const Token& bracket, const type& collection, const type& index);
        void check_member(TypedExpr& expr, const Token& name, const type& instance, const string& key, bool is_store);
        // param_counts has the number of parameters of every function that callee can be
        void check_call(TypedExpr& expr, const Token& paren, const type& callee, const std::set<size_t>& param_counts, size_t args);
        void check_native_args(CallExpr& expr, const FunctionType& native);
        void check_condition(const TypedExpr& cond, const Token& token);
    public:
        explicit type_checker(errorHandler::ErrorHandler& errors) : _errors(errors) {}

        void visitArithmeticExpr(ArithmeticExpr* expr) override;
        void visitComparisonExpr(ComparisonExpr* expr) override;
        void visitInstanceofExpr(InstanceofExpr* expr) override;
        void visitUnaryExpr(UnaryExpr* expr) override;
        void visitConditionalExpr(ConditionalExpr* expr) override;
        void visitCollectionGet(CollectionGet* expr) override;
        void visitCollectionSet(CollectionSet* expr) override;
        void visitInstGet(InstGet* expr) override;
        void visitInstSet(InstSet* expr) override;
        void visitCallExpr(CallExpr* expr) override;
        void visitInvokeExpr(InvokeExpr* expr) override;
        void visitIfStmt(IfStmt* stmt) override;
        void visitWhileStmt(WhileStmt* stmt) override;

        using typed_ast_walker::walk;
    };
}

void CFG::report_type_errors(const vector<AST::ast_module_ptr>& asts, errorHandler::ErrorHandler& errors) {
    auto modules = build_modules(asts, errors);
    // Sites need to be kept alive for the checker to work properly
    auto this_sites = infer_with_outside_code(modules);
    type_checker checker(errors);
    for (auto& module : modules) {
        for (auto& decl : module->declarations) decl->accept(&checker);
        checker.walk(module->init->block);
    }
}

void type_checker::report(TypedExpr& expr, const Token& token, const string& message) {
    _errors.reportError(message, token);
    expr.exprType = EMPTY;
}

#pragma region Operators

void type_checker::check_operands(TypedExpr& expr, const Token& op, const type& lhs, const type& rhs, kind_set expected) {
    // Both sides have to be of the same kind
    if (lhs.empty() || rhs.empty() || lhs.kinds() & rhs.kinds() & expected) return;
    report(expr, op, fmt::format("Operator '{}' expects two {}, got '{}' and '{}'.", op.getLexeme(),
        expected == NUMBER ? "numbers" : "numbers or two strings", to_string(lhs.kinds()), to_string(rhs.kinds())));
}

void type_checker::check_compound(TypedExpr& expr, SetType operation, const Token& op, const type& old, const type& value) {
    if (operation == SetType::SET) return;
    check_operands(expr, op, old, value, operation == SetType::ADD_SET ? NUMBER | STRING : kind_set(NUMBER));
}

void type_checker::visitArithmeticExpr(ArithmeticExpr* expr) {
    typed_ast_walker::visitArithmeticExpr(expr);
    check_operands(*expr, expr->dbgInfo.op, expr->lhs->exprType, expr->rhs->exprType,
        expr->opType == ArithmeticOp::ADD ? NUMBER | STRING : kind_set(NUMBER));
}

void type_checker::visitComparisonExpr(ComparisonExpr* expr) {
    typed_ast_walker::visitComparisonExpr(expr);
    auto& op = expr->dbgInfo.op;
    auto &lhs = expr->lhs->exprType, &rhs = expr->rhs->exprType;
    switch (expr->opType) {
        case ComparisonOp::AND:
        case ComparisonOp::OR:
            check_condition(*expr->lhs, op);
            return check_condition(*expr->rhs, op);
        case ComparisonOp::EQUAL:
        case ComparisonOp::NOT_EQUAL:
            // A null check that's always false can still make sense, e.g. for a field that this program doesn't use
            if (lhs.subset_of(NIL) || rhs.subset_of(NIL) || lhs.kinds() & rhs.kinds()) return;
            return _errors.reportWarning(fmt::format("'{}' and '{}' are never equal.", to_string(lhs.kinds()), to_string(rhs.kinds())), op);
        default: return check_operands(*expr, op, lhs, rhs, NUMBER);
    }
}

void type_checker::visitInstanceofExpr(InstanceofExpr* expr) {
    typed_ast_walker::visitInstanceofExpr(expr);
    auto& ty = expr->lhs->exprType;
    if (ty.subset_of(NIL) || ty.intersects(INSTANCE)) return;
    _errors.reportWarning(fmt::format("'{}' is never an instance of a class.", to_string(ty.kinds())), expr->dbgInfo.op);
}

void type_checker::visitUnaryExpr(UnaryExpr* expr) {
    typed_ast_walker::visitUnaryExpr(expr);
    auto& ty = expr->rhs->exprType;
    auto& op = expr->dbgInfo.op;
    auto expected = expr->opType == UnaryOp::NEG ? BOOL : NUMBER;
    if (never_works(ty, expected))
        report(*expr, op, fmt::format("Operator '{}' expects a {}, got '{}'.", op.getLexeme(), to_string(expected), to_string(ty.kinds())));
}

void type_checker::check_condition(const TypedExpr& cond, const Token& token) {
    if (!cond.exprType.empty() && cond.exprType.subset_of(NUMBER | STRING))
        _errors.reportWarning("This condition is always true, even 0 and \"\" are.", token);
}

void type_checker::visitConditionalExpr(ConditionalExpr* expr) {
    typed_ast_walker::visitConditionalExpr(expr);
    check_condition(*expr->cond, expr->dbgInfo.questionmark);
}

void type_checker::visitIfStmt(IfStmt* stmt) {
    typed_ast_walker::visitIfStmt(stmt);
    check_condition(*stmt->cond, stmt->dbgInfo.keyword);
}

void type_checker::visitWhileStmt(WhileStmt* stmt) {
    typed_ast_walker::visitWhileStmt(stmt);
    if (stmt->cond) check_condition(*stmt->cond, stmt->dbgInfo.keyword);
}

#pragma endregion

#pragma region Collections and instances

void type_checker::check_index(TypedExpr& expr, const Token& bracket, const type& collection, const type& index) {
    if (collection.empty() || index.empty()) return;
    if (collection.intersects(ARRAY) && index.intersects(NUMBER) || collection.intersects(HASHMAP) && index.intersects(STRING)) return;
    report(expr, bracket, fmt::format("Arrays need a number as index and hashmaps a string, got '{}' with index '{}'.",
        to_string(collection.kinds()), to_string(index.kinds())));
}

void type_checker::visitCollectionGet(CollectionGet* expr) {
    typed_ast_walker::visitCollectionGet(expr);
    check_index(*expr, expr->dbgInfo.accessor, expr->collection->exprType, expr->field->exprType);
}

void type_checker::visitCollectionSet(CollectionSet* expr) {
    typed_ast_walker::visitCollectionSet(expr);
    check_index(*expr, expr->dbgInfo.accessor, expr->collection->exprType, expr->field->exprType);
    check_compound(*expr, expr->operationType, expr->dbgInfo.op, element_type(expr->collection->exprType), expr->toStore->exprType);
}

void type_checker::check_member(TypedExpr& expr, const Token& name, const type& instance, const string& key, bool is_store) {
    if (never_works(instance, INSTANCE))
        return report(expr, name, fmt::format("Expected an instance, got '{}'.", to_string(instance.kinds())));
    // Unknown instances can have any member
    if (instance.has_unknown_site(INSTANCE)) return;
    vector<string> names;
    for (auto klass : classes(instance)) {
        if (klass->fields.contains(key) || (!is_store && klass->methods.contains(key))) return;
        names.push_back(klass->name);
    }
    if (!names.empty()) report(expr, name, fmt::format("Instance of '{}' doesn't contain field{} '{}'.",
        fmt::join(names, "' or '"), is_store ? "" : " or method", name.getLexeme()));
}

void type_checker::visitInstGet(InstGet* expr) {
    typed_ast_walker::visitInstGet(expr);
    check_member(*expr, expr->dbgInfo.field, expr->instance->exprType, expr->field, false);
}

void type_checker::visitInstSet(InstSet* expr) {
    typed_ast_walker::visitInstSet(expr);
    auto& instance = expr->instance->exprType;
    check_member(*expr, expr->dbgInfo.field, instance, expr->field, true);
    check_compound(*expr, expr->operationType, expr->dbgInfo.op, member_type(instance, expr->field), expr->toStore->exprType);
}

#pragma endregion

#pragma region Calls

void type_checker::check_call(TypedExpr& expr, const Token& paren, const type& callee, const std::set<size_t>& param_counts, size_t args) {
    if (never_works(callee, FUNCTION))
        report(expr, paren, fmt::format("Expected a function for a callee, got '{}'.", to_string(callee.kinds())));
    else if (!callee.has_unknown_site(FUNCTION) && !param_counts.empty() && !param_counts.contains(args))
        report(expr, paren, fmt::format("Function expects {} parameters, got {} arguments.", fmt::join(param_counts, " or "), args));
}

void type_checker::check_native_args(CallExpr& expr, const FunctionType& native) {
    if (native.params.size() != expr.args.size()) return;
    for (size_t i = 0; i < expr.args.size(); i++) {
        auto expected = native.params[i].simple();
        for (auto site : native.params[i].sites()) expected = expected | static_cast<generic_param*>(site)->matches;
        auto& arg = expr.args[i]->exprType;
        if (never_works(arg, expected)) report(expr, expr.dbgInfo.paren1, fmt::format("Argument {} of '{}' has to be '{}', got '{}'.",
            i + 1, native.name, to_string(expected), to_string(arg.kinds())));
    }
}

void type_checker::visitCallExpr(CallExpr* expr) {
    typed_ast_walker::visitCallExpr(expr);
    auto& callee = expr->callee->exprType;
    std::set<size_t> param_counts;
    for (auto func : functions(callee)) param_counts.insert(func->params.size());
    check_call(*expr, expr->dbgInfo.paren1, callee, param_counts, expr->args.size());
    if (auto func = single_function(callee); func && func->is_native) check_native_args(*expr, *func);
}

void type_checker::visitInvokeExpr(InvokeExpr* expr) {
    typed_ast_walker::visitInvokeExpr(expr);
    auto& instance = expr->inst->exprType;
    check_member(*expr, expr->dbgInfo.method, instance, expr->field, false);
    std::set<size_t> param_counts;
    for (auto klass : classes(instance)) {
        // `this` isn't written at the call
        if (auto method = klass->methods.find(expr->field); method != klass->methods.end())
            param_counts.insert(method->second.func->params.size() - 1);
        if (auto field = klass->fields.find(expr->field); field != klass->fields.end())
            for (auto func : functions(field->second.values)) param_counts.insert(func->params.size());
    }
    check_call(*expr, expr->dbgInfo.paren1, member_type(instance, expr->field), param_counts, expr->args.size());
}

#pragma endregion

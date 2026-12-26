#include "type-errors.h"
#include "outside-code.h"
#include "../TypedAST/build-modules.h"
#include "../../../ErrorHandling/errorHandler.h"
#include "../../../Includes/fmt/format.h"
#include "../../../TypedAST/operations.h"
#include "../../../TypedAST/typed-ast-walker.h"
#include <set>

using namespace CFG;
using namespace types;

static string call_message(const operation& call, const vector<type>& operand_types) {
    std::set<size_t> param_counts;
    for (auto& params : accepted_operands(call.rules, operand_types[0])) {
        param_counts.insert(params.size() - 1);
        if (params.size() != operand_types.size()) continue;
        for (size_t i = 1; i < params.size(); i++) if (!operand_types[i].intersects(params[i].kinds())) return fmt::format(
            "Argument {} of '{}' has to be '{}', got '{}'.", i, single_function(params[0])->name, to_string(params[i].kinds()), to_string(operand_types[i].kinds()));
    }
    if (!param_counts.empty())
        return fmt::format("Function expects {} parameters, got {} arguments.", fmt::join(param_counts, " or "), operand_types.size() - 1);
    auto& method = call.rules[0].member;
    auto callee = method.empty() ? operand_types[0] : member_type(operand_types[0], method);
    return fmt::format("Expected a function for a callee, got '{}'.", to_string(callee.kinds()));
}

static string member_message(const string& member, const type& instance, bool is_store) {
    vector<string> names;
    for (auto klass : classes(instance)) names.push_back(klass->name);
    if (names.empty()) return fmt::format("Expected an instance, got '{}'.", to_string(instance.kinds()));
    return fmt::format("Instance of '{}' doesn't contain field{} '{}'.", fmt::join(names, "' or '"), is_store ? "" : " or method", member);
}

static string operator_message(const operation& op, const vector<type>& operand_types) {
    // E.g. (number, null)
    auto show = [](const vector<type>& operand_types) {
        vector<string> kinds;
        for (auto& operand : operand_types) kinds.push_back(to_string(operand.kinds()));
        return fmt::format("({})", fmt::join(kinds, ", "));
    };
    std::set<string> expected;
    for (auto& types : accepted_operands(op.rules, operand_types[0])) expected.insert(show(types));
    return fmt::format("Operator '{}' expects {}, got {}.", op.token.getLexeme(), fmt::join(expected, " or "), show(operand_types));
}

static string error_message(const operation& op, const vector<type>& operand_types) {
    if (op.rules[0].is_call) return call_message(op, operand_types);
    if (auto& member = op.rules[0].member; !member.empty()) return member_message(member, operand_types[0], operand_types.size() == 2);
    return operator_message(op, operand_types);
}

// These have their own warnings. They leave out checks that can make sense although they always give the same in this
// program, e.g. for null
static bool is_comparison(const TypedExpr& expr) {
    if (expr.type == NodeType::UNARY) return is_comparison(*static_cast<const UnaryExpr&>(expr).rhs);
    return expr.type == NodeType::COMPARISON || expr.type == NodeType::INSTANCEOF;
}

namespace {
    class type_checker : public typed_ast_walker {
        errorHandler::ErrorHandler& _errors;

        // Reports an operation that never works, only the first one in an expression
        void check_operations(TypedExpr& expr) {
            for (auto& op : operations(expr)) {
                auto operand_types = op.operand_types(), narrowed = operand_types;
                expr.exprType = apply(op.rules, narrowed).first;
                // An operation never runs if one of its operands has no value
                if (std::ranges::none_of(narrowed, &type::empty) || std::ranges::any_of(operand_types, &type::empty)) continue;
                _errors.reportError(error_message(op, operand_types), op.token);
                // Code that uses the result isn't reported too
                expr.exprType = EMPTY;
                return;
            }
        }

        void check_equal(const type& lhs, const type& rhs, const Token& token) {
            // A null check that's always false can still make sense, e.g. for a field that this program doesn't use
            if (lhs.subset_of(NIL) || rhs.subset_of(NIL) || lhs.kinds() & rhs.kinds()) return;
            _errors.reportWarning(fmt::format("'{}' and '{}' are never equal.", to_string(lhs.kinds()), to_string(rhs.kinds())), token);
        }

        // if_true and if_false name the code that only runs if the condition is true or false, empty if there is none
        void check_condition(const TypedExpr& cond, const Token& token, std::string_view if_true, std::string_view if_false) {
            auto& type = cond.exprType;
            if (type.empty() || is_comparison(cond)) return;
            if (type.subset_of(NUMBER | STRING)) return _errors.reportWarning("This condition is always true, even 0 and \"\" are.", token);
            if (!type.intersects(FALSY) && !if_false.empty())
                _errors.reportWarning(fmt::format("This condition is always true, {} never runs.", if_false), token);
            if (!type.intersects(TRUTHY) && !if_true.empty())
                _errors.reportWarning(fmt::format("This condition is always false, {} never runs.", if_true), token);
        }

        void visitComparisonExpr(ComparisonExpr* expr) override {
            typed_ast_walker::visitComparisonExpr(expr);
            auto& op = expr->dbgInfo.op;
            switch (expr->opType) {
                case ComparisonOp::AND:
                    check_condition(*expr->lhs, op, "the right side", "");
                    return check_condition(*expr->rhs, op, "", "");
                case ComparisonOp::OR:
                    check_condition(*expr->lhs, op, "", "the right side");
                    return check_condition(*expr->rhs, op, "", "");
                case ComparisonOp::EQUAL:
                case ComparisonOp::NOT_EQUAL:
                    return check_equal(expr->lhs->exprType, expr->rhs->exprType, op);
                default: return;
            }
        }
        void visitInstanceofExpr(InstanceofExpr* expr) override {
            typed_ast_walker::visitInstanceofExpr(expr);
            auto& ty = expr->lhs->exprType;
            if (ty.subset_of(NIL) || ty.intersects(INSTANCE)) return;
            _errors.reportWarning(fmt::format("'{}' is never an instance of a class.", to_string(ty.kinds())), expr->dbgInfo.op);
        }
        void visitConditionalExpr(ConditionalExpr* expr) override {
            typed_ast_walker::visitConditionalExpr(expr);
            check_condition(*expr->cond, expr->dbgInfo.questionmark, "the first value", "the second value");
        }
        void visitIfStmt(IfStmt* stmt) override {
            typed_ast_walker::visitIfStmt(stmt);
            check_condition(*stmt->cond, stmt->dbgInfo.keyword, "the branch", stmt->elseBlock.stmts.empty() ? "" : "the else branch");
        }
        void visitWhileStmt(WhileStmt* stmt) override {
            typed_ast_walker::visitWhileStmt(stmt);
            if (stmt->cond) check_condition(*stmt->cond, stmt->dbgInfo.keyword, "the loop", "");
        }
        void visitSwitchStmt(SwitchStmt* stmt) override {
            typed_ast_walker::visitSwitchStmt(stmt);
            for (auto& [constant, index] : stmt->constants)
                check_equal(stmt->cond->exprType, literal_kind(constant), stmt->dbgInfo.cases[index]);
        }

        void walk(const exprPtr& expr) override {
            typed_ast_walker::walk(expr);
            if (expr) check_operations(*expr);
        }
    public:
        explicit type_checker(errorHandler::ErrorHandler& errors) : _errors(errors) {}
        using typed_ast_walker::walk;
    };
}

void CFG::report_type_errors(const vector<AST::ast_module_ptr>& asts, errorHandler::ErrorHandler& errors) {
    auto modules = build_modules(asts, errors);
    infer_with_outside_code(modules);
    type_checker checker(errors);
    for (auto& module : modules) checker.walk(*module);
}

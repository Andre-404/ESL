#include "type-errors.h"
#include "outside-code.h"
#include "../TypedAST/build-modules.h"
#include "../../../ErrorHandling/error-handler.h"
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
    return fmt::format("Operator '{}' expects {}, got {}.", op.token.get_lexeme(), fmt::join(expected, " or "), show(operand_types));
}

static string error_message(const operation& op, const vector<type>& operand_types) {
    if (op.rules[0].is_call) return call_message(op, operand_types);
    if (auto& member = op.rules[0].member; !member.empty()) return member_message(member, operand_types[0], operand_types.size() == 2);
    return operator_message(op, operand_types);
}

// These have their own warnings. They leave out checks that can make sense although they always give the same in this
// program, e.g. for null
static bool is_comparison(const typed_expr& expr) {
    if (expr.type == node_type::UNARY) return is_comparison(*static_cast<const unary_expr&>(expr).rhs);
    return expr.type == node_type::COMPARISON || expr.type == node_type::INSTANCEOF;
}

namespace {
    class type_checker : public typed_ast_walker {
        error_handling::error_handler& _errors;

        // Reports an operation that never works, only the first one in an expression
        void check_operations(typed_expr& expr) {
            for (auto& op : operations(expr)) {
                auto operand_types = op.operand_types(), narrowed = operand_types;
                expr.expr_type = apply(op.rules, narrowed);
                // An operation never runs if one of its operands has no value
                if (std::ranges::none_of(narrowed, &type::empty) || std::ranges::any_of(operand_types, &type::empty)) continue;
                _errors.report_error(error_message(op, operand_types), op.token);
                // Code that uses the result isn't reported too
                expr.expr_type = EMPTY;
                return;
            }
        }

        void check_equal(const type& lhs, const type& rhs, const Token& token) {
            // A null check that's always false can still make sense, e.g. for a field that this program doesn't use
            if (lhs.subset_of(NIL) || rhs.subset_of(NIL) || lhs.kinds() & rhs.kinds()) return;
            _errors.report_warning(fmt::format("'{}' and '{}' are never equal.", to_string(lhs.kinds()), to_string(rhs.kinds())), token);
        }

        // if_true and if_false name the code that only runs if the condition is true or false, empty if there is none
        void check_condition(const typed_expr& cond, const Token& token, std::string_view if_true, std::string_view if_false) {
            auto& type = cond.expr_type;
            if (type.empty() || is_comparison(cond)) return;
            if (type.subset_of(NUMBER | STRING)) return _errors.report_warning("This condition is always true, even 0 and \"\" are.", token);
            if (!type.intersects(FALSY) && !if_false.empty())
                _errors.report_warning(fmt::format("This condition is always true, {} never runs.", if_false), token);
            if (!type.intersects(TRUTHY) && !if_true.empty())
                _errors.report_warning(fmt::format("This condition is always false, {} never runs.", if_true), token);
        }

        void visit(comparison_expr& expr) override {
            typed_ast_walker::visit(expr);
            auto& op = expr.dbg_info.op;
            switch (expr.op_type) {
                case comparison_op::AND:
                    check_condition(*expr.lhs, op, "the right side", "");
                    return check_condition(*expr.rhs, op, "", "");
                case comparison_op::OR:
                    check_condition(*expr.lhs, op, "", "the right side");
                    return check_condition(*expr.rhs, op, "", "");
                case comparison_op::EQUAL:
                case comparison_op::NOT_EQUAL:
                    return check_equal(expr.lhs->expr_type, expr.rhs->expr_type, op);
                default: return;
            }
        }
        void visit(instanceof_expr& expr) override {
            typed_ast_walker::visit(expr);
            auto& ty = expr.lhs->expr_type;
            if (ty.subset_of(NIL) || ty.intersects(INSTANCE)) return;
            _errors.report_warning(fmt::format("'{}' is never an instance of a class.", to_string(ty.kinds())), expr.dbg_info.op);
        }
        void visit(conditional_expr& expr) override {
            typed_ast_walker::visit(expr);
            check_condition(*expr.cond, expr.dbg_info.questionmark, "the first value", "the second value");
        }
        void visit(if_stmt& stmt) override {
            typed_ast_walker::visit(stmt);
            check_condition(*stmt.cond, stmt.dbg_info.keyword, "the branch", stmt.else_block.stmts.empty() ? "" : "the else branch");
        }
        void visit(while_stmt& stmt) override {
            typed_ast_walker::visit(stmt);
            if (stmt.cond) check_condition(*stmt.cond, stmt.dbg_info.keyword, "the loop", "");
        }
        void visit(switch_stmt& stmt) override {
            typed_ast_walker::visit(stmt);
            for (auto& [constant, index] : stmt.constants)
                check_equal(stmt.cond->expr_type, literal_kind(constant), stmt.dbg_info.cases[index]);
        }

        void walk(const expr_ptr& expr) override {
            typed_ast_walker::walk(expr);
            if (expr) check_operations(*expr);
        }
    public:
        explicit type_checker(error_handling::error_handler& errors) : _errors(errors) {}
        using typed_ast_walker::walk;
    };
}

void CFG::report_type_errors(const vector<AST::ast_module_ptr>& asts, error_handling::error_handler& errors) {
    auto modules = build_modules(asts, errors);
    infer_with_outside_code(modules);
    type_checker checker(errors);
    for (auto& module : modules) checker.walk(*module);
}

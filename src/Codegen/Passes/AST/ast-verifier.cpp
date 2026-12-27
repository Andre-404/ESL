#include "ast-verifier.h"
#include "../../../AST/ast-walker.h"
#include "../../../ErrorHandling/error-handler.h"
#include "../../../Includes/fmt/format.h"
#include <span>
#include <utility>

using namespace AST;
using enum token_type;

static bool is_comparison(const Token& op) {
    return op.type == LESS || op.type == LESS_EQUAL || op.type == GREATER || op.type == GREATER_EQUAL;
}

// Keyword of the statement that always leaves node, null if the code after node can run
static const Token* find_exit(const ast_node_ptr& node) {
    if (!node) return nullptr;
    if (auto jump = as<jump_stmt>(node)) return &jump->keyword;
    if (auto ret = as<return_stmt>(node)) return &ret->keyword;
    if (auto branch = as<if_stmt>(node))
        return find_exit(branch->then_branch) && find_exit(branch->else_branch) ? &branch->keyword : nullptr;
    if (auto block = as<block_stmt>(node)) {
        for (auto& stmt : block->statements)
            if (auto exit = find_exit(stmt)) return exit;
    }
    return nullptr;
}

// Operator of an assignment with '=', null for any other node
static const Token* find_assignment(const ast_node_ptr& node) {
    if (!node) return nullptr;
    const Token* op = nullptr;
    if (auto var = as<assignment_expr>(node)) op = &var->op;
    else if (auto field = as<set_field_expr>(node)) op = &field->op;
    else if (auto index = as<set_index_expr>(node)) op = &index->op;
    return op && op->type == EQUAL ? op : nullptr;
}

// Token to point at if node does nothing but give a value, null if it can do more
static const Token* find_unused_value(const ast_node_ptr& node) {
    // `a && f()` is a way to call f only if a is true
    if (auto binary = as<binary_expr>(node)) return binary->op.type == AND || binary->op.type == OR ? nullptr : &binary->op;
    if (auto unary = as<unary_expr>(node)) return unary->is_prefix ? &unary->op : nullptr;
    if (auto instance = as<instanceof_expr>(node)) return &instance->op;
    if (auto field = as<field_access_expr>(node)) return &field->field;
    if (auto index = as<index_expr>(node)) return &index->bracket;
    if (auto literal = as<literal_expr>(node)) return &literal->token;
    if (auto name = as<name_expr>(node)) return &name->name.ident;
    return nullptr;
}

namespace {
    class ast_verifier : public ast_walker {
        enum class function_type { none, function, constructor };

        // The innermost function, needed because of lambda definitions inside of functions
        struct function {
            function_type type = function_type::none;
            int loop_depth = 0;
            int switch_depth = 0;
        };

        error_handling::error_handler& _errors;
        function _function;
        bool _in_class = false;

        // Names, keys or case constants found so far
        using name_table = unordered_map<string, Token>;
        // Reports name and returns false if it's already in the table
        bool declare(name_table& names, const Token& name, string_view redefined, string_view first) {
            string key = name.get_lexeme();
            // 1 and 1.0 are the same number
            if (name.type == NUMBER) key = fmt::format("{}", std::stod(key));
            auto [it, is_new] = names.try_emplace(key, name);
            if (is_new) return true;
            _errors.report_error(redefined, name);
            _errors.report_error(first, it->second);
            it->second = name;
            return false;
        }

        void walk_function(block_stmt& body, function_type type) {
            function outer = std::exchange(_function, { type });
            visit(body);
            _function = outer;
        }
        void walk_loop(auto& loop) {
            check_condition(loop.condition);
            _function.loop_depth++;
            ast_walker::visit(loop);
            _function.loop_depth--;
        }

        void check_condition(const ast_node_ptr& condition) {
            if (auto op = find_assignment(condition))
                _errors.report_warning("This assigns a value, use '==' to compare.", *op);
        }
        void check_unreachable(std::span<const ast_node_ptr> stmts) {
            for (size_t i = 0; i + 1 < stmts.size(); i++) {
                auto exit = find_exit(stmts[i]);
                if (!exit) continue;
                _errors.report_warning("The code after this can never run.", *exit);
                return;
            }
        }
    public:
        explicit ast_verifier(error_handling::error_handler& errors) : _errors(errors) {}

        void run(ast_module& module) {
            name_table names;
            for (auto decl : module.top_declarations)
                declare(names, decl->get_name(), "Redefinition of name.", "Name first defined here.");
            walk(module.stmts);
            // Names that are both exported and imported
            for (auto decl : module.exports) {
                auto it = module.imported_names.find(decl->get_name().get_lexeme());
                if (it == module.imported_names.end()) continue;
                _errors.report_error(fmt::format("Ambiguous definition, symbol '{}' defined in '{}' and redefined here, "
                    "consider using an alias when importing.", it->first, it->second->name), decl->get_name());
            }
        }

        void visit(binary_expr& expr) override {
            if (auto left = as<binary_expr>(expr.left); left && is_comparison(left->op) && is_comparison(expr.op))
                _errors.report_warning("Comparisons like 'X<=Y<=Z' don't have their mathematical meaning.", expr.op);
            ast_walker::visit(expr);
        }
        void visit(struct_literal& expr) override {
            name_table keys;
            for (auto& entry : expr.fields) declare(keys, entry.name, "Duplicate key.", "Key first used here.");
            ast_walker::visit(expr);
        }
        void visit(name_expr& expr) override {
            if (expr.name.ident.type == THIS && !_in_class)
                _errors.report_error("Can't use keyword 'this' outside of a class.", expr.name.ident);
        }

        void visit(func_literal& expr) override { walk_function(*expr.body, function_type::function); }
        void visit(func_decl& decl) override { walk_function(*decl.body, function_type::function); }
        void visit(class_decl& decl) override {
            if (decl.superclass && !decl.superclass->module && decl.superclass->ident.equals(decl.name))
                _errors.report_error("A class can't inherit from itself.", decl.superclass->ident);

            _in_class = true;
            name_table methods, fields;
            for (auto& method : decl.methods) {
                const Token& name = method.method->name;
                bool is_constructor = name.equals(decl.name);
                walk_function(*method.method->body, is_constructor ? function_type::constructor : function_type::function);
                declare(methods, name, "Redefinition of method.", "Method first defined here.");
                if (is_constructor && !method.is_public)
                    _errors.report_warning("Constructor isn't declared pub, won't be called when creating class.", name);
            }
            _in_class = false;

            for (auto& [_, field] : decl.fields) {
                if (!declare(fields, field, "Field redefinition.", "Field first defined here.")) continue;
                auto method = methods.find(field.get_lexeme());
                if (method == methods.end()) continue;
                bool method_first = field.str.start > method->second.str.start;
                _errors.report_error(method_first ? "Method redefined as a field." : "Field redefined as a method.", field);
                _errors.report_error(method_first ? "Method first defined here." : "Field first defined here.", method->second);
            }
        }

        void visit(expr_stmt& stmt) override {
            // A macro used as a statement can expand to a plain value
            if (auto token = find_unused_value(stmt.expr); token && !token->is_part_of_macro)
                _errors.report_warning("The value of this expression is never used.", *token);
            ast_walker::visit(stmt);
        }
        void visit(block_stmt& stmt) override {
            check_unreachable(stmt.statements);
            ast_walker::visit(stmt);
        }
        void visit(if_stmt& stmt) override {
            check_condition(stmt.condition);
            ast_walker::visit(stmt);
        }
        void visit(while_stmt& stmt) override { walk_loop(stmt); }
        void visit(for_stmt& stmt) override { walk_loop(stmt); }
        void visit(switch_stmt& stmt) override {
            bool has_default = false;
            name_table constants;
            for (auto& _case : stmt.cases) {
                if (_case->case_type.type == DEFAULT && std::exchange(has_default, true))
                    _errors.report_error("Only 1 default case is allowed inside a switch statement.", _case->case_type);
                for (auto& constant : _case->constants)
                    declare(constants, constant, "Duplicate case value.", "Value already in a case here.");
            }
            _function.switch_depth++;
            ast_walker::visit(stmt);
            _function.switch_depth--;
        }
        void visit(case_stmt& _case) override {
            // Without the implicit break at the end
            check_unreachable(std::span(_case.stmts).first(_case.stmts.size() - 1));
            ast_walker::visit(_case);
        }
        void visit(jump_stmt& stmt) override {
            const Token& keyword = stmt.keyword;
            auto [_, loop_depth, switch_depth] = _function;
            if (keyword.type == BREAK && loop_depth == 0 && switch_depth == 0)
                _errors.report_error("Cannot use 'break' outside of loops or switch statements.", keyword);
            if (keyword.type == CONTINUE && loop_depth == 0)
                _errors.report_error("Cannot use 'continue' outside of loops.", keyword);
            if (keyword.type == ADVANCE && switch_depth == 0)
                _errors.report_error("Cannot use 'advance' outside of switch statements.", keyword);
        }
        void visit(return_stmt& stmt) override {
            if (_function.type == function_type::none)
                _errors.report_error("Can't return from top-level code.", stmt.keyword);
            if (_function.type == function_type::constructor && stmt.expr)
                _errors.report_error("Can't return a value from a constructor.", stmt.keyword);
            ast_walker::visit(stmt);
        }
    };
}

void AST::verify(vector<ast_module_ptr>& modules, error_handling::error_handler& errors) {
    for (auto& module : modules) ast_verifier(errors).run(*module);
}

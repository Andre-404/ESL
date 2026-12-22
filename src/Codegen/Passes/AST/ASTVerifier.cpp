#include "ASTVerifier.h"
#include "../../../AST/ast-walker.h"
#include "../../../ErrorHandling/errorHandler.h"
#include "../../../Includes/fmt/format.h"
#include <algorithm>

using namespace AST;
using enum TokenType;

static bool is_comparison(const Token& op) {
    return op.type == LESS || op.type == LESS_EQUAL || op.type == GREATER || op.type == GREATER_EQUAL;
}

namespace {
    class ast_verifier : public ast_walker {
        errorHandler::ErrorHandler& _errors;
        int _loop_depth = 0;
        int _switch_depth = 0;

        // Names declared so far
        using name_table = unordered_map<string, Token>;
        // Reports name and returns false if it's already in the table
        bool declare(name_table& names, const Token& name, const string& redefined, const string& first) {
            auto [it, is_new] = names.try_emplace(name.getLexeme(), name);
            if (is_new) return true;
            _errors.reportError(redefined, name);
            _errors.reportError(first, it->second);
            it->second = name;
            return false;
        }
    public:
        explicit ast_verifier(errorHandler::ErrorHandler& errors) : _errors(errors) {}

        void run(ast_module& module) {
            name_table names;
            for (auto decl : module.top_declarations) {
                string name = decl->get_name().getLexeme();
                declare(names, decl->get_name(), fmt::format("Error, redefinition of {}.", name),
                    fmt::format("Error, {} already defined.", name));
            }
            walk(module.stmts);
            // Names that are both exported and imported
            for (auto decl : module.exports) {
                auto it = module.imported_names.find(decl->get_name().getLexeme());
                if (it == module.imported_names.end()) continue;
                _errors.reportError(fmt::format("Ambiguous definition, symbol '{}' defined in '{}' and redefined here, "
                    "consider using an alias when importing.", it->first, it->second->name), decl->get_name());
            }
        }

        void visit(binary_expr& expr) override {
            // TODO: move this to SemanticVerifer
            if (auto left = as<binary_expr>(expr.left); left && is_comparison(left->op) && is_comparison(expr.op))
                _errors.reportWarning("Comparisons like 'X<=Y<=Z' don't have their mathematical meaning.", expr.op);
            ast_walker::visit(expr);
        }

        void visit(class_decl& decl) override {
            ast_walker::visit(decl);
            name_table methods, fields;
            for (auto& method : decl.methods) {
                const Token& name = method.method->name;
                declare(methods, name, "Redefinition of method.", "Method first defined here.");
                if (name.equals(decl.name))
                    _errors.reportWarning("Constructor isn't declared pub, won't be called when creating class.", name);
            }
            for (auto& [_, field] : decl.fields) {
                if (!declare(fields, field, "Field redefinition.", "Field first defined here.")) continue;
                auto method = methods.find(field.getLexeme());
                if (method == methods.end()) continue;
                bool method_first = field.str.start > method->second.str.start;
                _errors.reportError(method_first ? "Method redefined as a field." : "Field redefined as a method.", field);
                _errors.reportError(method_first ? "Method first defined here." : "Field first defined here.", method->second);
            }
        }

        void visit(while_stmt& stmt) override {
            _loop_depth++;
            ast_walker::visit(stmt);
            _loop_depth--;
        }
        void visit(for_stmt& stmt) override {
            _loop_depth++;
            ast_walker::visit(stmt);
            _loop_depth--;
        }
        void visit(switch_stmt& stmt) override {
            _switch_depth++;
            bool has_default = false;
            for (auto& _case : stmt.cases) {
                if (_case->case_type.type != DEFAULT) continue;
                if (std::exchange(has_default, true))
                    _errors.reportError("Only 1 default case is allowed inside a switch statement.", _case->case_type);
            }
            ast_walker::visit(stmt);
            _switch_depth--;
        }
        void visit(case_stmt& _case) override {
            auto& constants = _case.constants;
            for (auto it = constants.begin(); it != constants.end(); ++it) {
                auto first = std::find_if(constants.begin(), it, [&](auto& constant) { return constant.equals(*it); });
                if (first == it) continue;
                _errors.reportError("Duplicate case value.", *it);
                _errors.reportError("Value already in a case here.", *first);
            }
            ast_walker::visit(_case);
        }

        void visit(jump_stmt& stmt) override {
            const Token& keyword = stmt.keyword;
            if (keyword.type == BREAK && _loop_depth == 0 && _switch_depth == 0)
                _errors.reportError("Cannot use 'break' outside of loops or switch statements.", keyword);
            if (keyword.type == CONTINUE && _loop_depth == 0)
                _errors.reportError("Cannot use 'continue' outside of loops.", keyword);
            if (keyword.type == ADVANCE && _switch_depth == 0)
                _errors.reportError("Cannot use 'advance' outside of switch statements.", keyword);
        }
    };
}

void AST::verify(vector<ast_module_ptr>& modules, errorHandler::ErrorHandler& errors) {
    for (auto& module : modules) ast_verifier(errors).run(*module);
}

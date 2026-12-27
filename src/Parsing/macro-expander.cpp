#include "macro-expander.h"
#include "../AST/ast-walker.h"
#include "../Includes/fmt/format.h"

using namespace AST;

namespace {
    class macro_expander : public ast_walker {
        static constexpr int recursion_limit = 128;

        const macro_table& _macros;
        error_handling::error_handler& _errors;
        int _depth = 0;
        // Set by a visited macro call, takes the call's place in the tree
        ast_node_ptr _expansion;
    public:
        macro_expander(const macro_table& macros, error_handling::error_handler& errors) : _macros(macros), _errors(errors) {}

        void child(ast_node_ptr& node) override {
            ast_walker::child(node);
            if (_expansion) node = std::exchange(_expansion, nullptr);
        }

        void visit(macro_expr& expr) override {
            if (++_depth >= recursion_limit) {
                report(&_errors, expr.macro_name, fmt::format("Macro recursion limit({}) reached.", recursion_limit));
                throw parse_error { .macro_limit_reached = true };
            }
            try {
                auto& macro = _macros.at(expr.macro_name.get_lexeme());
                ast_node_ptr expansion = macro.expand(expr.args, expr.macro_name, _macros, _errors);
                child(expansion);
                _expansion = std::move(expansion);
            }
            catch (const parse_error& e) {
                if (!e.macro_limit_reached) report(&_errors, expr.macro_name, "Note: in expansion of macro");
                throw;
            }
            _depth--;
        }

        // Macro calls in field accesses, indices and the target of an assignment aren't expanded
        void visit(set_field_expr& expr) override { walk(expr.value); }
        void visit(set_index_expr& expr) override { walk(expr.value); }
        void visit(field_access_expr& expr) override {}
        void visit(index_expr& expr) override {}
    };
}

void AST::expand_macros(ast_module& module, const macro_table& macros, error_handling::error_handler& errors) {
    for (auto& stmt : module.stmts) {
        try {
            macro_expander(macros, errors).child(stmt);
        }
        catch (const parse_error&) {}
    }
}

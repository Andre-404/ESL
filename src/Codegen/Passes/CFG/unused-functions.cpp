#include "unused-functions.h"
#include "../../../ErrorHandling/error-handler.h"
#include "../../../Includes/fmt/format.h"
#include "../../../TypedAST/typed-ast-walker.h"

using namespace CFG;
using types::class_type;

namespace {
    class usage_walker : public typed_ast_walker {
        error_handling::error_handler& _errors;
        ankerl::unordered_dense::set<const types::function_type*> _functions;
        // Keys of the members that are used
        ankerl::unordered_dense::set<string> _members;

        void report(const Token& name) {
            _errors.report_warning(fmt::format("'{}' is never used.", name.get_lexeme()), name);
        }

        void visit(var_read& expr) override { use(*expr.var); }
        void visit(inst_get& expr) override {
            typed_ast_walker::visit(expr);
            _members.insert(expr.field);
        }
        void visit(invoke_expr& expr) override {
            typed_ast_walker::visit(expr);
            _members.insert(expr.field);
        }
        void visit(func_decl& decl) override {
            if (_functions.contains(decl.fn->fn_ty.get())) walk(decl.fn->block);
            else report(decl.dbg_info.name);
        }
        void visit(class_decl& decl) override {
            // Methods can use each other in any order, so this goes through all of them first
            typed_ast_walker::visit(decl);
            for (auto& [key, method] : decl.methods) {
                auto& dbg = method.first.dbg;
                // The parent can call an override
                bool is_override = dbg.overrides.type == token_type::OVERRIDE;
                if (!class_type::is_public(key) && !is_override && !_members.contains(key)) report(dbg.name);
            }
        }
    public:
        explicit usage_walker(error_handling::error_handler& errors) : _errors(errors) {}

        void use(const var_decl& var) { for (auto func : types::functions(var.decl_type)) _functions.insert(func); }
        using typed_ast_walker::walk;
    };
}

void CFG::report_unused_functions(const vector<typed_module_ptr>& modules, error_handling::error_handler& errors) {
    usage_walker walker(errors);
    // Functions are only used by themselves and by code that comes after them, so this goes backwards
    for (auto& module : modules | std::views::reverse) {
        for (auto& symbol : module->exports | std::views::values)
            if (auto var = std::get_if<shared_ptr<var_decl>>(&symbol)) walker.use(**var);
        walker.walk(module->init->block);
        for (auto& decl : module->declarations | std::views::reverse) decl->accept(walker);
    }
}

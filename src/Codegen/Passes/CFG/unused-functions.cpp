#include "unused-functions.h"
#include "../../../ErrorHandling/errorHandler.h"
#include "../../../Includes/fmt/format.h"
#include "../../../TypedAST/typed-ast-walker.h"

using namespace CFG;
using types::ClassType;

namespace {
    class usage_walker : public typed_ast_walker {
        errorHandler::ErrorHandler& _errors;
        ankerl::unordered_dense::set<const types::FunctionType*> _functions;
        // Keys of the members that are used
        ankerl::unordered_dense::set<string> _members;

        void report(const Token& name) {
            _errors.reportWarning(fmt::format("'{}' is never used.", name.getLexeme()), name);
        }

        void visitVarRead(VarRead* expr) override { use(*expr->varPtr); }
        void visitInstGet(InstGet* expr) override {
            typed_ast_walker::visitInstGet(expr);
            _members.insert(expr->field);
        }
        void visitInvokeExpr(InvokeExpr* expr) override {
            typed_ast_walker::visitInvokeExpr(expr);
            _members.insert(expr->field);
        }
        void visitFuncDecl(FuncDecl* decl) override {
            if (_functions.contains(decl->fn->fnTy.get())) walk(decl->fn->block);
            else report(decl->dbgInfo.name);
        }
        void visitClassDecl(ClassDecl* decl) override {
            // Methods can use each other in any order, so this goes through all of them first
            typed_ast_walker::visitClassDecl(decl);
            for (auto& [key, method] : decl->methods) {
                auto& dbg = method.first.dbg;
                // The parent can call an override
                bool is_override = dbg.overrides.type == TokenType::OVERRIDE;
                if (!ClassType::is_public(key) && !is_override && !_members.contains(key)) report(dbg.name);
            }
        }
    public:
        explicit usage_walker(errorHandler::ErrorHandler& errors) : _errors(errors) {}

        void use(const VarDecl& var) { for (auto func : types::functions(var.declType)) _functions.insert(func); }
        using typed_ast_walker::walk;
    };
}

void CFG::report_unused_functions(const vector<typed_module_ptr>& modules, errorHandler::ErrorHandler& errors) {
    usage_walker walker(errors);
    // Functions are only used by themselves and by code that comes after them, so this goes backwards
    for (auto& module : modules | std::views::reverse) {
        for (auto& symbol : module->exports | std::views::values)
            if (auto var = std::get_if<shared_ptr<VarDecl>>(&symbol)) walker.use(**var);
        walker.walk(module->init->block);
        for (auto& decl : module->declarations | std::views::reverse) decl->accept(&walker);
    }
}

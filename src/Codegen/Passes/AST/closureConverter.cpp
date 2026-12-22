#include "closureConverter.h"
#include "../../../AST/ast-walker.h"
#include <algorithm>

using namespace AST;

// 'this' is declared with an identifier token, so the types of the tokens can differ
static bool same_name(const Token& a, const Token& b) { return a.getLexeme() == b.getLexeme(); }

namespace {
    class closure_converter : public ast_walker {
        struct local {
            ast_var* var;
            int depth;
        };
        struct function {
            function* enclosing = nullptr;
            // 0 at the top level of a module
            int scope_depth = 0;
            vector<local> locals;
            vector<free_var> free_vars;
        };
        function* _current = nullptr;
        free_var_map _free_vars;

        void begin_scope() { _current->scope_depth++; }
        void end_scope() {
            _current->scope_depth--;
            std::erase_if(_current->locals, [&](auto& local) { return local.depth > _current->scope_depth; });
        }

        void declare_local(ast_var& var) {
            // The typed AST pass reports redeclarations
            for (auto& [other, depth] : _current->locals)
                if (depth == _current->scope_depth && same_name(other->name, var.name)) return;
            var.type = ast_var_type::LOCAL;
            _current->locals.emplace_back(&var, _current->scope_depth);
        }

        // Index of the innermost local with the name, -1 if there is none
        static int resolve_local(const function& func, const Token& name) {
            for (int i = func.locals.size() - 1; i >= 0; i--)
                if (same_name(func.locals[i].var->name, name)) return i;
            return -1;
        }
        // Index in the function's free variables, -1 if no enclosing function has a local with the name
        // Every function in between captures the variable too
        static int resolve_free_var(function& func, const Token& name) {
            if (!func.enclosing) return -1;
            int index = resolve_local(*func.enclosing, name);
            bool is_local = index != -1;
            if (is_local) func.enclosing->locals[index].var->type = ast_var_type::FREEVAR;
            else index = resolve_free_var(*func.enclosing, name);
            if (index == -1) return -1;

            auto& vars = func.free_vars;
            auto it = std::ranges::find_if(vars, [&](auto& var) { return var.index == index && var.is_local == is_local; });
            if (it != vars.end()) return it - vars.begin();
            vars.emplace_back(index, is_local, name.getLexeme());
            return vars.size() - 1;
        }
        void use_name(const Token& name) {
            if (resolve_local(*_current, name) == -1) resolve_free_var(*_current, name);
        }

        vector<free_var> walk_function(vector<ast_var>& args, block_stmt& body) {
            function func { .enclosing = _current, .scope_depth = 1 };
            _current = &func;
            for (auto& arg : args) declare_local(arg);
            walk(body.statements);
            _current = func.enclosing;
            return std::move(func.free_vars);
        }
    public:
        free_var_map run(vector<ast_module_ptr>& modules) {
            function top_level;
            _current = &top_level;
            for (auto& module : modules) walk(module->stmts);
            return std::move(_free_vars);
        }

        void visit(assignment_expr& expr) override {
            walk(expr.value);
            use_name(expr.name);
        }
        void visit(name_expr& expr) override {
            // Names from other modules are globals
            if (!expr.name.module) use_name(expr.name.ident);
        }
        void visit(func_literal& expr) override { _free_vars[&expr] = walk_function(expr.args, *expr.body); }

        void visit(var_decl& decl) override {
            if (_current->scope_depth == 0) decl.var.type = ast_var_type::GLOBAL;
            else declare_local(decl.var);
            walk(decl.value);
        }
        void visit(func_decl& decl) override { walk_function(decl.args, *decl.body); }

        void visit(block_stmt& stmt) override {
            begin_scope();
            walk(stmt.statements);
            end_scope();
        }
        void visit(for_stmt& stmt) override {
            // The init's variable is scoped to the loop
            begin_scope();
            ast_walker::visit(stmt);
            end_scope();
        }
    };
}

free_var_map AST::find_free_vars(vector<ast_module_ptr>& modules) {
    return closure_converter().run(modules);
}

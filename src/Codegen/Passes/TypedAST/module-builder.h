#pragma once
#include "build-modules.h"
#include <span>

namespace CFG {
    using var_ptr = shared_ptr<var_decl>;
    using class_ptr = shared_ptr<types::class_type>;
    using finished_modules = unordered_map<const AST::ast_module*, const typed_module*>;

    // Builds the typed AST of one module.
    // Errors are reported and building goes on, the result isn't used then
    class module_builder : AST::visitor {
        // Variables of a scope, null while their initializer is built
        using scope = unordered_map<string, var_ptr>;

        // A function whose body is being built
        struct function {
            function* enclosing = nullptr;
            shared_ptr<typed_function> code;
            // Null outside of classes. A closure in a method has the class of the method
            class_ptr klass;
            typed_block* block = &code->block;
            // The first one has the captured variables, the last one is the innermost
            vector<scope> scopes = vector<scope>(1);
        };

        const AST::ast_module& _ast;
        const finished_modules& _finished;
        error_handling::error_handler& _errors;
        typed_module_ptr _module;
        // Top-level names of this module, private ones too
        unordered_map<string, symbol> _symbols;

        // The innermost function
        function* _func = nullptr;
        // What the last visited expression was built into
        expr_ptr _result;

        void add(node_ptr node) { _func->block->stmts.push_back(std::move(node)); }
        void begin_scope(const Token& location);
        void end_scope(const Token& location);
        // Builds statements into the current block, up to the first one that always leaves it
        void build_stmts(std::span<const AST::ast_node_ptr> stmts);
        typed_block build_block(AST::ast_node& stmt);
        shared_ptr<typed_function> build_function(shared_ptr<types::function_type> type, const vector<Token>& params,
            AST::block_stmt& body, class_ptr klass = nullptr);

        // In names.cpp
        string full_name(const Token& name) { return _ast.name + "." + name.get_lexeme(); }
        bool is_top_level() { return _func->scopes.size() == 1; }
        // Names a variable that can't be used until it's defined
        void declare(const Token& name);
        var_ptr define(const Token& keyword, const Token& name, var_kind type);
        // Null if there is no such name, that's only an error if the name has a module
        const symbol* find_symbol(const AST::qualified_name& name);
        // These two return null if there is no such variable, and a placeholder after an error
        var_ptr find_global(const AST::qualified_name& name);
        // Looks in func, then in the functions around it, whose variables are captured
        var_ptr find_local(function& func, const Token& name);
        // Never null, a placeholder after an error
        class_ptr find_class(const AST::qualified_name& name);
        var_ptr check_initialized(const var_ptr& var, const Token& name);
        // Key of a member of the current class, empty if there is none
        string find_member(const Token& name, bool is_store);
        // Key of object.field
        string field_key(const AST::ast_node_ptr& object, const Token& field, bool is_store);
        expr_ptr implicit_this(const Token& member);
        expr_ptr read_var(const AST::qualified_name& name);

        // In expressions.cpp
        expr_ptr build_expr(const AST::ast_node_ptr& expr);
        vector<expr_ptr> build_exprs(const vector<AST::ast_node_ptr>& exprs);
        void visit(AST::assignment_expr& expr) override;
        void visit(AST::set_field_expr& expr) override;
        void visit(AST::set_index_expr& expr) override;
        void visit(AST::conditional_expr& expr) override;
        void visit(AST::binary_expr& expr) override;
        void visit(AST::instanceof_expr& expr) override;
        void visit(AST::unary_expr& expr) override;
        void visit(AST::call_expr& expr) override;
        void visit(AST::new_expr& expr) override;
        void visit(AST::field_access_expr& expr) override;
        void visit(AST::index_expr& expr) override;
        void visit(AST::array_literal_expr& expr) override;
        void visit(AST::struct_literal& expr) override;
        void visit(AST::literal_expr& expr) override;
        void visit(AST::name_expr& expr) override;
        void visit(AST::func_literal& expr) override;
        void visit(AST::macro_expr& expr) override;

        // In classes.cpp
        // Makes the type of the class, with all its members
        class_ptr declare_class(AST::class_decl& decl);
        void visit(AST::class_decl& decl) override;

        // In statements.cpp
        void visit(AST::var_decl& decl) override;
        void visit(AST::func_decl& decl) override;
        void visit(AST::expr_stmt& stmt) override;
        void visit(AST::spawn_stmt& stmt) override;
        void visit(AST::block_stmt& stmt) override;
        void visit(AST::if_stmt& stmt) override;
        void visit(AST::while_stmt& stmt) override;
        void visit(AST::for_stmt& stmt) override;
        void visit(AST::jump_stmt& stmt) override;
        void visit(AST::switch_stmt& stmt) override;
        void visit(AST::case_stmt& _case) override;
        void visit(AST::return_stmt& stmt) override;
    public:
        module_builder(const AST::ast_module& ast, const finished_modules& finished, error_handling::error_handler& errors)
            : _ast(ast), _finished(finished), _errors(errors),
            _module(std::make_unique<typed_module>(ast.file, ast.name)) {}

        typed_module_ptr build();
    };
}

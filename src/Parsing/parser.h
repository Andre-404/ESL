#pragma once
#include "../AST/ASTDefs.h"
#include "macros.h"
#include "token-cursor.h"

namespace AST {
    // Weakest binding first
    enum class precedence {
        none,
        assignment,
        conditional,
        logical_or,
        logical_and,
        equality,
        relational,
        bit_or,
        bit_xor,
        bit_and,
        bitshift,
        sum,
        factor,
        is,
        unary_prefix,
        unary_postfix,
        call,
        primary
    };

    // Builds the AST for a list of tokens
    class parser : public token_cursor {
        const macro_table& _macros;
        // Null outside a macro expansion
        meta_vars* _meta_vars;

        // In expressions.cpp
        ast_node_ptr parse_prefix(const Token& token);
        ast_node_ptr parse_infix(ast_node_ptr left, const Token& op);
        ast_node_ptr parse_meta_var(const Token& dollar);
        ast_node_ptr parse_array(const Token& bracket);
        ast_node_ptr parse_struct(const Token& brace);
        ast_node_ptr parse_func_literal(const Token& keyword);
        ast_node_ptr parse_new(const Token& keyword);
        ast_node_ptr parse_assignment(ast_node_ptr left, const Token& op);
        ast_node_ptr parse_conditional(ast_node_ptr condition, const Token& questionmark);
        ast_node_ptr parse_module_access(const ast_node_ptr& left, const Token& op);
        ast_node_ptr parse_macro_call(const ast_node_ptr& left, const Token& bang);
        unique_ptr<call_expr> parse_call(ast_node_ptr callee, const Token& paren);
        // Parses the arguments of a call, from after the '(' past the ')'
        vector<ast_node_ptr> parse_args();
        // Parses the class after 'new', 'is' or ':', empty if it isn't a name
        std::optional<qualified_name> parse_class_name(precedence min);
        // Parses expressions separated by ',' and the closing token, msg is the error if it's missing
        vector<ast_node_ptr> parse_expr_list(TokenType close, const string& msg);

        // In statements.cpp
        ast_node_ptr parse_statement();
        unique_ptr<var_decl> parse_var(const Token& keyword);
        unique_ptr<func_decl> parse_func(const Token& keyword);
        unique_ptr<class_decl> parse_class(const Token& keyword);
        vector<ast_var> parse_params();
        unique_ptr<block_stmt> parse_func_body();
        unique_ptr<block_stmt> parse_block(const Token& brace);
        // Parses statements up to a token with one of the types, syncs after errors
        vector<ast_node_ptr> parse_statements(auto... ends);
        ast_node_ptr parse_expr_stmt();
        // break, continue or advance, msg is the error if the ';' is missing
        ast_node_ptr parse_jump(const Token& keyword, const string& msg);
        ast_node_ptr parse_spawn(const Token& keyword);
        ast_node_ptr parse_if(const Token& keyword);
        ast_node_ptr parse_while(const Token& keyword);
        ast_node_ptr parse_for(const Token& keyword);
        ast_node_ptr parse_switch(const Token& keyword);
        unique_ptr<case_stmt> parse_case(const Token& keyword);
        ast_node_ptr parse_return(const Token& keyword);
    public:
        parser(std::span<const Token> tokens, const macro_table& macros, errorHandler::ErrorHandler* errors,
            meta_vars* vars = nullptr) : token_cursor(tokens, errors), _macros(macros), _meta_vars(vars) {}

        // Parses an expression made of operators that bind tighter than min
        ast_node_ptr expression(precedence min = precedence::none);
        ast_node_ptr local_decl();
        // Adds the declaration or statement to the module
        void top_level_decl(ast_module& module);
    };
}

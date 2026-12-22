#pragma once
#include "../moduleDefs.h"
#include <memory>
#include <optional>
#include <utility>

namespace AST {
    using std::unique_ptr;

    enum class ast_type {
        ASSIGNMENT,
        SET_FIELD,
        SET_INDEX,
        CONDITIONAL,
        BINARY,
        INSTANCEOF,
        UNARY,
        ARRAY_LITERAL,
        CALL,
        NEW,
        FIELD_ACCESS,
        INDEX,
        STRUCT,
        LITERAL,
        NAME,
        FUNC_LITERAL,
        MACRO,

        VAR,
        FUNC,
        CLASS,

        SPAWN,

        EXPR_STMT,
        BLOCK,
        IF,
        WHILE,
        FOR,
        JUMP,
        SWITCH,
        CASE,
        RETURN
    };

    struct assignment_expr;
    struct set_field_expr;
    struct set_index_expr;
    struct conditional_expr;
    struct binary_expr;
    struct instanceof_expr;
    struct unary_expr;
    struct array_literal_expr;
    struct call_expr;
    struct new_expr;
    struct field_access_expr;
    struct index_expr;
    struct struct_literal;
    struct literal_expr;
    struct name_expr;
    struct func_literal;
    struct macro_expr;

    struct var_decl;
    struct func_decl;
    struct class_decl;

    struct spawn_stmt;
    struct expr_stmt;
    struct block_stmt;
    struct if_stmt;
    struct while_stmt;
    struct for_stmt;
    struct jump_stmt;
    struct switch_stmt;
    struct case_stmt;
    struct return_stmt;

    class visitor {
    public:
        virtual void visit(assignment_expr& expr) = 0;
        virtual void visit(set_field_expr& expr) = 0;
        virtual void visit(set_index_expr& expr) = 0;
        virtual void visit(conditional_expr& expr) = 0;
        virtual void visit(binary_expr& expr) = 0;
        virtual void visit(instanceof_expr& expr) = 0;
        virtual void visit(unary_expr& expr) = 0;
        virtual void visit(call_expr& expr) = 0;
        virtual void visit(new_expr& expr) = 0;
        virtual void visit(field_access_expr& expr) = 0;
        virtual void visit(index_expr& expr) = 0;
        virtual void visit(array_literal_expr& expr) = 0;
        virtual void visit(struct_literal& expr) = 0;
        virtual void visit(literal_expr& expr) = 0;
        virtual void visit(name_expr& expr) = 0;
        virtual void visit(func_literal& expr) = 0;
        virtual void visit(macro_expr& expr) = 0;

        virtual void visit(var_decl& decl) = 0;
        virtual void visit(func_decl& decl) = 0;
        virtual void visit(class_decl& decl) = 0;

        virtual void visit(spawn_stmt& stmt) = 0;
        virtual void visit(expr_stmt& stmt) = 0;
        virtual void visit(block_stmt& stmt) = 0;
        virtual void visit(if_stmt& stmt) = 0;
        virtual void visit(while_stmt& stmt) = 0;
        virtual void visit(for_stmt& stmt) = 0;
        virtual void visit(jump_stmt& stmt) = 0;
        virtual void visit(switch_stmt& stmt) = 0;
        virtual void visit(case_stmt& _case) = 0;
        virtual void visit(return_stmt& stmt) = 0;
    };

    struct ast_node {
        const ast_type type;

        explicit ast_node(ast_type type) : type(type) {}
        virtual ~ast_node() = default;
        virtual void accept(visitor& vis) = 0;
    };
    using ast_node_ptr = unique_ptr<ast_node>;

    struct ast_decl : ast_node {
        using ast_node::ast_node;
        virtual Token get_name() = 0;
    };

    // Base of every node: Node is the node itself, Type its tag
    template<typename Node, ast_type Type, typename Base = ast_node>
    struct node_base : Base {
        static constexpr ast_type kind = Type;

        node_base() : Base(Type) {}
        void accept(visitor& vis) override { vis.visit(static_cast<Node&>(*this)); }
    };

    // The node as a Node, null if it's some other node
    template<typename Node>
    Node* as(const ast_node_ptr& node) {
        return node->type == Node::kind ? static_cast<Node*>(node.get()) : nullptr;
    }

    struct ast_module {
        File* file;
        // Dotted module name, e.g. util.strings
        string name;
        // `import a.b [as c]`: c, or b without 'as', to the module
        unordered_map<string, const ast_module*> aliases;
        // `from a.b import f, g` or `*`: each name to the module that exports it
        unordered_map<string, const ast_module*> imported_names;
        // AST of this file
        vector<ast_node_ptr> stmts;
        // Point into stmts
        vector<ast_decl*> exports;
        vector<ast_decl*> top_declarations;
    };
    using ast_module_ptr = unique_ptr<ast_module>;

    enum class ast_var_type { LOCAL, FREEVAR, GLOBAL, NONE };
    struct ast_var {
        Token name;
        ast_var_type type = ast_var_type::NONE;
    };

    // b, or a::b where a is the alias of an imported module
    struct qualified_name {
        std::optional<Token> module;
        Token ident;
    };

    #pragma region Expressions

    struct assignment_expr : node_base<assignment_expr, ast_type::ASSIGNMENT> {
        Token name;
        Token op;
        ast_node_ptr value;

        assignment_expr(Token name, Token op, ast_node_ptr value)
            : name(std::move(name)), op(std::move(op)), value(std::move(value)) {}
    };

    // callee.field = value
    struct set_field_expr : node_base<set_field_expr, ast_type::SET_FIELD> {
        ast_node_ptr callee;
        Token accessor;
        Token field;
        Token op;
        ast_node_ptr value;

        set_field_expr(ast_node_ptr callee, Token accessor, Token field, Token op, ast_node_ptr value)
            : callee(std::move(callee)), accessor(std::move(accessor)), field(std::move(field)), op(std::move(op)),
            value(std::move(value)) {}
    };

    // callee[index] = value
    struct set_index_expr : node_base<set_index_expr, ast_type::SET_INDEX> {
        ast_node_ptr callee;
        Token bracket;
        ast_node_ptr index;
        Token op;
        ast_node_ptr value;

        set_index_expr(ast_node_ptr callee, Token bracket, ast_node_ptr index, Token op, ast_node_ptr value)
            : callee(std::move(callee)), bracket(std::move(bracket)), index(std::move(index)), op(std::move(op)),
            value(std::move(value)) {}
    };

    struct conditional_expr : node_base<conditional_expr, ast_type::CONDITIONAL> {
        ast_node_ptr condition;
        ast_node_ptr mhs;
        ast_node_ptr rhs;
        Token questionmark;
        Token colon;

        conditional_expr(ast_node_ptr condition, ast_node_ptr mhs, ast_node_ptr rhs, Token questionmark, Token colon)
            : condition(std::move(condition)), mhs(std::move(mhs)), rhs(std::move(rhs)),
            questionmark(std::move(questionmark)), colon(std::move(colon)) {}
    };

    struct binary_expr : node_base<binary_expr, ast_type::BINARY> {
        Token op;
        ast_node_ptr left;
        ast_node_ptr right;

        binary_expr(ast_node_ptr left, Token op, ast_node_ptr right)
            : op(std::move(op)), left(std::move(left)), right(std::move(right)) {}
    };

    struct instanceof_expr : node_base<instanceof_expr, ast_type::INSTANCEOF> {
        ast_node_ptr value;
        Token op;
        qualified_name class_name;

        instanceof_expr(ast_node_ptr value, Token op, qualified_name class_name)
            : value(std::move(value)), op(std::move(op)), class_name(std::move(class_name)) {}
    };

    struct unary_expr : node_base<unary_expr, ast_type::UNARY> {
        Token op;
        ast_node_ptr right;
        bool is_prefix;

        unary_expr(Token op, ast_node_ptr right, bool is_prefix)
            : op(std::move(op)), right(std::move(right)), is_prefix(is_prefix) {}
    };

    struct array_literal_expr : node_base<array_literal_expr, ast_type::ARRAY_LITERAL> {
        vector<ast_node_ptr> members;
        Token bracket1;
        Token bracket2;

        array_literal_expr(vector<ast_node_ptr> members, Token bracket1, Token bracket2)
            : members(std::move(members)), bracket1(std::move(bracket1)), bracket2(std::move(bracket2)) {}
    };

    struct call_expr : node_base<call_expr, ast_type::CALL> {
        ast_node_ptr callee;
        vector<ast_node_ptr> args;
        Token paren1;
        Token paren2;

        call_expr(ast_node_ptr callee, vector<ast_node_ptr> args, Token paren1, Token paren2)
            : callee(std::move(callee)), args(std::move(args)), paren1(std::move(paren1)), paren2(std::move(paren2)) {}
    };

    struct new_expr : node_base<new_expr, ast_type::NEW> {
        Token keyword;
        qualified_name class_name;
        vector<ast_node_ptr> args;
        Token paren1;
        Token paren2;

        new_expr(Token keyword, qualified_name class_name, vector<ast_node_ptr> args, Token paren1, Token paren2)
            : keyword(std::move(keyword)), class_name(std::move(class_name)), args(std::move(args)),
            paren1(std::move(paren1)), paren2(std::move(paren2)) {}
    };

    // callee.field
    struct field_access_expr : node_base<field_access_expr, ast_type::FIELD_ACCESS> {
        ast_node_ptr callee;
        Token accessor;
        Token field;

        field_access_expr(ast_node_ptr callee, Token accessor, Token field)
            : callee(std::move(callee)), accessor(std::move(accessor)), field(std::move(field)) {}
    };

    // callee[index]
    struct index_expr : node_base<index_expr, ast_type::INDEX> {
        ast_node_ptr callee;
        Token bracket;
        ast_node_ptr index;

        index_expr(ast_node_ptr callee, Token bracket, ast_node_ptr index)
            : callee(std::move(callee)), bracket(std::move(bracket)), index(std::move(index)) {}
    };

    // A number, string, boolean or nil
    struct literal_expr : node_base<literal_expr, ast_type::LITERAL> {
        Token token;

        explicit literal_expr(Token token) : token(std::move(token)) {}
    };

    // Reads a variable or a function, or 'this'
    struct name_expr : node_base<name_expr, ast_type::NAME> {
        qualified_name name;

        explicit name_expr(qualified_name name) : name(std::move(name)) {}
    };

    struct struct_entry {
        Token name;
        Token colon;
        ast_node_ptr expr;
    };

    struct struct_literal : node_base<struct_literal, ast_type::STRUCT> {
        vector<struct_entry> fields;
        Token brace1;
        Token brace2;

        struct_literal(vector<struct_entry> fields, Token brace1, Token brace2)
            : fields(std::move(fields)), brace1(std::move(brace1)), brace2(std::move(brace2)) {}
    };

    // Here because func_literal owns one
    struct block_stmt : node_base<block_stmt, ast_type::BLOCK> {
        vector<ast_node_ptr> statements;
        Token start;
        Token end;

        block_stmt(vector<ast_node_ptr> statements, Token start, Token end)
            : statements(std::move(statements)), start(std::move(start)), end(std::move(end)) {}
    };

    struct func_literal : node_base<func_literal, ast_type::FUNC_LITERAL> {
        vector<ast_var> args;
        unique_ptr<block_stmt> body;
        Token keyword;

        func_literal(vector<ast_var> args, unique_ptr<block_stmt> body, Token keyword)
            : args(std::move(args)), body(std::move(body)), keyword(std::move(keyword)) {}
    };

    struct macro_expr : node_base<macro_expr, ast_type::MACRO> {
        Token macro_name;
        vector<Token> args;

        macro_expr(Token macro_name, vector<Token> args) : macro_name(std::move(macro_name)), args(std::move(args)) {}
    };

    #pragma endregion

    #pragma region Statements

    struct spawn_stmt : node_base<spawn_stmt, ast_type::SPAWN> {
        ast_node_ptr call;
        Token keyword;

        spawn_stmt(ast_node_ptr call, Token keyword) : call(std::move(call)), keyword(std::move(keyword)) {}
    };

    struct expr_stmt : node_base<expr_stmt, ast_type::EXPR_STMT> {
        ast_node_ptr expr;

        explicit expr_stmt(ast_node_ptr expr) : expr(std::move(expr)) {}
    };

    struct var_decl : node_base<var_decl, ast_type::VAR, ast_decl> {
        ast_node_ptr value;
        Token op;
        Token keyword;
        ast_var var;

        var_decl(Token name, ast_node_ptr value, Token keyword, Token op)
            : value(std::move(value)), op(std::move(op)), keyword(std::move(keyword)), var { std::move(name) } {}
        Token get_name() override { return var.name; }
    };

    struct if_stmt : node_base<if_stmt, ast_type::IF> {
        ast_node_ptr then_branch;
        ast_node_ptr else_branch;
        ast_node_ptr condition;
        Token keyword;

        if_stmt(ast_node_ptr then_branch, ast_node_ptr else_branch, ast_node_ptr condition, Token keyword)
            : then_branch(std::move(then_branch)), else_branch(std::move(else_branch)), condition(std::move(condition)),
            keyword(std::move(keyword)) {}
    };

    struct while_stmt : node_base<while_stmt, ast_type::WHILE> {
        ast_node_ptr body;
        ast_node_ptr condition;
        Token keyword;

        while_stmt(ast_node_ptr body, ast_node_ptr condition, Token keyword)
            : body(std::move(body)), condition(std::move(condition)), keyword(std::move(keyword)) {}
    };

    struct for_stmt : node_base<for_stmt, ast_type::FOR> {
        ast_node_ptr body;
        ast_node_ptr init;
        ast_node_ptr condition;
        ast_node_ptr increment;
        Token keyword;

        for_stmt(ast_node_ptr init, ast_node_ptr condition, ast_node_ptr increment, ast_node_ptr body, Token keyword)
            : body(std::move(body)), init(std::move(init)), condition(std::move(condition)),
            increment(std::move(increment)), keyword(std::move(keyword)) {}
    };

    // break, continue or advance
    struct jump_stmt : node_base<jump_stmt, ast_type::JUMP> {
        Token keyword;

        explicit jump_stmt(Token keyword) : keyword(std::move(keyword)) {}
    };

    struct case_stmt : node_base<case_stmt, ast_type::CASE> {
        // 'case' or 'default'
        Token case_type;
        vector<Token> constants;
        vector<ast_node_ptr> stmts;

        case_stmt(Token case_type, vector<Token> constants, vector<ast_node_ptr> stmts)
            : case_type(std::move(case_type)), constants(std::move(constants)), stmts(std::move(stmts)) {}
    };

    struct switch_stmt : node_base<switch_stmt, ast_type::SWITCH> {
        ast_node_ptr expr;
        vector<unique_ptr<case_stmt>> cases;
        Token keyword;

        switch_stmt(ast_node_ptr expr, vector<unique_ptr<case_stmt>> cases, Token keyword)
            : expr(std::move(expr)), cases(std::move(cases)), keyword(std::move(keyword)) {}
    };

    struct func_decl : node_base<func_decl, ast_type::FUNC, ast_decl> {
        vector<ast_var> args;
        unique_ptr<block_stmt> body;
        Token name;
        Token keyword;

        func_decl(Token name, vector<ast_var> args, unique_ptr<block_stmt> body, Token keyword)
            : args(std::move(args)), body(std::move(body)), name(std::move(name)), keyword(std::move(keyword)) {}
        Token get_name() override { return name; }
    };

    struct return_stmt : node_base<return_stmt, ast_type::RETURN> {
        ast_node_ptr expr;
        Token keyword;

        return_stmt(ast_node_ptr expr, Token keyword) : expr(std::move(expr)), keyword(std::move(keyword)) {}
    };

    struct class_method {
        bool is_public;
        // The 'override' keyword, type NONE without it
        Token override;
        unique_ptr<func_decl> method;
        bool overrides = override.type == TokenType::OVERRIDE;
    };

    struct class_field {
        bool is_public;
        Token field;
    };

    struct class_decl : node_base<class_decl, ast_type::CLASS, ast_decl> {
        Token name;
        Token keyword;
        Token colon; // Optional
        std::optional<qualified_name> superclass;
        vector<class_method> methods;
        vector<class_field> fields;

        class_decl(Token name, Token keyword, Token colon, vector<class_method> methods, vector<class_field> fields,
            std::optional<qualified_name> superclass)
            : name(std::move(name)), keyword(std::move(keyword)), colon(std::move(colon)),
            superclass(std::move(superclass)), methods(std::move(methods)), fields(std::move(fields)) {}
        Token get_name() override { return name; }
    };
    #pragma endregion

    inline bool is_this(const ast_node_ptr& node) {
        auto name = as<name_expr>(node);
        return name && name->name.ident.type == TokenType::THIS;
    }
}

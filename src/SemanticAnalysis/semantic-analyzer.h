#pragma once
#include <array>
#include <span>
#include "../common.h"
#include "../AST/ast-defs.h"
#include "../Includes/fmt/format.h"
#include "../Parsing/macros.h"

namespace semantic_analysis {
    enum class func_type {
        TYPE_FUNC,
        TYPE_METHOD,
        TYPE_CONSTRUCTOR,
        TYPE_SCRIPT,
    };

    struct local_var {
        string name = "";
        int depth = -1;
        // Whether this local variable has been captured as an upvalue
        bool is_local_upvalue = false;
        bool is_function_parameter = false;
    };

    struct upvalue {
        uint8_t index = 0;
        bool is_local = false;
    };

    struct class_chunk_info {
        Token name;
        std::unordered_map<string, bool> fields;
        std::shared_ptr<class_chunk_info> superclass;

        explicit class_chunk_info(Token name) : name(std::move(name)) {}
    };

    // Information about the code chunk we're currently analyzing, has a pointer to the enclosing chunk which created this one
    struct current_chunk_info {
        // Null for top-level code
        current_chunk_info* enclosing;
        func_type type;
        local_var locals[LOCAL_MAX];
        uint32_t local_count;
        uint32_t scope_depth;
        std::array<upvalue, UPVAL_MAX> upvalues;
        bool has_captured_locals;

        current_chunk_info(current_chunk_info* enclosing, func_type type);
    };

    struct global_var {
        Token name;
        AST::ast_type type;
        // If type is CLASS ptr points to the class(used for inheritance)
        std::shared_ptr<class_chunk_info> ptr = nullptr;
        bool is_defined = false;
    };

    struct semantic_analyzer_exception {
        int a = 0;
    };

    struct semantic_token {
        int line = 0;
        int start = 0;
        int length = 0;

        string type;
        vector<string> modifiers;

        semantic_token(int line, int column, int length, string type, vector<string> modifiers = {})
            : line(line), start(column), length(length), type(std::move(type)), modifiers(std::move(modifiers)) {}
        semantic_token(Token token, string type, vector<string> modifiers = {})
            : line(token.str.compute_line()), start(token.str.compute_column()), length(token.str.end - token.str.start),
            type(std::move(type)), modifiers(std::move(modifiers)) {}

        string to_json() {
            string final = "{";
            final += fmt::format("\"line\": {}, \"start\": {}, \"length\": {}, \"type\": \"{}\"",
                line, start, length, type);
            final += ",\"modifiers\": [";
            for (auto str : modifiers) final += "\"" + str + "\",";
            if (modifiers.size() > 0) final.pop_back();
            final += "]";
            final += "}";
            return final;
        }
    };

    struct diagnostic_related_info {
        string message;
        int line = 0, start = 0, length = 0;

        diagnostic_related_info() = default;
        diagnostic_related_info(Token token, string message)
            : message(std::move(message)), line(token.str.compute_line()), start(token.str.compute_column()),
            length(token.str.end - token.str.start) {}

        string to_json() {
            return "{" + fmt::format("\"line\": {}, \"start\": {}, \"end\": {}, \"message\": {}", line, start, start + length, message) + "}";
        }
    };

    struct diagnostic {
        int line = 0, start = 0, length = 0;
        int code = 0;

        string message;
        string severity = "error";
        string path;
        vector<diagnostic_related_info> related_info;

        diagnostic() = default;
        diagnostic(Token token, string message, int code)
            : line(token.str.compute_line()), start(token.str.compute_column()), length(token.str.end - token.str.start),
            code(code), message(std::move(message)), path(token.str.file->path) {}

        string to_json() {
            string final = "{";
            final += fmt::format("\"path\": \"{}\",\"line\": {}, \"start\": {}, \"end\": {}, \"message\": \"{}\", \"code\": {}, \"severity\": \"{}\"",
                path, line, start, start + length, message, code, severity);
            final += ",\"relatedInformation\": [";
            for (auto& info : related_info) final += info.to_json() + ",";
            if (related_info.size() > 0) final.pop_back();
            final += "]";
            final += "}";
            return final;
        }
    };

    // Generates diagnostics for entire project and semantic tokens on a file basis
    class semantic_analyzer : public AST::visitor {
    public:
        current_chunk_info* current;

        semantic_analyzer();

        string highlight(vector<AST::ast_module_ptr>& units, AST::ast_module* unit_to_highlight, const AST::macro_table& macros);
        string generate_diagnostics(vector<AST::ast_module_ptr>& units);

        #pragma region Visitor pattern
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
        void visit(AST::var_decl& decl) override;
        void visit(AST::func_decl& decl) override;
        void visit(AST::class_decl& decl) override;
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
        #pragma endregion
    private:
        AST::ast_module* _cur_unit;
        int _cur_global_index;
        std::span<AST::ast_module_ptr> _units;

        vector<global_var> _globals;
        std::shared_ptr<class_chunk_info> _current_class;

        vector<semantic_token> _semantic_tokens;
        // Analyzer needs to run through all files to understand the code, but it only returns semantic tokens for the requested file
        bool _generate_semantic_tokens;

        vector<diagnostic> _diagnostics;

        #pragma region Helpers
        void create_semantic_token(Token token, string type, std::vector<string> modifiers = std::vector<string>());
        void named_var(Token name, bool can_assign);

        // Locals
        void declare_local_var(const Token& name, bool is_param);
        void define_local_var();
        uint16_t declare_global_var(Token name);
        void define_global_var(uint16_t name, Token token);
        void add_local(const Token& name, bool is_param);
        int resolve_local(Token name);
        int resolve_local(current_chunk_info* func, Token name);
        int resolve_upvalue(current_chunk_info* func, Token name);
        int add_upvalue(current_chunk_info* func, byte index, bool is_local);
        void begin_scope();
        void end_scope();

        // Classes and methods
        void method(AST::func_decl& method, Token class_name);
        bool invoke(AST::call_expr& expr);
        string resolve_class_field(Token name, bool can_assign);
        void resolve_super_class_field(Token name);
        std::shared_ptr<class_chunk_info> get_class(const AST::qualified_name& name);

        // Resolve public/private fields when this.object_field in encountered
        bool resolve_this(AST::field_access_expr& expr);
        bool resolve_this(AST::set_field_expr& expr);
        bool resolve_implicit_object_field(AST::call_expr& expr);
        semantic_analyzer_exception error(Token token, const string& msg) noexcept(false);

        // Checks all imports to see if the symbol 'token' is imported
        int check_symbol(Token token);

        // Given a token and whether the operation is assigning or reading a variable, determines the correct symbol to use
        int resolve_global(Token token, bool can_assign);

        // Index in globals of 'symbol' if the module exports it, -1 if it doesn't
        int resolve_export(const AST::ast_module& module, Token symbol);

        // Given a token for module alias and a token for variable name, returns correct symbol to use
        uint32_t resolve_module_variable(Token module_alias, Token variable);
        #pragma endregion
    };
}

#pragma once
#include "../module-defs.h"

namespace AST {

    struct var_decl_debug_info {
        Token keyword;
        Token var_name;

        var_decl_debug_info(const Token& keyword, const Token& var_name) : keyword(keyword), var_name(var_name) {}

        // Default constructor just for it to stop complaining in TypedAST::var_decl, the debug info is set after var_decl's creation
        var_decl_debug_info() {}
    };

    struct var_store_debug_info {
        Token var_name;
        Token op;

        var_store_debug_info(const Token& var_name, const Token& op) : var_name(var_name), op(op) {}
    };

    struct var_read_debug_info {
        Token var_name;

        explicit var_read_debug_info(const Token& var_name) : var_name(var_name) {}
    };

    struct binary_expr_debug_info {
        Token op;

        explicit binary_expr_debug_info(const Token& op) : op(op) {}
    };

    struct unary_expr_debug_info {
        Token op;

        explicit unary_expr_debug_info(const Token& op) : op(op) {}
    };

    struct literal_debug_info {
        Token literal;

        explicit literal_debug_info(const Token& literal) : literal(literal) {}
    };

    struct array_literal_debug_info {
        Token bracket1;
        Token bracket2;

        array_literal_debug_info(const Token& bracket1, const Token& bracket2) : bracket1(bracket1), bracket2(bracket2) {}
    };

    struct struct_dbg_info_field {
        Token str;
        Token colon;

        struct_dbg_info_field(const Token& str, const Token& colon) : str(str), colon(colon) {}
    };

    struct struct_literal_debug_info {
        Token brace1;
        vector<struct_dbg_info_field> fields;
        Token brace2;

        struct_literal_debug_info(const Token& brace1, const vector<struct_dbg_info_field>& fields, const Token& brace2)
        : brace1(brace1), fields(fields), brace2(brace2) {}
    };

    struct collection_set_debug_info {
        Token accessor;
        Token op;

        collection_set_debug_info(const Token& accessor, const Token& op) : accessor(accessor), op(op) {}
    };

    struct collection_access_debug_info {
        Token accessor;

        collection_access_debug_info(const Token& accessor) : accessor(accessor) {}
    };

    struct conditional_expr_debug_info {
        Token questionmark;
        Token colon;

        conditional_expr_debug_info(const Token& questionmark, const Token& colon) : questionmark(questionmark), colon(colon) {}
    };

    struct call_expr_debug_info {
        Token paren1;
        Token paren2;

        call_expr_debug_info(const Token& paren1, const Token& paren2) :
        paren1(paren1), paren2(paren2) {}
    };

    struct invoke_expr_debug_info {
        Token accessor;
        Token method;
        Token paren1;
        Token paren2;

        invoke_expr_debug_info(const Token& accessor, const Token& method, const Token& paren1, const Token& paren2) :
                            accessor(accessor), method(method), paren1(paren1), paren2(paren2) {}
    };

    struct new_expr_debug_info {
        Token keyword;
        Token class_name;
        Token paren1;
        Token paren2;

        new_expr_debug_info(const Token& keyword, const Token& class_name, const Token& paren1, const Token& paren2)
            : keyword(keyword), class_name(class_name), paren1(paren1), paren2(paren2) {}
    };

    struct spawn_stmt_debug_info {
        Token keyword;

        spawn_stmt_debug_info(const Token& keyword) : keyword(keyword) {}
    };

    struct func_literal_debug_info {
        Token keyword;
        vector<Token> params;

        func_literal_debug_info(const Token& keyword, const vector<Token>& params) : keyword(keyword), params(params) {}
    };

    struct func_decl_debug_info {
        Token keyword;
        Token name;
        vector<Token> params;

        func_decl_debug_info(const Token& keyword, const Token& name, const vector<Token>& params) :
            keyword(keyword), name(name), params(params) {}
    };

    struct return_stmt_debug_info {
        Token keyword;

        explicit return_stmt_debug_info(const Token& keyword) : keyword(keyword) {}
    };

    struct uncond_jmp_debug_info {
        Token keyword;

        explicit uncond_jmp_debug_info(const Token& keyword) : keyword(keyword) {}
    };

    struct if_stmt_debug_info {
        Token keyword;

        explicit if_stmt_debug_info(const Token& keyword) : keyword(keyword) {}
    };

    struct while_stmt_debug_info {
        Token keyword;

        explicit while_stmt_debug_info(const Token& keyword) : keyword(keyword) {}
    };

    struct switch_stmt_debug_info {
        Token keyword;
        vector<Token> cases;

        explicit switch_stmt_debug_info(const Token& keyword, const vector<Token>& cases) : keyword(keyword), cases(cases) {}
    };

    struct class_decl_debug_info {
        Token keyword;
        Token class_name;
        // Optional
        Token colon;

        class_decl_debug_info(const Token& keyword, const Token& class_name) : keyword(keyword), class_name(class_name) {}
    };

    struct method_debug_info {
        Token overrides; // Optional
        Token keyword;
        Token name;
        vector<Token> params;

        method_debug_info(const Token& overrides, const Token& keyword, const Token& name, const vector<Token>& params)
                : overrides(overrides), keyword(keyword), name(name), params(params) {}

        method_debug_info() {} // Default constructor to shut up errors
    };

    struct inst_set_debug_info {
        Token field;
        Token accessor;
        Token op;

        inst_set_debug_info(const Token& field, const Token& accessor, const Token& op) : field(field), accessor(accessor),
                                                                                       op(op) {}
    };

    struct inst_get_debug_info {
        Token field;
        Token accessor;

        inst_get_debug_info(const Token& field, const Token& accessor) : field(field), accessor(accessor) {}
    };
}

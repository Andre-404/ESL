#pragma once
#include <deque>
#include <map>
#include <optional>
#include "../AST/ast-defs.h"
#include "token-cursor.h"

namespace AST {
    struct macro;
    using macro_table = unordered_map<string, macro>;

    // Value of a meta variable in each iteration of the loops around it, the key has an index per loop
    struct meta_var {
        std::map<vector<int>, vector<Token>> values;
        int loop_depth = 0;
    };

    // What the arguments of a macro call matched
    struct meta_vars {
        unordered_map<string, meta_var> exprs;
        unordered_map<string, meta_var> token_trees;
        // Values of each expr variable in the order the expansion uses them
        unordered_map<string, std::deque<vector<Token>>> expr_uses;
    };

    // The part of a macro rule before the '=>'
    class match_pattern {
        enum class token_kind { neutral, iterate, skippable, loop_end, loop_begin, ignore };

        vector<Token> _tokens;
        vector<token_kind> _kinds;
        // Where each loop token jumps to
        vector<int> _jumps;
        // Token indices in topological order of the moves that consume no argument
        vector<int> _order;
    public:
        match_pattern(vector<Token> tokens, error_handling::error_handler& errors);

        const vector<Token>& tokens() const { return _tokens; }
        // Matches the arguments of a call, empty if they don't fit the pattern
        std::optional<meta_vars> match(std::span<const Token> args, const macro_table& macros,
            error_handling::error_handler& errors) const;
    };

    struct macro {
        struct rule {
            match_pattern pattern;
            vector<Token> body;
        };
        Token name;
        vector<rule> rules;

        // Expands a call with the first rule that matches args
        ast_node_ptr expand(std::span<const Token> args, const Token& caller, const macro_table& macros,
            error_handling::error_handler& errors) const;
    };

    // Parses a macro definition, from after 'addMacro'
    void define_macro(token_cursor& cursor, macro_table& macros, error_handling::error_handler& errors);
}

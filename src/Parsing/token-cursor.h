#pragma once
#include <concepts>
#include <span>
#include "../moduleDefs.h"

namespace errorHandler {
    class ErrorHandler;
}

namespace AST {
    // Unwinds to where the parser can go on after an error
    struct parse_error {
        bool macro_limit_reached = false;
    };

    // Reports msg at token and returns the exception to throw. Null errors reports nothing
    parse_error report(errorHandler::ErrorHandler* errors, const Token& token, const string& msg);

    // Position in a list of tokens
    class token_cursor {
        std::span<const Token> _tokens;
        errorHandler::ErrorHandler* _errors;
        size_t _pos;
    public:
        token_cursor(std::span<const Token> tokens, errorHandler::ErrorHandler* errors, size_t pos = 0)
            : _tokens(tokens), _errors(errors), _pos(pos) {}

        size_t pos() const { return _pos; }
        bool at_end() const { return _pos >= _tokens.size(); }
        const Token& peek() const;
        const Token& previous() const;
        const Token& advance();

        // True if the current token has one of the types
        bool check(std::same_as<TokenType> auto... types) const {
            return !at_end() && ((_tokens[_pos].type == types) || ...);
        }
        // Moves past the current token if it has one of the types
        bool match(std::same_as<TokenType> auto... types) {
            if (!check(types...)) return false;
            _pos++;
            return true;
        }
        // Moves past a token of the given type, anything else is an error
        const Token& consume(TokenType type, const string& msg);

        // Reads a bracketed group of tokens, brackets included
        vector<Token> token_tree();
        // Reads a bracketed group or a single token
        vector<Token> token_or_tree();

        parse_error error(const Token& token, const string& msg) const { return report(_errors, token, msg); }
        // Skips past the next ';' or up to a token that can start or end a statement
        void sync();
    };
}

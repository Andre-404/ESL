#include "token-cursor.h"
#include "../ErrorHandling/error-handler.h"
#include "../Includes/fmt/format.h"

using namespace AST;
using enum token_type;

parse_error AST::report(error_handling::error_handler* errors, const Token& token, string_view msg) {
    // The scanner already reported the error at an ERROR token
    if (errors && token.type != ERROR) errors->report_error(msg, token);
    return {};
}

const Token& token_cursor::peek() const {
    if (at_end()) throw error(_tokens.back(), "Expected token.");
    return _tokens[_pos];
}

const Token& token_cursor::previous() const {
    if (_pos == 0) throw error(_tokens.front(), "Expected token.");
    return _tokens[_pos - 1];
}

const Token& token_cursor::advance() {
    const Token& token = peek();
    _pos++;
    return token;
}

const Token& token_cursor::consume(token_type type, string_view msg) {
    if (!check(type)) throw error(peek(), msg);
    return advance();
}

vector<Token> token_cursor::token_or_tree() {
    if (check(LEFT_PAREN, LEFT_BRACE, LEFT_BRACKET, RIGHT_PAREN, RIGHT_BRACE, RIGHT_BRACKET)) return token_tree();
    return { advance() };
}

vector<Token> token_cursor::token_tree() {
    if (!check(LEFT_PAREN, LEFT_BRACE, LEFT_BRACKET))
        throw error(peek(), "Expected '(', '{' or '[' initiating token tree.");

    vector<Token> tree;
    // Closing brackets still to come
    vector<token_type> closers;
    do {
        if (at_end()) throw error(previous(), "Unexpected end of file.");
        switch (peek().type) {
            case LEFT_PAREN: closers.push_back(RIGHT_PAREN); break;
            case LEFT_BRACE: closers.push_back(RIGHT_BRACE); break;
            case LEFT_BRACKET: closers.push_back(RIGHT_BRACKET); break;
            case RIGHT_PAREN:
            case RIGHT_BRACE:
            case RIGHT_BRACKET:
                if (closers.back() != peek().type)
                    throw error(peek(), fmt::format("Unexpected '{}' in token tree.", peek().get_lexeme()));
                closers.pop_back();
                break;
            default: break;
        }
        tree.push_back(advance());
        tree.back().is_part_of_macro = true;
    } while (!closers.empty());
    return tree;
}

void token_cursor::sync() {
    while (!at_end()) {
        switch (peek().type) {
            case SEMICOLON:
                advance();
                return;
            case CLASS:
            case FN:
            case LET:
            case FOR:
            case IF:
            case ELSE:
            case WHILE:
            case RETURN:
            case SWITCH:
            case CASE:
            case DEFAULT:
            case LEFT_BRACE:
            case RIGHT_BRACE:
            case STATIC:
            case PUB:
            case IMPORT:
            case FROM:
                return;
            default: advance();
        }
    }
}

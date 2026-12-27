#pragma once
#include "common.h"

enum class token_type {
    // Single-character tokens.
    LEFT_PAREN, RIGHT_PAREN,
    LEFT_BRACE, RIGHT_BRACE,
    LEFT_BRACKET, RIGHT_BRACKET,
    COMMA, DOT, MINUS, PLUS,
    SEMICOLON, SLASH, STAR, PERCENTAGE, DIV,
    QUESTIONMARK, COLON, TILDA, DOLLAR,
    // One or two character tokens.
    BITWISE_AND, BITWISE_OR, BITWISE_XOR,
    BANG, BANG_EQUAL,
    EQUAL, EQUAL_EQUAL, PLUS_EQUAL, MINUS_EQUAL, STAR_EQUAL, SLASH_EQUAL,
    PERCENTAGE_EQUAL, BITWISE_AND_EQUAL, BITWISE_OR_EQUAL, BITWISE_XOR_EQUAL,
    GREATER, GREATER_EQUAL,
    LESS, LESS_EQUAL,
    BITSHIFT_LEFT, BITSHIFT_RIGHT,
    INCREMENT, DECREMENT, DOUBLE_COLON, ARROW,
    DOUBLE_QUESTIONMARK, DOT_QUESTIONMARK, DOUBLE_BANG,
    // Literals.
    IDENTIFIER, STRING, NUMBER,
    // Keywords.
    AND, OR,
    NIL, FALSE, TRUE,
    IF, ELSE,
    FN, RETURN,
    WHILE, FOR, CONTINUE, BREAK, ADVANCE,
    CLASS, THIS,
    SWITCH, CASE, DEFAULT,
    LET, STATIC,
    IMPORT, FROM, PUB, IS, NEW, OVERRIDE, CHECK, AS,
    SPAWN, DEFER,
    ADDMACRO, EXPR, TT,

    ERROR, NONE
};

struct source_file {
    string name;
    // The code itself
    string source;
    string path;
};

// Characters [start, end) of a source file
struct source_span {
    int start = 0;
    int end = 0;
    source_file* file = nullptr;

    source_span() = default;
    source_span(int start, int end, source_file* file) : start(start), end(end), file(file) {}

    string get_str() const { return file->source.substr(start, end - start); }
    // The whole line that the span starts in
    string_view get_line() const {
        int line_start = start;
        while (line_start >= 0 && file->source[line_start] != '\n') line_start--;
        line_start++;
        int line_end = end;
        while (line_end < file->source.size() && file->source[line_end] != '\n') line_end++;
        line_end--;
        return string_view(file->source.data() + line_start, line_end - line_start + 1);
    }
    int compute_line() {
        int i = start;
        int line = 0;
        while (i >= 0) {
            if (file->source[i] == '\n') line++;
            i--;
        }
        return line + 1;
    }
    int compute_column() {
        int line_start = start;
        while (line_start >= 0 && file->source[line_start] != '\n') line_start--;
        line_start++;
        return start - line_start;
    }
};

struct Token {
    // A synthetic token isn't in any file, its text is synthetic_str
    bool is_synthetic = true;
    bool is_part_of_macro = false;
    token_type type = token_type::NONE;
    source_span str;
    string synthetic_str;

    Token() = default;
    Token(source_span str, token_type type) : is_synthetic(false), type(type), str(str) {}
    Token(token_type type, string str) : is_part_of_macro(true), type(type), synthetic_str(std::move(str)) {}

    string get_lexeme() const { return is_synthetic ? synthetic_str : str.get_str(); }
    bool equals(const Token& token) const {
        return type == token.type && get_lexeme().compare(token.get_lexeme()) == 0;
    }
};

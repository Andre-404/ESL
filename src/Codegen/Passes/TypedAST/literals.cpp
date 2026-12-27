#include "literals.h"
#include <optional>

using namespace CFG;
using enum token_type;

// Character that a letter after a backslash stands for
static std::optional<char> escape_value(char letter) {
    switch (letter) {
        case 'n': return '\n';
        case 'r': return '\r';
        case 't': return '\t';
        case 'a': return '\a';
        case 'b': return '\b';
        case 'f': return '\f';
        case 'v': return '\v';
        case '\\': return '\\';
        default: return {};
    }
}

string CFG::string_value(const Token& token) {
    string source = token.get_lexeme();
    source = source.substr(1, source.size() - 2);
    string value;
    for (size_t i = 0; i < source.size(); i++) {
        auto escape = source[i] == '\\' && i + 1 < source.size() ? escape_value(source[i + 1]) : std::nullopt;
        if (escape) i++;
        value += escape.value_or(source[i]);
    }
    return value;
}

literal CFG::literal_value(const Token& token) {
    switch (token.type) {
        case STRING: return string_value(token);
        case NUMBER: return std::stod(token.get_lexeme());
        case NIL: return nullptr;
        default: return token.type == TRUE;
    }
}

expr_ptr CFG::nil_literal() {
    return std::make_shared<literal_expr>(nullptr, AST::literal_debug_info(Token()));
}

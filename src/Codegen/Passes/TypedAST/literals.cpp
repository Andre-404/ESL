#include "literals.h"
#include <optional>

using namespace CFG;
using enum TokenType;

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
    string source = token.getLexeme();
    source = source.substr(1, source.size() - 2);
    string value;
    for (size_t i = 0; i < source.size(); i++) {
        auto escape = source[i] == '\\' && i + 1 < source.size() ? escape_value(source[i + 1]) : std::nullopt;
        if (escape) i++;
        value += escape.value_or(source[i]);
    }
    return value;
}

std::variant<double, bool, void*, string> CFG::literal_value(const Token& token) {
    switch (token.type) {
        case STRING: return string_value(token);
        case NUMBER: return std::stod(token.getLexeme());
        case NIL: return nullptr;
        default: return token.type == TRUE;
    }
}

exprPtr CFG::nil_literal() {
    return std::make_shared<LiteralExpr>(nullptr, AST::LiteralDebugInfo(Token()));
}

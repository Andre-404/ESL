#include "scanner.h"
#include "../ErrorHandling/errorHandler.h"
#include <string_view>

using std::string_view;
using enum TokenType;

static const unordered_map<string_view, TokenType> keyword_types = {
    {"and", AND},
    {"break", BREAK},
    {"class", CLASS},
    {"case", CASE},
    {"continue", CONTINUE},
    {"default", DEFAULT},
    {"else", ELSE},
    {"pub", PUB},
    {"if", IF},
    {"import", IMPORT},
    {"from", FROM},
    {"as", AS},
    {"null", NIL},
    {"advance", ADVANCE},
    {"or", OR},
    {"return", RETURN},
    {"switch", SWITCH},
    {"let", LET},
    {"while", WHILE},
    {"false", FALSE},
    {"for", FOR},
    {"fn", FN},
    {"this", THIS},
    {"true", TRUE},
    {"addMacro", ADDMACRO},
    {"expr", EXPR},
    {"tt", TT},
    {"static", STATIC},
    {"is", IS},
    {"new", NEW},
    {"spawn", SPAWN},
    {"override", OVERRIDE},
    {"check", CHECK},
    {"defer", DEFER},
};

namespace {
    class scanner {
        File* _file;
        errorHandler::ErrorHandler& _errors;
        string_view _src = _file->sourceFile;
        size_t _start = 0, _current = 0;

        unsigned char peek(int ahead = 0) { return _current + ahead < _src.size() ? _src[_current + ahead] : '\0'; }
        bool match(char expected) {
            if (peek() != expected) return false;
            _current++;
            return true;
        }
        void skip_while(auto pred) { while (pred(peek())) _current++; }
        bool skip_past(string_view end) {
            size_t pos = _src.find(end, _current);
            _current = pos == string_view::npos ? _src.size() : pos + end.size();
            return pos != string_view::npos;
        }

        Token make_token(TokenType type) { return Token(Span(_start, _current, _file), type); }
        // Reports msg at the first 'length' characters of the token
        Token error_token(const string& msg, int length) {
            _errors.reportError(msg, Token(Span(_start, _start + length, _file), ERROR));
            return make_token(ERROR);
        }

        Token number() {
            skip_while(isdigit);
            // Fractional part
            if (peek() == '.' && isdigit(peek(1))) {
                _current++;
                skip_while(isdigit);
            }
            return make_token(NUMBER);
        }
        Token identifier() {
            skip_while([](unsigned char c) { return isalnum(c) || c == '_'; });
            auto it = keyword_types.find(_src.substr(_start, _current - _start));
            return make_token(it != keyword_types.end() ? it->second : IDENTIFIER);
        }
        Token scan_token() {
            unsigned char c = _src[_current++];
            // Identifiers start with _ or [a-z][A-Z]
            if (isdigit(c)) return number();
            if (isalpha(c) || c == '_') return identifier();

            switch (c) {
                case '(': return make_token(LEFT_PAREN);
                case ')': return make_token(RIGHT_PAREN);
                case '{': return make_token(LEFT_BRACE);
                case '}': return make_token(RIGHT_BRACE);
                case '[': return make_token(LEFT_BRACKET);
                case ']': return make_token(RIGHT_BRACKET);
                case ';': return make_token(SEMICOLON);
                case ',': return make_token(COMMA);
                case '.': return make_token(match('?') ? DOT_QUESTIONMARK : DOT);
                case '$': return make_token(DOLLAR);
                case '-': return make_token(match('=') ? MINUS_EQUAL : match('-') ? DECREMENT : MINUS);
                case '+': return make_token(match('=') ? PLUS_EQUAL : match('+') ? INCREMENT : PLUS);
                case '/': return make_token(match('=') ? SLASH_EQUAL : SLASH);
                case '*': return make_token(match('=') ? STAR_EQUAL : STAR);
                case '&': return make_token(match('=') ? BITWISE_AND_EQUAL : match('&') ? AND : BITWISE_AND);
                case '|': return make_token(match('=') ? BITWISE_OR_EQUAL : match('|') ? OR : BITWISE_OR);
                case '^': return make_token(match('=') ? BITWISE_XOR_EQUAL : BITWISE_XOR);
                case '%': return make_token(match('=') ? PERCENTAGE_EQUAL : PERCENTAGE);
                case '~': return make_token(TILDA);
                case '!': return make_token(match('!') ? DOUBLE_BANG : match('=') ? BANG_EQUAL : BANG);
                case '=': return make_token(match('=') ? EQUAL_EQUAL : match('>') ? ARROW : EQUAL);
                case '<': return make_token(match('=') ? LESS_EQUAL : match('<') ? BITSHIFT_LEFT : LESS);
                case '>': return make_token(match('=') ? GREATER_EQUAL : match('>') ? BITSHIFT_RIGHT : GREATER);
                case '"': return skip_past("\"") ? make_token(STRING) : error_token("Unterminated string.", 1);
                case ':': return make_token(match(':') ? DOUBLE_COLON : COLON);
                case '?': return make_token(match('?') ? DOUBLE_QUESTIONMARK : QUESTIONMARK);
            }

            // Rest of a UTF-8 sequence
            skip_while([](unsigned char c) { return (c & 0xC0) == 0x80; });
            return error_token("Unexpected character.", _current - _start);
        }
    public:
        scanner(File* file, errorHandler::ErrorHandler& errors) : _file(file), _errors(errors) {}

        vector<Token> tokenize() {
            vector<Token> tokens;
            while (true) {
                skip_while([](unsigned char c) { return c == ' ' || c == '\r' || c == '\t' || c == '\n'; });
                if (_current == _src.size()) return tokens;

                _start = _current;
                if (_src.substr(_start).starts_with("//")) skip_past("\n");
                else if (_src.substr(_start).starts_with("/*")) {
                    _current += 2;
                    if (!skip_past("*/")) tokens.push_back(error_token("Unterminated block comment.", 2));
                }
                else tokens.push_back(scan_token());
            }
        }
    };
}

vector<Token> tokenize(File* file, errorHandler::ErrorHandler& errors) { return scanner(file, errors).tokenize(); }

#pragma once
#include "common.h"

enum class TokenType {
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

struct File {
    string name;
    // Raw src
    string sourceFile;
    string path;
};

// Span of characters in a source file of code
struct Span {
    //sourceFile.lines[line - 1] + column is the start of the string
    int start;
    int end;

    File* sourceFile = nullptr;

    Span() : start(0), end(0) {};
    Span(int _start, int _end, File* _src) : start(_start), end(_end), sourceFile(_src) {};

    // Get string corresponding to this Span
    [[nodiscard]] string getStr() const {
        return sourceFile->sourceFile.substr(start, end - start);
    }

    // Get the entire line this span is in.
    std::string_view getLine() const {
        int lineStart = start;
        while(lineStart >= 0 && sourceFile->sourceFile[lineStart] != '\n') lineStart--;
        lineStart++;
        int lineEnd = end;
        while(lineEnd < sourceFile->sourceFile.size() && sourceFile->sourceFile[lineEnd] != '\n') lineEnd++;
        lineEnd--;

        return std::string_view(sourceFile->sourceFile.data()+lineStart, lineEnd - lineStart+1);
    }
    int computeLine(){
        int i = start;
        int line = 0;
        while(i >= 0){
            if(sourceFile->sourceFile[i] == '\n') line++;
            i--;
        }
        return line+1;
    }
    int computeColumn(){
        int lineStart = start;
        while(lineStart >= 0 && sourceFile->sourceFile[lineStart] != '\n') lineStart--;
        lineStart++;
        return start - lineStart;
    }
};

struct Token {
    // For things like synthetic tokens and expanded macros
    bool isSynthetic;
    bool isPartOfMacro;
    TokenType type;
    Span str;
    string syntheticStr;
    //default constructor
    Token() {
        isSynthetic = true;
        isPartOfMacro = false;
        type = TokenType::NONE;
    }
    //construct a token from source file string data
    Token(Span _str, TokenType _type) {
        isSynthetic = false;
        isPartOfMacro = false;
        str = _str;
        type = _type;
    }
    Token(TokenType _type, string str) {
        isSynthetic = true;
        isPartOfMacro = true;
        type = _type;
        syntheticStr = str;
    }
    string getLexeme() const {
        if (isSynthetic) return syntheticStr;
        return str.getStr();
    }

    bool equals(const Token& token) const {
        return type == token.type && getLexeme().compare(token.getLexeme()) == 0;
    }
};

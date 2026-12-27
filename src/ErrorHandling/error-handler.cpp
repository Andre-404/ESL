#include "error-handler.h"
#include "../Includes/fmt/format.h"
#include <iostream>
#include <algorithm>

// name:line:column: error: msg
// line
// which part
// symbol: token.get_lexeme()

const string cyan = "\u001b[38;5;117m";
const string black = "\u001b[0m";
const string red = "\u001b[38;5;196m";
const string yellow = "\u001b[38;5;220m";

// Highlights a token
void highlight_token(source_span span) {
    source_file* src = span.file;

    string line_number = std::to_string(span.compute_line());
    string_view line = span.get_line();
    std::cout << yellow << src->name << black << ":" << cyan << line_number << " | " << black;
    std::cout << line << std::endl;

    string highlight = "";
    highlight.insert(highlight.end(), src->name.length() + line_number.length() + 4, ' ');
    for (int i = 0; i < span.compute_column(); i++) {
        if (line[i] == '\t') highlight += '\t';
        else highlight += ' ';
    }
    highlight.insert(highlight.end(), span.end - span.start, '^');

    std::cout << red << highlight << black << "\n";
}
/*
// Reports the origin of a token (climbs the expansion chain the given token took during preprocessing)
void log_expansion_path(Token token) {
    if (!token.macro_ptr) return;

    Token macro_token = *token.macro_ptr;
    std::cout << red << "Note: " << black << "in expansion of macro '" << yellow << macro_token.get_lexeme() << black << "'" << std::endl;
    highlight_token(macro_token);
    log_expansion_path(macro_token);
}

// Used for tokens which appear in macro arguments. Reports the argument substitution path used during preprocessing.
void log_definition_path(Token token) {
    if (!token.parent_ptr || token.parent_ptr == token.macro_ptr) return;

    Token parent_token = *token.parent_ptr;
    Token macro_token = *token.macro_ptr;
    std::cout << red << "Note: " << black << "in definition of macro '" << yellow << macro_token.get_lexeme() << black << "'" << std::endl;
    highlight_token(parent_token);
    log_definition_path(macro_token);
}
*/

namespace error_handling {
    void error_handler::report_error(string_view msg, const Token& token) {
        _errors.emplace_back(string(msg), token.str);
    }
    void error_handler::report_warning(string_view msg, const Token& token) {
        _warnings.emplace_back(string(msg), token.str);
    }
    void error_handler::report_unrecoverable_error(string_view msg) {
        std::cout << msg;
        exit(64);
    }
    vector<string> error_handler::convert_to_json() {
        vector<string> converted_errors;
        for (error& error : _errors) {
            string final = "{";
            source_span span = error.highlight_area;
            final += fmt::format("\"path\": \"{}\", \"code\": {}, \"message\": \"{}\", \"line\": {}, \"start\": {}, \"end\": {}, \"severity\": \"{}\", \"relatedInformation\" :",
                span.file->path, 0, error.msg, span.compute_line(), span.compute_column(),
                span.compute_column() + span.end - span.start, "error");
            final += "[] }";
            converted_errors.push_back(final);
        }
        return converted_errors;
    }
    // Prints the messages in the order they appear in the source
    static void display(vector<error>& messages, const string& label) {
        std::sort(messages.begin(), messages.end(), [](error& left, error& right) {
            return left.highlight_area.start < right.highlight_area.start;
        });
        for (error& message : messages) {
            std::cout << label << black << message.msg << "\n";
            highlight_token(message.highlight_area);
            std::cout << "\n";
        }
    }
    void error_handler::display_errors() { display(_errors, red + "error: "); }
    void error_handler::display_warnings() { display(_warnings, yellow + "warning: "); }
}

#pragma once
#include "../module-defs.h"

namespace error_handling {
    class error {
    public:
        string msg;
        source_span highlight_area;
    };
    class error_handler {
    public:
        // msg is copied, it only has to live until the call returns
        void report_error(string_view msg, const Token& token);
        void report_warning(string_view msg, const Token& token);
        void report_unrecoverable_error(string_view msg);
        bool has_errors() const { return !_errors.empty(); }

        vector<string> convert_to_json();
        void display_errors();
        void display_warnings();
    private:
        vector<error> _errors;
        vector<error> _warnings;
    };
}

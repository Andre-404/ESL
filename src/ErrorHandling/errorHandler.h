#pragma once
#include "../moduleDefs.h"

namespace errorHandler {
    class Error{
    public:
        string msg;
        Span highlightArea;
    };
    class ErrorHandler{
    public:
        // msg is copied, it only has to live until the call returns
        void reportError(string_view msg, const Token& token);
        void reportWarning(string_view msg, const Token& token);
        void reportUnrecoverableError(string_view msg);
        bool hasErrors() const { return !errors.empty(); }

        vector<string> convertToJSON();
        void displayErrors();
        void displayWarnings();
    private:
        vector<Error> errors;
        vector<Error> warnings;
    };
}
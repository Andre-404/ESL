#pragma once
#include "../../../AST/ASTDefs.h"

namespace errorHandler {
    class ErrorHandler;
}

namespace CFG {
    // Functions that are never called are checked too
    // Builds its own typed modules, because unused code might expand type unions and create less optimized code
    void report_type_errors(const vector<AST::ast_module_ptr>& asts, errorHandler::ErrorHandler& errors);
}

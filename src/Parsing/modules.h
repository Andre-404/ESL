#pragma once
#include "../AST/ASTDefs.h"

namespace errorHandler {
    class ErrorHandler;
}

namespace AST {
    // Parses the file at entry_path and every module it imports. A module comes after the modules it imports
    vector<ast_module_ptr> parse_modules(const string& entry_path, errorHandler::ErrorHandler& errors);
}

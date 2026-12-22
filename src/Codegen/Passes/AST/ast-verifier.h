#pragma once
#include "../../../AST/ASTDefs.h"

namespace errorHandler {
    class ErrorHandler;
}

namespace AST {
    void verify(vector<ast_module_ptr>& modules, errorHandler::ErrorHandler& errors);
}

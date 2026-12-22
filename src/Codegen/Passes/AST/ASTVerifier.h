#pragma once
#include "../../../AST/ASTDefs.h"

namespace errorHandler {
    class ErrorHandler;
}

namespace AST {
    // Reports redefinitions, duplicate case values and jumps outside of loops and switches
    void verify(vector<ast_module_ptr>& modules, errorHandler::ErrorHandler& errors);
}

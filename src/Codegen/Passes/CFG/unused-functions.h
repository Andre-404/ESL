#pragma once
#include "../../../TypedAST/typed-ast-defs.h"

namespace errorHandler {
    class ErrorHandler;
}

namespace CFG {
    // Reports a warning for each function and method that isn't `pub` and is never used
    // Methods that only use themselves or each other aren't found
    void report_unused_functions(const vector<typed_module_ptr>& modules, errorHandler::ErrorHandler& errors);
}

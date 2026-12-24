#pragma once
#include "../../../AST/ASTDefs.h"
#include "../../../Includes/unorderedDense.h"
#include "../../../TypedAST/typed-ast-defs.h"

namespace errorHandler {
    class ErrorHandler;
}

namespace CFG {
    // Builds one typed module for each module, in the same order
    vector<typed_module_ptr> build_modules(const vector<AST::ast_module_ptr>& asts, errorHandler::ErrorHandler& errors);

    // Type of each native function
    ankerl::unordered_dense::map<string, shared_ptr<types::FunctionType>>& native_functions();
}

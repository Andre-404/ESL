#pragma once
#include "../../../AST/ast-defs.h"
#include "../../../Includes/unorderedDense.h"
#include "../../../TypedAST/typed-ast-defs.h"

namespace error_handling {
    class error_handler;
}

namespace CFG {
    // Builds one typed module for each module, in the same order
    vector<typed_module_ptr> build_modules(const vector<AST::ast_module_ptr>& asts, error_handling::error_handler& errors);
}

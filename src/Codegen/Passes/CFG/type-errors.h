#pragma once
#include "../../../AST/ast-defs.h"

namespace error_handling {
    class error_handler;
}

namespace CFG {
    // Functions that are never called are checked too
    // Builds its own typed modules, because unused code might expand type unions and create less optimized code
    void report_type_errors(const vector<AST::ast_module_ptr>& asts, error_handling::error_handler& errors);
}

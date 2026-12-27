#pragma once
#include "../AST/ast-defs.h"

namespace error_handling {
    class error_handler;
}

namespace AST {
    // Parses the file at entry_path and every module it imports. A module comes after the modules it imports
    vector<ast_module_ptr> parse_modules(const string& entry_path, error_handling::error_handler& errors);
}

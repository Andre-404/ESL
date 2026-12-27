#pragma once
#include "../../../AST/ast-defs.h"

namespace error_handling {
    class error_handler;
}

namespace AST {
    void verify(vector<ast_module_ptr>& modules, error_handling::error_handler& errors);
}

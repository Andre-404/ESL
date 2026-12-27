#pragma once
#include "macros.h"

namespace AST {
    // Replaces every macro call in the module with its expansion
    void expand_macros(ast_module& module, const macro_table& macros, error_handling::error_handler& errors);
}

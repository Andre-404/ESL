#pragma once
#include "../../../AST/ASTDefs.h"

namespace AST {
    // Removes the statements after a return, break, continue or advance
    void remove_dead_code(vector<ast_module_ptr>& modules);
}

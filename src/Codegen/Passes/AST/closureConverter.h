#pragma once
#include "../../../AST/ASTDefs.h"

namespace AST {
    // A variable that a function literal captures
    struct free_var {
        // In the enclosing function's locals if is_local, else in its own captured variables
        int index;
        bool is_local;
        string name;
    };
    using free_var_map = unordered_map<func_literal*, vector<free_var>>;

    // Marks each variable as global, local or captured, and finds what each function literal captures
    free_var_map find_free_vars(vector<ast_module_ptr>& modules);
}

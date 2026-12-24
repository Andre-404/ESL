#pragma once
#include "../../../TypedAST/typed-ast-defs.h"

namespace CFG {
    // Sets the type of every expression
    void infer_types(const vector<typed_module_ptr>& modules);
}

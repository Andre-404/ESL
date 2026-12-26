#pragma once
#include "../../../TypedAST/typed-ast-defs.h"

namespace CFG {
    // Like infer_types, but parameters, fields and globals that the program never sets can be anything
    void infer_with_outside_code(const vector<typed_module_ptr>& modules);
}

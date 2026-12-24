#pragma once
#include "../../../TypedAST/typed-ast-defs.h"

namespace CFG {
    // Adds nil to the type of every field that may be read before the constructor assigns it, or that it may never assign
    void add_nil_to_unassigned_fields(const vector<typed_module_ptr>& modules);
}

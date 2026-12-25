#pragma once
#include "../../../TypedAST/typed-ast-defs.h"

namespace CFG {
    // Returns instance sites that need to be kept alive for further analysis to work
    vector<types::instance_site> infer_with_outside_code(const vector<typed_module_ptr>& modules);
}

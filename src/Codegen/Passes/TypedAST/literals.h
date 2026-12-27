#pragma once
#include "../../../TypedAST/typed-ast-defs.h"

namespace CFG {
    // Value of a number, string, bool or null token, a null pointer for null
    literal literal_value(const Token& token);
    // Without the quotes, and with escapes replaced
    string string_value(const Token& token);
    // For a null that isn't in the source, like the value of `let a;`
    expr_ptr nil_literal();
}

#pragma once
#include "type-rules.h"
#include "typed-ast-defs.h"

namespace CFG {
    // One step of an expression. `a.x += 1` has three: read a.x, add 1 to that, store the sum in a.x
    struct operation {
        vector<types::rule> rules;
        vector<typed_expr*> operands;
        Token token;

        // The current types of the operands. If expr is one of them, its type is the result of the previous step
        vector<types::type> operand_types() const;
    };
    // The steps of expr in the order they run, after its operands are evaluated
    // Each one gives expr a new value, and the next one can use expr as an operand: `a.x += 1` adds 1 to expr, then stores expr in a.x
    // Variables, assignments, && and || and ?: have none, they only pass on a value
    vector<operation> operations(typed_expr& expr);
}

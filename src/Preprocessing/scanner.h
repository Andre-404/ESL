#pragma once
#include "../module-defs.h"

namespace error_handling {
    class error_handler;
}

vector<Token> tokenize(source_file* file, error_handling::error_handler& errors);

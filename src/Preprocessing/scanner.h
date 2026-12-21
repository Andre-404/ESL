#pragma once
#include "../moduleDefs.h"

namespace errorHandler {
    class ErrorHandler;
}

vector<Token> tokenize(File* file, errorHandler::ErrorHandler& errors);

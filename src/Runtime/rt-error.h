#pragma once
#include "../common.h"

enum class runtimeErrorType : uint8_t{
    WRONG_TYPE,
    WRONG_TYPE_BINARY,
    ARG_CNT,
    INST_FIELD,
    OUT_OF_BOUNDS,
    PLAIN    // msg is printed as is
};
inline constexpr unsigned operator+ (runtimeErrorType const val) { return static_cast<byte>(val); }

// Prints the error with the ESL backtrace and exits. Defined in LLVMHelperExports.h
extern "C" DLLEXPORT void rt_error(const char* msg, uint8_t errType, uint64_t val1, uint64_t val2, uint64_t val3);

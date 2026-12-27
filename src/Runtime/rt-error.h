#pragma once
#include "../common.h"

enum class rt_error_type : uint8_t {
    WRONG_TYPE,
    WRONG_TYPE_BINARY,
    ARG_CNT,
    INST_FIELD,
    OUT_OF_BOUNDS,
    // msg is printed as is
    PLAIN
};
inline constexpr unsigned operator+(rt_error_type const val) { return static_cast<byte>(val); }

// Prints the error with the ESL backtrace and exits. Defined in llvm-helper-exports.h
extern "C" DLLEXPORT void rt_error(const char* msg, uint8_t err_type, uint64_t val1, uint64_t val2, uint64_t val3);

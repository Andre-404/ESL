#pragma once
#include <algorithm>
#include <cstring>
#include "../esl-gc-helpers.h"

namespace object {
    // Number of bytes to copy between 2 polls
    constexpr size_t copy_chunk = 256 * 1024;
    // Elements handled between two safepoints when filling a big store or table
    constexpr size_t fill_chunk = 16 * 1024;

    // For bytes the collector never reads, between objects the stack keeps pinned
    inline void copy_bytes(char* dst, const char* src, size_t n) {
        for (size_t i = 0; i < n; i += copy_chunk) {
            std::memcpy(dst + i, src + i, std::min(copy_chunk, n - i));
            if (i) gc::poll();
        }
    }
    // Same, but the ranges may overlap
    inline void move_bytes(void* dst, const void* src, size_t n) {
        auto move = [&](size_t at) {
            std::memmove((char*)dst + at, (const char*)src + at, std::min(copy_chunk, n - at));
            if (at) gc::poll();
        };
        if (dst <= src) for (size_t i = 0; i < n; i += copy_chunk) move(i);
        else for (size_t i = (n + copy_chunk - 1) / copy_chunk; i-- > 0;) move(i * copy_chunk);
    }
    // Same as memcmp
    inline int compare_bytes(const void* a, const void* b, size_t n) {
        for (size_t i = 0; i < n; i += copy_chunk) {
            if (auto c = std::memcmp((const char*)a + i, (const char*)b + i, std::min(copy_chunk, n - i))) return c;
            if (i) gc::poll();
        }
        return 0;
    }
}

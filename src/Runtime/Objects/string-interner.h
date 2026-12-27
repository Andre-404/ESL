#pragma once
#include "../../Includes/unorderedDense.h"
#include "rt-string.h"

namespace object {

    class string_interner {
        uint64_t _largest_str_size = 0;
        ankerl::unordered_dense::set<rt_string*, rt_string::hash, rt_string::equality> _interned;
        inline static string_interner* global = nullptr;
    public:
        // Not thread safe
        void intern(rt_string* str) {
            _interned.insert(str);
            if (str->sz() > _largest_str_size) _largest_str_size = str->sz();
        }
        // Optimizes checking to avoid having to hash large strings
        rt_string* check_interned(rt_string* str) {
            if (str->sz() > _largest_str_size) return str;
            auto it = _interned.find(str);
            if (it != _interned.end()) return *it;
            return str;
        }
        static void init() {
            string_interner::global = new string_interner {};
        }

        static string_interner& get() {
            return *string_interner::global;
        }
    };

}

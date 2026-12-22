#pragma once
#include <optional>
#include <string_view>
#include "rt-obj.h"

namespace object {
    class rt_arr;

    // This is a header which is followed by the bytes of the string
    // Never changes after it's built, every method that edits returns a new string
    class rt_string : public rt_obj {
        uint32_t _size;

        // The caller fills the bytes. Runtime error if size doesn't fit in 32 bits
        static rt_string* alloc(uint64_t size);
        template<typename F> rt_string* map_bytes(F fn);
        // Calls fn(index) for every match, left to right and without overlaps. An empty needle has none
        template<typename F> void each_match(rt_string* needle, F fn);
    public:
        static constexpr rt_type tag = rt_type::STRING;
        struct hash {
            uint64_t operator()(const object::rt_string* str) const noexcept;
        };

        struct equality {
            bool operator()(object::rt_string* x, object::rt_string* y) const {
                return x->compare(y);
            }
        };
        
        static constexpr bool needs_zeroing = false;

        explicit rt_string(uint32_t sz) : rt_obj(tag), _size(sz) {
            get_str()[sz] = '\0';
        }

        char* get_str() const { return (char*)(this + 1);}
        uint32_t sz() const { return _size; }
        std::string_view view() const { return { get_str(), _size }; }

        bool compare(rt_string* other);

        bool compare(const string& other);

        // Negative, 0 or positive, compares byte by byte
        int order(rt_string* other);

        // Index of the first match at or after from, or -1
        int64_t find(rt_string* needle, uint32_t from = 0);
        // Index of the last match, or -1
        int64_t rfind(rt_string* needle);
        bool starts_with(rt_string* prefix);
        bool ends_with(rt_string* suffix);

        rt_string* concat(rt_string* other);
        // pos and len are clamped to the string
        rt_string* substr(uint32_t pos, uint32_t len);
        // Replaces len bytes at pos, both clamped. Inserts if len is 0, erases if with is empty
        rt_string* splice(uint32_t pos, uint32_t len, rt_string* with);
        // Replaces every match. An empty needle has no matches
        rt_string* replace(rt_string* needle, rt_string* with);
        rt_string* repeat(uint32_t times);
        // Only change ASCII letters
        rt_string* to_upper();
        rt_string* to_lower();
        // Removes ASCII whitespace
        rt_string* trim(bool start = true, bool end = true);
        // Array of the strings between the matches of sep, the whole string if there are none
        rt_arr* split(rt_string* sep);

        // The whole string has to be a number, whitespace around it is fine
        std::optional<double> to_number();

        static rt_string* create(std::string_view sv);
    };
}

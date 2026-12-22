#pragma once
#include "rt-arr-store.h"

namespace object {
    class rt_string;

    class rt_arr : public rt_obj {
        uint32_t _size;
        rt_arr_store* _storage;

        // Returns the storage, which is a new one if it had to grow
        rt_arr_store* reserve(uint64_t min_cap);
    public:
        static constexpr rt_type tag = rt_type::ARRAY;
        rt_arr(size_t size);
        // Copy of init, has_obj has to be true if it may hold objects
        rt_arr(std::span<Value> init, bool has_obj);

        std::span<Value> get_data() { return { get_store()->get_data().data(), _size }; }
        rt_arr_store* get_store() { return gc::read_ref(_storage); }

        uint32_t size() const { return _size; }
        uint32_t capacity() { return get_store()->get_data().size(); }

        void push(Value item);
        // Adds other's elements to the end, other can be this array
        void append(rt_arr* other);
        // Returns the removed element, nil if the array is empty
        Value pop();
        // Grows with copies of fill, or shrinks and zeroes the dropped slots
        void resize(uint32_t new_size, Value fill);
        // index is clamped to _size, so index == _size appends
        void insert(uint32_t index, Value item);
        // Removes up to cnt elements, no-op if index is out of range
        void erase(uint32_t index, uint32_t cnt = 1);
        // Overwrites up to cnt elements, no-op if from is out of range
        void fill(Value val, uint32_t from = 0, uint32_t cnt = UINT32_MAX);
        void reverse();
        // Stable. less can run ESL code: changes it makes to this array are lost
        void sort(function_ref<bool(Value, Value)> less);
        // Zeroes the entire storage(not just the live part) and sets size to 0
        void clear();

        // New array of the elements in [from, to), both are clamped
        rt_arr* slice(uint32_t from, uint32_t to);
        // Index of the first element at or after from that == val, or -1
        int64_t find(Value val, uint32_t from = 0);
        // True if the elements are == pairwise, so nested arrays compare by identity
        bool compare(rt_arr* other);
        // Elements as print shows them, with sep in between
        rt_string* join(rt_string* sep);

        void gc_trace(trace_fn cb);
    };
}

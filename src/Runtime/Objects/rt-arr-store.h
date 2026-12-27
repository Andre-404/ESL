#pragma once
#include <atomic>
#include <span>
#include "rt-obj.h"

namespace object {
    class rt_arr_store : public rt_obj {
        byte _contains_obj; // Optimization flag
        uint32_t _capacity;

    public:
        static constexpr rt_type tag = rt_type::ARRAY_STORAGE_HEADER;
        // The constructor zeroes the slots
        static constexpr bool needs_zeroing = false;

        explicit rt_arr_store(uint32_t cap, uint32_t zero_start);

        std::span<Value> get_data() { return { (Value*)((this + 1)), _capacity }; }
        void set_has_obj() {
            std::atomic_ref<byte> { _contains_obj }.store(1, std::memory_order_release);
        }
        bool has_obj() {
            auto ref = std::atomic_ref<byte> { _contains_obj };
            return ref.load(std::memory_order_acquire) != 0;
        }

        // has_obj has to be true if init may hold objects. Runtime error if capacity is over 2^31
        static rt_arr_store* alloc(uint64_t capacity, std::span<Value> init, bool has_obj = false);

        // Stores val and barriers it
        void set(uint32_t i, Value val) {
            gc::store_ref(get_data()[i], val);
            if (!is_obj(val)) return;
            set_has_obj();
            gc::write_b(decode_obj(val));
        }
        // Copies another store's slots, from_has_obj is that store's has_obj()
        void copy(uint32_t to, std::span<Value> from, bool from_has_obj);
        // Moves cnt slots, the ranges may overlap
        void shift(uint32_t to, uint32_t from, uint32_t cnt);
        void fill(uint32_t from, uint32_t cnt, Value val);

        // For the collector, see gc-customization.cpp
        void gc_trace(trace_fn cb);
    };
}

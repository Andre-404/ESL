#pragma once
#include <bit>
#include <cstring>
#include "rt-arr.h"
#include "rt-arr-store.h"
#include "rt-buffer.h"
#include "rt-string.h"

namespace object {
    // Swiss table(see abseil's flat_hash_map / go's swisstable)
    // Every helper returns a bitset with the high bit of each matching byte set.
    // Control byte: 0b0hhhhhhh full(low 7 bits of the hash), 0b10000000 empty, 0b11111110 deleted
    namespace swiss {
        constexpr uint32_t group_sz = 8;
        constexpr byte ctrl_empty = 0x80;
        constexpr byte ctrl_deleted = 0xFE;
        constexpr uint64_t lsb = 0x0101010101010101ull;
        constexpr uint64_t msb = 0x8080808080808080ull;

        inline uint64_t load_group(const byte* ctrl, uint32_t group) {
            uint64_t v;
            memcpy(&v, ctrl + group * group_sz, sizeof(v));
            return v;
        }
        inline void set_group(byte* ctrl, uint32_t group, uint64_t g) {
            memcpy(ctrl + group * group_sz, &g, sizeof(g));
        }
        // Can report false positives in bytes above a real match(borrow propagation),
        // callers always confirm with a key comparison. Never matches an empty or deleted byte
        inline uint64_t match_h2(uint64_t group, byte h2) {
            uint64_t x = group ^ (lsb * h2);
            return (x - lsb) & ~x & msb;
        }
        inline uint64_t match_empty(uint64_t group) { return group & ~(group << 6) & msb; }
        inline uint64_t match_empty_or_deleted(uint64_t group) { return group & ~(group << 7) & msb; }
        inline uint64_t match_full(uint64_t group) { return ~group & msb; }
        // Slot(within the group) of the lowest set bit of a match bitset
        inline uint32_t first_slot(uint64_t bits) { return std::countr_zero(bits) >> 3; }
        inline uint64_t reset_group(uint64_t group) {
            auto x = group & msb;
            return (~x + (x >> 7)) & ~lsb;
        }
    }

    // Control bytes live in an unscanned rt_buffer, slots live in a traced rt_arr_store laid out as
    // [key0, val0, key1, val1, ...]
    // Empty slots are always zeroed since the whole slot store gets traced.
    class rt_hashmap : public rt_obj {
        uint32_t _count;
        uint32_t _growth_left;  // Empty slots not counting tombstones
        uint32_t _capacity;     // Must be power of 2 multiple of swiss::group_sz
        rt_buffer* _ctrl;
        rt_arr_store* _slots;

        rt_buffer* get_ctrl() { return gc::read_ref(_ctrl); }
        rt_arr_store* get_slots() { return gc::read_ref(_slots); }

        byte* ctrl() { return get_ctrl()->get_data().data(); }
        Value* slots() { return get_slots()->get_data().data(); }

        // Slot holding key, or -1. c and s are the current ctrl() and slots()
        int64_t find_slot(const byte* c, Value* s, rt_string* key, uint64_t hash);
        void rehash(uint32_t new_cap);
        void in_place_rehash();
    public:
        static constexpr rt_type tag = rt_type::HASH_MAP;
        // Capacity is sized so that expected entries fit without a rehash
        rt_hashmap(uint32_t expected = 0);

        uint32_t size() const { return _count; }
        uint32_t capacity() const { return _capacity; }

        // Pointer to the value slot, invalidated by any later mutation of the map or gc cycle
        Value* find(rt_string* key);
        bool contains(rt_string* key) { return find(key) != nullptr; }
        void insert_or_assign(rt_string* key, Value val);
        bool erase(rt_string* key);
        void clear();

        // Inserts all of other's entries, they replace the ones with the same key
        void merge(rt_hashmap* other);
        // New map with the same entries
        rt_hashmap* copy();
        // Both list the entries in the same order until the map changes
        rt_arr* keys();
        rt_arr* values();

        // fn(Value key, Value val), key is always an encoded rt_string
        template<typename F>
        void for_each(F fn) {
            auto c = ctrl();
            auto s = slots();
            for (uint32_t g = 0; g < _capacity / swiss::group_sz; g++) {
                for (auto m = swiss::match_full(swiss::load_group(c, g)); m; m &= m - 1) {
                    auto i = g * swiss::group_sz + swiss::first_slot(m);
                    fn(gc::read_ref(s[2 * i]), gc::read_ref(s[2 * i + 1]));
                }
            }
        }

        void gc_trace(trace_fn cb);
    };
}

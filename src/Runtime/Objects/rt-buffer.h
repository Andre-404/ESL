#pragma once
#include <algorithm>
#include <array>
#include <bit>
#include <cassert>
#include <cstring>
#include <span>
#include "rt-obj.h"

namespace object {
    // Raw bytes owned by the gc. Movable like every other rt_obj, but never scanned,
    // so it must not hold references to other managed objects
    class rt_string;

    class rt_buffer : public rt_obj {
        uint32_t _size;

        std::span<byte> range(uint32_t from, uint32_t to) {
            to = std::min(to, _size);
            from = std::min(from, to);
            return get_data().subspan(from, to - from);
        }
    public:
        static constexpr rt_type tag = rt_type::BUFFER;
        static constexpr bool needs_zeroing = false;
        // The bytes are left as they are
        explicit rt_buffer(uint32_t size) : rt_obj(tag), _size(size) {}
        rt_buffer(uint32_t size, byte fill);

        std::span<byte> get_data() { return { (byte*)(this + 1), _size }; }
        uint32_t size() const { return _size; }

        // T at index at, which has to fit in the buffer
        template<typename T>
        T load(uint32_t at, std::endian order = std::endian::little) {
            assert(uint64_t(at) + sizeof(T) <= _size);
            std::array<byte, sizeof(T)> raw;
            memcpy(raw.data(), get_data().data() + at, sizeof(T));
            if (order != std::endian::native) std::ranges::reverse(raw);
            return std::bit_cast<T>(raw);
        }
        template<typename T>
        void store(uint32_t at, T val, std::endian order = std::endian::little) {
            assert(uint64_t(at) + sizeof(T) <= _size);
            auto raw = std::bit_cast<std::array<byte, sizeof(T)>>(val);
            if (order != std::endian::native) std::ranges::reverse(raw);
            memcpy(get_data().data() + at, raw.data(), sizeof(T));
        }

        // src can be part of this buffer
        uint32_t write(uint32_t at, std::span<const byte> src);
        // Overwrites up to cnt bytes, no-op if from is out of range
        void fill(byte val, uint32_t from = 0, uint32_t cnt = UINT32_MAX);
        // Index of the first val at or after from, or -1
        int64_t find(byte val, uint32_t from = 0);
        bool compare(rt_buffer* other);

        // Copies of the bytes in [from, to), both are clamped
        rt_buffer* slice(uint32_t from, uint32_t to);
        rt_string* to_string(uint32_t from = 0, uint32_t to = UINT32_MAX);

        static rt_buffer* alloc(uint32_t size, byte fill = 0);
        static rt_buffer* create(std::span<const byte> bytes);
    };
}

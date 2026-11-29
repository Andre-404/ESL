#pragma once
#include <atomic>
#include <cstdint>

namespace gc {
    class managed {
        uint8_t _type_id;
    public:
        static constexpr bool needs_zeroing = true;
        static constexpr uint8_t unbuilt_type = 0;

        // Release, so a collector that reads the type as built also sees the zeroing before it
        explicit managed(uint8_t type_id) {
            std::atomic_ref { _type_id }.store(type_id, std::memory_order_release);
        }

        uint8_t get_type_id() const { return _type_id; }
        bool is_built() {
            return std::atomic_ref { _type_id }.load(std::memory_order_acquire) != unbuilt_type;
        }
    };
}

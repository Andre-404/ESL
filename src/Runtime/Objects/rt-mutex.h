#pragma once
#include <mutex>
#include "rt-obj.h"

namespace object {
    class rt_mutex : public rt_obj {
        static_assert(std::is_trivially_destructible_v<std::mutex>);
        std::mutex _mtx;
    public:
        static constexpr rt_type tag = rt_type::MUTEX;
        rt_mutex() : rt_obj(tag) {}

        // Pauses don't wait for a thread that waits here
        void lock() { if (!try_lock()) gc::run_blocking([this] { _mtx.lock(); }); }
        bool try_lock() { return _mtx.try_lock(); }
        void unlock() { _mtx.unlock(); }
    };
}

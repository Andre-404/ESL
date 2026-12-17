#pragma once
#include <atomic>
#include <cstdint>
#include <mutex>

namespace gc::detail {
    class sync_point {
        std::mutex _mtx;
        size_t _waiting, _expected;
        // Int-sized, so wait and notify go straight to the futex (linux quirks)
        std::atomic<uint32_t> _phase;

    public:
        sync_point() : _waiting(0), _expected(0), _phase(0) {}
        void register_waiter()  { std::lock_guard lk(_mtx); ++_expected; }

        size_t expected() { std::lock_guard lk(_mtx); return _expected; }

        void as_waiter(auto&& f) {
            register_waiter();
            f();
            deregister_waiter();
        }

        void deregister_waiter() {
            auto lk = std::unique_lock { _mtx };
            if (_waiting == --_expected) {
                ++_phase;
                _waiting = 0;
                lk.unlock();
                _phase.notify_all();
            }
        }

        void arrive_and_wait() {
            auto lk = std::unique_lock { _mtx };
            auto my_phase = _phase.load();
            if (++_waiting == _expected) {
                ++_phase;
                _waiting = 0;
                lk.unlock();
                _phase.notify_all();
            } else {
                lk.unlock();
                _phase.wait(my_phase);
            }
        }
    };
}

#pragma once

#include <mutex>
#include "../../Includes/unorderedDense.h"
#include "../../Includes/rpmalloc/rpmalloc.h"

namespace gc::detail {
    class tcb;
    class tcb_registry {
        std::mutex _mtx;
        ankerl::unordered_dense::set<tcb*> _registry;
        std::vector<tcb*> _pending_free;
    public:
        tcb_registry() {};

        template<typename F>
        void add(tcb* tcb, F under_lock) {
            auto lk = std::lock_guard { _mtx };
            _registry.insert(tcb);
            under_lock();
        }
        // Freeing the tcb immediatelly can cause problems, so we introduce epoch reclamation
        template<typename F>
        void remove(tcb* tcb, F under_lock) {
            auto lk = std::lock_guard { _mtx };
            _registry.erase(tcb);
            _pending_free.push_back(tcb);
            under_lock();
        }

        template<typename F>
        void with_snapshot(F consume) {
            auto lk = std::lock_guard { _mtx };
            // Before each snapshow free the dead tcbs, guaranteed to happen every cycle
            for (auto t : _pending_free) rpfree(t);
            _pending_free.clear();
            consume(_registry);
        }

        template<typename F>
        void under_lock(F f) {
            auto lk = std::lock_guard { _mtx };
            f();
        }

        size_t size() {
            auto lk = std::lock_guard { _mtx };
            return _registry.size();
        }
    };
}
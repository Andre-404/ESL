#pragma once
#include <atomic>
#include <concepts>
#include <mutex>
#include "platform-specific.h"

// Pushes and take_all are lock free, pops exclude each other: with one popper at a time the head
// can't leave and come back under it, so there's no ABA (Linux llist's rule)
namespace gc::detail {
    template<typename T>
    concept tstack_node = requires(T* node, T* next) {
        node->link(next);
        node->unlink();
        { node->next() } -> std::convertible_to<T*>;
    };
    
    template<typename T>
    class tnode {
        std::atomic<T*> _next;
    public:
        tnode() : _next(nullptr) {}

        void link(T* next) { _next.store(next, std::memory_order_relaxed); }
        void unlink() { _next.store(nullptr, std::memory_order_relaxed); }
        T* next() const { return _next.load(std::memory_order_relaxed); }
    };

    template<tstack_node T>
    class tstack {
        T* _head;
        std::mutex _pop_mtx;
    public:
        tstack() : _head(nullptr) {}

        void lfpush(T* node) { lfpush_range(node, node); }
        T* lfpop() {
            platform::spin_lock(_pop_mtx);
            auto _ = std::scoped_lock { std::adopt_lock, _pop_mtx };
            auto ref = std::atomic_ref { _head };
            auto old_head = ref.load(std::memory_order_acquire);

            // Fails only on a push, and nobody else can pop the new head
            while (old_head && !ref.compare_exchange_weak(
                old_head, old_head->next(),
                std::memory_order_acquire,  // observe prior push stores
                std::memory_order_acquire)) {}

            if (old_head) old_head->unlink();
            return old_head;
        }
        void lfpush_range(T* first, T* last) {
            auto ref = std::atomic_ref { _head };
            auto old_head = ref.load(std::memory_order_relaxed);

            do last->link(old_head);
            while (!ref.compare_exchange_weak(old_head, first, std::memory_order_release,std::memory_order_relaxed));
        }

        T* lf_take_all() { return std::atomic_ref { _head }.exchange(nullptr, std::memory_order_acquire); }
    };
}

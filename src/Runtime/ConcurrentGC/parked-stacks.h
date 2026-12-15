#pragma once
#include <cassert>
#include <cstddef>
#include <ranges>
#include <span>

namespace gc::detail {
    // At the top of every coroutine stack, the main thread stack's is in the tcb
    // While parked the stack is live from sp to top
    struct alignas(16) stack_meta {
        stack_meta *prev = nullptr, *next = nullptr;
        size_t *sp = nullptr, *top = nullptr;
        std::span<size_t> words() { return { sp, top }; }
    };
    // Newest first, stacks before _clean were parked since the last scan
    class parked_list {
        stack_meta *_head = nullptr, *_clean = nullptr;
    public:
        struct iterator {
            stack_meta* s = nullptr;
            using value_type = std::span<size_t>;
            using difference_type = std::ptrdiff_t;
            std::span<size_t> operator*() const { return s->words(); }
            iterator& operator++() { s = s->next; return *this; }
            iterator operator++(int) { auto i = *this; s = s->next; return i; }
            bool operator==(const iterator&) const = default;
        };
        auto all() { return std::ranges::subrange(iterator { _head }, iterator {}); }
        auto dirty() { return std::ranges::subrange(iterator { _head }, iterator { _clean }); }
        void mark_clean() { _clean = _head; }

        void push(stack_meta* s) {
            assert(!s->prev && _head != s && "parking a stack already parked");
            s->next = _head;
            if (_head) _head->prev = s;
            _head = s;
        }
        // No-op if it isn't parked
        void remove(stack_meta* s) {
            if (!s->prev && _head != s) return;
            if (_clean == s) _clean = s->next;
            (s->prev ? s->prev->next : _head) = s->next;
            if (s->next) s->next->prev = s->prev;
            s->prev = s->next = nullptr;
        }
    };
}

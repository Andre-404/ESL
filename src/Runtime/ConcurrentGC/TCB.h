#pragma once

#include <array>
#include <span>

#include "mark-buf.h"
#include "arena.h"

namespace gc {
    // Users of TCB shouldn't be able to see any of its methods so we hide them by casting to this handle
    class tcb_handle {};
    namespace detail {
        class thd_mark_info {
            mark_buf* _wbbuf;
            size_t* _stack_start;
            size_t* _stack_end;
            // Main stack of this thread, used when a thread runs coroutines
            std::span<size_t> _parent;
        public:
            thd_mark_info() : _wbbuf(nullptr), _stack_start(nullptr), _stack_end(nullptr) {}

            // start == high address
            void set_stack(size_t* start) { _stack_start = start; _parent = {}; }
            void set_stack_end(size_t* end) { _stack_end = end; }
            // The stack the thread ran on becomes the parent, live from parent_end up to its start
            void switch_stack(size_t* start, size_t* parent_end) {
                assert(_stack_start && _parent.empty() && "a coroutine switches only from the thread's own stack");
                _parent = { parent_end, _stack_start };
                _stack_start = start;
            }
            // Back onto the parent
            void switch_stack() {
                assert(!_parent.empty() && "switching back without a coroutine to leave");
                _stack_start = _parent.data() + _parent.size();
                _parent = {};
            }
            std::array<std::span<size_t>, 2> get_stacks() {
                if (!_stack_start) return {};
                return {
                    std::span<size_t>{ _stack_end, (size_t)(_stack_start - _stack_end) },
                    _parent
                };
            }

            void set_wbbuf(mark_buf* wbbuf) { _wbbuf = wbbuf; }
            mark_buf* get_wbbuf() const { return _wbbuf; }
        };

        // TODO: maybe implement an intrusive dll to store tcbs in registry
        enum class thd_state : uint8_t { running = 0, has_pending = 1, blocked = 2, handshaking = 3, dead = 4 };
        class tcb : public tcb_handle {
            std::atomic<thd_state> _thd_state;
            thd_mark_info _mark_info;
            uint8_t _opcode;
            arena _arena;
        public:
            tcb() : _thd_state(thd_state::running), _opcode(0) {}

            thd_mark_info& get_mark_info() { return _mark_info; }
            arena& get_arena() { return _arena; }

            // Always read AFTER and acq load, and set before a rel store on thd_state
            void set_opcode(uint8_t opcode) { _opcode = opcode; }
            // Opcode == 0 is reserved
            uint8_t get_opcode() const { return _opcode; }

            thd_state load_state() const { return _thd_state.load(std::memory_order_acquire); }

            bool is_running() const { auto s = load_state(); return s == thd_state::running || s == thd_state::has_pending; }
            void wait_transition(thd_state old) const { _thd_state.wait(old); }
            void transition(thd_state new_state) {
                _thd_state.store(new_state, std::memory_order_release);
                _thd_state.notify_one();
            }
            // acq because we are reading the old state, rel because we are usually publishing opcode before this
            bool try_transition(thd_state expected, thd_state desired) {
                return _thd_state.compare_exchange_strong(expected, desired, std::memory_order_acq_rel);
            }
        };
    }



}
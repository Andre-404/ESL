#pragma once

#include <span>

#include "mark-buf.h"
#include "parked-stacks.h"
#include "arena.h"

namespace gc {
    // Users of TCB shouldn't be able to see any of its methods so we hide them by casting to this handle
    class tcb_handle {};
    namespace detail {
        class thd_mark_info {
            mark_buf* _wbbuf;
            // Currently executing stack
            stack_meta* _running;
            // Main thread stack, parked while a coroutine runs
            stack_meta _main;
            // Stacks parked on this thread
            parked_list _parked;

            void switch_to(stack_meta* to, size_t* sp) {
                assert(to != _running && "switching to the running stack");
                _running->sp = sp;
                _parked.push(_running);
                _parked.remove(to);
                _running = to;
            }
        public:
            thd_mark_info() : _wbbuf(nullptr), _running(&_main) {}
            thd_mark_info(const thd_mark_info&) = delete;
            thd_mark_info(thd_mark_info&&) = delete;

            // start == high address
            void set_stack(size_t* start) { _parked.remove(&_main); _main.top = start; _running = &_main; }
            void set_stack_end(size_t* end) { _running->sp = end; }
            // Switch to a coroutine stack and park the running stack at sp
            void switch_stack(size_t* top, size_t* sp) { switch_to((stack_meta*)top, sp); }
            // Switch back to main thread stack and park the coroutine
            void switch_stack(size_t* sp) { switch_to(&_main, sp); }
            auto all_parked() { return _parked.all(); }
            auto dirty_parked() { return _parked.dirty(); }
            // Called after a scan
            void mark_parked_clean() { _parked.mark_clean(); }
            void remove_parked(size_t* top) { _parked.remove((stack_meta*)top); }
            std::span<size_t> get_stack() { return _running->top ? _running->words() : std::span<size_t> {}; }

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

#pragma once

#include <thread>
#include <unordered_map>

#include "pg-manager.h"
#include "parked-stacks.h"
#include "copier.h"
#include "marker.h"
#include "pruner.h"
#include "TCB-registry.h"
#include "sync-point.h"
#include "transition-manager.h"
#include "gc-heuristic.h"
#include "gc-metrics.h"
#include "collection-request.h"
#include "cleanups.h"
#include "heap-verifier.h"

namespace gc::detail {
    enum class gc_state : uint8_t {
        none = 0,
        marking = 1,
        stw = 2
    };
    constexpr uint8_t gc_state_mask = 0b011;
    class collector {
        // Roughly grouped by cache lines
        tcb_registry _tcb_registry;

        std::atomic<size_t> _alloc_sz;
        size_t _mark_alloc_start;
        post_manager _thd_state_mngr;
        std::atomic_ref<uint8_t> _gc_flag;
        // Master copy of the good pointer color, every thread caches it in r14
        std::atomic<uint64_t> _good_color { 0 };
        collection_request _collection_req;
        bool _express = false;

        sync_point _gate;
        std::mutex _root_mtx;
        std::vector<size_t*> _roots;
        // Start args of the threads that haven't started yet
        std::unordered_map<tcb*, std::span<size_t>> _temp_roots;

        marker _marker;
        copier _copier;
        cleanups _cleanups;
        heap_verifier _verifier;

        gc_heuristics _heuristic;
        gc_metrics    _metrics;
        cycle_stats   _cycle;

        pruner _pruner;

        // Intentionally last because it contains large cache
        pg_manager _pg_manager;
        std::thread _worker;

        enum class stw_role : uint8_t { mutator, collector };

        bool state_is(gc_state s) const {
            return (_gc_flag.load(std::memory_order_acquire) & gc_state_mask) == (uint8_t)s;
        }
        void reload_color() const {
            platform::write_color(_good_color.load(std::memory_order_relaxed));
        }

        // Page mutators, shared by mutator and worker stw functions. Both tolerate a null
        // list, which is what an arena with no pages of a given size class hands them.
        auto gather_fn() {
            return [this](pg_meta* start) { _copier.gather(start, !_express); return start; };
        }
        auto prune_pgs_fn() {
            return [this](pg_meta* start) {
                auto b = _pg_manager.start_batch();
                return _pruner.prune(start, _pg_manager.bits(), [&](pg_meta* pg) { b.add(pg); });
            };
        }
        // Every stw phase runs its mutator over the pages this thread owns, and the collector
        // additionally over the ones handed back to the manager by dead threads
        template<typename F>
        void mutate_all(std::span<tcb*> owned, stw_role role, F fn) {
            for (auto t : owned) t->get_arena().mutate_owned(fn);
            if (role == stw_role::collector) _pg_manager.mutate_owned(fn);
        }
        auto get_obj_base() {
            return [&](uint8_t* ptr) {
                if (auto pg = _pg_manager.pg_from_ptr(ptr))
                    return pg->from_interior(ptr);
                return (managed*)nullptr;
            };
        }

        std::vector<tcb*> post_with_state(uint8_t flags, uint8_t op);
        void stw_enter(std::span<tcb*> owned, stw_role role);
        size_t stw_mark(std::span<tcb*> owned, stw_role role);
        void stw_copy(std::span<tcb*> owned, stw_role role);
        void stw_prune(std::span<tcb*> owned, stw_role role);
        size_t stw(std::span<tcb*> owned, stw_role role);

        void concurrent_mark();
        void scan_stacks(tcb* t, bool stw);
        void scan_temp_roots(bool pin);
        size_t worker_stw();
        void mutator_stw(tcb* handle);
        void collect_metrics();
        uint64_t* end_cycle(size_t alloc_snapshot);

        void concurrent_loop();
        void process_pending(tcb* handle);
        void handle_pending(tcb* handle);
        void block(tcb* handle);
        // Pushes the callee-saved registers, sets the stack end below them and runs f
        void with_stack_end(tcb* handle, function_ref<void() const> f);

        // Requests a cycle once alloc, the external cost and the live set pass the trigger
        void request_if_over(size_t alloc);
        [[gnu::cold, clang::noinline]] void alloc_update(tcb* t, size_t debt);
        // Collects and retries try_alloc, aborts if there is still no room for sz bytes
        [[gnu::cold, clang::noinline]] void* force_collection(size_t sz, tcb* handle, function_ref<void*() const> try_alloc);

    public:
        explicit collector(uint8_t& flag, gc_tuning tuning = {})
            : _gc_flag(flag), _mark_alloc_start(0),_copier(config::copy_evac_threshold),
            _verifier(tuning.verify_heap, _pg_manager), _heuristic(tuning), _pg_manager(tuning.scavenge)
        {
            _worker = std::thread { &collector::concurrent_loop, this };
            _cleanups.run(*this);
        }
        ~collector() {
            stop();
        }
        // Waits for the cleanups already queued, then ends collection. Mutators may keep running against
        // the collector after it, the runner too
        void stop() {
            if (!_worker.joinable()) return;
            _cleanups.drain();
            _collection_req.shutdown();
            _worker.join();
        }
        // Leaves blocked, where create_tcb starts a thread, and hands back its start args: from here only
        // the caller holds them, so they must be on its tracked stack before it polls
        std::span<size_t> thd_prologue(tcb* handle);
        // Runs f with the thread blocked: pauses don't wait for it, stack/reg info is frozen on the stack
        // and scanned by the marker in the event of a gc cycle
        // For this reason f must not access any references on the heap since they might be moved,
        // and what it uses must stay reachable from the calling frames (see gc::run_blocked)
        void run_blocked(tcb* handle, function_ref<void() const> f);
        tcb* create_tcb(size_t* start_args, size_t args_cnt);
        void delete_tcb(tcb* handle);

        void flush_wbbuf(tcb* handle);
        void register_root(size_t* root);
        // Blocks until a cycle that starts after the call completes
        void collect(tcb* handle);
        int64_t add_cleanup(managed* tracked, size_t cleanup, size_t arg, size_t external = 0);
        bool remove_cleanup(int64_t id) { return _cleanups.remove(id); }

        managed* alloc(size_t sz, tcb* handle);
        // GC uses the top 32 bytes of the stack to keep track of it with a linked list structure
        void* alloc_stack(tcb* t, size_t bytes) {
            auto* base = (uint8_t*)_pg_manager.new_stack(bytes);
            if (!base) [[unlikely]]
                base = (uint8_t*)force_collection(bytes, t, [&] { return _pg_manager.new_stack(bytes); });
            auto* top = base + bytes - sizeof(stack_meta);
            return new (top) stack_meta { .top = (size_t*)top };
        }
        void free_stack(tcb* t, void* top, size_t bytes) {
            t->get_mark_info().remove_parked((size_t*)top);
            _pg_manager.free_stack((uint8_t*)top + sizeof(stack_meta) - bytes, bytes);
        }

        void poll(tcb* handle) {
            if (handle->load_state() == thd_state::has_pending) process_pending(handle);
        }

        bool wb_active() const { return _gc_flag.load(std::memory_order_acquire) > 0; }

        gc_stats stats();
    };
}

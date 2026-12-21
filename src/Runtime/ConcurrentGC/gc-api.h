#pragma once
#include <atomic>
#include <cstdint>

#include "TCB.h"
#include "customization.h"
#include "gc-heuristic.h"
#include "gc-metrics.h"
#include "pg-meta.h"
#include "ref-slot.h"  // IWYU pragma: export

namespace gc {
    void init_gc(uint8_t& flag, gc_tuning tuning = {});
    void end_gc();
    // start_args is a root until init_thd hands it back
    [[nodiscard]] tcb_handle* create_tcb(void* start_args, size_t arg_cnt);
    // Starts the thread create_tcb registered and returns the start args it was given
    // Also sets main thread stack start
    std::span<size_t> init_thd(tcb_handle* handle, void* stack_start);
    // switches to the coroutine stack at top and parks the working stack from sp (the switch's fctx)
    void switch_stack(tcb_handle* handle, void* top, void* sp);
    // switches to main thread stack and parks the coroutine from sp to its top
    void switch_stack(tcb_handle* handle, void* sp);
    void delete_tcb(tcb_handle* handle);
    // Must be done once at the start of the program from a single thread
    void register_root(size_t* root);
    // Runs f with the thread blocked: pauses don't wait for it, and scan the frames that called this but
    // not f's own, so f must not load any references, but can touch general heap bytes
    // f must never move or clear its captures
    void run_blocked(tcb_handle* handle, function_ref<void() const> f);
    // Blocks until a cycle that starts after the call completes
    void collect(tcb_handle* handle);
    gc_stats stats();
    // cleanup and arg are kept alive until tracked dies if they are objects, so they must not point to
    // tracked or it never dies
    // Returns the cleanup's id, 0 if it isn't registered (tracked lives outside the heap, or the GC is stopping).
    // external_bytes is what tracked holds outside the heap (an fd, a socket): it counts toward triggering the
    // next collection, and remove_cleanup takes it back
    int64_t add_cleanup(managed* tracked, size_t cleanup, size_t arg, size_t external_bytes = 0);
    // True if the cleanup was registered and now never runs. Finds only cleanups whose object is alive
    bool remove_cleanup(int64_t id);
    // Stack that can be used for coroutines, never moved, scanned conservativly
    // Pointer returned is the top of the stack (high addr)
    // Collects if there is no room, and aborts if that didn't make any
    void* alloc_stack(tcb_handle* handle, size_t bytes);
    // Free it on the thread that ran its coroutine
    void free_stack(tcb_handle* handle, void* top, size_t bytes);
    namespace detail {
        [[nodiscard]] managed* alloc(size_t sz, tcb_handle* handle, bool zero);
    }

    // If needs_zeroing is false, the constructor must make sure that the entire object is setup in the constructor
    // (meaning there the tracer cannot possibly reach stale memory)
    // memory fence is required to publish everything the object wrote to its header
    // A zeroed object over 256 KiB polls between memset chunks, so a cycle can mark it while it still reads as
    // managed::unbuilt_type and never trace it: its constructor barriers every reference it stores, as an
    // object allocated black does
    template<typename T, typename... Args>
    [[nodiscard]] T* make_gc(tcb_handle* handle, size_t extra_bytes, Args&&... args) {
        static_assert(std::is_base_of_v<managed, T>);
        auto* obj = new (detail::alloc(sizeof(T) + extra_bytes, handle, T::needs_zeroing))
            T(std::forward<Args>(args)...);
        std::atomic_thread_fence(std::memory_order_release);
        // Always pin when allocating in case there is a collection running right now
        if (obj_is_pinned(obj)) [[unlikely]] detail::pg_meta::head_from_ptr(obj)->pin();
        return obj;
    }

    void write_barrier(tcb_handle* handle, managed* obj);
    void poll_safepoint(tcb_handle* handle);
    void push_wbbuf(tcb_handle* handle);
}

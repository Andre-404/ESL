#include <bit>
#include <utility>

#include "pg-manager.h"
#include "gc-config.h"

using namespace gc::detail;

pg_meta* pg_manager::new_pg(size_t obj_sz) {
    auto cl = config::sz_to_class(obj_sz);
    if (cl == config::large_class) [[unlikely]] {
        auto n = (obj_sz + config::page_sz - 1) / config::page_sz;
        return _allocator.alloc_pg(obj_sz, n);
    }

    if (!_partial[cl].approx_empty()) {
        auto _ = std::lock_guard { _part_mtx };
        auto pg = _partial[cl].pop();
        if (pg) return pg;
    }

    // alloc_aligned takes a power of two of at most 64 pages
    static_assert(std::has_single_bit(config::small_obj_pgs) && config::small_obj_pgs <= 64);
    return _allocator.alloc_pg(config::sz_classes[cl], config::small_obj_pgs, true);
}

void* pg_manager::new_stack(size_t bytes) {
    auto n = bytes / config::page_sz;
    assert(n * config::page_sz == bytes && std::has_single_bit(n) && n >= config::commit_granule && n <= 64);
    auto base = _allocator.alloc_span(n, true);
    if (base && !os::stack_install(base, bytes, config::page_sz)) [[unlikely]] {
        _allocator.free_span(base, n);
        return nullptr;
    }
    return base;
}

void pg_manager::free_stack(void* base, size_t bytes) {
    // TODO: what if removing the guard fails?
    if (os::stack_remove(base, bytes, config::page_sz)) _allocator.free_span(base, bytes / config::page_sz);
}

static size_t compute_idx(pg_meta* pg, pg_meta* base) {
    auto offset = pg - base;
    return offset * gc::config::page_sz / gc::config::free_batch_sz;
}

std::generator<pg_meta*> pg_manager::runs() {
    auto hdrs = _allocator.meta_base();
    for (size_t i = 0, n = _allocator.committed(); i < n;) {
        if (hdrs[i].is_active())  {
            co_yield hdrs + i;
            i += hdrs[i].num_pages();
        } else {
            i++;
        }
    }
}

void pg_manager::free_pgs() {
    auto wl = _pending_free.lf_take_all();
    size_t lo = ~size_t(0), hi = 0;
    while (wl) {
        auto pg = wl;
        wl = wl->next();
        auto idx = compute_idx(pg, _allocator.meta_base());
        lo = std::min(lo, idx);
        hi = std::max(hi, idx);
        pg->link(_buckets[idx]);
        _buckets[idx] = pg;
    }

    for (auto i = lo; i <= hi; i++) {
        auto pg = std::exchange(_buckets[i], nullptr);
        if (pg) _allocator.free_pgs(pg);
    }
}

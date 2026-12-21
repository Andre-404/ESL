#include <gtest/gtest.h>
#include <atomic>
#include <cmath>
#include <cstring>
#include <mutex>
#include <thread>
#include <ucontext.h>
#include <unordered_set>
#include <vector>
#include "../collector.h"
#include "../TCB.h"
#include "../managed.h"
#include "../pg-meta.h"
#include "../gc-heuristic.h"
#include "../gc-api.h"
#include "customization-helper.h"
#include "rpmalloc/rpmalloc.h"

using namespace gc;
using namespace gc::detail;
using namespace std::chrono_literals;

namespace {

    struct RpmallocThreadInitializer {
        RpmallocThreadInitializer() {
            rpmalloc_thread_initialize();
        }
        ~RpmallocThreadInitializer() {
            rpmalloc_thread_finalize();
        }
    };

    inline void ensure_rpmalloc_thread_ready() {
        thread_local RpmallocThreadInitializer thread_init;
    }

    class CollectorTest : public ::testing::Test {
    protected:
        collector*  gc          = nullptr;
        uint8_t*    gc_flag     = nullptr;

        void SetUp() override {
            gc_flag = new uint8_t(0);
            gc      = new collector(*gc_flag);
            // Give the worker thread a moment to enter its loop.
            std::this_thread::sleep_for(20ms);
            ensure_rpmalloc_thread_ready();
        }

        void TearDown() override {
            // Must actually run. A collector owns a 1 TiB heap reservation, and
            // leaking one per test overruns the address space thread sanitizer
            // leaves to the application after ~10 fixtures, at which point every
            // later SetUp throws bad_alloc.
            delete gc;
            delete gc_flag;
            gc = nullptr;
            gc_flag = nullptr;
        }

        // Blocked until the thread that runs it calls thd_prologue
        tcb* make_tcb() { return gc->create_tcb(nullptr, 0); }
    };

}

TEST_F(CollectorTest, WbActiveFalseWhenNoCollectionRunning) {
    EXPECT_FALSE(gc->wb_active()) << "gc_flag is none(0); write barrier should be off";
}

TEST_F(CollectorTest, RegisterManyRoots) {
    std::vector<size_t> roots(100, 0);
    for (auto& r : roots) gc->register_root(&r);
    SUCCEED();
}

TEST_F(CollectorTest, ThdPrologueOnFreshTcbDoesNotBlock) {
    auto* t = make_tcb();
    auto thd = std::thread { [&]() {
        gc->thd_prologue(t);
        gc->delete_tcb(t);
    }};
    thd.join();
}

TEST_F(CollectorTest, AllocReturnsNonNullForEachSizeClass) {
    auto* t = make_tcb();
    auto thd = std::thread { [&]() {
        gc->thd_prologue(t);
        for (size_t sz : config::sz_classes) {
            auto* obj = gc->alloc(sz, t);
            EXPECT_NE(obj, nullptr) << "alloc(sz=" << sz << ") failed";
        }
        gc->delete_tcb(t);
    }};
    thd.join();
}

TEST_F(CollectorTest, AllocOfDifferentSizesUsesDifferentPages) {
    auto* t = make_tcb();
    auto thd = std::thread { [&]() {
        gc->thd_prologue(t);
        auto* o32  = gc->alloc(32, t);
        auto* o64  = gc->alloc(64, t);
        auto* o128 = gc->alloc(128, t);
        ASSERT_NE(o32,  nullptr);
        ASSERT_NE(o64,  nullptr);
        ASSERT_NE(o128, nullptr);
        EXPECT_NE(pg_meta::head_from_ptr(o32),  pg_meta::head_from_ptr(o64));
        EXPECT_NE(pg_meta::head_from_ptr(o64),  pg_meta::head_from_ptr(o128));
        EXPECT_NE(pg_meta::head_from_ptr(o32),  pg_meta::head_from_ptr(o128));
        gc->delete_tcb(t);
    }};
    thd.join();
}

TEST_F(CollectorTest, AllocLargeSizeRoutesToBigPage) {
    auto* t = make_tcb();
    auto thd = std::thread { [&]() {
        gc->thd_prologue(t);
        auto* obj = gc->alloc(4000, t);
        ASSERT_NE(obj, nullptr);
        EXPECT_TRUE(pg_meta::head_from_ptr(obj)->szclass() == config::large_class);
        gc->delete_tcb(t);
    }};
    thd.join();
}

TEST_F(CollectorTest, ManyAllocsExerciseNewPageFetches) {
    auto* t = make_tcb();
    auto thd = std::thread { [&]() {
        gc->thd_prologue(t);
        std::vector<managed*> objs;
        // One past two full pages, so a third fetch is forced
        for (size_t i = 0; i < config::blocks_in_pg(config::sz_to_class(64)) * 2 + 1; ++i) {
            auto* o = gc->alloc(64, t);
            ASSERT_NE(o, nullptr) << "alloc #" << i;
            objs.push_back(o);
        }
        std::unordered_set<pg_meta*> pages;
        for (auto* o : objs) pages.insert(pg_meta::head_from_ptr(o));
        EXPECT_GE(pages.size(), 3u);
        gc->delete_tcb(t);
    }};
    thd.join();
}

TEST_F(CollectorTest, AllocReturnsObjectsAtPageSlots) {
    // Every returned pointer should land at slot k of its page, for some non-negative k
    auto* t = make_tcb();
    auto thd = std::thread { [&]() {
        gc->thd_prologue(t);
        for (int i = 0; i < 50; ++i) {
            auto* o = gc->alloc(64, t);
            ASSERT_NE(o, nullptr);
            auto* pg = pg_meta::head_from_ptr(o);
            auto offset = reinterpret_cast<uint8_t*>(o) - pg->get_data();
            EXPECT_GE(offset, 0);
            EXPECT_LT(offset, (ptrdiff_t)config::page_sz);
            EXPECT_EQ(offset % pg->block_sz(), 0u);
        }
        gc->delete_tcb(t);
    }};
    thd.join();
}

TEST_F(CollectorTest, TCBDeathReusePages) {
    auto* t = make_tcb();
    managed* o = nullptr;
    managed* o2 = nullptr;
    auto thd = std::thread { [&]() {
        gc->thd_prologue(t);
        o = gc->alloc(64, t);
        gc->delete_tcb(t);
    }};
    thd.join();
    t = make_tcb();
    thd = std::thread { [&]() {
        gc->thd_prologue(t);
        o2 = gc->alloc(64, t);
        gc->delete_tcb(t);
    }};
    thd.join();

    EXPECT_EQ(pg_meta::head_from_ptr(o), pg_meta::head_from_ptr(o2));
}

TEST_F(CollectorTest, BlockedAndResumed) {
    auto* t = make_tcb();
    auto thd = std::thread { [&]() {
        gc->thd_prologue(t);
        gc->alloc(64, t);
        gc->run_blocked(t, [] {});
        auto* obj_after_resume = gc->alloc(64, t);
        EXPECT_NE(obj_after_resume, nullptr);
        gc->delete_tcb(t);
    }};
    thd.join();
}

TEST_F(CollectorTest, RepeatedPauseResumeCycles) {
    auto* t = make_tcb();
    auto thd = std::thread { [&]() {
        gc->thd_prologue(t);
        for (int i = 0; i < 20; ++i) {
            gc->alloc(64, t);
            gc->run_blocked(t, [] {});
        }
        SUCCEED();
        gc->delete_tcb(t);
    }};
    thd.join();
}

TEST_F(CollectorTest, ConcurrentLightAllocsManyThreads) {
    constexpr int kThreads = 8;
    constexpr int kAllocs  = 30;
    std::atomic<int> success{0};

    std::vector<std::thread> threads;
    for (int t = 0; t < kThreads; ++t) {
        auto* tcb = make_tcb();
        threads.emplace_back([&, tcb]{
            gc->thd_prologue(tcb);
            for (int i = 0; i < kAllocs; ++i) {
                if (gc->alloc(64, tcb)) success.fetch_add(1, std::memory_order_relaxed);
            }
            gc->delete_tcb(tcb);
        });
    }
    for (auto& th : threads) th.join();
    EXPECT_EQ(success.load(), kThreads * kAllocs);
}

TEST_F(CollectorTest, ConcurrentLightAllocsProduceDistinctPointers) {
    constexpr int kThreads = 4;
    constexpr int kAllocs  = 20;

    std::vector<std::vector<managed*>> per_thread(kThreads);
    std::vector<std::thread> threads;

    for (int t = 0; t < kThreads; ++t) {
        auto* tcb = make_tcb();
        threads.emplace_back([&, t, tcb]{
            gc->thd_prologue(tcb);
            per_thread[t].reserve(kAllocs);
            for (int i = 0; i < kAllocs; ++i) {
                auto* o = gc->alloc(64, tcb);
                ASSERT_NE(o, nullptr);
                per_thread[t].push_back(o);
            }
            gc->delete_tcb(tcb);
        });
    }
    for (auto& th : threads) th.join();

    std::unordered_set<managed*> all;
    for (auto& v : per_thread)
        for (auto* p : v)
            EXPECT_TRUE(all.insert(p).second) << "duplicate pointer across threads: " << p;
    EXPECT_EQ(all.size(), kThreads * kAllocs);
}

TEST_F(CollectorTest, ConcurrentTcbCreationAndDeletion) {
    constexpr int kThreads = 8;
    constexpr int kCycles  = 50;

    std::vector<std::thread> threads;
    for (int t = 0; t < kThreads; ++t) {
        threads.emplace_back([&]{
            ensure_rpmalloc_thread_ready();
            std::vector<std::thread> new_thds;
            for (int i = 0; i < kCycles; ++i) {
                auto* tcb = make_tcb();
                new_thds.emplace_back([&, tcb]() {
                    gc->thd_prologue(tcb);
                    gc->alloc(64, tcb);
                    gc->delete_tcb(tcb);
                });
            }
            for (auto& thd : new_thds) thd.join();
        });
    }
    for (auto& th : threads) th.join();
    SUCCEED();
}

TEST_F(CollectorTest, ConcurrentMixedSizeClassesLightLoad) {
    // Each thread sticks to one size class, allocating fewer items than
    // a page holds. Per-size-class allocator isolation under contention.
    constexpr int kThreads = 10;
    constexpr int kAllocs  = 200;
    std::atomic<int> success{0};

    std::vector<std::thread> threads;
    for (int t = 0; t < kThreads; ++t) {
        auto* tcb = make_tcb();
        threads.emplace_back([&, t, tcb]{
            gc->thd_prologue(tcb);
            size_t sz = config::sz_classes[t % config::szclass_cnt];
            for (int i = 0; i < kAllocs; ++i) {
                if (gc->alloc(sz, tcb)) success.fetch_add(1, std::memory_order_relaxed);
            }
            gc->delete_tcb(tcb);
        });
    }
    for (auto& th : threads) th.join();
    EXPECT_EQ(success.load(), kThreads * kAllocs);
}

TEST_F(CollectorTest, ManyShortLivedThreadsInWavesLightLoad) {
    constexpr int kWaves   = 4;
    constexpr int kPerWave = 16;

    for (int w = 0; w < kWaves; ++w) {
        std::vector<std::thread> threads;
        for (int t = 0; t < kPerWave; ++t) {
            auto* tcb = make_tcb();
            threads.emplace_back([&, tcb]{
                gc->thd_prologue(tcb);
                pg_meta::head_from_ptr(gc->alloc(64, tcb));
                pg_meta::head_from_ptr(gc->alloc(32, tcb));
                pg_meta::head_from_ptr(gc->alloc(128, tcb));
                gc->delete_tcb(tcb);
            });
        }
        for (auto& th : threads) th.join();
    }
    SUCCEED();
}

TEST_F(CollectorTest, ConcurrentBigAllocsAreImmuneToRecycledFullPageBug) {
    constexpr int kThreads = 4;
    constexpr int kPer     = 10;
    std::atomic<int> success{0};

    std::vector<std::thread> threads;
    for (int t = 0; t < kThreads; ++t) {
        auto* tcb = make_tcb();
        threads.emplace_back([&, tcb]{
            gc->thd_prologue(tcb);
            for (int i = 0; i < kPer; ++i) {
                if (gc->alloc(4000, tcb)) success.fetch_add(1, std::memory_order_relaxed);
            }
            gc->delete_tcb(tcb);
        });
    }
    for (auto& th : threads) th.join();
    EXPECT_EQ(success.load(), kThreads * kPer);
}

TEST_F(CollectorTest, MixedAllocAndBlockingPatternLightLoad) {
    // Half the threads weave run_blocked into their loops,
    // each thread stays under one page worth of allocs.
    constexpr int kThreads = 4;
    constexpr int kAllocs  = 20;
    std::atomic<int> alloc_ok{0};

    std::vector<std::thread> threads;
    for (int t = 0; t < kThreads; ++t) {
        auto* tcb = make_tcb();
        threads.emplace_back([&, t, tcb]{
            gc->thd_prologue(tcb);
            for (int i = 0; i < kAllocs; ++i) {
                if (t % 2 == 0 && i % 5 == 0) gc->run_blocked(tcb, [] {});
                if (gc->alloc(64, tcb)) alloc_ok.fetch_add(1, std::memory_order_relaxed);
            }
            gc->delete_tcb(tcb);
        });
    }
    for (auto& th : threads) th.join();
    EXPECT_EQ(alloc_ok.load(), kThreads * kAllocs);
}

TEST_F(CollectorTest, ManyAllocsSinglePersistentThread) {
    auto* t = make_tcb();
    auto thd = std::thread {[&]() {
        gc->thd_prologue(t);
        constexpr int kAllocs = 500000;
        int ok = 0;
        for (int i = 0; i < kAllocs; ++i) {
            size_t sz = config::sz_classes[i % config::szclass_cnt];
            if (gc->alloc(sz, t)) ++ok;
        }
        EXPECT_EQ(ok, kAllocs);
        gc->delete_tcb(t);
    }};
    thd.join();
}

TEST_F(CollectorTest, ConcurrentAllocsFromMultipleThreads) {
    constexpr int kThreads = 4;
    constexpr int kAllocsPerThread = 200;
    std::atomic<int> success{0};

    std::vector<std::thread> threads;
    for (int t = 0; t < kThreads; ++t) {
        auto* tcb = make_tcb();
        threads.emplace_back([&, tcb]{
            gc->thd_prologue(tcb);
            for (int i = 0; i < kAllocsPerThread; ++i)
                if (gc->alloc(64, tcb)) success.fetch_add(1, std::memory_order_relaxed);
            gc->delete_tcb(tcb);
        });
    }
    for (auto& th : threads) th.join();
    EXPECT_EQ(success.load(), kThreads * kAllocsPerThread);
}

TEST_F(CollectorTest, HighChurnTcbLifecycleNoCrashesNoHangs) {
    constexpr int kThreads   = 12;
    constexpr int kCycles    = 30;
    constexpr int kPerCycle  = 8;

    std::vector<std::thread> threads;
    for (int t = 0; t < kThreads; ++t) {
        threads.emplace_back([&]{
            ensure_rpmalloc_thread_ready();
            for (int c = 0; c < kCycles; ++c) {
                auto* tcb = make_tcb();
                auto thd = std::thread { [&, tcb]() {
                    gc->thd_prologue(tcb);
                    for (int i = 0; i < kPerCycle; ++i) gc->alloc(32 + 32 * (i % 3), tcb);
                    gc->delete_tcb(tcb);
                } };
                thd.join();
            }
        });
    }
    for (auto& th : threads) th.join();
    SUCCEED();
}

TEST_F(CollectorTest, ConcurrentAllocsAndPauseResumeUnderPressure) {
    constexpr int kThreads = 8;
    constexpr int kIters   = 100;
    std::atomic<int> alloc_ok{0};

    std::vector<std::thread> threads;
    for (int t = 0; t < kThreads; ++t) {
        auto* tcb = make_tcb();
        threads.emplace_back([&, tcb]{
            gc->thd_prologue(tcb);
            for (int i = 0; i < kIters; ++i) {
                if (gc->alloc(64, tcb)) alloc_ok.fetch_add(1, std::memory_order_relaxed);
                gc->run_blocked(tcb, [] {});
            }
            gc->delete_tcb(tcb);
        });
    }
    for (auto& th : threads) th.join();
    EXPECT_EQ(alloc_ok.load(), kThreads * kIters);
}

// The default heap never triggers here, so every cycle is one a collect asked for
TEST_F(CollectorTest, EachCollectRunsACycleOfItsOwn) {
    auto* t = make_tcb();
    auto thd = std::thread { [&, t] {
        gc->thd_prologue(t);
        for (size_t i = 1; i <= 3; ++i) {
            gc->collect(t);
            EXPECT_EQ(gc->stats().cycles, i);
        }
        gc->delete_tcb(t);
    } };
    thd.join();
}

// A finished coroutine's stack stays parked until it is freed
TEST_F(CollectorTest, FreeingAStackStopsItsScan) {
    constexpr size_t sz = 64 << 10;
    tcb t;
    auto& info = t.get_mark_info();
    std::array<size_t, 8> own {};
    info.set_stack(own.data() + own.size());
    auto* top = (size_t*)gc->alloc_stack(&t, sz);
    ASSERT_NE(top, nullptr);
    info.switch_stack(top, own.data());
    info.switch_stack(top - 4);
    ASSERT_EQ(std::ranges::distance(info.dirty_parked()), 1);
    gc->free_stack(&t, top, sz);
    EXPECT_EQ(std::ranges::distance(info.all_parked()), 0) << "a freed stack is still scanned";
}

// ---------------------------------------------------------------------------------------
// Whole-cycle tests.
//
// Every fixture above runs under the default 20 MB initial heap, which almost none of them
// come close to - so the collector never actually collects, and mark/copy/prune/free went
// untested end to end. That is how an evacuated page that was never returned to the allocator,
// and a live count that doubled on every copying cycle, both went unnoticed.
//
// A small initial heap makes cycles cost a few hundred KB of allocation instead of twenty MB.
// ---------------------------------------------------------------------------------------
namespace {
    class CollectorCycleTest : public ::testing::Test {
    protected:
        // Small enough that a few hundred KB of garbage drives a cycle, instead of the 20 MB
        // the default tuning wants. Every pause runs the heap verifier
        static constexpr size_t kInitialHeap = 256u << 10;
        virtual gc_tuning tuning() const { return { .initial_heap = kInitialHeap, .verify_heap = true }; }

        collector* gc      = nullptr;
        uint8_t*   gc_flag = nullptr;

        void SetUp() override {
            test_custom::hooks.reset();
            gc_flag = new uint8_t(0);
            gc = new collector(*gc_flag, tuning());
            std::this_thread::sleep_for(20ms);
            ensure_rpmalloc_thread_ready();
        }
        void TearDown() override {
            delete gc;
            delete gc_flag;
            gc = nullptr;
            gc_flag = nullptr;
            test_custom::hooks.reset();
        }

        // Blocked until the thread that runs it calls thd_prologue
        tcb* make_tcb() { return gc->create_tcb(nullptr, 0); }

        // alloc hands back raw storage; a managed has to be constructed in it or its state
        // byte is whatever the previous occupant of the slot left behind - which the marker
        // reads, and which after a copying cycle can be a stale forwarding word.
        managed* fresh(size_t sz, tcb* t) {
            auto* mem = gc->alloc(sz, t);
            return mem ? new (mem) managed(1) : nullptr;
        }

        // What generated code does between operations. Without it a thread never reaches a
        // safepoint, the collector blocks forever in wait_on_all_ack, and no cycle can finish.
        void poll(tcb* t) { gc->poll(t); }

        // A mutator's load of a word slot, for the raw pointer words of the test hooks. Only
        // right on a mutator thread, whose r14 is reloaded after every pause
        static managed* read_word(size_t& slot) {
            auto w = load_raw(slot);
            if ((w & ~config::color_bit) && ((w ^ platform::read_color()) & config::color_bit))
                w = heal_word(&slot, w);
            return reinterpret_cast<managed*>(w & ~config::color_bit);
        }

        // Fills the root array, spacing the objects out with garbage so they end up scattered
        // over many pages rather than packed onto one.
        //
        // This has to finish before the first cycle can start. scan_globals reads root slots
        // straight out of the array with a plain load, so a mutator storing into one while a
        // cycle is in flight is an unsynchronized write to memory the collector is reading -
        // and every object reached through that torn read then races too. Generated code
        // writes globals under the write barrier, which is what makes it safe in production;
        // a test has no barrier, so it stays under the allocation trigger instead.
        void seed_roots(std::vector<size_t>& roots, int garbage_per_root, tcb* t) {
            auto budget = (roots.size() * (garbage_per_root + 1) + 1) * 64;
            ASSERT_LT(budget, kInitialHeap) << "seeding must not itself trigger a collection";

            for (size_t i = 0; i < roots.size(); ++i) {
                auto* obj = fresh(64, t);
                ASSERT_NE(obj, nullptr);
                roots[i] = ptr_to_word(obj);
                for (int k = 0; k < garbage_per_root; ++k) ASSERT_NE(fresh(64, t), nullptr);
            }
            ASSERT_EQ(gc->stats().cycles, 0u) << "a cycle ran during seeding";
        }

        // Churns garbage on its own thread until at least `want` cycles have completed.
        void churn_until_cycles(size_t want, size_t max_allocs = 2'000'000) {
            auto* t = make_tcb();
            auto thd = std::thread { [&, t] {
                gc->thd_prologue(t);
                for (size_t i = 0; i < max_allocs && gc->stats().cycles < want; ++i) {
                    ASSERT_NE(fresh(64 + 64 * (i % 4), t), nullptr) << "allocation " << i << " failed";
                    poll(t);
                }
                gc->delete_tcb(t);
            } };
            thd.join();
        }
    };
}

TEST_F(CollectorCycleTest, CyclesRunToCompletionUnderChurn) {
    churn_until_cycles(5);
    EXPECT_GE(gc->stats().cycles, 5u) << "a small heap plus steady garbage must drive real cycles";
}

// A pause is the wait for every thread to stop (ttsp) followed by the stop itself (stw), both
// inside the pause's interval, so neither maximum can pass the pause's
TEST_F(CollectorCycleTest, PauseSplitsIntoTimeToSafepointAndStw) {
    churn_until_cycles(3);
    auto s = gc->stats();
    EXPECT_GT(s.ttsp.max_ms, 0.0);
    EXPECT_GT(s.stw.max_ms, 0.0);
    EXPECT_LE(s.ttsp.max_ms, s.pause.max_ms);
    EXPECT_LE(s.stw.max_ms, s.pause.max_ms);
}

// A collect's pause takes the debt of the thread blocked in it, so the total covers what it allocated.
// Nothing stays live, so the heap is read while the thread still owns its pages
TEST_F(CollectorCycleTest, StatsCountWhatTheCyclesDid) {
    constexpr size_t kAllocs = 1000;
    churn_until_cycles(3);
    auto before = gc->stats();
    gc_stats inside;
    auto* t = make_tcb();
    std::thread { [&, t] {
        gc->thd_prologue(t);
        for (size_t i = 0; i < kAllocs; ++i) { ASSERT_NE(fresh(64, t), nullptr); poll(t); }
        inside = gc->stats();
        gc->collect(t);
        gc->delete_tcb(t);
    } }.join();
    auto s = gc->stats();

    EXPECT_GE(s.allocated_bytes, before.allocated_bytes + kAllocs * 64);
    EXPECT_GT(inside.heap_in_use_bytes, 0u);
    EXPECT_GE(inside.heap_resident_bytes, inside.heap_in_use_bytes);
    EXPECT_EQ(inside.threads, s.threads + 1);
    EXPECT_GT(s.concurrent_mark.max_ms, 0.0);
    EXPECT_GT(s.collector_cpu_ms, before.collector_cpu_ms);
}

// Any thread may read the stats while cycles run. The cleanups die during the churn, so the pauses change
// their counts. Run under tsan
TEST_F(CollectorCycleTest, StatsCanBeReadWhileCyclesRun) {
    std::atomic<bool> done { false };
    auto reader = std::thread { [&] {
        for (size_t last = 0; !done;) {
            auto s = gc->stats();
            EXPECT_GE(s.cycles, last);
            last = s.cycles;
        }
    } };
    auto* t = make_tcb();
    std::thread { [&, t] {
        gc->thd_prologue(t);
        for (size_t i = 0; i < 2'000'000 && gc->stats().cycles < 5; ++i) {
            auto* obj = fresh(64, t);
            ASSERT_NE(obj, nullptr);
            if (i % 64 == 0) gc->add_cleanup(obj, 0, 0);
            poll(t);
        }
        gc->delete_tcb(t);
    } }.join();
    done = true;
    reader.join();
    EXPECT_GE(gc->stats().cycles, 5u);
}

// A stale word can point at a page while another thread builds a run there. Run under tsan
TEST_F(CollectorCycleTest, StackScansReadPagesBeingBuilt) {
    std::atomic<bool> done { false };
    auto* t = make_tcb();
    auto scanned = std::thread { [&] {
        gc->thd_prologue(t);
        std::array<size_t, 1024> words;
        t->get_mark_info().set_stack(words.data() + words.size());
        auto* heap = heap_layout::heap(fresh(64, t));
        for (size_t i = 0; i < words.size(); ++i) words[i] = size_t(heap + i * config::page_sz);
        while (!done) poll(t);
        gc->delete_tcb(t);
    } };
    auto* b = make_tcb();
    std::thread { [&] {
        gc->thd_prologue(b);
        for (int i = 0; i < 200'000 && gc->stats().cycles < 50; ++i) { ASSERT_NE(fresh(40'000, b), nullptr); poll(b); }
        gc->delete_tcb(b);
    } }.join();
    done = true;
    scanned.join();
    EXPECT_GE(gc->stats().cycles, 50u);
}

TEST_F(CollectorCycleTest, ManyCyclesLeaveTheCollectorUsable) {
    churn_until_cycles(20);
    ASSERT_GE(gc->stats().cycles, 20u);

    // The collector has to still hand out memory after all that mark/copy/prune/free traffic.
    auto* t = make_tcb();
    auto thd = std::thread { [&, t] {
        gc->thd_prologue(t);
        for (int i = 0; i < 1000; ++i) { EXPECT_NE(fresh(64, t), nullptr); poll(t); }
        gc->delete_tcb(t);
    } };
    thd.join();
}

TEST_F(CollectorCycleTest, ConcurrentThreadsSurviveManyCycles) {
    constexpr int kThreads = 4;
    constexpr int kAllocs  = 40'000;

    std::vector<std::thread> threads;
    std::atomic<int> ok { 0 };
    for (int i = 0; i < kThreads; ++i) {
        auto* t = make_tcb();
        threads.emplace_back([&, t] {
            gc->thd_prologue(t);
            for (int k = 0; k < kAllocs; ++k) {
                if (fresh(64, t)) ok.fetch_add(1, std::memory_order_relaxed);
                poll(t);
            }
            gc->delete_tcb(t);
        });
    }
    for (auto& th : threads) th.join();

    EXPECT_EQ(ok.load(), kThreads * kAllocs);
    EXPECT_GT(gc->stats().cycles, 0u) << "this much allocation must have collected at least once";
}

// Objects reachable from a registered root have to survive every cycle, and have to still be
// allocated slots afterwards - healing a root left from before a copy on the way.
// This is the end to end statement of what mark, copy, root healing and prune owe each other.
TEST_F(CollectorCycleTest, RootedObjectsSurviveAndStayAllocated) {
    constexpr int kRoots = 32;
    // Never resized: the collector holds pointers into this storage for its whole life.
    std::vector<size_t> roots(kRoots, 0);
    for (auto& r : roots) gc->register_root(&r);

    auto* t = make_tcb();
    auto thd = std::thread { [&, t] {
        gc->thd_prologue(t);
        seed_roots(roots, 3, t);
        // Enough garbage to run cycles over and over while the roots stay reachable.
        for (int i = 0; i < 200'000 && gc->stats().cycles < 10; ++i) {
            ASSERT_NE(fresh(64, t), nullptr);
            poll(t);
        }
        // Read like a mutator would, which takes this thread's color
        for (int i = 0; i < kRoots; ++i) {
            auto* obj = read_word(roots[i]);
            ASSERT_NE(obj, nullptr) << "root " << i << " was cleared";
            auto* pg = pg_meta::head_from_ptr(obj);
            EXPECT_EQ(pg->from_interior(reinterpret_cast<uint8_t*>(obj)), obj)
                << "root " << i << " no longer points at an allocated slot";
        }
        gc->delete_tcb(t);
    } };
    thd.join();

    ASSERT_GE(gc->stats().cycles, 1u);
}

// Nothing rewrites pointers in the pause: a copy only flips the color, and every reference left
// from before it, in a root or inside an object, is forwarded by its next load or by the next
// mark, which then lets the reloc tables go. Half the chains are only ever walked at the end, so
// they rely on the marker alone, across several copies. Only stranded runs are copied, so the churn
// stays out of the chains' size class, and the chains grow after the first copy to strand more
namespace {
    // Copies at the few KB these tests keep live, which the default floor never allows
    struct CopyingCycleTest : CollectorCycleTest {
        gc_tuning tuning() const override { return { .initial_heap = kInitialHeap, .min_copy_bytes = 0, .verify_heap = true }; }

        static constexpr int kRoots = 768, kHeld = kRoots / 6;

        // Three runs of 64 B blocks in roots, a quarter of them live. The held object is left alone mid-run, so its
        // run is the sparsest and every split of the copy into plans takes it, and compacting would move it.
        // Seeded on a thread that exits, so no stack points into the runs. Returns the held object's payload, all 0xab
        uint8_t* seed_held(std::vector<size_t>& roots) {
            for (auto& r : roots) gc->register_root(&r);
            uint8_t* data = nullptr;
            auto* s = make_tcb();
            std::thread { [&, t = s] {
                gc->thd_prologue(t);
                seed_roots(roots, 3, t);
                data = (uint8_t*)read_word(roots[kHeld]) + 8;
                std::memset(data, 0xab, 56);
                gc->delete_tcb(t);
            } }.join();
            auto* run = pg_meta::head_from_ptr((void*)roots[kHeld]);
            for (int i = 0; i < kRoots; ++i)
                if (i != kHeld && pg_meta::head_from_ptr((void*)roots[i]) == run) roots[i] = 0;
            return data;
        }
        // Churn stays out of the 64 B class, which leaves its runs stranded and copied
        void churn_until_copied() {
            auto* c = make_tcb();
            std::thread { [&, t = c] {
                gc->thd_prologue(t);
                for (int i = 0; i < 400'000 && gc->stats().cycles < 40 && !gc->stats().copied_bytes; ++i) {
                    ASSERT_NE(fresh(128, t), nullptr);
                    poll(t);
                }
                gc->delete_tcb(t);
            } }.join();
        }

        // Blocking holder: park() waits for the copy
        // Polling holder: start(), then poll until done()
        struct parker {
            std::atomic<bool> parked { false }, copied { false };
            void start() { parked = true; parked.notify_one(); }
            void operator()() { start(); copied.wait(false); }
            bool done() const { return copied; }
        };
        // hold(t, root, park) runs on the only scanned thread and holds root's object until park is done
        // Checks its run stays put, payload included, while other runs are copied
        template<typename F> void expect_held_run_stays(F hold) {
            std::vector<size_t> roots(kRoots, 0);
            // data lives on this thread, which no pause scans
            auto* data = seed_held(roots);
            auto orig = roots;

            parker park;
            auto* t = make_tcb();
            auto holder = std::thread { [&, t] {
                gc->thd_prologue(t);
                t->get_mark_info().set_stack((size_t*)__builtin_frame_address(0));
                hold(t, roots[kHeld], park);

                EXPECT_EQ((uint8_t*)read_word(roots[kHeld]) + 8, data) << "the held object moved";
                EXPECT_EQ(std::count(data, data + 56, 0xab), 56);
                int moved = 0;
                for (int i = 0; i < kRoots; ++i) moved += (size_t)read_word(roots[i]) != orig[i];
                EXPECT_GT(moved, 0) << "nothing moved, so nothing shows the pin is what kept the held object";
                gc->delete_tcb(t);
            } };
            park.parked.wait(false);
            churn_until_copied();
            park.copied = true;
            park.copied.notify_one();
            holder.join();

            EXPECT_GT(gc->stats().copied_bytes, 0u);
        }

        // Coroutine on an alloc_stack stack, switched with ucontext instead of fcontext
        // Each side calls switch_stack right after a switch
        struct test_coroutine {
            static constexpr size_t sz = 256 << 10;
            collector* gc;
            tcb* t;
            std::function<void(test_coroutine&)> f;
            size_t* top = (size_t*)gc->alloc_stack(t, sz);
            // On the coroutine stack, where fcontext saves registers, so its scan sees them
            ucontext_t& self = *new ((uint8_t*)top - ((sizeof(ucontext_t) + 15) & ~15)) ucontext_t {};
            ucontext_t sched;
            bool done = false;

            test_coroutine(collector* gc, tcb* t, std::function<void(test_coroutine&)> f) : gc(gc), t(t), f(std::move(f)) {
                getcontext(&self);
                auto* base = (uint8_t*)top + sizeof(stack_meta) - sz;
                self.uc_stack = { .ss_sp = base, .ss_flags = 0, .ss_size = size_t((uint8_t*)&self - base) };
                self.uc_link = &sched;
                makecontext(&self, entry, 0);
            }
            ~test_coroutine() { gc->free_stack(t, top, sz); }
            // Runs it until it parks or ends
            void resume() {
                running = this;
                swapcontext(&sched, &self);
                t->get_mark_info().switch_stack(sp_of(self));
            }
            // Switch back to the scheduler
            void park() { swapcontext(&self, &sched); entered(); }
        private:
            static inline thread_local test_coroutine* running;
            static size_t* sp_of(ucontext_t& c) { return (size_t*)c.uc_mcontext.gregs[REG_RSP]; }
            // sched holds the scheduler's registers and is above its sp
            void entered() { t->get_mark_info().switch_stack(top, sp_of(sched)); }
            static void entry() { auto& c = *running; c.entered(); c.f(c); c.done = true; }
        };

        // A sender puts a fresh object in a root and polls every 50 ms. A coroutine on the owner takes it out and
        // parks. A cycle then runs with the owner blocked in collect, or polling while another thread collects.
        // Returns how many of the object's 56 payload bytes the heap verifier left
        int handed_over_intact(bool owner_polls) {
            size_t mailbox = 0;
            gc->register_root(&mailbox);
            std::atomic<bool> sent { false }, collected { false };
            int intact = -1;
            auto* s = make_tcb();
            std::thread sender { [&, s] {
                gc->thd_prologue(s);
                s->get_mark_info().set_stack((size_t*)__builtin_frame_address(0));
                // In its own frame, so no word on this stack points to it
                [&] [[gnu::noinline]] {
                    auto* obj = (uint8_t*)fresh(64, s);
                    std::memset(obj + 8, 0xab, 56);
                    mailbox = ptr_to_word((managed*)obj);
                }();
                sent = true;
                sent.notify_one();
                while (!collected) { std::this_thread::sleep_for(50ms); poll(s); }
                gc->delete_tcb(s);
            } };
            auto* o = make_tcb();
            std::thread owner { [&, o] {
                gc->thd_prologue(o);
                o->get_mark_info().set_stack((size_t*)__builtin_frame_address(0));
                sent.wait(false);
                {
                    test_coroutine c { gc, o, [&](test_coroutine& c) {
                        auto* volatile obj = (uint8_t*)read_word(mailbox);
                        mailbox = 0;
                        c.park();
                        intact = std::count(obj + 8, obj + 64, 0xab);
                    } };
                    c.resume();
                    if (!owner_polls) { gc->collect(o); collected = true; }
                    while (!collected) poll(o);
                    c.resume();
                }
                gc->delete_tcb(o);
            } };
            if (owner_polls) {
                auto* t = make_tcb();
                std::thread { [&, t] { gc->thd_prologue(t); gc->collect(t); collected = true; gc->delete_tcb(t); } }.join();
            }
            owner.join();
            sender.join();
            return intact;
        }
    };
}

TEST_F(CopyingCycleTest, ChainsSurviveCopiesWithoutAPointerUpdate) {
    struct node : managed {
        uint64_t id;
        managed* next;
        explicit node(uint64_t i) : managed(1), id(i), next(nullptr) {}
    };
    constexpr int kChains = 16, kLen = 48;   // three runs of 64 B blocks, a quarter of them live
    test_custom::hooks.obj_trace = [](managed* m, std::function<void(managed*)>& cb) {
        if (auto next = read_ref(static_cast<node*>(m)->next, std::memory_order_acquire)) cb(next);
    };
    std::vector<size_t> roots(kChains, 0);
    for (auto& r : roots) gc->register_root(&r);

    size_t flips = 0;
    auto* t = make_tcb();
    auto thd = std::thread { [&, t] {
        gc->thd_prologue(t);
        // Every block is a node, garbage too: the marker may trace whatever the stack scan finds
        auto make = [&](uint64_t id, size_t sz = 64) { return new (gc->alloc(sz, t)) node(id); };
        // Garbage between the nodes, so the runs they end up in are sparse. No poll in here, so
        // no copy moves prev
        int len = 0;
        auto grow = [&](int to) {
            for (int c = 0; c < kChains; ++c) {
                auto* prev = (node*)nullptr;
                if (len) {
                    prev = static_cast<node*>(read_word(roots[c]));
                    for (int k = 1; k < len; ++k) prev = static_cast<node*>(read_ref(prev->next));
                }
                for (int k = len; k < to; ++k) {
                    auto* n = make(c * kLen * 2 + k);
                    if (prev) store_ref(prev->next, (managed*)n); else roots[c] = ptr_to_word(n);
                    prev = n;
                    for (int g = 0; g < 3; ++g) make(~0ull);
                }
            }
            len = to;
        };
        grow(kLen);
        ASSERT_EQ(gc->stats().cycles, 0u) << "a cycle ran during seeding";

        auto walk = [&](int c) {
            auto* n = read_word(roots[c]);
            for (int k = 0; k < len; ++k, n = read_ref(static_cast<node*>(n)->next)) {
                ASSERT_NE(n, nullptr) << "chain " << c << " cut at " << k;
                ASSERT_EQ(pg_meta::head_from_ptr(n)->from_interior((uint8_t*)n), n) << "chain " << c << " node " << k;
                ASSERT_EQ(static_cast<node*>(n)->id, uint64_t(c * kLen * 2 + k)) << "chain " << c << " node " << k;
            }
        };
        auto color = platform::read_color();
        for (int i = 0; i < 400'000 && gc->stats().cycles < 20; ++i) {
            make(~0ull, 128);
            poll(t);
            if (platform::read_color() == color) continue;
            color = platform::read_color();
            if (flips++ == 0) grow(2 * kLen);
            for (int c = 0; c < kChains; c += 2) walk(c);
        }
        for (int c = 0; c < kChains; ++c) walk(c);
        gc->delete_tcb(t);
    } };
    thd.join();

    EXPECT_GE(flips, 2u) << "fewer than two copies ran, the marker's healing went untested";
    EXPECT_GT(gc->stats().copied_bytes, 0u);
    // Only a cycle that copied flips the color
    EXPECT_GE(gc->stats().copying_cycles, flips);
}

// Every pause scans a blocked thread with pin, so the run a pointer in its frame points into stays put,
// payload included, while the list's other runs are copied. At -O0 the pointer is in the frame;
// PlatformTest covers one in a register
TEST_F(CopyingCycleTest, WhatABlockedThreadPointsIntoIsNotCopied) {
    expect_held_run_stays([&](tcb* t, size_t& root, auto& park) {
        // Into the payload, like a native's buf->get_data().data()
        auto* data = (uint8_t*)read_word(root) + 8;
        gc->run_blocked(t, [&] { (void)data; park(); });
    });
}

// The same when the only pointer on the stack is one f captured by value. run_blocked passes f on as a
// function_ref, so the closure stays in the caller's frame, which the pause scans. sole_ref empties its
// source when moved, so nothing else on the stack keeps the object
TEST_F(CopyingCycleTest, WhatABlockedClosureCapturedIsNotCopied) {
    struct sole_ref {
        uint8_t* p;
        explicit sole_ref(uint8_t* p) : p(p) {}
        sole_ref(sole_ref&& o) noexcept : p(std::exchange(o.p, nullptr)) {}
    };
    expect_held_run_stays([&](tcb* t, size_t& root, auto& park) {
        gc->run_blocked(t, [&park, held = sole_ref { (uint8_t*)read_word(root) + 8 }] { (void)held; park(); });
    });
}

// A coroutine's pause scans the scheduler frames it was entered from too, so the run a pointer there points into
// stays put
TEST_F(CopyingCycleTest, WhatTheMainThreadStackPointsIntoIsNotCopied) {
    expect_held_run_stays([&](tcb* t, size_t& root, auto& park) {
        // In this frame, not in a register the coroutine's frames would save on its own stack
        auto* volatile data = (uint8_t*)read_word(root) + 8;
        test_coroutine { gc, t, [&](auto&) { gc->run_blocked(t, [&] { park(); }); } }.resume();
        (void)data;
    });
}

// The thread is blocked, so the collector scans its parked stack
TEST_F(CopyingCycleTest, WhatAParkedStackPointsIntoIsNotCopied) {
    expect_held_run_stays([&](tcb* t, size_t& root, auto& park) {
        test_coroutine c { gc, t, [&](test_coroutine& c) {
            auto* volatile data = (uint8_t*)read_word(root) + 8;
            c.park();
            (void)data;
        } };
        c.resume();
        gc->run_blocked(t, [&] { park(); });
        c.resume();
    });
}

// The coroutine runs during each handshake and parks after tracing starts, so only STW sees it parked
// The thread polls, so it scans its own stacks
TEST_F(CopyingCycleTest, WhatAStackParkedSinceTheHandshakePointsIntoIsNotCopied) {
    // Tracing starts once every thread has scanned its stacks
    static std::atomic<bool> traced { false };
    test_custom::hooks.obj_trace = [](managed*, auto&) { traced = true; };
    expect_held_run_stays([&](tcb* t, size_t& root, auto& park) {
        test_coroutine c { gc, t, [&](test_coroutine& c) {
            auto* volatile data = (uint8_t*)read_word(root) + 8;
            while (!park.done())
                if (traced) c.park(); else poll(t);
            (void)data;
        } };
        park.start();
        // Resume right after a cycle ends, so the next handshake finds the coroutine running
        for (c.resume(); !c.done; c.resume()) {
            for (auto n = gc->stats().cycles; gc->stats().cycles == n && !park.done();) poll(t);
            traced = false;
        }
    });
}

// The first block of a fresh run is only in its thread's alloc cache until the handshake flushes it
// The heap verifier poisons a block the cycle didn't mark
TEST_F(CopyingCycleTest, AnObjectOnlyAParkedStackHoldsSurvivesACollect) {
    int intact = -1;
    auto* t = make_tcb();
    std::thread { [&] {
        gc->thd_prologue(t);
        t->get_mark_info().set_stack((size_t*)__builtin_frame_address(0));
        {
            test_coroutine c { gc, t, [&](test_coroutine& c) {
                auto* volatile obj = (uint8_t*)fresh(64, t);
                std::memset(obj + 8, 0xab, 56);
                c.park();
                intact = std::count(obj + 8, obj + 64, 0xab);
            } };
            c.resume();
            gc->collect(t);
            c.resume();
        }
        gc->delete_tcb(t);
    } }.join();
    EXPECT_EQ(intact, 56) << "the object the parked stack held was freed";
}

// The same for an object another thread allocated, which only that thread can flush
// The owner is blocked, so the collector scans its stacks
TEST_F(CopyingCycleTest, AnObjectAnotherThreadSentSurvivesOnABlockedThreadsParkedStack) {
    EXPECT_EQ(handed_over_intact(false), 56) << "the object the parked stack held was freed";
}

// The owner polls, so it scans its own stacks
TEST_F(CopyingCycleTest, AnObjectAnotherThreadSentSurvivesOnARunningThreadsParkedStack) {
    EXPECT_EQ(handed_over_intact(true), 56) << "the object the parked stack held was freed";
}

// f is called as const, so it can't move out of what it captured by value. A lambda without captures
// still binds, through its conversion to a function pointer, but it has nothing to move
static_assert(!std::is_constructible_v<function_ref<void() const>, decltype([x = 0]() mutable { ++x; })>);

// A blocked frame holds only the address one past an object that fills its 64 B block, which is where
// the next block starts. The object must survive the cycles, not the next block in its place
TEST_F(CollectorCycleTest, AnObjectHeldOnlyPastItsEndSurvives) {
    size_t root = 0;
    gc->register_root(&root);
    // On this thread, which no pause scans, and written by one that exits
    uint8_t* end = nullptr;
    auto* s = make_tcb();
    std::thread { [&, t = s] {
        gc->thd_prologue(t);
        // The rooted block before keeps the run in use, the garbage after is what the scan used to take
        root = ptr_to_word(fresh(64, t));
        end = (uint8_t*)fresh(64, t) + 64;
        ASSERT_EQ((uint8_t*)fresh(64, t), end) << "the blocks weren't handed out in order";
        gc->delete_tcb(t);
    } }.join();
    ASSERT_EQ(gc->stats().cycles, 0u) << "a cycle ran during seeding";

    std::atomic<bool> parked { false }, done { false };
    auto* t = make_tcb();
    auto holder = std::thread { [&, t] {
        gc->thd_prologue(t);
        t->get_mark_info().set_stack((size_t*)__builtin_frame_address(0));
        auto* held = end;
        gc->run_blocked(t, [&] {
            (void)held;
            parked = true;
            parked.notify_one();
            done.wait(false);
        });
        auto* obj = (managed*)(held - 64);
        EXPECT_EQ(pg_meta::head_from_ptr(obj)->from_interior((uint8_t*)obj), obj) << "the object was freed";
        gc->delete_tcb(t);
    } };
    parked.wait(false);
    // Out of the 64 B class, so no allocation can take over the block if it is freed
    auto* c = make_tcb();
    std::thread { [&, t = c] {
        gc->thd_prologue(t);
        for (int i = 0; i < 400'000 && gc->stats().cycles < 3; ++i) {
            ASSERT_NE(fresh(128, t), nullptr);
            poll(t);
        }
        gc->delete_tcb(t);
    } }.join();
    EXPECT_GE(gc->stats().cycles, 3u);
    done = true;
    done.notify_one();
    holder.join();
}

// Each thread stays under debt_trigger and exits, so only delete_tcb can count what it allocated
TEST_F(CollectorCycleTest, ThreadsThatExitUnderTheDebtTriggerStillDriveCycles) {
    constexpr size_t kThreads = 16, kAllocs = 1000;   // 64 KB each, 1 MB in all against a 256 KB trigger
    static_assert(kAllocs * 64 < size_t(config::debt_trigger));
    for (size_t i = 0; i < kThreads; ++i) {
        auto* t = make_tcb();
        auto thd = std::thread { [&, t] {
            gc->thd_prologue(t);
            for (size_t k = 0; k < kAllocs; ++k) { ASSERT_NE(fresh(64, t), nullptr); poll(t); }
            gc->delete_tcb(t);
        } };
        thd.join();
    }
    // No mutator is left to hold a cycle up
    for (int i = 0; i < 200 && gc->stats().cycles == 0; ++i) std::this_thread::sleep_for(10ms);
    EXPECT_GT(gc->stats().cycles, 0u);
}

// Only a cycle's snapshot frees a dead tcb, so threads that never allocate have to drive cycles with their tcbs alone
TEST_F(CollectorCycleTest, ThreadsThatNeverAllocateStillDriveCycles) {
    constexpr size_t kThreads = 2 * kInitialHeap / sizeof(tcb);
    for (size_t i = 0; i < kThreads; ++i) {
        auto* t = make_tcb();
        std::thread { [&, t] { gc->thd_prologue(t); gc->delete_tcb(t); } }.join();
    }
    for (int i = 0; i < 200 && gc->stats().cycles == 0; ++i) std::this_thread::sleep_for(10ms);
    EXPECT_GT(gc->stats().cycles, 0u);
}

// A thread made after the mark post doesn't flush with the others, so it waits in handshaking until they all have.
// The runner doesn't poll until told, so the post waits on its ack
TEST_F(CollectorCycleTest, AThreadMadeBeforeEveryThreadFlushedForMarkStartsInHandshaking) {
    std::atomic<bool> go { false }, collected { false };
    auto* r = make_tcb();
    std::thread runner { [&, r] {
        gc->thd_prologue(r);
        go.wait(false);
        while (!collected) poll(r);
        gc->delete_tcb(r);
    } };
    auto* c = make_tcb();
    std::thread collecting { [&, c] { gc->thd_prologue(c); gc->collect(c); collected = true; gc->delete_tcb(c); } };
    while (r->load_state() != thd_state::has_pending) std::this_thread::yield();
    auto* n = make_tcb();
    EXPECT_EQ(n->load_state(), thd_state::handshaking);
    go = true;
    go.notify_one();
    collecting.join();
    runner.join();
    EXPECT_EQ(n->load_state(), thd_state::blocked);
    std::thread { [&, n] { gc->thd_prologue(n); gc->delete_tcb(n); } }.join();
}

// The pause that finds a block dead fills it, so a dangling read sees the poison rather than a new tenant.
// No allocation follows the collect, so nothing has reused the block when it's read
TEST_F(CollectorCycleTest, VerifierPoisonsWhatDied) {
    size_t root = 0;
    gc->register_root(&root);
    auto* t = make_tcb();
    std::thread { [&, t] {
        gc->thd_prologue(t);
        auto* kept = (uint8_t*)fresh(64, t);
        auto* dropped = (uint8_t*)fresh(64, t);
        std::memset(kept + 8, 0xab, 56);
        std::memset(dropped + 8, 0xab, 56);
        root = ptr_to_word((managed*)kept);
        gc->collect(t);
        EXPECT_EQ(std::count(dropped, dropped + 64, heap_verifier::poison_byte), 64);
        EXPECT_EQ(std::count(kept + 8, kept + 64, 0xab), 56);
        gc->delete_tcb(t);
    } }.join();
}

// A planted missed barrier: once the mark has traced H, and before it traces Y, the mutator moves X's only
// reference from Y into H without write_barrier. X is never marked, and the pause has to abort on H -> X.
// Neither of the test's threads tracks its stack, so no conservative scan can find X
using CollectorCycleDeathTest = CollectorCycleTest;
TEST_F(CollectorCycleDeathTest, VerifierAbortsOnAStoreThatSkippedTheBarrier) {
    GTEST_FLAG_SET(death_test_style, "threadsafe");
    struct holder : managed {
        managed* a = nullptr;
        managed* b = nullptr;
        holder() : managed(1) {}
    };
    holder* y = nullptr;
    // 1: Y's trace waits, 2: X has moved. Y is traced by the concurrent mark, on the worker
    std::atomic<int> step { 0 };
    test_custom::hooks.obj_trace = [&](managed* m, std::function<void(managed*)>& cb) {
        auto h = static_cast<holder*>(m);
        if (m == y && step == 0) { step = 1; step.notify_all(); step.wait(1); }
        if (auto r = read_ref(h->a, std::memory_order_acquire)) cb(r);
        if (auto r = read_ref(h->b, std::memory_order_acquire)) cb(r);
    };
    size_t root = 0;
    gc->register_root(&root);

    auto plant = [&] {
        std::atomic<bool> ready { false }, done { false };
        auto* m = make_tcb();
        auto* c = make_tcb();
        std::thread mut { [&, t = m] {
            gc->thd_prologue(t);
            auto make = [&] { return new (gc->alloc(sizeof(holder), t)) holder(); };
            auto h = make(), x = make();
            y = make();
            store_ref(h->a, (managed*)y);
            store_ref(y->a, (managed*)x);
            root = ptr_to_word(h);
            ready = true;
            ready.notify_one();
            while (step != 1) poll(t);
            store_ref(h->b, read_ref(y->a));
            store_ref(y->a, (managed*)nullptr);
            step = 2;
            step.notify_all();
            while (!done) poll(t);
            gc->delete_tcb(t);
        } };
        std::thread col { [&, t = c] {
            gc->thd_prologue(t);
            ready.wait(false);
            gc->collect(t);
            done = true;
            gc->delete_tcb(t);
        } };
        mut.join();
        col.join();
    };
    EXPECT_DEATH(plant(), "heap verifier: 0x[0-9a-f]+ -> 0x[0-9a-f]+: unmarked");
}

// Churn of 64-256 byte garbage leaves nothing worth packing. What it allocates black during a mark
// can spread over a few runs, but never past the minimum gain's floor (bug 17), so nothing moves.
// Compaction itself is covered in test-copier.cpp, which builds the runs directly.
TEST_F(CollectorCycleTest, CyclesWithoutFragmentationNeverCopy) {
    churn_until_cycles(4);

    ASSERT_GT(gc->stats().cycles, 3u);
    EXPECT_EQ(gc->stats().copied_bytes, 0u);
    EXPECT_EQ(gc->stats().copying_cycles, 0u);
}

// add_cleanup end to end. Objects are seeded on a thread that exits, so no stack keeps them alive.
// The hooks read what they get: a block that churn reused has fresh's type 1 instead of 7
namespace {
    struct tagged : managed {
        uint64_t id;
        explicit tagged(uint64_t i) : managed(7), id(i) {}
    };
    uint64_t tag_of(size_t word) {
        auto obj = reinterpret_cast<tagged*>(word);
        return obj->get_type_id() == 7 ? obj->id : ~0ull;
    }
}

// A thread that hasn't started is blocked, and its start args are its only roots. Cycles run without it, and
// what only its arg points to survives them in place while the runs around it are copied. args lives on this
// thread, which no pause scans
TEST_F(CopyingCycleTest, WhatANotStartedThreadWasGivenSurvivesInPlace) {
    std::vector<size_t> roots(kRoots, 0);
    auto* data = seed_held(roots);
    size_t args[1] = { std::exchange(roots[kHeld], 0) };
    auto orig = roots;
    auto* n = gc->create_tcb(args, 1);
    churn_until_copied();
    EXPECT_GT(gc->stats().copied_bytes, 0u);

    std::thread { [&] {
        auto got = gc->thd_prologue(n);
        ASSERT_EQ(got.data(), args);
        ASSERT_EQ(got.size(), 1u);
        EXPECT_EQ((uint8_t*)read_word(got[0]) + 8, data) << "the arg's object moved";
        EXPECT_EQ(std::count(data, data + 56, 0xab), 56);
        int moved = 0;
        for (int i = 0; i < kRoots; ++i) moved += (size_t)read_word(roots[i]) != orig[i];
        EXPECT_GT(moved, 0) << "nothing moved, so nothing shows the pin is what kept the arg's object";
        gc->delete_tcb(n);
    } }.join();
}

TEST_F(CollectorCycleTest, CleanupRunsOnceOnTheRunnerAfterItsObjectDies) {
    std::atomic<int> calls { 0 };
    std::atomic<bool> rooted { true }, ran_while_rooted { false }, runner_running { false };
    std::atomic<uint64_t> got { 0 };
    test_custom::hooks.invoke_cleanup = [&](tcb_handle* thd, size_t cleanup, size_t arg) {
        if (rooted) ran_while_rooted = true;
        runner_running = static_cast<tcb*>(thd)->load_state() == thd_state::running;
        got = tag_of(cleanup) * 1000 + tag_of(arg);
        calls++;
    };
    size_t root = 0, kept = 0;
    gc->register_root(&root);
    gc->register_root(&kept);
    auto* t = make_tcb();
    std::thread { [&, t] {
        gc->thd_prologue(t);
        auto make = [&](uint64_t id) { return ptr_to_word(new (gc->alloc(64, t)) tagged(id)); };
        root = make(1);
        gc->add_cleanup(to_accurate_ptr(root), make(2), make(3));
        // Alive when the collector goes away
        kept = make(4);
        gc->add_cleanup(to_accurate_ptr(kept), make(5), make(6));
        gc->delete_tcb(t);
    } }.join();
    ASSERT_EQ(gc->stats().cycles, 0u) << "a cycle ran during seeding";

    churn_until_cycles(3);
    EXPECT_EQ(calls.load(), 0);
    rooted = false;
    store_raw(root, size_t(0));
    // A mark may have read the root just before, so the object can live one more cycle
    churn_until_cycles(gc->stats().cycles + 3);
    for (int i = 0; i < 100 && !calls; ++i) std::this_thread::sleep_for(10ms);

    EXPECT_EQ(calls.load(), 1);
    EXPECT_FALSE(ran_while_rooted.load());
    EXPECT_TRUE(runner_running.load()) << "the runner pops and runs only while running";
    EXPECT_EQ(got.load(), 2003u) << "the cleanup and arg survived on the registry's roots alone";
    delete gc;
    gc = nullptr;
    EXPECT_EQ(calls.load(), 1) << "the cleanup of an object alive at the end never runs";
}

// Copies move tracked objects and args. A tracked slot left from before a copy is healed by the next
// pause's queue_dead, a strong one by the next mark or by the runner's pop
TEST_F(CopyingCycleTest, CleanupsFollowTheirObjectsAcrossCopies) {
    constexpr int kEntries = 96;   // 9 garbage blocks each, so a quarter of the 64 B blocks stay live
    std::vector<size_t> roots(kEntries, 0), tracked(kEntries), args(kEntries);
    for (auto& r : roots) gc->register_root(&r);
    std::mutex mtx;
    std::vector<int> runs(kEntries, 0);
    int moved_args = 0, bad = 0;
    std::atomic<int> calls { 0 };
    std::atomic<bool> rooted { true }, ran_while_rooted { false };
    test_custom::hooks.invoke_cleanup = [&](tcb_handle*, size_t cleanup, size_t arg) {
        if (rooted) ran_while_rooted = true;
        auto i = tag_of(cleanup) - 1000;
        auto _ = std::scoped_lock { mtx };
        if (i >= kEntries || tag_of(arg) != 2000 + i) bad++;
        else { runs[i]++; moved_args += arg != args[i]; }
        calls++;
    };
    // Each phase on a thread of its own, so no stack keeps a tracked object alive
    auto run = [&](auto body) {
        auto* t = make_tcb();
        std::thread { [&, t] { gc->thd_prologue(t); body(t); gc->delete_tcb(t); } }.join();
    };
    run([&](tcb* t) {
        auto make = [&](uint64_t id) { return ptr_to_word(new (gc->alloc(64, t)) tagged(id)); };
        for (int i = 0; i < kEntries; ++i) {
            roots[i] = tracked[i] = make(i);
            args[i] = make(2000 + i);
            gc->add_cleanup(to_accurate_ptr(tracked[i]), make(1000 + i), args[i]);
            for (int g = 0; g < 9; ++g) make(~0ull);
        }
    });
    ASSERT_EQ(gc->stats().cycles, 0u) << "a cycle ran during seeding";

    // Churn stays out of the 64 B class, which leaves its runs stranded and copied
    auto churn = [&](auto done) {
        run([&](tcb* t) {
            for (int i = 0; i < 400'000 && gc->stats().cycles < 40 && !done(); ++i) {
                new (gc->alloc(128, t)) tagged(~0ull);
                poll(t);
            }
        });
    };
    // On to a pause after the copy with the roots still set, whose queue_dead must heal the tracked slots
    size_t flips = 0, flip_cycle = 0;
    auto color = ~0ull;
    churn([&] {
        auto c = platform::read_color();
        if (color != ~0ull && c != color && !flips++) flip_cycle = gc->stats().cycles;
        color = c;
        return flips && gc->stats().cycles >= flip_cycle + 2;
    });
    int moved_tracked = 0;
    run([&](tcb*) { for (int i = 0; i < kEntries; ++i) moved_tracked += (size_t)read_word(roots[i]) != tracked[i]; });
    rooted = false;
    for (auto& r : roots) store_raw(r, size_t(0));
    churn([&] { return calls >= kEntries; });
    for (int i = 0; i < 100 && calls < kEntries; ++i) std::this_thread::sleep_for(10ms);

    ASSERT_GE(flips, 1u) << "nothing was copied";
    EXPECT_GT(moved_tracked, 0) << "no tracked object moved, queue_dead's heal went untested";
    EXPECT_GT(moved_args, 0) << "no arg moved, the strong slots' heal went untested";
    EXPECT_FALSE(ran_while_rooted.load());
    EXPECT_EQ(bad, 0) << "a cleanup got a stale address";
    for (int i = 0; i < kEntries; ++i) EXPECT_EQ(runs[i], 1) << "entry " << i;
}

// A cleanup is ordinary mutator code on the runner: it allocates, polls and takes part in the pauses
// it causes, while another thread churns
TEST_F(CollectorCycleTest, CleanupsMayAllocateAndPollOnTheRunner) {
    constexpr int kEntries = 8;
    std::mutex mtx;
    std::vector<int> runs(kEntries, 0);
    std::atomic<int> calls { 0 };
    test_custom::hooks.invoke_cleanup = [&](tcb_handle* thd, size_t, size_t arg) {
        auto rt = static_cast<tcb*>(thd);
        for (int i = 0; i < 20'000; ++i) { EXPECT_NE(fresh(64, rt), nullptr); poll(rt); }
        auto i = tag_of(arg) - 2000;
        { auto _ = std::scoped_lock { mtx }; if (i < kEntries) runs[i]++; }
        calls++;
    };
    auto* s = make_tcb();
    std::thread { [&, t = s] {
        gc->thd_prologue(t);
        auto make = [&](uint64_t id) { return ptr_to_word(new (gc->alloc(64, t)) tagged(id)); };
        for (int i = 0; i < kEntries; ++i) gc->add_cleanup(to_accurate_ptr(make(i)), make(1000 + i), make(2000 + i));
        gc->delete_tcb(t);
    } }.join();
    EXPECT_EQ(gc->stats().cleanups_registered, size_t(kEntries));

    auto* t = make_tcb();
    std::thread { [&, t] {
        gc->thd_prologue(t);
        for (size_t i = 0; i < 4'000'000 && calls < kEntries; ++i) { EXPECT_NE(fresh(64 + 64 * (i % 4), t), nullptr); poll(t); }
        gc->delete_tcb(t);
    } }.join();
    for (int i = 0; i < 100 && calls < kEntries; ++i) std::this_thread::sleep_for(10ms);

    EXPECT_EQ(calls.load(), kEntries);
    for (int i = 0; i < kEntries; ++i) EXPECT_EQ(runs[i], 1) << "entry " << i;
    EXPECT_GT(gc->stats().cycles, 4u) << "the cleanups' allocation drove cycles";
    EXPECT_EQ(gc->stats().cleanups_registered, 0u);
    EXPECT_EQ(gc->stats().cleanups_queued, 0u);
}

// Exit waits for every cleanup queued when it starts, and keeps collecting meanwhile, since they allocate
TEST_F(CollectorCycleTest, StopWaitsForTheCleanupsAlreadyQueued) {
    constexpr int kEntries = 5;
    std::atomic<int> calls { 0 };
    test_custom::hooks.invoke_cleanup = [&](tcb_handle* thd, size_t, size_t) {
        auto rt = static_cast<tcb*>(thd);
        std::this_thread::sleep_for(50ms);
        for (int i = 0; i < 2'000; ++i) { EXPECT_NE(fresh(64, rt), nullptr); poll(rt); }
        calls++;
    };
    auto* s = make_tcb();
    std::thread { [&, t = s] {
        gc->thd_prologue(t);
        auto make = [&](uint64_t id) { return ptr_to_word(new (gc->alloc(64, t)) tagged(id)); };
        for (int i = 0; i < kEntries; ++i) gc->add_cleanup(to_accurate_ptr(make(i)), make(1000 + i), make(2000 + i));
        gc->delete_tcb(t);
    } }.join();
    ASSERT_EQ(gc->stats().cycles, 0u);

    // The first pause queues them all
    churn_until_cycles(2);
    EXPECT_LT(calls.load(), kEntries) << "all of them ran before stop, which then had nothing to wait for";
    // This thread has no tcb, as stop's caller must
    gc->stop();
    EXPECT_EQ(calls.load(), kEntries);
}

// The 1 MiB passes the 256 KiB trigger on its own. The thread waits blocked, because exit flushes its
// debt through the trigger check, which would also see the cost
TEST_F(CollectorCycleTest, ExternalCostAloneDrivesACycle) {
    auto* t = make_tcb();
    std::thread { [&, t] {
        gc->thd_prologue(t);
        EXPECT_GT(gc->add_cleanup(fresh(64, t), 0, 0, 1u << 20), 0);
        gc->run_blocked(t, [&] { for (int i = 0; i < 100 && !gc->stats().cycles; ++i) std::this_thread::sleep_for(10ms); });
        EXPECT_GE(gc->stats().cycles, 1u);
        gc->delete_tcb(t);
    } }.join();
}

// Both objects die, only the cleanup that wasn't removed runs
TEST_F(CollectorCycleTest, RemovedCleanupNeverRuns) {
    std::atomic<int> calls { 0 };
    std::atomic<uint64_t> got { 0 };
    test_custom::hooks.invoke_cleanup = [&](tcb_handle*, size_t cleanup, size_t) { got = tag_of(cleanup); calls++; };
    auto* t = make_tcb();
    std::thread { [&, t] {
        gc->thd_prologue(t);
        auto make = [&](uint64_t id) { return ptr_to_word(new (gc->alloc(64, t)) tagged(id)); };
        auto id = gc->add_cleanup(to_accurate_ptr(make(0)), make(1), 0);
        gc->add_cleanup(to_accurate_ptr(make(0)), make(2), 0);
        EXPECT_TRUE(gc->remove_cleanup(id));
        gc->delete_tcb(t);
    } }.join();
    ASSERT_EQ(gc->stats().cycles, 0u) << "a cycle ran during seeding";

    churn_until_cycles(3);
    for (int i = 0; i < 100 && !calls; ++i) std::this_thread::sleep_for(10ms);
    churn_until_cycles(gc->stats().cycles + 2);
    EXPECT_EQ(calls.load(), 1);
    EXPECT_EQ(got.load(), 2u);
    EXPECT_EQ(gc->stats().cleanups_registered, 0u) << "a pause dropped the removed entry";
}

// collection_request alone. A cycle reads the request in worker_stw and clears only what it served
TEST(CollectionRequestTest, ExpressPostedAfterTheCycleReadItOutlivesItsClear) {
    collection_request req;
    req.request_normal();
    // The cycle has read normal, then a mutator runs out of memory
    req.request_express();
    req.clear(false);
    EXPECT_TRUE(req.is_express()) << "the next cycle has to serve it";
    req.clear(true);
    EXPECT_FALSE(req.is_express());
}

// A normal cycle that ends while a mutator posts express must not drop the request
TEST(CollectionRequestTest, ExpressIsNeverLostToANormalCycleEnding) {
    collection_request req;
    std::atomic<bool> stop { false };
    auto cycles = std::thread { [&] {
        while (!stop.load(std::memory_order_relaxed)) { req.request_normal(); req.clear(false); }
    } };
    int lost = 0;
    for (int i = 0; i < 200'000; ++i) {
        req.request_express();
        lost += !req.is_express();
        req.clear(true);
    }
    stop = true;
    cycles.join();
    EXPECT_EQ(lost, 0);
}

TEST(CollectionRequestTest, EndReleasesCollectWaiters) {
    collection_request req;
    auto waiter = std::thread { [&] { req.await_cycle(); } };
    req.shutdown();
    EXPECT_TRUE(req.await_request());
    waiter.join();
    req.await_cycle();
}

// The cycle running at the call may have marked what the caller just dropped, so it doesn't count
TEST(CollectionRequestTest, CollectWaitsForACycleThatStartsAfterIt) {
    collection_request req;
    req.request_normal();
    ASSERT_FALSE(req.await_request());
    std::atomic<bool> done { false };
    auto waiter = std::jthread { [&] { req.await_cycle(); done = true; } };
    // Lets the waiter block on the running cycle
    std::this_thread::sleep_for(20ms);
    req.clear(false);
    std::this_thread::sleep_for(20ms);
    ASSERT_FALSE(done) << "the cycle running at the call counted";
    EXPECT_FALSE(req.await_request()) << "the waiter requests the next cycle";
    req.clear(false);
    waiter.join();
    EXPECT_TRUE(done);
}

TEST(CollectionRequestTest, ShutdownMidCycleReleasesCollect) {
    collection_request req;
    req.request_normal();
    ASSERT_FALSE(req.await_request());
    auto waiter = std::thread { [&] { req.await_cycle(); } };
    std::this_thread::sleep_for(20ms);
    req.shutdown();
    waiter.join();
    // The running cycle still ends with its clear
    req.clear(false);
    EXPECT_TRUE(req.await_request());
    req.await_cycle();
}

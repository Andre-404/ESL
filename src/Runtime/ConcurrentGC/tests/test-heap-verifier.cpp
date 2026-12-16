#include <gtest/gtest.h>
#include <algorithm>
#include <cstdlib>
#include <cstring>
#include <new>
#include <vector>

#include "../heap-verifier.h"
#include "customization-helper.h"

#ifdef _WIN32
#define NOMINMAX
#include <tuple>
#include <windows.h>
#endif

using namespace gc;
using namespace gc::detail;

// Pages come from a pg_manager of the test's own, not pg-fixture's shared allocator: there is one heap per
// process, and the verifier walks a pg_manager
namespace {
    struct holder : managed {
        managed* ref;
        explicit holder(managed* r = nullptr) : managed(1), ref(r) {}
    };

    size_t count_bytes(void* p, size_t n, uint8_t b) { return std::count((uint8_t*)p, (uint8_t*)p + n, b); }

    class HeapVerifierTest : public ::testing::Test {
    protected:
        pg_manager pgs;
        heap_verifier verifier { true, pgs };
        pg_meta* run = nullptr;

        void SetUp() override {
            test_custom::hooks.reset();
            // Every object in these tests is a holder
            test_custom::hooks.obj_trace = [](managed* m, std::function<void(managed*)>& cb) {
                cb(static_cast<holder*>(m)->ref);
            };
            run = pgs.new_pg(64);
        }
        void TearDown() override { test_custom::hooks.reset(); }

        // An allocated block of run, marked if the mark reached it
        holder* block(uint16_t i, bool marked, managed* ref = nullptr) {
            auto obj = new (run->get_data() + i * run->block_sz()) holder(ref);
            run->store_alloc_word(i, run->load_alloc_word(i) | 1ull << i % 64);
            if (marked) run->record_mark(obj);
            return obj;
        }
        // A large run's object, published the way arena does once it is built
        holder* large(managed* ref = nullptr) {
            auto pg = pgs.new_pg(64 * 1024);
            auto obj = new (pg->get_data()) holder(ref);
            pg->store_alloc_word(0, 1);
            return obj;
        }
    };
}

TEST_F(HeapVerifierTest, RunsAreTheActiveHeads) {
    auto big = pg_meta::head_from_ptr(large());
    auto gone = pg_meta::head_from_ptr(large());
    { auto b = pgs.start_batch(); b.add(gone); }
    pgs.free_pgs();

    std::vector<pg_meta*> seen;
    for (auto r : pgs.runs()) seen.push_back(r);
    std::vector<pg_meta*> want { run, big };
    std::ranges::sort(seen);
    std::ranges::sort(want);
    EXPECT_EQ(seen, want) << "a continuation page or a freed run was taken for a run";
}

// A stack is a span, not a run: it takes a freed run's pages, and neither the conservative lookup nor
// the verifier's run walk sees it. Only the top page is written: on Windows it is the only one committed
TEST_F(HeapVerifierTest, StacksAreNotRuns) {
    constexpr size_t sz = 64 * 1024;
    auto gone = pgs.new_pg(sz);
    { auto b = pgs.start_batch(); b.add(gone); }
    pgs.free_pgs();
    auto stack = (uint8_t*)pgs.new_stack(sz);
    ASSERT_EQ(stack, gone->get_data()) << "expected the freed run's pages";
    auto top_pg = stack + sz - config::page_sz;
    memset(top_pg, 0xAB, config::page_sz);

    for (size_t i = 0; i < sz; i += config::page_sz)
        for (auto p : { stack + i, stack + i + config::page_sz - 1 })
            EXPECT_EQ(pgs.pg_from_ptr(p), nullptr) << "offset " << p - stack;
    std::vector<pg_meta*> seen;
    for (auto r : pgs.runs()) seen.push_back(r);
    EXPECT_EQ(seen, std::vector<pg_meta*>{ run });
    EXPECT_EQ(verifier.check(), std::vector<violation>{});
    heap_verifier { false, pgs }.after_mark();
    EXPECT_EQ(count_bytes(top_pg, config::page_sz, 0xAB), config::page_sz);
    pgs.free_stack(stack, sz);
}

// The lowest page faults. Freed, the stack's pages serve a run end to end, the old guard included
TEST_F(HeapVerifierTest, FreedStackPagesServeARun) {
    GTEST_FLAG_SET(death_test_style, "threadsafe");
    constexpr size_t sz = 64 * 1024;
    auto stack = (uint8_t*)pgs.new_stack(sz);
    ASSERT_NE(stack, nullptr);
    EXPECT_DEATH({ *(volatile uint8_t*)stack = 1; }, "");
    memset(stack + sz - config::page_sz, 0xAB, config::page_sz);
    pgs.free_stack(stack, sz);

    auto big = pgs.new_pg(sz);
    ASSERT_EQ(big->get_data(), stack) << "expected the stack's pages";
    EXPECT_EXIT({ memset(stack, 0, sz); std::exit(0); }, ::testing::ExitedWithCode(0), "")
        << "the guard outlived the stack";
}

#ifdef _WIN32
namespace {
    // Calls fn on the stack [base, base + bytes), with the TEB fields the switch library sets
    void run_on_stack(uint8_t* base, size_t bytes, void (*fn)()) {
        auto* tib = (NT_TIB*)NtCurrentTeb();
        auto& dealloc = *(void**)((uint8_t*)tib + 0x1478); // TEB DeallocationStack
        auto saved = std::tuple { tib->StackBase, tib->StackLimit, dealloc };
        tib->StackBase = base + bytes;
        tib->StackLimit = base + bytes - config::page_sz;
        dealloc = base;
        asm volatile(
            "movq %%rsp, %%rbx\n\t"
            "leaq -32(%0), %%rsp\n\t"
            "callq *%1\n\t"
            "movq %%rbx, %%rsp"
            :: "r"(base + bytes), "r"(fn)
            : "rax", "rbx", "rcx", "rdx", "r8", "r9", "r10", "r11", "memory", "cc",
              "xmm0", "xmm1", "xmm2", "xmm3", "xmm4", "xmm5");
        std::tie(tib->StackBase, tib->StackLimit, dealloc) = saved;
    }

    // The asm keeps the whole array in the frame. Each frame stays live while the next one runs
    [[gnu::noinline]] size_t recurse(size_t n) {
        uint8_t frame[512];
        frame[0] = uint8_t(n);
        asm volatile("" :: "r"(frame) : "memory");
        auto below = n ? recurse(n - 1) : 0;
        return below + frame[0];
    }

    // Bigger than the top page and the guard together, so __chkstk probes through the guard
    [[gnu::noinline]] void big_frame() {
        uint8_t frame[2 * config::page_sz];
        frame[0] = 1;
        asm volatile("" :: "r"(frame) : "memory");
    }
}

TEST_F(HeapVerifierTest, StackGrowsThroughTheGuard) {
    constexpr size_t sz = 256 * 1024;
    auto stack = (uint8_t*)pgs.new_stack(sz);
    ASSERT_NE(stack, nullptr);
    EXPECT_EXIT({ run_on_stack(stack, sz, [] { recurse(sz / 1024); }); std::exit(0); }, ::testing::ExitedWithCode(0), "");
    pgs.free_stack(stack, sz);
}

TEST_F(HeapVerifierTest, FreshStackRunsAFrameBiggerThanItsCommittedPages) {
    constexpr size_t sz = 64 * 1024;
    auto stack = (uint8_t*)pgs.new_stack(sz);
    ASSERT_NE(stack, nullptr);
    EXPECT_EXIT({ run_on_stack(stack, sz, big_frame); std::exit(0); }, ::testing::ExitedWithCode(0), "");
    pgs.free_stack(stack, sz);
}
#endif

TEST_F(HeapVerifierTest, ConsistentHeapHasNoViolations) {
    // Out of the heap, like a constant compiled into the program
    static holder constant;
    auto big = large(&constant);
    pg_meta::head_from_ptr(big)->record_mark(big);
    block(0, true, block(1, true, big));
    block(2, false);
    EXPECT_EQ(verifier.check(), std::vector<violation>{});
}

TEST_F(HeapVerifierTest, MarkedHolderPointingAtAnUnmarkedBlockIsReported) {
    auto dead = block(5, false);
    auto h = block(0, true, dead);
    EXPECT_EQ(verifier.check(), (std::vector<violation>{ { violation::unmarked, h, dead } }));
}

TEST_F(HeapVerifierTest, PointersThatAreNotABlockStartAreReported) {
    auto mid = (managed*)((uint8_t*)block(4, true) + 8);
    auto never_allocated = (managed*)(run->get_data() + 6 * run->block_sz());
    // In the heap, on a page no run ever took
    auto no_page = (managed*)(heap_layout::heap(run->get_data()) + config::heap_max_sz - config::page_sz);
    auto a = block(0, true, mid), b = block(1, true, never_allocated), c = block(2, true, no_page);
    EXPECT_EQ(verifier.check(), (std::vector<violation>{
        { violation::not_a_block, a, mid },
        { violation::not_a_block, b, never_allocated },
        { violation::not_a_block, c, no_page },
    }));
}

TEST_F(HeapVerifierTest, MarkedButUnallocatedIsReported) {
    auto obj = new (run->get_data() + 3 * run->block_sz()) holder();
    run->record_mark(obj);
    EXPECT_EQ(verifier.check(), (std::vector<violation>{ { violation::unallocated, obj, nullptr } }));
}

TEST_F(HeapVerifierTest, AfterMarkPoisonsTheDeadSmallBlocks) {
    auto live = block(0, true);
    auto dead = block(1, false);
    auto never_allocated = run->get_data() + 2 * run->block_sz();
    auto big = large();

    heap_verifier { false, pgs }.after_mark();
    EXPECT_EQ(count_bytes(dead, 64, heap_verifier::poison_byte), 0u) << "off, it touched the heap";

    verifier.after_mark();
    EXPECT_EQ(count_bytes(dead, 64, heap_verifier::poison_byte), 64u);
    EXPECT_EQ(count_bytes(live, 64, heap_verifier::poison_byte), 0u);
    EXPECT_EQ(count_bytes(never_allocated, 64, heap_verifier::poison_byte), 0u);
    EXPECT_EQ(count_bytes(big, 64 * 1024, heap_verifier::poison_byte), 64 * 1024);
}

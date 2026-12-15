#include <gtest/gtest.h>
#include <algorithm>
#include <array>
#include <vector>
#include "../TCB.h"
#include "../mark-buf.h"
#include "../platform-specific.h"

using namespace gc;
using namespace gc::detail;

#ifdef __x86_64__
// What the asm below leaves for the checks: the caller's sp at the call and its rbp, then rbx and r12-r15
// once the call has returned. Named in the asm, so it needs no operand registers
extern "C" { size_t platform_test_out[7]; }

namespace {
    std::vector<size_t> pushed;
    void record_pushed(void*, size_t* sp) {
        auto* call_sp = reinterpret_cast<size_t*>(platform_test_out[0]);
        if (sp < call_sp && call_sp - sp < 64) pushed.assign(sp, call_sp);
    }
}

// A frame that waits keeps values in callee-saved registers, which a pause only sees if they are between
// the sp fn gets and the caller's frame. Each must also be back as it was once the call returns
TEST(PlatformTest, X86WithRegsPushedPutsEveryCalleeSavedRegisterAboveSp) {
    void* arg = nullptr;
    auto* fn = &record_pushed;
    auto* entry = &platform::with_regs_pushed;
    asm volatile(
        "movq $0xb0, %%rbx\n\t"
        "movq $0x12, %%r12\n\t"
        "movq $0x13, %%r13\n\t"
        "movq $0x14, %%r14\n\t"
        "movq $0x15, %%r15\n\t"
        "movq %%rsp, platform_test_out(%%rip)\n\t"
        "movq %%rbp, platform_test_out+8(%%rip)\n\t"
        "call *%%rax\n\t"
        "movq %%rbx, platform_test_out+16(%%rip)\n\t"
        "movq %%r12, platform_test_out+24(%%rip)\n\t"
        "movq %%r13, platform_test_out+32(%%rip)\n\t"
        "movq %%r14, platform_test_out+40(%%rip)\n\t"
        "movq %%r15, platform_test_out+48(%%rip)"
        : "+D"(arg), "+S"(fn), "+a"(entry)
        :
        : "rbx", "r12", "r13", "r14", "r15", "rcx", "rdx", "r8", "r9", "r10", "r11", "cc", "memory",
          "xmm0", "xmm1", "xmm2", "xmm3", "xmm4", "xmm5", "xmm6", "xmm7",
          "xmm8", "xmm9", "xmm10", "xmm11", "xmm12", "xmm13", "xmm14", "xmm15");
    size_t rbp = platform_test_out[1];
    for (size_t reg : { size_t(0xb0), rbp, size_t(0x12), size_t(0x13), size_t(0x14), size_t(0x15) })
        EXPECT_NE(std::ranges::find(pushed, reg), pushed.end()) << std::hex << reg << " isn't above sp";
    std::array<size_t, 5> after;
    std::copy_n(platform_test_out + 2, 5, after.begin());
    EXPECT_EQ(after, (std::array<size_t, 5> { 0xb0, 0x12, 0x13, 0x14, 0x15 })) << "a register changed across the call";
}
#endif

namespace {
    // Same layout as alloc_stack: words, then the parked_stack at the top
    struct fake_coroutine {
        std::array<size_t, 8> words {};
        stack_meta record { .top = (size_t*)&record };
        size_t* top() { return (size_t*)&record; }
    };
    static_assert(sizeof(fake_coroutine::words) % alignof(stack_meta) == 0, "no padding below the record");

    using spans = std::vector<std::pair<size_t*, size_t>>;
    spans in(auto parked) { spans v; for (auto s : parked) v.emplace_back(s.data(), s.size()); return v; }
}

TEST(ThdMarkInfoTest, DefaultGetStackIsEmpty) {
    thd_mark_info info;
    EXPECT_TRUE(info.get_stack().empty());
}

TEST(ThdMarkInfoTest, GetStackSpansFromTheEndToTheStartAndTheMainThreadStackIsParked) {
    thd_mark_info info;
    std::array<size_t, 8> own {};
    fake_coroutine coro;
    info.set_stack(own.data() + own.size());
    info.switch_stack(coro.top(), own.data() + 3);
    info.set_stack_end(coro.words.data() + 2);
    auto live = info.get_stack();
    EXPECT_EQ(live.data(), coro.words.data() + 2);
    EXPECT_EQ(live.size(), 6u);
    EXPECT_EQ(in(info.all_parked()), (spans { { own.data() + 3, 5 } }));
}

TEST(ThdMarkInfoTest, NoStacksRestoresEmptyContext) {
    thd_mark_info info;
    std::array<size_t, 8> own {};
    fake_coroutine coro;
    info.set_stack(own.data() + own.size());
    info.switch_stack(coro.top(), own.data());
    info.set_stack_end(coro.words.data());
    info.set_stack(nullptr);
    EXPECT_TRUE(info.get_stack().empty());
    EXPECT_EQ(in(info.all_parked()), spans {}) << "the main thread stack is still parked";
}

TEST(ThdMarkInfoTest, SwitchingBackRestoresTheThreadsOwnStack) {
    thd_mark_info info;
    std::array<size_t, 8> own {};
    fake_coroutine coro;
    info.set_stack(own.data() + own.size());
    info.switch_stack(coro.top(), own.data() + 3);
    info.switch_stack(coro.words.data());
    info.set_stack_end(own.data() + 1);
    auto live = info.get_stack();
    EXPECT_EQ(live.data(), own.data() + 1);
    EXPECT_EQ(live.size(), 7u);
    EXPECT_EQ(in(info.all_parked()), (spans { { coro.words.data(), 8 } }));
}

TEST(ThdMarkInfoTest, CoroutinesSwitchToEachOther) {
    thd_mark_info info;
    std::array<size_t, 8> own {};
    fake_coroutine a, b;
    info.set_stack(own.data() + own.size());
    info.switch_stack(a.top(), own.data() + 3);
    info.switch_stack(b.top(), a.words.data() + 2);
    info.set_stack_end(b.words.data() + 4);
    EXPECT_EQ(info.get_stack().data(), b.words.data() + 4);
    EXPECT_EQ(in(info.all_parked()), (spans { { a.words.data() + 2, 6 }, { own.data() + 3, 5 } }));
    info.switch_stack(b.words.data() + 1);
    EXPECT_EQ(in(info.all_parked()), (spans { { b.words.data() + 1, 7 }, { a.words.data() + 2, 6 } }));
}

// Parking makes a stack dirty, a scan makes it clean, resuming removes it
TEST(ThdMarkInfoTest, ParkedStacksStayUntilTheirCoroutineResumes) {
    thd_mark_info info;
    std::array<size_t, 8> own {};
    fake_coroutine a, b;
    info.set_stack(own.data() + own.size());
    info.switch_stack(a.top(), own.data());
    info.switch_stack(a.words.data() + 2);
    info.switch_stack(b.top(), own.data());
    info.switch_stack(b.words.data() + 5);
    spans both { { b.words.data() + 5, 3 }, { a.words.data() + 2, 6 } };
    EXPECT_EQ(in(info.dirty_parked()), both);
    EXPECT_EQ(in(info.all_parked()), both);

    info.mark_parked_clean();
    EXPECT_EQ(in(info.dirty_parked()), spans {});
    EXPECT_EQ(in(info.all_parked()), both);

    // b is the first clean stack
    info.switch_stack(b.top(), own.data());
    EXPECT_EQ(in(info.all_parked()), (spans { { own.data(), 8 }, { a.words.data() + 2, 6 } })) << "a resumed stack is still parked";
    info.switch_stack(b.words.data() + 1);
    EXPECT_EQ(in(info.dirty_parked()), (spans { { b.words.data() + 1, 7 } }));
    EXPECT_EQ(in(info.all_parked()), (spans { { b.words.data() + 1, 7 }, { a.words.data() + 2, 6 } }));

    info.switch_stack(a.top(), own.data());
    EXPECT_EQ(in(info.all_parked()), (spans { { own.data(), 8 }, { b.words.data() + 1, 7 } }));
}

#ifndef NDEBUG
TEST(ThdMarkInfoTest, SwitchingToTheRunningStackDies) {
    thd_mark_info info;
    std::array<size_t, 8> own {};
    fake_coroutine a;
    info.set_stack(own.data() + own.size());
    EXPECT_DEATH(info.switch_stack(own.data()), "running stack");
    info.switch_stack(a.top(), own.data());
    EXPECT_DEATH(info.switch_stack(a.top(), a.words.data()), "running stack");
}
#endif

TEST(ThdMarkInfoTest, WbBufGetSet) {
    thd_mark_info info;
    EXPECT_EQ(info.get_wbbuf(), nullptr);

    mark_buf buf;
    info.set_wbbuf(&buf);
    EXPECT_EQ(info.get_wbbuf(), &buf);
}


TEST(TcbTest, DefaultStateIsRunning) {
    tcb t;
    EXPECT_EQ(t.load_state(), thd_state::running);
    EXPECT_EQ(t.get_opcode(), 0u);
}

TEST(TcbTest, OpcodeRoundTrip) {
    tcb t;
    t.set_opcode(7);
    EXPECT_EQ(t.get_opcode(), 7u);
    t.set_opcode(0);
    EXPECT_EQ(t.get_opcode(), 0u);
}

TEST(TcbTest, TransitionPublishesNewState) {
    tcb t;
    t.transition(thd_state::blocked);
    EXPECT_EQ(t.load_state(), thd_state::blocked);
}

TEST(TcbTest, TryTransitionRequiresMatchingExpected) {
    tcb t;
    EXPECT_FALSE(t.try_transition(thd_state::blocked, thd_state::running)) << "expected mismatch must fail the CAS";
    EXPECT_EQ(t.load_state(), thd_state::running);

    EXPECT_TRUE(t.try_transition(thd_state::running, thd_state::has_pending));
    EXPECT_EQ(t.load_state(), thd_state::has_pending);
}

TEST(TcbTest, ArenaAccessibleByReference) {
    tcb t;
    // Just confirm we can take a reference (the test arena shim is empty).
    arena& a = t.get_arena();
    (void)a;
    SUCCEED();
}

TEST(TcbTest, MarkInfoSurvivesAcrossTcb) {
    tcb t;
    mark_buf buf;
    t.get_mark_info().set_wbbuf(&buf);
    EXPECT_EQ(t.get_mark_info().get_wbbuf(), &buf);
}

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


TEST(ThdMarkInfoTest, DefaultGetStacksIsEmpty) {
    thd_mark_info info;
    for (auto s : info.get_stacks()) EXPECT_TRUE(s.empty());
}

TEST(ThdMarkInfoTest, GetStacksSpansFromTheEndToTheStartThenTheParent) {
    thd_mark_info info;
    std::array<size_t, 8> stack {}, parent {};
    info.set_stack(parent.data() + parent.size());
    info.switch_stack(stack.data() + stack.size(), parent.data() + 3);
    info.set_stack_end(stack.data() + 2);
    auto [live, from] = info.get_stacks();
    EXPECT_EQ(live.data(), stack.data() + 2);
    EXPECT_EQ(live.size(), 6u);
    EXPECT_EQ(from.data(), parent.data() + 3);
    EXPECT_EQ(from.size(), 5u);
}

TEST(ThdMarkInfoTest, NoStacksRestoresEmptyContext) {
    thd_mark_info info;
    std::array<size_t, 8> stack {}, parent {};
    info.set_stack(parent.data() + parent.size());
    info.switch_stack(stack.data() + stack.size(), parent.data());
    info.set_stack_end(stack.data());
    info.set_stack(nullptr);
    for (auto s : info.get_stacks()) EXPECT_TRUE(s.empty());
}

TEST(ThdMarkInfoTest, SwitchingBackRestoresTheThreadsOwnStack) {
    thd_mark_info info;
    std::array<size_t, 8> own {}, coro {};
    info.set_stack(own.data() + own.size());
    info.switch_stack(coro.data() + coro.size(), own.data() + 3);
    info.switch_stack();
    info.set_stack_end(own.data() + 1);
    auto [live, parent] = info.get_stacks();
    EXPECT_EQ(live.data(), own.data() + 1);
    EXPECT_EQ(live.size(), 7u);
    EXPECT_TRUE(parent.empty());
}

#ifndef NDEBUG
// From one coroutine straight to another would leave the thread's own frames unscanned
TEST(ThdMarkInfoTest, SwitchesOnlyBetweenTheThreadsOwnStackAndACoroutine) {
    thd_mark_info info;
    std::array<size_t, 8> own {}, a {}, b {};
    info.set_stack(own.data() + own.size());
    EXPECT_DEATH(info.switch_stack(), "without a coroutine");
    info.switch_stack(a.data() + a.size(), own.data());
    EXPECT_DEATH(info.switch_stack(b.data() + b.size(), a.data()), "own stack");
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
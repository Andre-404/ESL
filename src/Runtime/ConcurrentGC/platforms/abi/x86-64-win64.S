// with_regs_pushed (../abi.h) for the Windows x64 ABI, COFF
// The eight callee-saved general registers are pushed, xmm6-xmm15 stored right below them
// fn gets the 32 bytes of shadow space the ABI requires below sp, and 8 bytes of padding align the call
    .text
    .globl gc_platform_with_regs_pushed
    .def gc_platform_with_regs_pushed
    .scl 2
    .type 32
    .endef
    .p2align 4
gc_platform_with_regs_pushed:
    .seh_proc gc_platform_with_regs_pushed
    pushq %rbp
    .seh_pushreg %rbp
    pushq %rbx
    .seh_pushreg %rbx
    pushq %rdi
    .seh_pushreg %rdi
    pushq %rsi
    .seh_pushreg %rsi
    pushq %r12
    .seh_pushreg %r12
    pushq %r13
    .seh_pushreg %r13
    pushq %r14
    .seh_pushreg %r14
    pushq %r15
    .seh_pushreg %r15
    subq $200, %rsp
    .seh_stackalloc 200
    .seh_endprologue
    movups %xmm6, 40(%rsp)
    movups %xmm7, 56(%rsp)
    movups %xmm8, 72(%rsp)
    movups %xmm9, 88(%rsp)
    movups %xmm10, 104(%rsp)
    movups %xmm11, 120(%rsp)
    movups %xmm12, 136(%rsp)
    movups %xmm13, 152(%rsp)
    movups %xmm14, 168(%rsp)
    movups %xmm15, 184(%rsp)
    movq %rdx, %rax
    leaq 40(%rsp), %rdx
    callq *%rax
    addq $200, %rsp
    popq %r15
    popq %r14
    popq %r13
    popq %r12
    popq %rsi
    popq %rdi
    popq %rbx
    popq %rbp
    retq
    .seh_endproc

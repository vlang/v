#ifndef GOROUTINES_CONTEXT_ARM64_H
#define GOROUTINES_CONTEXT_ARM64_H

// AAPCS64 call-preserved registers, SP, and the floating-point environment.
// Slot offsets below are in bytes. The switch has the ABI of an ordinary call,
// so it does not need to save caller-clobbered registers or set a signal mask.
typedef struct {
    uint64_t saved[23];
} goroutine_ctx_t;

__attribute__((naked, noinline))
static void goroutines_swap_registers(void *from, void *to) {
    __asm__ volatile(
        "cbz x0, 1f\n"
        "stp x19, x20, [x0, #0]\n"
        "stp x21, x22, [x0, #16]\n"
        "stp x23, x24, [x0, #32]\n"
        "stp x25, x26, [x0, #48]\n"
        "stp x27, x28, [x0, #64]\n"
        "stp x29, x30, [x0, #80]\n"
        "mov x2, sp\n"
        "str x2, [x0, #96]\n"
        "stp d8, d9, [x0, #104]\n"
        "stp d10, d11, [x0, #120]\n"
        "stp d12, d13, [x0, #136]\n"
        "stp d14, d15, [x0, #152]\n"
        "mrs x2, fpcr\n"
        "mrs x3, fpsr\n"
        "stp x2, x3, [x0, #168]\n"
        "1:\n"
        "ldp x19, x20, [x1, #0]\n"
        "ldp x21, x22, [x1, #16]\n"
        "ldp x23, x24, [x1, #32]\n"
        "ldp x25, x26, [x1, #48]\n"
        "ldp x27, x28, [x1, #64]\n"
        "ldp x29, x30, [x1, #80]\n"
        "ldr x2, [x1, #96]\n"
        "mov sp, x2\n"
        "ldp d8, d9, [x1, #104]\n"
        "ldp d10, d11, [x1, #120]\n"
        "ldp d12, d13, [x1, #136]\n"
        "ldp d14, d15, [x1, #152]\n"
        "ldp x2, x3, [x1, #168]\n"
        "msr fpcr, x2\n"
        "msr fpsr, x3\n"
        "ret\n"
    );
}

__attribute__((naked))
static void goroutines_start_registers(void) {
    __asm__ volatile("mov x0, x20\nblr x19\nbrk #0\n");
}

static void goroutines_context_init(void *ctx_buf, void *stack, int stack_size,
                                    void *entry_fn, void *arg) {
    goroutine_ctx_t *ctx = (goroutine_ctx_t *)ctx_buf;
    uintptr_t top = (uintptr_t)stack + (size_t)stack_size;
    ctx->saved[0] = (uintptr_t)entry_fn;
    ctx->saved[1] = (uintptr_t)arg;
    ctx->saved[10] = 0; // End the frame chain on the coroutine stack.
    ctx->saved[11] = (uintptr_t)goroutines_start_registers;
    ctx->saved[12] = top & ~(uintptr_t)15;
    __asm__ volatile("mrs %0, fpcr\nmrs %1, fpsr" : "=r"(ctx->saved[21]), "=r"(ctx->saved[22]));
}

static void goroutines_context_switch(void *from, void *to) {
    goroutines_swap_registers(from, to);
}

static void goroutines_context_set(void *to) {
    goroutines_swap_registers(NULL, to);
}

static int goroutines_context_can_reuse(void) {
    return 1;
}

#endif

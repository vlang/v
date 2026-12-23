#ifndef GOROUTINES_CONTEXT_NIX_H
#define GOROUTINES_CONTEXT_NIX_H

#include <stdint.h>
#include <stdlib.h>

// Keep the system implementation for unsupported or instrumented builds.
#if defined(__APPLE__) && defined(__aarch64__) && !defined(__arm64e__) && defined(__clang__)
#if !__has_feature(address_sanitizer) && !__has_feature(thread_sanitizer) && !__has_feature(memory_sanitizer)
#define GOROUTINES_FAST_CONTEXT 1
#endif
#endif

#ifdef GOROUTINES_FAST_CONTEXT
#include "context_arm64.h"
#else
#include <ucontext.h>

// Extended context: ucontext_t + entry function info for first-time starts.
typedef struct {
    ucontext_t uctx;
    void (*entry_fn)(void *);
    void *entry_arg;
} goroutine_ctx_t;

// Thread-local pointer to the target goroutine context.
// Set just before swapcontext/setcontext so the trampoline can find its fn/arg.
#if defined(__APPLE__) && defined(__TINYC__)
// TinyCC cannot resolve Darwin's thread-local variable bootstrap at runtime.
#include <pthread.h>

static pthread_key_t _goroutine_start_ctx_key;
static pthread_once_t _goroutine_start_ctx_once = PTHREAD_ONCE_INIT;

static void goroutines_make_start_ctx_key(void) {
    if (pthread_key_create(&_goroutine_start_ctx_key, NULL) != 0) abort();
}

static goroutine_ctx_t *goroutines_get_start_ctx(void) {
    pthread_once(&_goroutine_start_ctx_once, goroutines_make_start_ctx_key);
    return (goroutine_ctx_t *)pthread_getspecific(_goroutine_start_ctx_key);
}

static void goroutines_set_start_ctx(goroutine_ctx_t *gctx) {
    pthread_once(&_goroutine_start_ctx_once, goroutines_make_start_ctx_key);
    if (pthread_setspecific(_goroutine_start_ctx_key, gctx) != 0) abort();
}
#else
#if defined(_WIN32) || defined(_WIN64)
static __declspec(thread) goroutine_ctx_t *_goroutine_start_ctx = NULL;
#else
static _Thread_local goroutine_ctx_t *_goroutine_start_ctx = NULL;
#endif

static goroutine_ctx_t *goroutines_get_start_ctx(void) {
    return _goroutine_start_ctx;
}

static void goroutines_set_start_ctx(goroutine_ctx_t *gctx) {
    _goroutine_start_ctx = gctx;
}
#endif

// Zero-argument trampoline. Reads fn/arg from the TLS-stored context.
// This avoids passing arguments through makecontext, which is broken on macOS ARM64.
static void goroutines__context_trampoline(void) {
    goroutine_ctx_t *gctx = goroutines_get_start_ctx();
    goroutines_set_start_ctx(NULL);
    void (*fn)(void *) = gctx->entry_fn;
    void *arg = gctx->entry_arg;
    // Clear so future context switches to this goroutine don't re-trigger
    gctx->entry_fn = NULL;
    gctx->entry_arg = NULL;
    fn(arg);
}

static void goroutines_context_init(void *ctx_buf, void *stack, int stack_size, void *entry_fn, void *arg) {
    goroutine_ctx_t *gctx = (goroutine_ctx_t *)ctx_buf;
    gctx->entry_fn = (void (*)(void *))entry_fn;
    gctx->entry_arg = arg;
    getcontext(&gctx->uctx);
    gctx->uctx.uc_stack.ss_sp = stack;
    gctx->uctx.uc_stack.ss_size = (size_t)stack_size;
    gctx->uctx.uc_link = NULL;
    makecontext(&gctx->uctx, (void (*)())goroutines__context_trampoline, 0);
}

static void goroutines_context_switch(void *from_buf, void *to_buf) {
    goroutine_ctx_t *from = (goroutine_ctx_t *)from_buf;
    goroutine_ctx_t *to = (goroutine_ctx_t *)to_buf;
    // If switching to a goroutine that hasn't started yet, set TLS for trampoline
    if (to->entry_fn != NULL) {
        goroutines_set_start_ctx(to);
    }
    swapcontext(&from->uctx, &to->uctx);
}

static void goroutines_context_set(void *to_buf) {
    goroutine_ctx_t *to = (goroutine_ctx_t *)to_buf;
    if (to->entry_fn != NULL) {
        goroutines_set_start_ctx(to);
    }
    setcontext(&to->uctx);
}

static int goroutines_context_can_reuse(void) {
    return 0;
}
#endif

static void *goroutines_context_alloc(void) {
    return calloc(1, sizeof(goroutine_ctx_t));
}

static void goroutines_context_free(void *p) {
    free(p);
}

// The scheduler context lives for the entire native worker loop.
static void goroutines_run_with_scheduler_context(void *run, void *arg) {
    goroutine_ctx_t ctx = {0};
    ((void (*)(void *, void *))run)(arg, &ctx);
}

#endif

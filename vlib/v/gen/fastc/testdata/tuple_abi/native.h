#ifndef FASTC_NATIVE_TUPLE_ABI_H
#define FASTC_NATIVE_TUPLE_ABI_H
#include <stdint.h>
typedef struct { uint64_t a; uint64_t b; } native_pair;
static uint64_t native_context = UINT64_C(0x13579bdf2468ace0);
static void *native_context_pointer(void) { return &native_context; }
static uint64_t native_context_read(void *context) { return *(uint64_t *)context; }
static uint64_t native_invoke_pair(void *callback, void *context, uint64_t argument, uint64_t index) {
    native_pair result = ((native_pair (*)(void *, uint64_t))callback)(context, argument);
    return index == 0 ? result.a : result.b;
}
#endif

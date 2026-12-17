#ifndef AUTOFREE_OWNED_ARRAY_ESCAPE_HEAP_H
#define AUTOFREE_OWNED_ARRAY_ESCAPE_HEAP_H

#include <stdint.h>

#ifndef CUSTOM_DEFINE_track_heap
#error "Owned array escape tests require -d track_heap"
#endif

// Record live heap blocks, without allocating in the hooks, so the program can check that
// a returned or stored element still owns live storage and that nothing is freed twice.
#define ESCAPE_HEAP_SLOTS 16384
static void *escape_heap_live[ESCAPE_HEAP_SLOTS];
static int escape_heap_overflow;
static int escape_heap_bad_frees;

void vheap_alloc(void *pointer, uint64_t size) {
    (void)size;
    if (!pointer) return;
    for (int i = 0; i < ESCAPE_HEAP_SLOTS; i++) {
        if (!escape_heap_live[i]) {
            escape_heap_live[i] = pointer;
            return;
        }
    }
    escape_heap_overflow = 1;
}

void vheap_free(void *pointer) {
    if (!pointer) return;
    for (int i = 0; i < ESCAPE_HEAP_SLOTS; i++) {
        if (escape_heap_live[i] == pointer) {
            escape_heap_live[i] = 0;
            return;
        }
    }
    if (!escape_heap_overflow) escape_heap_bad_frees++;
}

static int escape_heap_is_live(void *pointer) {
    if (escape_heap_overflow) return 1;
    for (int i = 0; i < ESCAPE_HEAP_SLOTS; i++) {
        if (escape_heap_live[i] == pointer) return 1;
    }
    return 0;
}

static int escape_heap_bad_free_count(void) {
    return escape_heap_bad_frees;
}

#endif

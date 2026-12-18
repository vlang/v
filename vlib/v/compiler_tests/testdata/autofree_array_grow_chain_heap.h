#ifndef AUTOFREE_ARRAY_GROW_CHAIN_HEAP_H
#define AUTOFREE_ARRAY_GROW_CHAIN_HEAP_H

#include <stdint.h>

#ifndef CUSTOM_DEFINE_track_heap
#error "Array growth allocation tests require -d track_heap"
#endif

// Track only allocations made inside the measured helper, without allocating in the hooks.
#define GROW_HEAP_SLOTS 4096
static void *grow_heap_live[GROW_HEAP_SLOTS];
static int grow_heap_tracking;
static int grow_heap_overflow;

void vheap_alloc(void *pointer, uint64_t size) {
    (void)size;
    if (!grow_heap_tracking || !pointer) return;
    for (int i = 0; i < GROW_HEAP_SLOTS; i++) {
        if (!grow_heap_live[i]) {
            grow_heap_live[i] = pointer;
            return;
        }
    }
    grow_heap_overflow = 1;
}

void vheap_free(void *pointer) {
    if (!grow_heap_tracking || !pointer) return;
    for (int i = 0; i < GROW_HEAP_SLOTS; i++) {
        if (grow_heap_live[i] == pointer) {
            grow_heap_live[i] = 0;
            return;
        }
    }
}

static void grow_heap_start(void) {
    for (int i = 0; i < GROW_HEAP_SLOTS; i++) grow_heap_live[i] = 0;
    grow_heap_overflow = 0;
    grow_heap_tracking = 1;
}

static int grow_heap_stop(void) {
    grow_heap_tracking = 0;
    if (grow_heap_overflow) return -1;
    int count = 0;
    for (int i = 0; i < GROW_HEAP_SLOTS; i++) {
        if (grow_heap_live[i]) count++;
    }
    return count;
}

#endif

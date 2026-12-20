#ifndef AUTOFREE_MAP_INTERPOLATION_HEAP_H
#define AUTOFREE_MAP_INTERPOLATION_HEAP_H

#include <stdint.h>

#ifndef CUSTOM_DEFINE_track_heap
#error "Interpolation allocation tests require -d track_heap"
#endif

// Track only allocations made inside the measured helper, without allocating in the hooks.
#define INTERPOLATION_HEAP_SLOTS 1024
static void *interpolation_heap_live[INTERPOLATION_HEAP_SLOTS];
static int interpolation_heap_tracking;
static int interpolation_heap_overflow;

void vheap_alloc(void *pointer, uint64_t size) {
    (void)size;
    if (!interpolation_heap_tracking || !pointer) return;
    for (int i = 0; i < INTERPOLATION_HEAP_SLOTS; i++) {
        if (!interpolation_heap_live[i]) {
            interpolation_heap_live[i] = pointer;
            return;
        }
    }
    interpolation_heap_overflow = 1;
}

void vheap_free(void *pointer) {
    if (!interpolation_heap_tracking || !pointer) return;
    for (int i = 0; i < INTERPOLATION_HEAP_SLOTS; i++) {
        if (interpolation_heap_live[i] == pointer) {
            interpolation_heap_live[i] = 0;
            return;
        }
    }
}

static void interpolation_heap_start(void) {
    for (int i = 0; i < INTERPOLATION_HEAP_SLOTS; i++) interpolation_heap_live[i] = 0;
    interpolation_heap_overflow = 0;
    interpolation_heap_tracking = 1;
}

static int interpolation_heap_stop(void) {
    interpolation_heap_tracking = 0;
    if (interpolation_heap_overflow) return -1;
    int count = 0;
    for (int i = 0; i < INTERPOLATION_HEAP_SLOTS; i++) {
        if (interpolation_heap_live[i]) count++;
    }
    return count;
}

#endif

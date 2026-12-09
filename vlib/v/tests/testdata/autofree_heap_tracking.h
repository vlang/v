#ifndef AUTOFREE_HEAP_TRACKING_H
#define AUTOFREE_HEAP_TRACKING_H

#include <stdlib.h>

#ifndef CUSTOM_DEFINE_track_heap
#error "Autofree allocation tests require -d track_heap"
#endif

// Track only a measured scope. The hooks themselves must never allocate.
static void *autofree_heap_pointers[8192];
static int autofree_heap_tracking;
static int autofree_heap_allocation_count;
static int autofree_heap_unmatched_frees;

void vheap_alloc(void *pointer, unsigned long long size) {
    (void)size;
    if (!autofree_heap_tracking || !pointer) return;
    for (int i = 0; i < 8192; i++) {
        if (!autofree_heap_pointers[i]) {
            autofree_heap_pointers[i] = pointer;
            autofree_heap_allocation_count++;
            return;
        }
    }
    abort();
}

void vheap_free(void *pointer) {
    if (!autofree_heap_tracking || !pointer) return;
    for (int i = 0; i < 8192; i++) {
        if (autofree_heap_pointers[i] == pointer) {
            autofree_heap_pointers[i] = NULL;
            return;
        }
    }
    autofree_heap_unmatched_frees++;
}

static void autofree_heap_start(void) {
    for (int i = 0; i < 8192; i++) autofree_heap_pointers[i] = NULL;
    autofree_heap_allocation_count = 0;
    autofree_heap_unmatched_frees = 0;
    autofree_heap_tracking = 1;
}

static int autofree_heap_live(void) {
    autofree_heap_tracking = 0;
    int count = 0;
    for (int i = 0; i < 8192; i++) {
        if (autofree_heap_pointers[i]) count++;
    }
    return count;
}

static int autofree_heap_allocations(void) { return autofree_heap_allocation_count; }
static int autofree_heap_bad_frees(void) { return autofree_heap_unmatched_frees; }

#endif

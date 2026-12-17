#ifndef TEXT_HEAP_TRACKING_H
#define TEXT_HEAP_TRACKING_H

#include <stdint.h>

#ifndef CUSTOM_DEFINE_track_heap
#error "text allocation tests require -d track_heap"
#endif

// Counts heap blocks allocated and freed while tracking is on. The hooks
// themselves must not allocate.
static int text_heap_tracking;
static int text_heap_allocations;
static int text_heap_frees;

void vheap_alloc(void *pointer, uint64_t size) {
    (void)size;
    if (text_heap_tracking && pointer) text_heap_allocations++;
}

void vheap_free(void *pointer) {
    if (text_heap_tracking && pointer) text_heap_frees++;
}

static void text_heap_start(void) {
    text_heap_allocations = 0;
    text_heap_frees = 0;
    text_heap_tracking = 1;
}

// text_heap_stop answers how many blocks allocated since text_heap_start are
// still live.
static int text_heap_stop(void) {
    text_heap_tracking = 0;
    return text_heap_allocations - text_heap_frees;
}

static int text_heap_allocation_count(void) {
    return text_heap_allocations;
}

#endif

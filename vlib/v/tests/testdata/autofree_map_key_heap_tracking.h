#ifndef AUTOFREE_MAP_KEY_HEAP_TRACKING_H
#define AUTOFREE_MAP_KEY_HEAP_TRACKING_H

#include <stdint.h>

#ifndef CUSTOM_DEFINE_track_heap
#error "autofree map key tests require -d track_heap"
#endif

// Only count the measured calls; the hooks themselves must not allocate.
static int map_key_heap_tracking;
static int map_key_heap_live;

void vheap_alloc(void *pointer, uint64_t size) {
    (void)size;
    if (map_key_heap_tracking && pointer) map_key_heap_live++;
}

void vheap_free(void *pointer) {
    if (map_key_heap_tracking && pointer) map_key_heap_live--;
}

static void map_key_heap_start(void) {
    map_key_heap_live = 0;
    map_key_heap_tracking = 1;
}

static int map_key_heap_stop(void) {
    map_key_heap_tracking = 0;
    return map_key_heap_live;
}

#endif

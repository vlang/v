#ifndef BIG_ARITHMETIC_HEAP_TRACKING_H
#define BIG_ARITHMETIC_HEAP_TRACKING_H

#include <stdint.h>

#ifndef CUSTOM_DEFINE_track_heap
#error "big arithmetic allocation tests require -d track_heap"
#endif

#define BIG_HEAP_SLOTS 4096
static void *big_heap_live[BIG_HEAP_SLOTS];
static unsigned long long big_heap_sizes[BIG_HEAP_SLOTS];
static int big_heap_enabled;
static int big_heap_overflow;

void vheap_alloc(void *pointer, uint64_t size) {
    if (!big_heap_enabled || !pointer) return;
    for (int i = 0; i < BIG_HEAP_SLOTS; i++) {
        if (!big_heap_live[i]) {
            big_heap_live[i] = pointer;
            big_heap_sizes[i] = size;
            return;
        }
    }
    big_heap_overflow = 1;
}

void vheap_free(void *pointer) {
    if (!pointer) return;
    for (int i = 0; i < BIG_HEAP_SLOTS; i++) {
        if (big_heap_live[i] == pointer) {
            big_heap_live[i] = 0;
            big_heap_sizes[i] = 0;
            return;
        }
    }
}

static void big_heap_start(void) {
    for (int i = 0; i < BIG_HEAP_SLOTS; i++) {
        big_heap_live[i] = 0;
        big_heap_sizes[i] = 0;
    }
    big_heap_overflow = 0;
    big_heap_enabled = 1;
}

static void big_heap_stop(void) {
    big_heap_enabled = 0;
}

static int big_heap_live_count(void) {
    if (big_heap_overflow) return -1;
    int count = 0;
    for (int i = 0; i < BIG_HEAP_SLOTS; i++) {
        if (big_heap_live[i]) count++;
    }
    return count;
}

static unsigned long long big_heap_live_bytes(void) {
    unsigned long long bytes = 0;
    for (int i = 0; i < BIG_HEAP_SLOTS; i++) {
        if (big_heap_live[i]) bytes += big_heap_sizes[i];
    }
    return bytes;
}

#endif

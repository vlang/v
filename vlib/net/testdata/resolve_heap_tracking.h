#ifndef NET_RESOLVE_HEAP_TRACKING_H
#define NET_RESOLVE_HEAP_TRACKING_H

#include <stdint.h>

#ifndef CUSTOM_DEFINE_track_heap
#error "net resolve allocation tests require -d track_heap"
#endif

#include <stdio.h>

#define NET_HEAP_SLOTS 4096
static void *net_heap_live[NET_HEAP_SLOTS];
static unsigned long long net_heap_sizes[NET_HEAP_SLOTS];
static int net_heap_enabled;
static int net_heap_overflow;

void vheap_alloc(void *pointer, uint64_t size) {
    if (!net_heap_enabled || !pointer) return;
    for (int i = 0; i < NET_HEAP_SLOTS; i++) {
        if (!net_heap_live[i]) {
            net_heap_live[i] = pointer;
            net_heap_sizes[i] = size;
            return;
        }
    }
    net_heap_overflow = 1;
}

void vheap_free(void *pointer) {
    if (!pointer) return;
    for (int i = 0; i < NET_HEAP_SLOTS; i++) {
        if (net_heap_live[i] == pointer) {
            net_heap_live[i] = 0;
            net_heap_sizes[i] = 0;
            return;
        }
    }
}

static void net_heap_start(void) {
    for (int i = 0; i < NET_HEAP_SLOTS; i++) {
        net_heap_live[i] = 0;
        net_heap_sizes[i] = 0;
    }
    net_heap_overflow = 0;
    net_heap_enabled = 1;
}

static void net_heap_stop(void) {
    net_heap_enabled = 0;
}

static int net_heap_live_count(void) {
    if (net_heap_overflow) return -1;
    int count = 0;
    for (int i = 0; i < NET_HEAP_SLOTS; i++) {
        if (net_heap_live[i]) {
            count++;
            fprintf(stderr, "net retained allocation: %llu bytes\n", net_heap_sizes[i]);
        }
    }
    return count;
}

static unsigned long long net_heap_live_bytes(void) {
    unsigned long long bytes = 0;
    for (int i = 0; i < NET_HEAP_SLOTS; i++) {
        if (net_heap_live[i]) bytes += net_heap_sizes[i];
    }
    return bytes;
}

#endif

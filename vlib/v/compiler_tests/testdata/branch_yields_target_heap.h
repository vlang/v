#ifndef BRANCH_YIELDS_TARGET_HEAP_H
#define BRANCH_YIELDS_TARGET_HEAP_H

#include <stdint.h>
#include <string.h>

#ifndef CUSTOM_DEFINE_track_heap
#error "Branch value allocation tests require -d track_heap"
#endif

// Track the allocations made inside the measured code, without allocating in the hooks.
// A freed block is overwritten first, so a later read through a stale pointer finds
// different contents, and a second free of the same block is counted.
#define BRANCH_HEAP_SLOTS 1024
static void *branch_heap_pointers[BRANCH_HEAP_SLOTS];
static uint64_t branch_heap_sizes[BRANCH_HEAP_SLOTS];
static int branch_heap_is_live[BRANCH_HEAP_SLOTS];
static int branch_heap_tracking;
static int branch_heap_overflow;
static int branch_heap_repeated_frees;

void vheap_alloc(void *pointer, uint64_t size) {
    int slot = -1;
    if (!branch_heap_tracking || !pointer) return;
    for (int i = 0; i < BRANCH_HEAP_SLOTS; i++) {
        if (branch_heap_pointers[i] == pointer) {
            slot = i;
            break;
        }
        if (slot < 0 && !branch_heap_pointers[i]) slot = i;
    }
    if (slot < 0) {
        branch_heap_overflow = 1;
        return;
    }
    branch_heap_pointers[slot] = pointer;
    branch_heap_sizes[slot] = size;
    branch_heap_is_live[slot] = 1;
}

void vheap_free(void *pointer) {
    if (!branch_heap_tracking || !pointer) return;
    for (int i = 0; i < BRANCH_HEAP_SLOTS; i++) {
        if (branch_heap_pointers[i] != pointer) continue;
        if (!branch_heap_is_live[i]) {
            branch_heap_repeated_frees++;
            return;
        }
        branch_heap_is_live[i] = 0;
        memset(pointer, '#', branch_heap_sizes[i]);
        return;
    }
}

static void branch_heap_start(void) {
    memset(branch_heap_pointers, 0, sizeof(branch_heap_pointers));
    memset(branch_heap_is_live, 0, sizeof(branch_heap_is_live));
    branch_heap_overflow = 0;
    branch_heap_repeated_frees = 0;
    branch_heap_tracking = 1;
}

// branch_heap_stop returns the number of blocks that were never freed.
static int branch_heap_stop(void) {
    branch_heap_tracking = 0;
    if (branch_heap_overflow) return -1;
    int count = 0;
    for (int i = 0; i < BRANCH_HEAP_SLOTS; i++) {
        if (branch_heap_is_live[i]) count++;
    }
    return count;
}

static int branch_heap_repeated(void) { return branch_heap_repeated_frees; }

#endif
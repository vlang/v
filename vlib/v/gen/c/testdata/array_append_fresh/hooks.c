#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>

static void *allocations[128];
static int active, allocation_count, release_count;

void append_trace_begin(void) {
    active = 1;
    allocation_count = 0;
    release_count = 0;
}

int append_trace_end(void) {
    active = 0;
    return release_count;
}

void vheap_alloc(void *pointer, uint64_t size) {
    (void)size;
    if (!active || !pointer) return;
    if (allocation_count == 128) abort();
    allocations[allocation_count++] = pointer;
}

void vheap_free(void *pointer) {
    if (!active || !pointer) return;
    for (int i = 0; i < allocation_count; ++i) {
        if (allocations[i] == pointer) {
            allocations[i] = NULL;
            ++release_count;
            return;
        }
    }
    /* The destination and borrowed operands were allocated before tracing. */
    abort();
}

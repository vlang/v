#ifndef NET_HEAP_TRACKING_H
#define NET_HEAP_TRACKING_H

#include <stdint.h>

#ifndef CUSTOM_DEFINE_track_heap
#error "net allocation tests require -d track_heap"
#endif

// Keeps the address and size of every live block. The free hook is not told the size, so a
// freed address is looked up in this table. The hooks themselves do not allocate.
#define NET_HEAP_SLOTS 65536
static void *net_heap_ptr[NET_HEAP_SLOTS];
static uint64_t net_heap_size[NET_HEAP_SLOTS];
static int64_t net_heap_count;
static uint64_t net_heap_bytes;
static int net_heap_overflow;

void vheap_alloc(void *pointer, uint64_t size) {
	if (!pointer) return;
	if (net_heap_count >= NET_HEAP_SLOTS) {
		net_heap_overflow = 1;
		return;
	}
	net_heap_ptr[net_heap_count] = pointer;
	net_heap_size[net_heap_count] = size;
	net_heap_count++;
	net_heap_bytes += size;
}

void vheap_free(void *pointer) {
	if (!pointer) return;
	for (int64_t i = net_heap_count - 1; i >= 0; i--) {
		if (net_heap_ptr[i] == pointer) {
			net_heap_bytes -= net_heap_size[i];
			net_heap_count--;
			net_heap_ptr[i] = net_heap_ptr[net_heap_count];
			net_heap_size[i] = net_heap_size[net_heap_count];
			return;
		}
	}
}

// net_heap_live_bytes gives the bytes of the blocks allocated but not freed yet.
static uint64_t net_heap_live_bytes(void) {
	return net_heap_bytes;
}

// net_heap_overflowed reports whether the table was too small to follow every block.
static int net_heap_overflowed(void) {
	return net_heap_overflow;
}

#endif

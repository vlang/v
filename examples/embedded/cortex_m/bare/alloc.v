module builtin

// A bump allocator over a static heap: free is a no-op and realloc copies.
// That is the usual firmware trade-off - no fragmentation, no allocator state
// beyond one offset, and a hard upper bound on memory use.

// heap is 32 KiB of 8-byte words, so every allocation is naturally aligned for
// 64-bit values (unaligned word access can fault on some Cortex-M cores).
__global heap [4096]u64

__global heap_used u32

// __malloc returns an 8-byte aligned block, or nil when the heap is exhausted.
@[unsafe]
fn __malloc(size uint) voidptr {
	words := (u64(size) + 7) / 8
	if u64(heap_used) + words + 1 > u64(heap.len) {
		return unsafe { nil }
	}
	start := int(heap_used)
	heap[start] = u64(size)
	heap_used += u32(words + 1)
	return unsafe { voidptr(&heap[start + 1]) }
}

// __malloc_align over-allocates and aligns the returned pointer upwards; the
// wasted prefix is never reclaimed, which is fine for a bump heap.
@[unsafe]
fn __malloc_align(size uint, alignment uint) voidptr {
	if alignment == 0 || alignment & (alignment - 1) != 0 {
		return unsafe { nil }
	}
	if alignment <= 8 {
		return unsafe { __malloc(size) }
	}
	if size > ~uint(0) - alignment {
		return unsafe { nil }
	}
	raw := unsafe { __malloc(size + alignment) }
	if raw == unsafe { nil } {
		return unsafe { nil }
	}
	aligned := (u64(raw) + u64(alignment) - 1) & ~u64(alignment - 1)
	return voidptr(aligned)
}

// __free is a no-op: a bump heap cannot reclaim blocks.
@[unsafe]
fn __free(ptr voidptr) {}

// __calloc returns zeroed memory.
@[unsafe]
fn __calloc(count uint, size uint) voidptr {
	if size != 0 && count > ~uint(0) / size {
		return unsafe { nil }
	}
	total := count * size
	area := unsafe { __malloc(total) }
	if area != unsafe { nil } {
		mut p := unsafe { &u8(area) }
		for i in 0 .. int(total) {
			unsafe {
				p[i] = 0
			}
		}
	}
	return area
}

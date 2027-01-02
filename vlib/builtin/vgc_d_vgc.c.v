// vgc_d_vgc.c.v - V Garbage Collector: Core types, heap, and allocation
// Translated from Go's runtime GC (golang/go src/runtime/malloc.go, mheap.go, mspan.go, mcache.go, mcentral.go)
// Concurrent tri-color mark-and-sweep garbage collector with size-class allocation.

@[has_globals]
module builtin

#flag -I @VEXEROOT/thirdparty/vgc
// For the C files that are compiled on their own, and do not see the defines of the generated C.
#flag -DV_VGC_NATIVE
#include "vgc_platform.h"

// C interop declarations for platform header
fn C.vgc_get_cache_idx() int
fn C.vgc_set_cache_idx(idx int)
fn C.vgc_atomic_load_u32(ptr &u32) u32
fn C.vgc_atomic_store_u32(ptr &u32, val u32)
fn C.vgc_atomic_load_u64(ptr &u64) u64
fn C.vgc_atomic_store_u64(ptr &u64, val u64)
fn C.vgc_atomic_add_u64(ptr &u64, val u64) u64
fn C.vgc_atomic_sub_u64(ptr &u64, val u64) u64
fn C.vgc_atomic_add_u32(ptr &u32, val u32) u32
fn C.vgc_atomic_cas_u32(ptr &u32, expected &u32, desired u32) bool
fn C.vgc_atomic_exchange_u32(ptr &u32, val u32) u32
fn C.vgc_atomic_fence()
fn C.vgc_counter_load(ptr &u64) u64
fn C.vgc_counter_add(ptr &u64, val u64)
fn C.vgc_counter_add_atomic(ptr &u64, val u64)
fn C.vgc_count_alloc(live &u64, allocated &u64, size u64, n u64)
fn C.vgc_os_alloc(size uint) voidptr
fn C.vgc_os_alloc_heap(size uint) voidptr
fn C.vgc_os_free(ptr voidptr, size uint)
fn C.vgc_os_decommit(ptr voidptr, size uint)
fn C.vgc_os_recommit(ptr voidptr, size uint) int
fn C.vgc_get_sp() voidptr
fn C.vgc_get_stack_bounds(lo &uint, hi &uint) int
fn C.vgc_bitmap_get(bits &u8, idx u32) int
fn C.vgc_bitmap_set(bits &u8, idx u32)
fn C.vgc_bitmap_clear(bits &u8, idx u32)
fn C.vgc_bitmap_test_and_set(bits &u8, idx u32) int
fn C.vgc_bitmap_atomic_test_set(bits &u8, idx u32) int
fn C.vgc_popcount8(x u8) int
fn C.vgc_size_class(size u32) u8
fn C.vgc_get_class_size(cls int) u32
fn C.vgc_get_class_npages(cls int) u32
fn C.vgc_get_class_nobjs(cls int) u32
fn C.vgc_init_size_tables()
fn C.vgc_mutex_lock(lk &u32)
fn C.vgc_mutex_unlock(lk &u32)
fn C.vgc_mutex_trylock(lk &u32) int
fn C.vgc_try_lock_caches(lk &u32) int
fn C.vgc_unlock_caches(lk &u32)
fn C.vgc_prepare_thread(stack_lo &uint, stack_hi &uint) int
fn C.vgc_thread_yield()
fn C.vgc_backoff(round int)
fn C.vgc_now_ns() u64
fn C.vgc_set_thread_exit_hook(f fn (voidptr))
fn C.vgc_watch_thread_exit(idx int)
fn C.vgc_call_with_registers_spilled(f fn (voidptr, voidptr), arg voidptr)
fn C.vgc_wait_with_registers_spilled(f fn (voidptr, voidptr), arg voidptr)
fn C.vgc_start_thread(f fn ()) int
fn C.vgc_num_cpus() int
fn C.vgc_os_reserve(size uint) voidptr
fn C.vgc_set_in_vgc(ptr &u32, val u32)
fn C.vgc_init_threads(on_suspend fn (voidptr), before_fork fn (), after_fork fn (), after_fork_in_child fn ())
fn C.vgc_thread_open() u64
fn C.vgc_thread_close(id u64)
fn C.vgc_suspend_thread(id u64, in_vgc &u32, stack_lo uint, stack_hi uint, sp &uint) int
fn C.vgc_resume_thread(id u64)
fn C.vgc_stop_available() int
fn C.vgc_begin_stop()
fn C.vgc_end_stop()
fn C.vgc_end_collection(cache_lock &u32, phase &u32)
fn C.vgc_scan_thread_registers(id u64, scan fn (voidptr, voidptr, voidptr), arg voidptr)
fn C.vgc_create_pthread(thread voidptr, attr voidptr, start voidptr) i32
fn C.vgc_win_last_error() u32
fn C.vgc_win_set_last_error(code u32)
fn C.vgc_create_win_thread(security voidptr, stack_size voidptr, start voidptr, flags voidptr, id voidptr) voidptr
fn C.vgc_cancel_off() int
fn C.vgc_cancel_restore(state int)

// ============================================================
// Constants (translated from Go's runtime constants)
// ============================================================

const vgc_page_shift = 13
const vgc_page_size = 8192
const vgc_max_small_size = u32(32768) // objects > this are "large"
const vgc_num_classes = 68
const vgc_num_span_classes = 136 // 68 * 2 (scan + noscan variants)
// These MUST stay compile-time integer constants (no `uint()` cast, no division by
// another const). Otherwise V emits them as runtime globals initialized inside
// `_vinit()`, and the allocations that run earlier in `_vinit()` (const strings, etc.)
// see them as 0: arenas get sized to a single page instead of 64MB.
// The number of arenas has no limit: their table grows with the heap.
const vgc_arena_size = 64 * 1024 * 1024 // 64MB per arena (an object larger than that gets its own)
// The arena map finds the arena of an address in constant time, however many arenas there are.
// It cuts the address space into granules of 64 MB, the smallest arena size, so a granule
// overlaps at most two arenas: one that ends in it and one that starts in it. It covers the low
// 2^48 bytes (every user address on x86-64, on arm64 with 48-bit virtual addresses, on macOS and
// on Windows) in two levels: 1024 chunks of 4096 granules. A chunk (64 KB, for 256 GB of
// address space) is allocated when an arena first falls into it. Entries are only added, under
// vgc_heap.lock, and never change after that, so a lookup takes no lock.
const vgc_granule_shift = 26
const vgc_arena_map_l2_bits = 12
const vgc_arena_map_l2_size = 4096
const vgc_arena_map_granules = 4096 * 1024 // 2^22 granules of 2^26 bytes
// The table of the caches is reserved as a whole, and the system backs only the slots that were
// used, so a high limit costs address space (about 20 MB), not memory.
const vgc_max_threads = 16384
const vgc_tiny_size = 16 // tiny allocator threshold (no-pointer objects < 16 bytes)
// A span holds at most 1024 objects (8-byte objects in one page): 128 bytes of bits.
const vgc_bitmap_bytes = 128
const vgc_meta_chunk_size = 256 * 1024 // span metadata is carved out of chunks of this size

// GC phases (translated from Go's _GCoff, _GCmark, _GCmarktermination)
const vgc_phase_off = u32(0)
const vgc_phase_mark = u32(1)
const vgc_phase_mark_term = u32(2)
const vgc_phase_sweep = u32(3)

// ============================================================
// Core types (translated from Go's mspan, mheap, mcache, mcentral)
// ============================================================

// VGC_Span represents a run of contiguous pages containing objects of one size class.
// Translated from Go's runtime.mspan.
struct VGC_Span {
mut:
	base       uint // start address of the span
	npages     u32  // number of pages in this span
	elem_size  u32  // size of each object in bytes
	nelems     u32  // number of elements (objects) in the span
	class_idx  u8   // size class index (0 for large objects)
	noscan     bool // true if objects contain no pointers (noscan variant)
	in_use     bool // true if span is allocated to a size class
	has_ptrmap bool // true if ptrmap is valid (precise scanning available)
	// Pointer bitmap: bit N = word offset N contains a pointer.
	// Covers objects up to 512 bytes (64 words on 64-bit).
	// For larger objects, falls back to conservative scanning.
	ptrmap u64
	// Number of pointer words in the object (for precise scanning)
	ptr_words u8
	// Allocation bitmaps (translated from Go's allocBits/gcmarkBits)
	alloc_bits  &u8 = unsafe { nil } // 1 = allocated
	mark_bits   &u8 = unsafe { nil } // 1 = marked (used during GC)
	alloc_count u32 // number of currently allocated objects
	free_index  u32 // hint: scan from here for free slot
	// Sweep generation (translated from Go's sweepgen)
	sweep_gen u32
	// Cache index + 1 of the thread that allocates from the span, or that is setting it up;
	// 0 when no thread does. Only that thread changes the span's alloc bits, and the sweep
	// skips the span.
	cached_by int
	// Linked list pointers for central free lists. In vgc_greentea mode,
	// `next` doubles as the span work-queue link while `queued` is set.
	next &VGC_Span = unsafe { nil }
	prev &VGC_Span = unsafe { nil }
	// GreenTea span-queue state (only used behind -d vgc_greentea):
	// mark_bits is the "seen" bitmap. A second bitmap holds the "scanned"
	// bits, so pending objects are seen & ~scanned; we need no third bitmap.
	// The span is on the FIFO work queue at most once at a time (queued
	// flag), so pointers found while it waits accumulate into a single
	// locality-friendly pass. `hit` means two objects were seen while the
	// span was queued; without it the representative is scanned directly.
	scanned_bits &u8 = unsafe { nil }
	queued       bool
	hit          bool
	rep_addr     uint // representative object address when the span was enqueued
	// Storage for alloc/mark (first 256 bytes) and scanned (last 128 bytes)
	// in greentea mode. Kept unconditional so the struct layout is simple for C.
	bits [384]u8
}

// VGC_Cache is a per-thread allocation cache.
// Translated from Go's runtime.mcache - eliminates lock contention on hot path.
// Each cache starts a cache line of its own (128 bytes on Apple's arm64 cores, two lines on
// x86-64): its owner writes it on every allocation, and with caches packed next to each other
// threads slowed each other down through the lines they shared, by up to a quarter of their
// cycles with 8 threads, depending on where VGC_Heap happened to put the array.
@[aligned: 128]
struct VGC_Cache {
mut:
	alloc [136]&VGC_Span // one span per span class (68 scan + 68 noscan)
	// Tiny allocator for objects < 16 bytes without pointers
	// Translated from Go's mcache.tiny
	tiny        uint
	tiny_offset uint
	tiny_allocs uint
	// What the threads that had this slot allocated: the bytes of the objects that they allocated
	// minus the ones that they freed, and the bytes that they asked for. The slot's thread adds to
	// them with C.vgc_count_alloc and C.vgc_counter_add, macros without a lock, an atomic
	// read-modify-write or a call; other threads read them at any time (see vgc_heap_live). They
	// outlive the thread: the next thread that gets the slot continues them.
	live_bytes  u64
	alloc_bytes u64
	// Thread info
	registered   bool
	stack_base   uint    // fixed stack boundary for this thread
	stack_lo     uint    // lowest stack address (for root scanning)
	stack_hi     uint    // highest stack address
	stack_marker uint    // physical or ASan fake address of the saved registers
	fake_stack   voidptr // ASan's handle for this live thread, nil in ordinary builds
	// The far end of the stack from stack_base, 0 when it is not known
	stack_end uint
	// What the system stops the thread by: its id on Linux, its pthread_t on the BSDs, its Mach
	// port on macOS and a handle on Windows (see C.vgc_thread_open)
	thread_id  u64
	stop_epoch u32 // atomic: the gc_stop_epoch of the last collection that this thread stopped for
	// Above 0 while the thread is inside vgc, where it may hold a lock and must not be stopped
	// from outside; it counts the nested calls. The thread writes it (see vgc_enter and vgc_leave),
	// and reads it in its own signal handler; the collector reads it once it has suspended the
	// thread.
	in_vgc u32
	// The collector suspended the thread, and has to resume it (macOS and Windows)
	suspended bool
}

// VGC_RootBlock is the header of a block from vgc_root_alloc. Its size, 32 bytes on a 64-bit
// target, keeps the alignment that calloc gave the block.
struct VGC_RootBlock {
mut:
	prev &VGC_RootBlock = unsafe { nil }
	next &VGC_RootBlock = unsafe { nil }
	size uint
	pad  uint
}

// VGC_Central is a central free list for one span class.
// Translated from Go's runtime.mcentral.
struct VGC_Central {
mut:
	lock    u32 // spinlock
	partial &VGC_Span = unsafe { nil } // spans with free objects (swept)
	full    &VGC_Span = unsafe { nil } // spans with no free objects
}

// VGC_Arena tracks a chunk of memory obtained from the OS.
// Translated from Go's heapArena concept.
struct VGC_Arena {
mut:
	base uint
	size uint
	used uint
	// Map from page index to span (for finding which span owns an address): one entry for each
	// of the size / vgc_page_size pages, stored right after the arena.
	page_span &&VGC_Span = unsafe { nil }
}

// VGC_Granule holds the (at most two) arenas that overlap a granule of the arena map.
struct VGC_Granule {
mut:
	arena [2]&VGC_Arena
}

// VGC_WorkBuf is a work buffer for the mark phase.
// Translated from Go's runtime.workbuf.
struct VGC_WorkBuf {
mut:
	nobj int
	obj  [256]uint // pointers to mark
	next &VGC_WorkBuf = unsafe { nil }
}

// VGC_Heap is the global heap.
// Translated from Go's runtime.mheap.
struct VGC_Heap {
mut:
	lock u32 // spinlock
	// Arenas (memory from OS), in a table of arenas_cap entries that doubles when it is full.
	// Only code that holds `lock` reads the table: the old one is freed when it grows.
	arenas     &&VGC_Arena = unsafe { nil }
	narenas    int
	arenas_cap int
	// Arenas before this index have no room left for a span.
	arena_open int
	// The arena map (see vgc_arena_map_granules), and whether an arena is missing from it.
	arena_map         [1024]&VGC_Granule
	arena_map_partial bool
	// Central free lists (one per span class)
	central [136]VGC_Central
	// Large object spans
	large_alloc &VGC_Span = unsafe { nil }
	// The rest of the current chunk for span metadata, and the bytes of all chunks
	meta_next  uint
	meta_left  uint
	meta_bytes u64
	// Free spans (completely empty, reusable by page count)
	free_spans_lock u32
	free_spans      [32]&VGC_Span // free spans indexed by npages (1..31, 0=unused)
	// Free large spans (npages >= 32): single list, matched by exact page count.
	// Shares free_spans_lock. Without this, large objects are never reclaimed,
	// leaking both physical memory and arena address space.
	free_large &VGC_Span = unsafe { nil }
	// Per-thread caches: a table of vgc_max_threads slots, of which the first ncaches were used
	caches     &VGC_Cache = unsafe { nil }
	ncaches    int
	cache_lock u32
	// GC state
	gc_phase   u32 // atomic: current GC phase
	gc_enabled u32 // atomic: 1 = GC enabled
	sweep_gen  u32 // current sweep generation
	wb_enabled u32 // atomic: write barrier enabled
	// GC metrics (translated from Go's gcController). The live heap and the bytes allocated are
	// counted per cache slot (VGC_Cache.live_bytes and alloc_bytes), see vgc_heap_live and
	// vgc_total_alloc.
	heap_marked u64 // atomic: bytes marked in last cycle
	live_at_gc  u64 // atomic: the sum of the slots' live_bytes when the last collection ended
	next_gc     u64 // trigger next GC at this heap size
	alloc_at_gc u64 // atomic: vgc_total_alloc() when the last collection ended
	gc_cycle    u64 // number of completed GC cycles
	// Heap memory (see vgc_heap_usage), all atomic: the size of all arenas, the part of them
	// that spans were carved from, and the pages of free spans that went back to the OS.
	arena_bytes    u64
	arena_used     u64
	unmapped_bytes u64
	// GC work queues
	work_full  &VGC_WorkBuf = unsafe { nil }
	work_empty &VGC_WorkBuf = unsafe { nil }
	work_lock  u32
	// GreenTea span work queue (only used behind -d vgc_greentea).
	// The work_full/work_empty object queues above stay for the default
	// object-centric path and as the fallback when the span bitmap is
	// unavailable (large objects).
	spanq_head &VGC_Span = unsafe { nil }
	spanq_tail &VGC_Span = unsafe { nil }
	spanq_len  u64
	// GreenTea counters: density measured at dequeue.
	gc_span_enqueues    u64
	gc_span_dequeues    u64
	gc_multi_obj_spans  u64
	gc_single_obj_spans u64
	// GC worker coordination
	gc_workers_done u32 // atomic
	gc_nworkers     int
	gc_mark_done    u32 // atomic: main drained its queue; workers may exit when empty
	gc_stop_flag    u32 // atomic: tells threads to stop for GC
	gc_stop_epoch   u32 // atomic: numbers the stop-the-world requests, skipping 0
	gc_waiting      u32 // atomic: the threads in vgc_safepoint_wait
	gc_skipped      u64 // collections given up, because a thread did not stop
	gc_workers_up   u32 // atomic: mark workers that run and wait for gc_worker_go
	gc_worker_go    u32 // atomic: 0 = wait, 1 = mark, 2 = quit
	// Blocks outside the heap that the collector scans (see vgc_root_alloc)
	roots     &VGC_RootBlock = unsafe { nil }
	root_lock u32
	// The writable segments of the executable. They are looked up once at the start: that takes
	// the loader's lock, which a stopped thread could hold.
	data_lo [16]uint
	data_hi [16]uint
	ndata   int
	// Sweep state
	sweep_done u32 // atomic
	// GreenTea baseline metrics (P0): object-queue density proxy.
	// Counted with vgc_counter_add_atomic, read with vgc_counter_load. The
	// default object-queue marker only counts with -d vgc_mark_stats.
	gc_work_puts     u64  // objects enqueued for scanning
	gc_work_gets     u64  // objects dequeued for scanning
	gc_spans_visited u64  // dequeued objects whose span was scanable
	gc_objs_scanned  u64  // objects actually scanned (precise or conservative)
	gc_percent       int  // allowed growth as a percentage of the live heap
	gc_min_heap      u64  // minimum collection threshold in bytes
	gc_floor         u64  // current minimum collection threshold; adapts while unpinned
	gc_floor_pinned  bool // true when VGC_MIN_HEAP or gc_set_min_heap pins the floor
	// 0 before vgc_init, 1 while it sets up the heap, 2 after. Atomic.
	init_state u32
}

// Global heap instance.
// @[cinit] forces the initializer into C static (load-time) initialization instead
// of `_vinit()`. Without it, `_vinit()` runs *after* `vgc_init()` (see cmain.v) and
// re-assigns `vgc_heap = VGC_Heap{}`, wiping out `gc_enabled`/`next_gc` and every span
// allocated during const initialization. The result is that the GC stays disabled and
// the heap grows without bound.

@[cinit]
__global vgc_heap = VGC_Heap{}

// Fast bounds check for pointer validation. Also @[cinit]: otherwise `_vinit()` resets
// these to 0 after the first arena has already been mapped during const init.

@[cinit]
__global vgc_arena_lo = uint(0)

@[cinit]
__global vgc_arena_hi = uint(0)

// ============================================================
// Initialization
// ============================================================

// vgc_floor_min is the smallest effective collection threshold. While VGC_MIN_HEAP is
// unset, the effective floor starts here and adapts between it and the default minimum
// threshold, following the live heap (see vgc_adapt_floor).
const vgc_floor_min = u64(4 * 1024 * 1024)

// vgc_init configures the collector at startup and registers the main thread.
@[markused]
pub fn vgc_init() {
	C.vgc_init_size_tables()
	mut expected := u32(0)
	if !C.vgc_atomic_cas_u32(&vgc_heap.init_state, &expected, 1) {
		// The heap is set up already, or another thread is setting it up: this copy of vgc is in a
		// library, and the loader gave it the heap of the program that loads it (see VGC_STATE in
		// vgc_platform.h), or a C constructor allocated or started a thread before main.
		mut round := 0
		for C.vgc_atomic_load_u32(&vgc_heap.init_state) != 2 {
			round++
			C.vgc_backoff(round)
		}
		vgc_leave(vgc_enter())
		return
	}
	vgc_heap.gc_enabled = 1
	percent := vgc_parse_u64(C.getenv(c'VGC_PERCENT')) or { u64(100) }
	vgc_heap.gc_percent = if percent <= u64(max_i32) { int(percent) } else { 100 }
	if min_heap := vgc_parse_u64(C.getenv(c'VGC_MIN_HEAP')) {
		// A set VGC_MIN_HEAP pins the effective floor to it, as documented.
		vgc_heap.gc_min_heap = min_heap
		vgc_heap.gc_floor = min_heap
		vgc_heap.gc_floor_pinned = true
	} else {
		vgc_heap.gc_min_heap = u64(256 * 1024 * 1024)
		vgc_heap.gc_floor = vgc_floor_min
	}
	vgc_heap.next_gc = vgc_heap.gc_floor
	vgc_heap.gc_phase = vgc_phase_off
	vgc_heap.caches = unsafe { &VGC_Cache(C.vgc_os_reserve(uint(vgc_max_threads) * sizeof(VGC_Cache))) }
	if vgc_heap.caches == unsafe { nil } {
		C.fputs(c'vgc: no memory for the thread table\n', C.stderr)
		C.abort()
	}
	vgc_heap.ndata = C.vgc_data_ranges(&vgc_heap.data_lo[0], &vgc_heap.data_hi[0], 16)
	C.vgc_set_thread_exit_hook(vgc_on_thread_exit)
	C.vgc_init_threads(vgc_on_suspend_signal, vgc_before_fork, vgc_after_fork, vgc_after_fork_in_child)
	C.vgc_atomic_store_u32(&vgc_heap.init_state, 2)
	// Register the main thread
	vgc_leave(vgc_enter())
}

// vgc_parse_u64 reads an unsigned decimal environment value without allocating at GC startup.
fn vgc_parse_u64(raw &char) ?u64 {
	if raw == unsafe { nil } {
		return none
	}
	mut value := u64(0)
	for i := 0; ; i++ {
		// getenv returns a NUL-terminated string, valid until the environment changes.
		c := unsafe { u8(raw[i]) }
		if c == 0 {
			if i == 0 {
				return none
			}
			return value
		}
		if c < `0` || c > `9` {
			return none
		}
		d := u64(c - `0`)
		if value > (max_u64 - d) / 10 {
			return none
		}
		value = value * 10 + d
	}
}

// ============================================================
// Thread registration (for root scanning)
// ============================================================

// vgc_register_thread gives the calling thread a cache slot and returns its index. The thread is
// inside vgc then (in_vgc is 1): the caller ends that with vgc_leave. The slot is complete before
// it is marked as registered, because a collection can start as soon as cache_lock is free.
fn vgc_register_thread() int {
	if C.vgc_atomic_load_u32(&vgc_heap.init_state) != 2 {
		// A C constructor allocates or starts a thread before main has called vgc_init. Nothing in
		// vgc_init allocates, so this does not come back here while the heap is set up.
		vgc_init()
		return vgc_enter()
	}
	sp := uint(C.vgc_get_sp())
	mut stack_lo := uint(0)
	mut stack_hi := uint(0)
	mut stack_end := uint(0)
	mut stack_base := if sp > uint(8) * 1024 * 1024 {
		sp - uint(8) * 1024 * 1024
	} else {
		uint(0)
	}
	// The system can allocate memory for the thread-local values when a thread sets them for the first
	// time. That has to happen before the thread has a slot: the collector then waits for the thread,
	// and a stopped thread could hold the lock of the C heap.
	if C.vgc_prepare_thread(&stack_lo, &stack_hi) != 0 && stack_lo < stack_hi {
		dist_lo := if sp >= stack_lo { sp - stack_lo } else { stack_lo - sp }
		dist_hi := if stack_hi >= sp { stack_hi - sp } else { sp - stack_hi }
		stack_base = if dist_hi <= dist_lo { stack_hi } else { stack_lo }
		stack_end = if dist_hi <= dist_lo { stack_lo } else { stack_hi }
	}
	thread_id := C.vgc_thread_open()

	// A registered thread can have lost its index. While a thread exits, the system clears the index
	// before it tells vgc. And macOS sets up the index at its first use: when a signal handler
	// interrupts that and registers the thread, the index that it stored is gone. With a second slot,
	// the collector would stop its own thread. This needs no lock, because no other thread gives the slot
	// of a living thread to another one, and must not wait for one: a collection that waits for this
	// thread holds cache_lock.
	lost := vgc_find_slot(thread_id)
	if lost >= 0 {
		C.vgc_set_cache_idx(lost)
		C.vgc_thread_close(thread_id)
		// vgc_prepare_thread has reset that.
		C.vgc_watch_thread_exit(lost)
		return vgc_enter()
	}
	mut round := 0
	for C.vgc_try_lock_caches(&vgc_heap.cache_lock) == 0 {
		round++
		C.vgc_backoff(round)
	}
	if C.vgc_get_cache_idx() >= 0 {
		// A signal handler that allocated has registered the thread. With a second slot, the collector
		// would wait for a thread that never stops.
		C.vgc_unlock_caches(&vgc_heap.cache_lock)
		C.vgc_thread_close(thread_id)
		return vgc_enter()
	}
	// Reuse the slot of a thread that has exited.
	mut idx := 0
	for idx < vgc_heap.ncaches && unsafe { vgc_heap.caches[idx].registered } {
		idx++
	}
	// The slots are only reserved: on Windows, the system backs a slot once it is asked to.
	if idx >= vgc_max_threads
		|| C.vgc_os_recommit(unsafe { &vgc_heap.caches[idx] }, sizeof(VGC_Cache)) == 0 {
		C.vgc_unlock_caches(&vgc_heap.cache_lock)
		// Without a cache slot the allocator would index caches[-1].
		C.fputs(c'vgc: no cache slot for another thread (at most 16384 at the same time)\n', C.stderr)
		C.abort()
	}
	vgc_reset_cache(idx)
	unsafe {
		vgc_heap.caches[idx].stack_base = stack_base
		vgc_heap.caches[idx].stack_end = stack_end
		vgc_heap.caches[idx].thread_id = thread_id
		vgc_heap.caches[idx].in_vgc = 1
	}
	vgc_refresh_stack_range_for_sp(idx, sp)
	unsafe {
		vgc_heap.caches[idx].registered = true
	}
	if idx == vgc_heap.ncaches {
		vgc_heap.ncaches = idx + 1
	}
	C.vgc_set_cache_idx(idx)
	C.vgc_unlock_caches(&vgc_heap.cache_lock)
	C.vgc_watch_thread_exit(idx)
	return idx
}

// vgc_find_slot returns the slot of the thread that the system knows as thread_id, or -1.
fn vgc_find_slot(thread_id u64) int {
	// 0 is a free slot, or a thread for which Windows gave no handle.
	if thread_id != 0 {
		for i in 0 .. vgc_heap.ncaches {
			if unsafe { vgc_heap.caches[i].thread_id } == thread_id {
				return i
			}
		}
	}
	return -1
}

// vgc_on_thread_exit runs when a registered thread exits, with its cache index + 1.
fn vgc_on_thread_exit(value voidptr) {
	vgc_unregister_thread(int(int(value)) - 1)
}

// vgc_unregister_thread frees the slot of an exiting thread, so that the collector no longer
// scans its stack, which the system is about to unmap.
fn vgc_unregister_thread(idx int) {
	if idx < 0 || idx >= vgc_max_threads {
		return
	}
	C.vgc_set_in_vgc(&vgc_heap.caches[idx].in_vgc, 1)
	vgc_lock_caches(idx)
	// The thread has no slot from here on. A late stop signal must not find the index: the slot
	// can belong to another thread as soon as the lock is free.
	C.vgc_set_cache_idx(-1)
	$if !windows {
		// A signal handler that registered the thread again has set that, and the system would call
		// vgc_on_thread_exit a second time.
		C.vgc_watch_thread_exit(-1)
	}
	vgc_release_slot(idx)
	// Not vgc_unlock_caches: the thread takes no signals any more. While the C library cleans up
	// after the thread, it holds the lock of its heap, and a signal handler that registers the thread
	// again would wait for that.
	C.vgc_mutex_unlock(&vgc_heap.cache_lock)
}

// vgc_lock_caches takes cache_lock for the registered thread with cache index idx. A running
// collection holds the lock while it scans the stacks, and waits for this thread to stop.
fn vgc_lock_caches(idx int) {
	mut round := 0
	for C.vgc_try_lock_caches(&vgc_heap.cache_lock) == 0 {
		if C.vgc_atomic_load_u32(&vgc_heap.gc_stop_flag) != 0 {
			vgc_safepoint_at(idx)
			round = 0
		} else {
			round++
			C.vgc_backoff(round)
		}
	}
}

// vgc_release_slot frees the slot idx of a thread that exits, or that is gone. The spans that the
// thread had cached stay in use until a sweep finds them empty, like the spans that a thread
// filled. The caller holds cache_lock.
fn vgc_release_slot(idx int) {
	for span_class in 0 .. vgc_num_span_classes {
		span := unsafe { vgc_heap.caches[idx].alloc[span_class] }
		if span != unsafe { nil } {
			unsafe {
				span.cached_by = 0
			}
		}
	}
	C.vgc_thread_close(unsafe { vgc_heap.caches[idx].thread_id })
	vgc_reset_cache(idx)
}

// vgc_reset_cache empties the cache in slot idx, for a thread that gets the slot or gives it up,
// but keeps its counters, which other threads read at any time. The caller holds cache_lock.
fn vgc_reset_cache(idx int) {
	mut cache := unsafe { &vgc_heap.caches[idx] }
	unsafe { C.memset(&cache.alloc[0], 0, sizeof(cache.alloc)) }
	cache.tiny = 0
	cache.tiny_offset = 0
	cache.tiny_allocs = 0
	cache.registered = false
	cache.stack_base = 0
	cache.stack_lo = 0
	cache.stack_hi = 0
	cache.stack_marker = 0
	cache.fake_stack = unsafe { nil }
	cache.stack_end = 0
	cache.thread_id = 0
	cache.stop_epoch = 0
	cache.in_vgc = 0
	cache.suspended = false
}

// vgc_live_sum returns the sum of the live_bytes counters of all cache slots.
fn vgc_live_sum() u64 {
	mut sum := u64(0)
	for i in 0 .. vgc_heap.ncaches {
		sum += C.vgc_counter_load(unsafe { &vgc_heap.caches[i].live_bytes })
	}
	return sum
}

// vgc_heap_live returns the bytes of the heap objects that the last collection found live, plus
// the ones allocated since then, minus the ones freed since then. It adds up the threads'
// counters, so a thread that allocates touches no memory that other threads write.
fn vgc_heap_live() u64 {
	// The counters only wrap around: the difference is right, and it can be negative when
	// more was freed than allocated since the collection.
	since_gc := i64(vgc_live_sum() - C.vgc_atomic_load_u64(&vgc_heap.live_at_gc))
	live := i64(C.vgc_atomic_load_u64(&vgc_heap.heap_marked)) + since_gc
	return if live > 0 { u64(live) } else { u64(0) }
}

// vgc_total_alloc returns the bytes allocated since the program started.
fn vgc_total_alloc() u64 {
	mut sum := u64(0)
	for i in 0 .. vgc_heap.ncaches {
		sum += C.vgc_counter_load(unsafe { &vgc_heap.caches[i].alloc_bytes })
	}
	return sum
}

// vgc_enter starts an operation of vgc: it registers the thread, and keeps the collector from
// stopping it from outside. A collection that wants to start waits until the operation ends, so
// the thread can use its cache and the spans. Returns the thread's cache index. vgc_leave has to
// follow on every path. Calls can nest.
@[inline]
fn vgc_enter() int {
	idx := C.vgc_get_cache_idx()
	if idx < 0 {
		return vgc_register_thread()
	}
	cache := unsafe { &vgc_heap.caches[idx] }
	C.vgc_set_in_vgc(&cache.in_vgc, cache.in_vgc + 1)
	return idx
}

// vgc_leave ends the operation that vgc_enter started. A collection that found the thread inside
// vgc let it run on: the thread stops here instead. The order matters: with in_vgc cleared first,
// a stop request that comes before the check is seen here, and one that comes after it stops the
// thread from outside.
@[inline]
fn vgc_leave(idx int) {
	cache := unsafe { &vgc_heap.caches[idx] }
	depth := cache.in_vgc - 1
	C.vgc_set_in_vgc(&cache.in_vgc, depth)
	if depth == 0 && C.vgc_atomic_load_u32(&vgc_heap.gc_stop_flag) != 0 {
		vgc_safepoint_at(idx)
	}
}

// vgc_refresh_stack_range_for_sp records the live part of the calling thread's stack.
fn vgc_refresh_stack_range_for_sp(cache_idx int, sp uint) {
	if cache_idx < 0 || cache_idx >= vgc_max_threads {
		return
	}
	unsafe {
		vgc_heap.caches[cache_idx].fake_stack = C.vgc_current_fake_stack()
	}
	vgc_set_stack_range(cache_idx, sp)
}

// vgc_set_stack_range records the live part of the stack of the thread with cache index
// cache_idx, from its stack pointer sp to the base of the stack.
fn vgc_set_stack_range(cache_idx int, sp uint) {
	stack_base := unsafe { vgc_heap.caches[cache_idx].stack_base }
	physical_sp := C.vgc_real_stack_address(vgc_heap.caches[cache_idx].fake_stack, sp)
	unsafe {
		vgc_heap.caches[cache_idx].stack_marker = sp
	}
	if stack_base <= physical_sp {
		unsafe {
			vgc_heap.caches[cache_idx].stack_lo = stack_base
			vgc_heap.caches[cache_idx].stack_hi = physical_sp
		}
	} else {
		unsafe {
			vgc_heap.caches[cache_idx].stack_lo = physical_sp
			vgc_heap.caches[cache_idx].stack_hi = stack_base
		}
	}
}

// ============================================================
// Starting threads
// The compiler sends the pthread_create and CreateThread calls of a program here (see
// thread_allocation_helpers in vlib/v/gen/c/cleanc.v), so that a thread is registered before it
// runs any of the program's code. A thread that vgc does not start, like one of a C library, is
// registered by its first allocation.
// ============================================================

// vgc_root_alloc returns a zeroed block of `size` bytes from the C heap that the collector scans
// until vgc_root_free. It is for pointers that have to stay reachable while no stack holds them:
// the arguments of a thread that did not start yet, and the result of one that ended. Returns nil
// without memory. The size is passed as a voidptr, because the compiler declares this function
// before the integer types of V.
@[markused]
fn vgc_root_alloc(size voidptr) voidptr {
	mut block := unsafe { &VGC_RootBlock(C.calloc(1, sizeof(VGC_RootBlock) + uint(size))) }
	if block == unsafe { nil } {
		return unsafe { nil }
	}
	block.size = uint(size)
	idx := vgc_enter()
	C.vgc_mutex_lock(&vgc_heap.root_lock)
	block.next = vgc_heap.roots
	if vgc_heap.roots != unsafe { nil } {
		vgc_heap.roots.prev = block
	}
	vgc_heap.roots = block
	C.vgc_mutex_unlock(&vgc_heap.root_lock)
	vgc_leave(idx)
	return unsafe { voidptr(uint(block) + sizeof(VGC_RootBlock)) }
}

// vgc_root_free frees a block from vgc_root_alloc.
@[markused]
fn vgc_root_free(ptr voidptr) {
	if ptr == unsafe { nil } {
		return
	}
	mut block := unsafe { &VGC_RootBlock(uint(ptr) - sizeof(VGC_RootBlock)) }
	idx := vgc_enter()
	C.vgc_mutex_lock(&vgc_heap.root_lock)
	if block.prev != unsafe { nil } {
		block.prev.next = block.next
	} else {
		vgc_heap.roots = block.next
	}
	if block.next != unsafe { nil } {
		block.next.prev = block.prev
	}
	C.vgc_mutex_unlock(&vgc_heap.root_lock)
	vgc_leave(idx)
	unsafe { C.free(block) }
}

// vgc_new_thread_start returns a root block with the function and the argument of a new thread.
fn vgc_new_thread_start(start voidptr, arg voidptr) voidptr {
	mut words := unsafe { &voidptr(vgc_root_alloc(voidptr(2 * sizeof(voidptr)))) }
	if words != unsafe { nil } {
		unsafe {
			words[0] = start
			words[1] = arg
		}
	}
	return words
}

// vgc_thread_started runs first in a new thread. It registers the thread, moves its function and
// its argument from the root block to the variables `start` and `arg` on the thread's stack, and
// frees the block. The argument is reachable all the time.
@[markused]
fn vgc_thread_started(block voidptr, start &voidptr, arg &voidptr) {
	idx := vgc_enter()
	words := unsafe { &voidptr(block) }
	unsafe {
		*start = words[0]
		*arg = words[1]
	}
	vgc_leave(idx)
	vgc_root_free(block)
}

$if windows {
	// vgc_create_thread is CreateThread for a program with vgc. All parameters are voidptr,
	// because the compiler declares this function before the types of windows.h.
	@[markused]
	fn vgc_create_thread(security voidptr, stack_size voidptr, start voidptr, arg voidptr, flags voidptr, id voidptr) voidptr {
		block := vgc_new_thread_start(start, arg)
		if block == unsafe { nil } {
			// calloc does not set the error that the caller asks for.
			C.vgc_win_set_last_error(8) // ERROR_NOT_ENOUGH_MEMORY
			return unsafe { nil }
		}
		handle := C.vgc_create_win_thread(security, stack_size, block, flags, id)
		if handle == unsafe { nil } {
			code := C.vgc_win_last_error()
			vgc_root_free(block)
			C.vgc_win_set_last_error(code)
		}
		return handle
	}
} $else {
	// vgc_pthread_create is pthread_create for a program with vgc.
	@[markused]
	fn vgc_pthread_create(thread voidptr, attr voidptr, start voidptr, arg voidptr) i32 {
		block := vgc_new_thread_start(start, arg)
		if block == unsafe { nil } {
			return i32(C.EAGAIN)
		}
		rc := C.vgc_create_pthread(thread, attr, block)
		if rc != 0 {
			vgc_root_free(block)
		}
		return rc
	}
}

// ============================================================
// fork
// The child of a fork has only the thread that forked. The other threads' slots are freed there,
// and vgc's locks are held across the fork, so that the child gets the heap in a consistent state.
// A thread can also fork inside vgc: a panic or a crash there starts a program that prints the
// backtrace. It can hold one of the locks itself, so none of them is taken then.
// ============================================================

// vgc_forks_inside reports, between vgc_before_fork and vgc_after_fork, whether the thread was
// inside vgc already when it called fork.
fn vgc_forks_inside(idx int) bool {
	return unsafe { vgc_heap.caches[idx].in_vgc } > 1
}

fn vgc_before_fork() {
	idx := vgc_enter()
	if vgc_forks_inside(idx) {
		return
	}
	vgc_lock_caches(idx)
	// In the order in which the sweep takes them.
	C.vgc_mutex_lock(&vgc_heap.lock)
	for span_class in 0 .. vgc_num_span_classes {
		C.vgc_mutex_lock(unsafe { &vgc_heap.central[span_class].lock })
	}
	C.vgc_mutex_lock(&vgc_heap.free_spans_lock)
	C.vgc_mutex_lock(&vgc_heap.root_lock)
}

fn vgc_after_fork() {
	idx := C.vgc_get_cache_idx()
	if vgc_forks_inside(idx) {
		vgc_leave(idx)
		return
	}
	C.vgc_mutex_unlock(&vgc_heap.root_lock)
	C.vgc_mutex_unlock(&vgc_heap.free_spans_lock)
	for span_class in 0 .. vgc_num_span_classes {
		C.vgc_mutex_unlock(unsafe { &vgc_heap.central[span_class].lock })
	}
	C.vgc_mutex_unlock(&vgc_heap.lock)
	C.vgc_unlock_caches(&vgc_heap.cache_lock)
	vgc_leave(idx)
}

fn vgc_after_fork_in_child() {
	idx := C.vgc_get_cache_idx()
	for i in 0 .. vgc_heap.ncaches {
		if i != idx && unsafe { vgc_heap.caches[i].registered } {
			// The ids of the parent's threads mean nothing here.
			unsafe {
				vgc_heap.caches[i].thread_id = 0
			}
			vgc_release_slot(i)
		}
	}
	unsafe {
		vgc_heap.caches[idx].thread_id = C.vgc_thread_open()
	}
	// The thread that won the race for a collection waits for cache_lock, and is not here.
	C.vgc_atomic_store_u32(&vgc_heap.gc_phase, vgc_phase_off)
	// A thread of the parent that was just looking at the flag is counted, and is not here either.
	C.vgc_atomic_store_u32(&vgc_heap.gc_waiting, 0)
	vgc_after_fork()
}

// ============================================================
// Span management (translated from Go's mspan operations)
// ============================================================

// Try to get a recycled span from the free list
fn vgc_get_free_span(npages u32, owner int) &VGC_Span {
	mut span := vgc_take_free_span(npages, owner)
	if span == unsafe { nil } {
		return span
	}
	// The pages of a free span were given back to the OS; Windows faults on them until they
	// are committed again.
	if C.vgc_os_recommit(voidptr(span.base), uint(npages) * vgc_page_size) == 0 {
		vgc_push_free_span(mut span)
		return unsafe { nil }
	}
	C.vgc_atomic_sub_u64(&vgc_heap.unmapped_bytes, u64(npages) * vgc_page_size)
	return span
}

fn vgc_take_free_span(npages u32, owner int) &VGC_Span {
	if npages == 0 {
		return unsafe { nil }
	}
	// Large spans: walk the dedicated list looking for an exact page-count match.
	if npages >= 32 {
		C.vgc_mutex_lock(&vgc_heap.free_spans_lock)
		mut prev := unsafe { &VGC_Span(nil) }
		mut span := vgc_heap.free_large
		for span != unsafe { nil } {
			if span.npages == npages {
				unsafe {
					if prev != nil {
						prev.next = span.next
					} else {
						vgc_heap.free_large = span.next
					}
					span.next = nil
					span.prev = nil
					span.in_use = true
					span.cached_by = owner
				}
				C.vgc_mutex_unlock(&vgc_heap.free_spans_lock)
				return span
			}
			prev = span
			span = span.next
		}
		C.vgc_mutex_unlock(&vgc_heap.free_spans_lock)
		return unsafe { nil }
	}
	C.vgc_mutex_lock(&vgc_heap.free_spans_lock)
	span := vgc_heap.free_spans[npages]
	if span != unsafe { nil } {
		unsafe {
			vgc_heap.free_spans[npages] = span.next
			span.next = nil
			span.prev = nil
			span.in_use = true
			span.cached_by = owner
		}
		C.vgc_mutex_unlock(&vgc_heap.free_spans_lock)
		return span
	}
	C.vgc_mutex_unlock(&vgc_heap.free_spans_lock)
	return unsafe { nil }
}

// Return a fully-empty span to the free list for reuse
fn vgc_put_free_span(mut span VGC_Span) {
	npages := span.npages
	if npages == 0 {
		return
	}
	span.alloc_bits = unsafe { nil }
	span.mark_bits = unsafe { nil }
	span.in_use = false
	span.class_idx = 0
	span.elem_size = 0
	span.nelems = 0
	span.alloc_count = 0
	span.free_index = 0
	span.noscan = false
	span.has_ptrmap = false
	span.ptrmap = 0
	span.ptr_words = 0
	// A recycled span must not inherit span-queue state from an aborted cycle.
	span.queued = false
	span.hit = false
	span.rep_addr = 0
	// Decommit pages to return physical memory to OS
	page_bytes := uint(npages) * vgc_page_size
	C.vgc_os_decommit(voidptr(span.base), page_bytes)
	C.vgc_atomic_add_u64(&vgc_heap.unmapped_bytes, u64(page_bytes))
	vgc_push_free_span(mut span)
}

// vgc_push_free_span puts an empty span, whose pages are decommitted, on its free list.
fn vgc_push_free_span(mut span VGC_Span) {
	npages := span.npages
	span.in_use = false
	span.cached_by = 0
	C.vgc_mutex_lock(&vgc_heap.free_spans_lock)
	if npages >= 32 {
		// Large span: keep on the dedicated list, matched by exact page count.
		unsafe {
			span.next = vgc_heap.free_large
			vgc_heap.free_large = span
		}
	} else {
		unsafe {
			span.next = vgc_heap.free_spans[npages]
			vgc_heap.free_spans[npages] = span
		}
	}
	C.vgc_mutex_unlock(&vgc_heap.free_spans_lock)
}

// Allocate a new span with the given number of pages. `owner` is the cache index + 1 of the
// thread that sets it up: the sweep leaves the span alone until that thread is done with it.
fn vgc_span_alloc(npages u32, owner int) &VGC_Span {
	// First try to reuse a free span
	recycled := vgc_get_free_span(npages, owner)
	if recycled != unsafe { nil } {
		return recycled
	}

	nbytes := uint(npages) * vgc_page_size

	C.vgc_mutex_lock(&vgc_heap.lock)
	// Try to find space in existing arenas
	mut base := uint(0)
	mut arena := unsafe { &VGC_Arena(nil) }
	for i in vgc_heap.arena_open .. vgc_heap.narenas {
		mut a := unsafe { vgc_heap.arenas[i] }
		if a.used + nbytes <= a.size {
			base = a.base + a.used
			a.used += nbytes
			arena = a
			C.vgc_atomic_add_u64(&vgc_heap.arena_used, u64(nbytes))
			break
		}
	}
	for vgc_heap.arena_open < vgc_heap.narenas {
		open := unsafe { vgc_heap.arenas[vgc_heap.arena_open] }
		if open.used < open.size {
			break
		}
		vgc_heap.arena_open++
	}
	// Allocate new arena if needed
	if base == 0 {
		arena = vgc_new_arena(nbytes)
		if arena == unsafe { nil } {
			C.vgc_mutex_unlock(&vgc_heap.lock)
			return unsafe { nil }
		}
		arena.used = nbytes
		C.vgc_atomic_add_u64(&vgc_heap.arena_used, u64(nbytes))
		base = arena.base
	}

	// Create span metadata (allocate from OS for metadata to avoid chicken-and-egg)
	span := unsafe { &VGC_Span(vgc_meta_alloc(sizeof(VGC_Span))) }
	if span == unsafe { nil } {
		C.vgc_mutex_unlock(&vgc_heap.lock)
		return unsafe { nil }
	}
	unsafe {
		C.memset(span, 0, sizeof(VGC_Span))
		span.base = base
		span.npages = npages
		span.in_use = true
		span.cached_by = owner
	}
	// Register span in arena's page map
	page_start := (base - arena.base) / vgc_page_size
	for p in 0 .. uint(npages) {
		unsafe {
			arena.page_span[page_start + p] = span
		}
	}

	C.vgc_mutex_unlock(&vgc_heap.lock)
	return span
}

// vgc_new_arena gets an arena for a span of nbytes from the OS: vgc_arena_size bytes, or
// nbytes for a larger object. The caller holds vgc_heap.lock.
fn vgc_new_arena(nbytes uint) &VGC_Arena {
	if vgc_heap.narenas == vgc_heap.arenas_cap {
		new_cap := if vgc_heap.arenas_cap == 0 { 8 } else { vgc_heap.arenas_cap * 2 }
		table := unsafe { &&VGC_Arena(C.vgc_os_alloc(uint(new_cap) * sizeof(voidptr))) }
		if table == unsafe { nil } {
			return unsafe { nil }
		}
		if vgc_heap.arenas != unsafe { nil } {
			unsafe {
				C.memcpy(table, vgc_heap.arenas, uint(vgc_heap.narenas) * sizeof(voidptr))
			}
			C.vgc_os_free(vgc_heap.arenas, uint(vgc_heap.arenas_cap) * sizeof(voidptr))
		}
		vgc_heap.arenas = table
		vgc_heap.arenas_cap = new_cap
	}
	asize := if nbytes > vgc_arena_size { nbytes } else { uint(vgc_arena_size) }
	mem := C.vgc_os_alloc_heap(asize)
	if mem == unsafe { nil } {
		return unsafe { nil }
	}
	// The arena and its page map share one allocation, zeroed by the OS.
	npages := asize / vgc_page_size
	desc := C.vgc_os_alloc(sizeof(VGC_Arena) + npages * sizeof(voidptr))
	if desc == unsafe { nil } {
		C.vgc_os_free(mem, asize)
		return unsafe { nil }
	}
	mut arena := unsafe { &VGC_Arena(desc) }
	arena.base = uint(mem)
	arena.size = asize
	arena.page_span = unsafe { &&VGC_Span(uint(desc) + sizeof(VGC_Arena)) }
	unsafe {
		vgc_heap.arenas[vgc_heap.narenas] = arena
	}
	vgc_heap.narenas++
	if !vgc_arena_map_add(arena) {
		vgc_heap.arena_map_partial = true
	}
	C.vgc_atomic_add_u64(&vgc_heap.arena_bytes, u64(asize))
	// Update global arena bounds for fast pointer rejection
	if vgc_arena_lo == 0 || arena.base < vgc_arena_lo {
		vgc_arena_lo = arena.base
	}
	if arena.base + asize > vgc_arena_hi {
		vgc_arena_hi = arena.base + asize
	}
	return arena
}

// vgc_arena_map_add enters an arena in the arena map. It returns false when the arena lies above
// the map, or a chunk of the map cannot be allocated; vgc_find_arena then searches the table for
// it. The caller holds vgc_heap.lock.
fn vgc_arena_map_add(arena &VGC_Arena) bool {
	first := arena.base >> vgc_granule_shift
	last := (arena.base + arena.size - 1) >> vgc_granule_shift
	if last >= vgc_arena_map_granules {
		return false
	}
	for g in first .. last + 1 {
		mut chunk := vgc_heap.arena_map[g >> vgc_arena_map_l2_bits]
		if chunk == unsafe { nil } {
			chunk = unsafe { &VGC_Granule(C.vgc_os_alloc(vgc_arena_map_l2_size * sizeof(VGC_Granule))) }
			if chunk == unsafe { nil } {
				return false
			}
			C.vgc_atomic_fence()
			vgc_heap.arena_map[g >> vgc_arena_map_l2_bits] = chunk
		}
		mut granule := unsafe { &chunk[g & (vgc_arena_map_l2_size - 1)] }
		slot := if granule.arena[0] == unsafe { nil } { 0 } else { 1 }
		if granule.arena[slot] != unsafe { nil } {
			return false
		}
		// A lookup that finds the arena must see its fields.
		C.vgc_atomic_fence()
		granule.arena[slot] = arena
	}
	return true
}

// vgc_meta_alloc returns zeroed memory for the metadata of a span. Spans are recycled, never
// freed, so the metadata comes from large chunks; a page of its own for each span (and one for
// each of its two bitmaps) used more memory than the span's objects. The caller holds
// vgc_heap.lock.
fn vgc_meta_alloc(size uint) voidptr {
	n := (size + 15) & ~uint(15)
	if vgc_heap.meta_left < n {
		chunk := C.vgc_os_alloc(uint(vgc_meta_chunk_size))
		if chunk == unsafe { nil } {
			return unsafe { nil }
		}
		vgc_heap.meta_next = uint(chunk)
		vgc_heap.meta_left = uint(vgc_meta_chunk_size)
		vgc_heap.meta_bytes += u64(vgc_meta_chunk_size)
	}
	p := vgc_heap.meta_next
	vgc_heap.meta_next += n
	vgc_heap.meta_left -= n
	return voidptr(p)
}

// Initialize a span for a specific size class
fn vgc_span_init(mut span VGC_Span, class_idx u8, noscan bool) {
	size := C.vgc_get_class_size(int(class_idx))
	npages := C.vgc_get_class_npages(int(class_idx))
	nobjs := C.vgc_get_class_nobjs(int(class_idx))

	span.class_idx = class_idx
	span.noscan = noscan
	span.elem_size = size
	span.npages = npages
	span.nelems = nobjs
	span.free_index = 0
	span.alloc_count = 0

	// Bitmaps: ceil(nobjs/8) bytes each, in the span itself
	bitmap_size := (nobjs + 7) / 8
	vgc_span_set_bitmaps(mut span)
	unsafe {
		C.memset(span.alloc_bits, 0, bitmap_size)
		C.memset(span.mark_bits, 0, bitmap_size)
	}
}

fn vgc_span_set_bitmaps(mut span VGC_Span) {
	span.alloc_bits = unsafe { &u8(&span.bits[0]) }
	span.mark_bits = unsafe { &u8(&span.bits[vgc_bitmap_bytes]) }
	$if vgc_greentea ? {
		span.scanned_bits = unsafe { &u8(&span.bits[vgc_bitmap_bytes * 2]) }
	}
}

// Find a free slot in a span and allocate it
fn vgc_span_alloc_obj(mut span VGC_Span) voidptr {
	if span.alloc_bits == unsafe { nil } {
		return unsafe { nil }
	}
	start_idx := span.free_index
	nbytes := (span.nelems + 7) >> 3
	start_byte := start_idx >> 3
	end_byte := (start_idx + 7) >> 3
	for pass in 0 .. 2 {
		mut byte_idx := if pass == 0 { start_byte } else { u32(0) }
		limit := if pass == 0 { nbytes } else { end_byte }
		for byte_idx < limit {
			bit_base := byte_idx << 3
			mut b := unsafe { span.alloc_bits[byte_idx] }
			if b == 0xFF {
				byte_idx++
				continue
			}
			start_bit := if byte_idx == start_byte { start_idx & 7 } else { u32(0) }
			for bit := start_bit; bit < u32(8); bit++ {
				i := bit_base + bit
				if i >= span.nelems {
					break
				}
				mask := u8(1) << bit
				if (b & mask) == 0 {
					b |= mask
					unsafe {
						span.alloc_bits[byte_idx] = b
					}
					span.alloc_count++
					span.free_index = i + 1
					$if vgc_greentea ? {
						scanned := unsafe { span.scanned_bits }
						if scanned != unsafe { nil } {
							C.vgc_bitmap_clear(scanned, i)
						}
					}
					addr := span.base + uint(i) * uint(span.elem_size)
					return unsafe { voidptr(addr) }
				}
			}
			byte_idx++
		}
	}
	return unsafe { nil } // span is full
}

// ============================================================
// Central free list operations (translated from Go's mcentral)
// ============================================================

// Get a span with free objects for the given span class, for the cache with index owner - 1.
fn vgc_central_get_span(span_class int, owner int) &VGC_Span {
	central := unsafe { &vgc_heap.central[span_class] }
	C.vgc_mutex_lock(&central.lock)

	// Try partial list first (spans with free objects)
	mut span := central.partial
	if span != unsafe { nil } {
		// Remove from partial list
		unsafe {
			vgc_heap.central[span_class].partial = span.next
		}
		if span.next != unsafe { nil } {
			unsafe {
				span.next.prev = nil
			}
		}
		unsafe {
			span.next = nil
			span.prev = nil
			span.cached_by = owner
		}
		C.vgc_mutex_unlock(&central.lock)
		return span
	}

	C.vgc_mutex_unlock(&central.lock)

	// No spans available - allocate a new one
	class_idx := u8(span_class / 2)
	noscan := (span_class % 2) == 1
	npages := C.vgc_get_class_npages(int(class_idx))
	new_span := vgc_span_alloc(npages, owner)
	if new_span == unsafe { nil } {
		return unsafe { nil }
	}
	unsafe {
		vgc_span_init(mut new_span, class_idx, noscan)
	}

	return new_span
}

// Return a span to the central free list
fn vgc_central_return_span(span_class int, mut span VGC_Span) {
	central := unsafe { &vgc_heap.central[span_class] }
	C.vgc_mutex_lock(&central.lock)
	span.cached_by = 0
	// A sweep that runs now must not file the span a second time.
	span.sweep_gen = vgc_heap.sweep_gen
	vgc_central_file_span(span_class, mut span)
	C.vgc_mutex_unlock(&central.lock)
}

// vgc_central_file_span puts a span that no thread allocates from on the partial or the full
// list of its class. The caller holds the central lock.
fn vgc_central_file_span(span_class int, mut span VGC_Span) {
	if span.alloc_count < span.nelems {
		// Has free objects - add to partial
		unsafe {
			span.next = vgc_heap.central[span_class].partial
			span.prev = nil
		}
		if span.next != unsafe { nil } {
			unsafe {
				span.next.prev = span
			}
		}
		unsafe {
			vgc_heap.central[span_class].partial = span
		}
	} else {
		// Full - add to full list
		unsafe {
			span.next = vgc_heap.central[span_class].full
			span.prev = nil
		}
		if span.next != unsafe { nil } {
			unsafe {
				span.next.prev = span
			}
		}
		unsafe {
			vgc_heap.central[span_class].full = span
		}
	}
}

// ============================================================
// Cache operations (translated from Go's mcache)
// ============================================================

@[inline]
fn vgc_cache_get_span(cache_idx int, span_class int) &VGC_Span {
	span := unsafe { vgc_heap.caches[cache_idx].alloc[span_class] }
	if span != unsafe { nil } {
		// Check if span has free objects
		if span.alloc_count < span.nelems {
			return span
		}
		// Span is full - return to central and get a new one
		unsafe {
			vgc_central_return_span(span_class, mut span)
		}
	}
	// Get fresh span from central
	new_span := vgc_central_get_span(span_class, cache_idx + 1)
	unsafe {
		vgc_heap.caches[cache_idx].alloc[span_class] = new_span
	}
	return new_span
}

// ============================================================
// Main allocation entry points
// (translated from Go's runtime.mallocgc)
// ============================================================

fn vgc_malloc(n uint) voidptr {
	return vgc_malloc_typed_opts(n, 0, 0, true)
}

// vgc_malloc_typed allocates with a precise pointer map.
// ptrmap: bitmap where bit N means word offset N is a pointer.
// ptr_words: number of pointer words in the object.
// If ptrmap==0 && ptr_words==0, falls back to conservative scanning.
fn vgc_malloc_typed(n uint, ptrmap u64, ptr_words u8) voidptr {
	return vgc_malloc_typed_opts(n, ptrmap, ptr_words, true)
}

fn vgc_malloc_typed_opts(n uint, ptrmap u64, ptr_words u8, zero_fill bool) voidptr {
	if n == 0 {
		return unsafe { nil }
	}
	cache_idx := vgc_enter()
	ptr := vgc_malloc_typed_in(cache_idx, n, ptrmap, ptr_words, zero_fill)
	vgc_leave(cache_idx)
	return ptr
}

// vgc_malloc_typed_in is vgc_malloc_typed_opts for a thread that entered vgc.
fn vgc_malloc_typed_in(cache_idx int, n uint, ptrmap u64, ptr_words u8, zero_fill bool) voidptr {
	// Large allocation (> 32KB) - get dedicated span
	if n > uint(vgc_max_small_size) {
		vgc_maybe_gc()
		return vgc_alloc_large(n, false, zero_fill, cache_idx)
	}

	// Small allocation - use size class and cache
	class_idx := C.vgc_size_class(u32(n))
	if class_idx == 0 {
		vgc_maybe_gc()
		return vgc_alloc_large(n, false, zero_fill, cache_idx)
	}

	span_class := int(class_idx) * 2 // scan variant
	span := vgc_cache_get_span(cache_idx, span_class)
	if span == unsafe { nil } {
		return unsafe { nil }
	}

	// Precise maps are per-span: equal-sized structs with different pointer
	// offsets share a size class and span. If a new allocation disagrees with
	// the installed map (or is untyped), revert the whole span to conservative
	// scanning so no live pointer is missed. Only install a map on a fresh span.
	if span.has_ptrmap {
		if ptrmap == 0 || ptrmap != span.ptrmap || ptr_words != span.ptr_words {
			unsafe {
				(&VGC_Span(span)).has_ptrmap = false
				(&VGC_Span(span)).ptrmap = 0
				(&VGC_Span(span)).ptr_words = 0
			}
		}
	} else if ptrmap != 0 && span.alloc_count == 0 {
		unsafe {
			(&VGC_Span(span)).has_ptrmap = true
			(&VGC_Span(span)).ptrmap = ptrmap
			(&VGC_Span(span)).ptr_words = ptr_words
		}
	}

	ptr := unsafe { vgc_span_alloc_obj(mut span) }
	if ptr != unsafe { nil } {
		// Track actual object bytes, not page bytes
		cache := unsafe { &vgc_heap.caches[cache_idx] }
		C.vgc_count_alloc(&cache.live_bytes, &cache.alloc_bytes, u64(span.elem_size), u64(n))
		if zero_fill {
			unsafe { C.memset(ptr, 0, n) }
		}
		// Periodic GC check - only when span fills up (amortize cost)
		if span.alloc_count >= span.nelems {
			vgc_maybe_gc()
		}
	}
	return ptr
}

// Amortized GC trigger check - avoids atomic loads on every allocation
fn vgc_maybe_gc() {
	if C.vgc_atomic_load_u32(&vgc_heap.gc_enabled) != 0 {
		heap_live := vgc_heap_live()
		next_gc := C.vgc_atomic_load_u64(&vgc_heap.next_gc)
		if heap_live >= next_gc {
			vgc_gc_start()
		}
		if C.vgc_atomic_load_u32(&vgc_heap.gc_stop_flag) != 0 {
			vgc_safepoint()
		}
	}
}

fn vgc_malloc_noscan(n uint) voidptr {
	return vgc_malloc_noscan_opts(n, true)
}

fn vgc_malloc_noscan_opts(n uint, zero_fill bool) voidptr {
	if n == 0 {
		return unsafe { nil }
	}
	cache_idx := vgc_enter()
	ptr := vgc_malloc_noscan_in(cache_idx, n, zero_fill)
	vgc_leave(cache_idx)
	return ptr
}

// vgc_malloc_noscan_in is vgc_malloc_noscan_opts for a thread that entered vgc.
fn vgc_malloc_noscan_in(cache_idx int, n uint, zero_fill bool) voidptr {
	if n > uint(vgc_max_small_size) {
		vgc_maybe_gc()
		return vgc_alloc_large(n, true, zero_fill, cache_idx)
	}

	class_idx := C.vgc_size_class(u32(n))
	if class_idx == 0 {
		vgc_maybe_gc()
		return vgc_alloc_large(n, true, zero_fill, cache_idx)
	}

	// Tiny allocator for very small objects (translated from Go's mcache tiny allocator)
	if n < vgc_tiny_size && cache_idx >= 0 {
		cache := unsafe { &vgc_heap.caches[cache_idx] }
		if cache.tiny != 0 {
			// Align up for the allocation
			mut off := cache.tiny_offset
			if n >= 8 {
				off = (off + 7) & ~uint(7)
			} else if n >= 4 {
				off = (off + 3) & ~uint(3)
			} else if n >= 2 {
				off = (off + 1) & ~uint(1)
			}
			if off + n <= vgc_tiny_size {
				ptr := unsafe { voidptr(cache.tiny + off) }
				unsafe {
					vgc_heap.caches[cache_idx].tiny_offset = off + n
					vgc_heap.caches[cache_idx].tiny_allocs++
				}
				// A slot in the tiny block is no new object.
				C.vgc_counter_add(&cache.alloc_bytes, u64(n))
				return ptr
			}
		}
		// Allocate a new tiny block. The block is always vgc_tiny_size bytes (objects
		// are packed into it up to that offset), so it must come from the size class
		// that fits vgc_tiny_size - NOT the class for `n`, which may be smaller and
		// would let packing overflow the slot into the next object.
		tiny_class := C.vgc_size_class(u32(vgc_tiny_size))
		span_class := int(tiny_class) * 2 + 1 // noscan
		span := vgc_cache_get_span(cache_idx, span_class)
		if span != unsafe { nil } {
			ptr := unsafe { vgc_span_alloc_obj(mut span) }
			if ptr != unsafe { nil } {
				if zero_fill {
					unsafe { C.memset(ptr, 0, uint(span.elem_size)) }
				}
				unsafe {
					vgc_heap.caches[cache_idx].tiny = uint(ptr)
					vgc_heap.caches[cache_idx].tiny_offset = n
					vgc_heap.caches[cache_idx].tiny_allocs++
				}
				C.vgc_count_alloc(&cache.live_bytes, &cache.alloc_bytes, u64(span.elem_size),
					u64(n))
				if span.alloc_count >= span.nelems {
					vgc_maybe_gc()
				}
				return ptr
			}
		}
	}

	span_class := int(class_idx) * 2 + 1 // noscan variant
	span := vgc_cache_get_span(cache_idx, span_class)
	if span == unsafe { nil } {
		return unsafe { nil }
	}

	ptr := unsafe { vgc_span_alloc_obj(mut span) }
	if ptr != unsafe { nil } {
		cache := unsafe { &vgc_heap.caches[cache_idx] }
		C.vgc_count_alloc(&cache.live_bytes, &cache.alloc_bytes, u64(span.elem_size), u64(n))
		if zero_fill {
			unsafe { C.memset(ptr, 0, n) }
		}
		// Strings and other pointer-free data count toward the trigger like any allocation;
		// check it when a span fills up, as for objects with pointers.
		if span.alloc_count >= span.nelems {
			vgc_maybe_gc()
		}
	}
	return ptr
}

// Allocate a large object (> 32KB) with its own span
fn vgc_alloc_large(n uint, noscan bool, zero_fill bool, cache_idx int) voidptr {
	npages := u32((n + vgc_page_size - 1) / vgc_page_size)
	span := vgc_span_alloc(npages, cache_idx + 1)
	if span == unsafe { nil } {
		return unsafe { nil }
	}

	unsafe {
		span.class_idx = 0
		span.noscan = noscan
		span.elem_size = u32(n)
		span.nelems = 1
		span.alloc_count = 1

		// Single-element bitmap
		vgc_span_set_bitmaps(mut span)
		span.alloc_bits[0] = 1
		span.mark_bits[0] = 0
	}
	// Add to large allocation list
	C.vgc_mutex_lock(&vgc_heap.lock)
	unsafe {
		span.next = vgc_heap.large_alloc
		vgc_heap.large_alloc = span
		// Set up: the sweep may free it once it is garbage.
		span.cached_by = 0
	}
	C.vgc_mutex_unlock(&vgc_heap.lock)

	cache := unsafe { &vgc_heap.caches[cache_idx] }
	C.vgc_count_alloc(&cache.live_bytes, &cache.alloc_bytes, u64(n), u64(n))

	ptr := unsafe { voidptr(span.base) }
	if zero_fill {
		unsafe { C.memset(ptr, 0, n) }
	}
	return ptr
}

// Realloc for VGC-managed memory
fn vgc_realloc(old_ptr voidptr, new_size uint) voidptr {
	if old_ptr == unsafe { nil } {
		return vgc_malloc(new_size)
	}
	if new_size == 0 {
		return unsafe { nil }
	}
	idx := vgc_enter()
	ptr := vgc_realloc_in(idx, old_ptr, new_size)
	vgc_leave(idx)
	return ptr
}

// vgc_realloc_in is vgc_realloc for a thread that entered vgc.
fn vgc_realloc_in(cache_idx int, old_ptr voidptr, new_size uint) voidptr {
	// Find the span owning this pointer to get old size
	old_span := vgc_find_span(old_ptr)
	if old_span == unsafe { nil } {
		// Unknown object - just malloc new
		return vgc_malloc_typed_in(cache_idx, new_size, 0, 0, true)
	}
	old_size := uint(old_span.elem_size)
	if new_size <= old_size {
		return old_ptr // fits in current allocation
	}
	// Preserve the original scan policy so raw buffers do not become scan objects.
	mut new_ptr := unsafe { nil }
	if old_span.noscan {
		new_ptr = vgc_malloc_noscan_in(cache_idx, new_size, false)
	} else if old_span.has_ptrmap {
		new_ptr = vgc_malloc_typed_in(cache_idx, new_size, old_span.ptrmap, old_span.ptr_words, false)
	} else {
		new_ptr = vgc_malloc_typed_in(cache_idx, new_size, 0, 0, false)
	}
	if new_ptr != unsafe { nil } {
		copy_size := if old_size < new_size { old_size } else { new_size }
		unsafe { C.memcpy(new_ptr, old_ptr, copy_size) }
	}
	return new_ptr
}

// Free is mostly a no-op for GC, but can hint at deallocation
fn vgc_free(ptr voidptr) {
	if ptr == unsafe { nil } {
		return
	}
	// In a GC environment, explicit free is optional.
	// The object will be collected if unreachable.
	// However, we can mark it as free immediately for reuse.
	cache_idx := vgc_enter()
	vgc_free_in(cache_idx, ptr)
	vgc_leave(cache_idx)
}

// vgc_free_in is vgc_free for a thread that entered vgc.
fn vgc_free_in(cache_idx int, ptr voidptr) {
	span := vgc_find_span(ptr)
	if span == unsafe { nil } {
		return
	}
	if span.elem_size == 0 {
		return
	}
	// Never eagerly free noscan objects. The tiny allocator packs several sub-16-byte
	// noscan objects (e.g. short map key strings) into one slot that shares a single
	// alloc bit, so clearing it here would mark still-live neighbours as free and let
	// the next allocation overwrite them. GC marking reclaims dead noscan objects safely.
	if span.noscan {
		return
	}
	// Only the thread that allocates from a span changes its alloc bits. A span that no
	// thread allocates from changes only under its central lock; leave the objects of other
	// threads' spans to the collector.
	if span.cached_by == cache_idx + 1 {
		vgc_free_obj(span, ptr, cache_idx)
		return
	}
	if span.cached_by != 0 {
		return
	}
	span_class := int(span.class_idx) * 2 + if span.noscan { 1 } else { 0 }
	central := unsafe { &vgc_heap.central[span_class] }
	C.vgc_mutex_lock(&central.lock)
	if span.cached_by == 0 {
		vgc_free_obj(span, ptr, cache_idx)
	}
	C.vgc_mutex_unlock(&central.lock)
}

// vgc_free_obj frees the object at ptr for the thread with cache index cache_idx.
fn vgc_free_obj(span &VGC_Span, ptr voidptr, cache_idx int) {
	obj_idx := u32((uint(ptr) - span.base) / uint(span.elem_size))
	if obj_idx < span.nelems && span.alloc_bits != unsafe { nil } {
		if C.vgc_bitmap_get(span.alloc_bits, obj_idx) != 0 {
			C.vgc_bitmap_clear(span.alloc_bits, obj_idx)
			unsafe {
				(&VGC_Span(span)).alloc_count--
				if obj_idx < span.free_index {
					(&VGC_Span(span)).free_index = obj_idx
				}
			}
			// The counter wraps around: adding the two's complement subtracts.
			C.vgc_counter_add(unsafe { &vgc_heap.caches[cache_idx].live_bytes }, u64(0) - u64(span.elem_size))
		}
	}
}

// Calloc (zero-initialized allocation)
fn vgc_calloc(n uint) voidptr {
	return vgc_malloc(n) // vgc_malloc already zeroes memory
}

// vgc_calloc_noscan zeroes pointer-free storage on a noscan span, so the
// marker never scans it. Backs vcalloc_noscan under -gc vgc.
fn vgc_calloc_noscan(n uint) voidptr {
	return vgc_malloc_noscan_opts(n, true)
}

// Typed memdup: allocate with pointer map and copy source data.
// Used by HEAP_vgc() macro for struct allocations with known layout.
@[markused]
fn vgc_memdup_typed(src voidptr, n int, ptrmap u64, ptr_words u8) voidptr {
	if src == unsafe { nil } || n <= 0 {
		return unsafe { nil }
	}
	mem := vgc_malloc_typed_opts(uint(n), ptrmap, ptr_words, false)
	if mem != unsafe { nil } {
		unsafe { C.memcpy(mem, src, n) }
	}
	return mem
}

// Memdup variants that skip zero-fill when the destination will be overwritten.
@[markused]
fn vgc_memdup(src voidptr, n int) voidptr {
	if src == unsafe { nil } || n <= 0 {
		return unsafe { nil }
	}
	mem := vgc_malloc_typed_opts(uint(n), 0, 0, false)
	if mem != unsafe { nil } {
		unsafe { C.memcpy(mem, src, n) }
	}
	return mem
}

@[markused]
fn vgc_memdup_noscan(src voidptr, n int) voidptr {
	if src == unsafe { nil } || n <= 0 {
		return unsafe { nil }
	}
	mem := vgc_malloc_noscan_opts(uint(n), false)
	if mem != unsafe { nil } {
		unsafe { C.memcpy(mem, src, n) }
	}
	return mem
}

// ============================================================
// Span lookup (find which span owns an address) - O(1) via address map
// ============================================================

// vgc_next_span returns the first span at or after page `page` of arena `arena`, and the
// position after it; nil after the last span. The spans tile the used part of each arena, and
// a recycled span keeps its page count, so the page map holds every span exactly once. The
// position is returned rather than kept in an iterator, because the compiler may move a local
// whose address is taken to the heap, and the collector must not allocate.
fn vgc_next_span(arena int, page uint) (&VGC_Span, int, uint) {
	mut ai := arena
	mut p := page
	for ai < vgc_heap.narenas {
		a := unsafe { vgc_heap.arenas[ai] }
		used_pages := a.used / vgc_page_size
		for p < used_pages {
			span := unsafe { a.page_span[p] }
			if span == unsafe { nil } || span.npages == 0 {
				p++
				continue
			}
			return span, ai, p + uint(span.npages)
		}
		ai++
		p = 0
	}
	return unsafe { nil }, ai, p
}

@[direct_array_access]
fn vgc_find_span(ptr voidptr) &VGC_Span {
	addr := uint(ptr)
	// Fast reject: most probed words are not heap pointers at all.
	if addr < vgc_arena_lo || addr >= vgc_arena_hi {
		return unsafe { nil }
	}
	// The arena map lookup of vgc_find_arena, without a call: marking calls this for every word
	// that it scans.
	g := addr >> vgc_granule_shift
	if g < vgc_arena_map_granules {
		chunk := vgc_heap.arena_map[g >> vgc_arena_map_l2_bits]
		if chunk != unsafe { nil } {
			granule := unsafe { &chunk[g & (vgc_arena_map_l2_size - 1)] }
			mut a := granule.arena[0]
			if a != unsafe { nil } && addr - a.base < a.size {
				return unsafe { a.page_span[(addr - a.base) >> vgc_page_shift] }
			}
			a = granule.arena[1]
			if a != unsafe { nil } && addr - a.base < a.size {
				return unsafe { a.page_span[(addr - a.base) >> vgc_page_shift] }
			}
		}
	}
	if !vgc_heap.arena_map_partial {
		return unsafe { nil }
	}
	a := vgc_find_arena(addr)
	if a == unsafe { nil } {
		return unsafe { nil }
	}
	return unsafe { a.page_span[(addr - a.base) >> vgc_page_shift] }
}

// vgc_find_arena returns the arena that holds addr, or nil.
@[direct_array_access]
fn vgc_find_arena(addr uint) &VGC_Arena {
	g := addr >> vgc_granule_shift
	if g < vgc_arena_map_granules {
		chunk := vgc_heap.arena_map[g >> vgc_arena_map_l2_bits]
		if chunk != unsafe { nil } {
			granule := unsafe { &chunk[g & (vgc_arena_map_l2_size - 1)] }
			for a in granule.arena {
				if a != unsafe { nil } && addr - a.base < a.size {
					return a
				}
			}
		}
	}
	if !vgc_heap.arena_map_partial {
		return unsafe { nil }
	}
	// An arena that the map could not hold is searched for in the table.
	mut found := unsafe { &VGC_Arena(nil) }
	C.vgc_mutex_lock(&vgc_heap.lock)
	for i in 0 .. vgc_heap.narenas {
		b := unsafe { vgc_heap.arenas[i] }
		if addr >= b.base && addr < b.base + b.size {
			found = b
			break
		}
	}
	C.vgc_mutex_unlock(&vgc_heap.lock)
	return found
}

// Get the allocation size of an object
fn vgc_get_obj_size(ptr voidptr) uint {
	// The lookup can take vgc_heap.lock (see vgc_find_arena).
	idx := vgc_enter()
	span := vgc_find_span(ptr)
	vgc_leave(idx)
	if span == unsafe { nil } {
		return 0
	}
	return uint(span.elem_size)
}

// Check if an address is within the GC heap - O(1) with fast bounds reject
fn vgc_is_heap_ptr(addr uint) bool {
	// Fast reject: most words on the stack are NOT heap pointers
	if addr < vgc_arena_lo || addr >= vgc_arena_hi {
		return false
	}
	idx := vgc_enter()
	a := vgc_find_arena(addr)
	vgc_leave(idx)
	return a != unsafe { nil } && addr < a.base + a.used
}

// Safepoint: called when GC needs threads to stop
fn vgc_safepoint() {
	cache_idx := C.vgc_get_cache_idx()
	if cache_idx < 0 {
		return
	}
	vgc_safepoint_at(cache_idx)
}

fn vgc_safepoint_at(cache_idx int) {
	// Deeper in vgc, the thread is in a signal handler that interrupted vgc, which can hold a lock
	// that the collector needs. The thread stops when it leaves vgc.
	if unsafe { vgc_heap.caches[cache_idx].in_vgc } > 1 {
		return
	}
	// Wait below a frame that holds this thread's callee-saved registers, so that the
	// collector's scan of this stack sees them.
	C.vgc_wait_with_registers_spilled(vgc_safepoint_wait, voidptr(int(cache_idx)))
}

// vgc_safepoint_wait stops the thread with cache index arg while a collection runs. The
// collector scans its stack from regs, where the thread's registers are saved, upwards: the
// frames below are vgc's own.
fn vgc_safepoint_wait(arg voidptr, regs voidptr) {
	cache_idx := int(int(arg))
	// Update the live stack range for root scanning.
	vgc_refresh_stack_range_for_sp(cache_idx, uint(regs))
	// Acknowledge the stop request with its epoch, then wait until the collection ends. The
	// collector stores the epoch before it sets the flag, so a waiter that read the epoch of
	// the previous request sees the new one below and acknowledges it too: a collection that
	// starts right after the last one ended still waits for this thread.
	cancel_state := C.vgc_cancel_off()
	// Counted before the acknowledgement, so that vgc_resume_threads sees this thread.
	C.vgc_atomic_add_u32(&vgc_heap.gc_waiting, 1)
	defer {
		C.vgc_atomic_add_u32(&vgc_heap.gc_waiting, u32(0xffffffff))
		C.vgc_cancel_restore(cancel_state)
	}
	for {
		epoch := C.vgc_atomic_load_u32(&vgc_heap.gc_stop_epoch)
		if C.vgc_atomic_load_u32(&vgc_heap.gc_stop_flag) == 0 {
			break
		}
		C.vgc_atomic_store_u32(&vgc_heap.caches[cache_idx].stop_epoch, epoch)
		// A collection takes milliseconds: back off to yields and short sleeps instead of
		// spinning on the flag.
		mut round := 0
		for C.vgc_atomic_load_u32(&vgc_heap.gc_stop_flag) != 0
			&& C.vgc_atomic_load_u32(&vgc_heap.gc_stop_epoch) == epoch {
			round++
			C.vgc_backoff(round)
		}
	}
}

// vgc_on_suspend_signal runs in the handler of the stop signal, on the systems that stop threads
// with one. `frame` lies in the handler's frame, below the thread's registers, which the system
// saved on the stack.
@[markused]
fn vgc_on_suspend_signal(frame voidptr) {
	idx := C.vgc_get_cache_idx()
	if idx < 0 || C.vgc_atomic_load_u32(&vgc_heap.gc_stop_flag) == 0 {
		return
	}
	// Inside vgc, vgc_leave or a safepoint stops the thread. It can also have stopped already: the
	// signal is sent again to a thread that takes long.
	if unsafe { vgc_heap.caches[idx].in_vgc } != 0
		|| C.vgc_atomic_load_u32(&vgc_heap.caches[idx].stop_epoch) == C.vgc_atomic_load_u32(&vgc_heap.gc_stop_epoch) {
		return
	}
	// On another stack than its own (a coroutine or a context of its own), the thread's stack is out
	// of sight, as on an alternate signal stack. The collector asks again until it is back.
	// ASan can keep the variable that `frame` points to on its fake stack.
	sp := C.vgc_real_stack_address(C.vgc_current_fake_stack(), uint(frame))
	if !vgc_on_own_stack(idx, sp) {
		return
	}
	vgc_safepoint_wait(voidptr(int(idx)), voidptr(sp))
}

// vgc_on_own_stack reports whether sp lies in the stack of the thread with cache index idx, or
// whether that stack's bounds are unknown.
fn vgc_on_own_stack(idx int, sp uint) bool {
	base := unsafe { vgc_heap.caches[idx].stack_base }
	end := unsafe { vgc_heap.caches[idx].stack_end }
	if end == 0 {
		return true
	}
	lo := if base < end { base } else { end }
	hi := if base < end { end } else { base }
	return sp >= lo && sp < hi
}

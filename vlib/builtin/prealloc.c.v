@[has_globals]
module builtin

#insert "@VEXEROOT/vlib/builtin/prealloc_atomics.h"

fn C.v_prealloc_atomic_add_i32(ptr &i32, delta int) int

fn C.v_prealloc_atomic_load_i32(ptr &i32) int

fn C.v_prealloc_atomic_store_i32(ptr &i32, val int) int

fn C.v_prealloc_atomic_cas_i32(ptr &i32, expected int, desired int) int

fn C.v_prealloc_atomic_add_i64(ptr &i64, delta i64) i64

fn C.v_prealloc_atomic_load_i64(ptr &i64) i64

fn C.madvise(addr voidptr, length uint, advice int) int

// prealloc_discard_pages releases physical backing for dead arena storage on
// macOS and Linux. Only complete pages inside the range are discarded; their
// addresses remain reserved and writable until the containing arena is freed.
// No surviving value may depend on the contents of this range.
@[unsafe]
pub fn prealloc_discard_pages(start voidptr, size uint) {
	$if prealloc && !freestanding && !vinix && (macos || linux) {
		if prealloc_heap_active() {
			return
		}
		if size < 65_536 || start == unsafe { nil } {
			return
		}
		page_bytes := C.sysconf(C._SC_PAGESIZE)
		if page_bytes <= 0 {
			return
		}
		page_size := uint(page_bytes)
		lo := (uint(start) + page_size - 1) / page_size * page_size
		hi := (uint(start) + size) / page_size * page_size
		if hi <= lo {
			return
		}
		$if macos {
			// Darwin's MADV_DONTNEED keeps dirty pages resident. Replace only
			// the dead pages, preserving neighboring allocations and addresses.
			p := C.mmap(voidptr(lo), hi - lo, C.PROT_READ | C.PROT_WRITE, C.MAP_PRIVATE | C.MAP_ANONYMOUS | C.MAP_FIXED, -1, 0)
			if p == C.MAP_FAILED {
				panic('could not release unused arena pages')
			}
		} $else {
			C.madvise(voidptr(lo), hi - lo, C.MADV_DONTNEED)
		}
	}
}

// With -prealloc, V calls libc's malloc to get chunks, each at least 16MB
// in size, as needed. Once a chunk is available, all malloc() calls within
// V code, that can fit inside the chunk, will use it instead, each bumping a
// pointer, till the chunk is filled. Once a chunk is filled, a new chunk will
// be allocated by calling libc's malloc, and the process continues.
// Each new chunk has a pointer to the old one. The base arena is thread-local;
// scoped arenas can be freed earlier with `prealloc_scope_end` or transferred
// and freed later with `prealloc_scope_free_after`.
// The goal of all this is to amortize the cost of calling libc's malloc,
// trading higher memory usage for a compiler (or any single threaded batch
// mode program), for a ~8-10% speed increase.

// Block sizes can be tuned at compile time with
// -d prealloc_block_size=<bytes> and -d prealloc_scope_block_size=<bytes>.
// Larger base blocks trade memory for fewer mmap calls; larger scope blocks
// reduce refill churn in request-scoped arenas.
const prealloc_block_size = $d('prealloc_block_size', 16 * 1024 * 1024)

const prealloc_scope_block_size = $d('prealloc_scope_block_size', 256 * 1024)

// `malloc` has to return memory suitably aligned for any V value. Keep the
// default at the common max alignment used by libc malloc on current targets.
const prealloc_default_align = sizeof(voidptr) * 2

__global g_memory_block &VMemoryBlock
__global g_prealloc_allocation_count i64
__global g_prealloc_allocated_bytes i64
// Live (not cumulative) instrumented totals, maintained only with
// `-d prealloc_stats`. `used_bytes` is rewound on scope reentry and
// decremented on block release; `mapped_bytes` counts storage still backed
// by the OS, including blocks parked in the recycle pool.
__global g_prealloc_mapped_bytes i64
__global g_prealloc_used_bytes i64
__global g_prealloc_block_count i64
// Set with `-d prealloc_limits`; 0 means unlimited. Only block growth
// consults it, so allocations fitting in the current block still succeed.
__global g_prealloc_limit_bytes i64
__global g_prealloc_keep_at_exit bool
// Read by every thread that frees a block, through the `_i32` atomics.
__global g_prealloc_keep_freed i32
// Claimed once by the first thread that creates a base arena, which is the
// main thread in every ordinary program (builtin_init initializes its arena
// before user code can spawn). Only that arena requests huge pages on Linux.
__global g_prealloc_main_arena_claimed i32

// Scoped stage batches begin and free thousands of short-lived blocks, and
// munmap+mmap churn (page-table teardown plus refaulting fresh zero pages,
// several thousand instructions per page) was a measurable share of a compile.
// Blocks freed on one thread are usually needed next on another: the driver
// frees the scopes of a finished stage on the main thread while the workers of
// the next stage map fresh blocks, so per-thread caches mostly held memory
// idle. A process-wide pool hands freed blocks of any size on instead.
// Pooled blocks are dirty, exactly like libc malloc memory; prealloc_calloc
// already memsets its result and nothing else may rely on the incidental
// zero-fill of fresh mmaps.
const prealloc_pool_bins = 16
const prealloc_pool_bin_slots = 32
const prealloc_pool_min_block = 64 * 1024
const prealloc_block_pool_max_bytes = i64(512) * 1024 * 1024
const prealloc_block_pool_max_block = 256 * 1024 * 1024

struct VPreallocBlockPool {
mut:
	lock  i32
	bytes i64
	// max_bytes bounds `bytes` instead of prealloc_block_pool_max_bytes once
	// has_max_bytes is set (see prealloc_block_pool_set_limit).
	max_bytes     i64
	has_max_bytes bool
	counts        [prealloc_pool_bins]int
	starts        [prealloc_pool_bins * prealloc_pool_bin_slots]voidptr
	sizes         [prealloc_pool_bins * prealloc_pool_bin_slots]int
}

__global g_prealloc_block_pool VPreallocBlockPool

// prealloc_pool_bin maps a block size to a power-of-two size class. Small
// classes are checked first by take(), so common sizes need no scan of larger
// bins at all.
@[inline]
fn prealloc_pool_bin(size int) int {
	mut bin := 0
	mut limit := prealloc_pool_min_block
	for bin < prealloc_pool_bins - 1 && size > limit {
		limit <<= 1
		bin++
	}
	return bin
}

// The critical sections are a scan of at most 256 entries, and block
// allocation and release happen a few thousand times per compile, so a spin
// lock costs less than a mutex and needs no initialization.
@[inline]
fn prealloc_block_pool_lock() {
	for C.v_prealloc_atomic_cas_i32(&g_prealloc_block_pool.lock, 0, 1) == 0 {
	}
}

@[inline]
fn prealloc_block_pool_unlock() {
	C.v_prealloc_atomic_store_i32(&g_prealloc_block_pool.lock, 0)
}

// prealloc_block_pool_put keeps a freed mmap block for reuse by any thread. It
// returns false when the pool is full or the block is too large to keep.
@[unsafe]
fn prealloc_block_pool_put(start voidptr, size int) bool {
	if size <= 0 || size > prealloc_block_pool_max_block {
		return false
	}
	bin := prealloc_pool_bin(size)
	prealloc_block_pool_lock()
	max_bytes := if g_prealloc_block_pool.has_max_bytes {
		g_prealloc_block_pool.max_bytes
	} else {
		prealloc_block_pool_max_bytes
	}
	count := g_prealloc_block_pool.counts[bin]
	if count >= prealloc_pool_bin_slots
		|| g_prealloc_block_pool.bytes + i64(size) > max_bytes {
		prealloc_block_pool_unlock()
		return false
	}
	idx := bin * prealloc_pool_bin_slots + count
	unsafe {
		g_prealloc_block_pool.starts[idx] = start
		g_prealloc_block_pool.sizes[idx] = size
	}
	g_prealloc_block_pool.bytes += i64(size)
	g_prealloc_block_pool.counts[bin] = count + 1
	prealloc_block_pool_unlock()
	return true
}

// prealloc_block_pool_take removes and returns the smallest pooled block of at
// least `size` bytes and its actual size, or nil and zero when none fits.
// Return the size by value: taking a local's address can make older bootstrap
// compilers heap-allocate it, recursively entering the arena being initialized.
@[unsafe]
fn prealloc_block_pool_take(size int) (voidptr, int) {
	// Counts and slots are read only under the lock.
	prealloc_block_pool_lock()
	mut best_bin := -1
	mut best_slot := -1
	mut best_size := 0
	first_bin := prealloc_pool_bin(size)
	for bin := first_bin; bin < prealloc_pool_bins; bin++ {
		count := g_prealloc_block_pool.counts[bin]
		for slot := 0; slot < count; slot++ {
			idx := bin * prealloc_pool_bin_slots + slot
			sz := unsafe { g_prealloc_block_pool.sizes[idx] }
			if sz < size {
				continue
			}
			if best_bin < 0 || sz < best_size {
				best_bin = bin
				best_slot = slot
				best_size = sz
				if sz == size {
					break
				}
			}
		}
		if best_size == size {
			break
		}
	}
	if best_bin < 0 {
		prealloc_block_pool_unlock()
		return unsafe { nil }, 0
	}
	base := best_bin * prealloc_pool_bin_slots
	mut start := unsafe { nil }
	unsafe {
		start = g_prealloc_block_pool.starts[base + best_slot]
		last := g_prealloc_block_pool.counts[best_bin] - 1
		if best_slot != last {
			g_prealloc_block_pool.starts[base + best_slot] = g_prealloc_block_pool.starts[base + last]
			g_prealloc_block_pool.sizes[base + best_slot] = g_prealloc_block_pool.sizes[base + last]
		}
		g_prealloc_block_pool.counts[best_bin] = last
	}
	g_prealloc_block_pool.bytes -= i64(best_size)
	prealloc_block_pool_unlock()
	return start, best_size
}

// prealloc_block_pool_release returns pooled blocks to the OS until at most
// `keep` bytes of them are left.
@[unsafe]
fn prealloc_block_pool_release(keep i64) {
	$if !windows && !freestanding && !vinix {
		for {
			mut start := unsafe { nil }
			mut size := 0
			prealloc_block_pool_lock()
			if g_prealloc_block_pool.bytes > keep {
				for bin := 0; bin < prealloc_pool_bins; bin++ {
					count := g_prealloc_block_pool.counts[bin]
					if count == 0 {
						continue
					}
					base := bin * prealloc_pool_bin_slots
					last := count - 1
					unsafe {
						start = g_prealloc_block_pool.starts[base + last]
						size = g_prealloc_block_pool.sizes[base + last]
						g_prealloc_block_pool.counts[bin] = last
					}
					g_prealloc_block_pool.bytes -= i64(size)
					break
				}
			}
			prealloc_block_pool_unlock()
			if start == unsafe { nil } {
				break
			}
			// Unmapped outside the lock: other threads keep taking and putting blocks.
			unsafe { C.munmap(start, uint(size)) }
			// The block stayed counted as mapped while pooled, so returning it
			// to the OS must drop it from the live mapped total, like every
			// other unmap path (see vmemory_block_free).
			prealloc_stats_add_mapped(-i64(size))
		}
	}
}

// prealloc_block_pool_set_limit bounds the freed arena blocks that stay mapped
// for reuse to `bytes` in total, from now on and on every thread, and returns
// what is kept beyond that to the OS. Kept blocks save the next arena its page
// faults, but they are resident memory that nothing uses meanwhile: a program
// lowers the limit before the part of its work in which its memory peaks.
// Without a call the limit is 256 MiB.
@[unsafe]
pub fn prealloc_block_pool_set_limit(bytes i64) {
	$if prealloc {
		limit := if bytes < 0 { i64(0) } else { bytes }
		prealloc_block_pool_lock()
		g_prealloc_block_pool.max_bytes = limit
		g_prealloc_block_pool.has_max_bytes = true
		prealloc_block_pool_unlock()
		unsafe { prealloc_block_pool_release(limit) }
	}
}

// prealloc_block_pool_idle_bytes returns the bytes of freed arena blocks that
// are kept mapped for reuse at the moment.
pub fn prealloc_block_pool_idle_bytes() i64 {
	mut bytes := i64(0)
	$if prealloc {
		prealloc_block_pool_lock()
		bytes = g_prealloc_block_pool.bytes
		prealloc_block_pool_unlock()
	}
	return bytes
}

// prealloc_block_pool_free returns every pooled block to the OS.
@[unsafe]
fn prealloc_block_pool_free() {
	$if !windows && !freestanding && !vinix {
		prealloc_block_pool_lock()
		unsafe {
			for bin := 0; bin < prealloc_pool_bins; bin++ {
				base := bin * prealloc_pool_bin_slots
				for slot := 0; slot < g_prealloc_block_pool.counts[bin]; slot++ {
					C.munmap(g_prealloc_block_pool.starts[base + slot], uint(g_prealloc_block_pool.sizes[base + slot]))
				}
			}
		}
		prealloc_stats_add_mapped(-g_prealloc_block_pool.bytes)
		for bin := 0; bin < prealloc_pool_bins; bin++ {
			g_prealloc_block_pool.counts[bin] = 0
		}
		g_prealloc_block_pool.bytes = 0
		prealloc_block_pool_unlock()
	}
}

// prealloc_stats_add_mapped adds `delta` to the live mapped-storage counter.
// It is inlined to nothing unless -d prealloc_stats or -d prealloc_limits is
// set, so default builds pay no atomic cost on block map/unmap.
@[inline]
fn prealloc_stats_add_mapped(delta i64) {
	$if prealloc_stats ? {
		C.v_prealloc_atomic_add_i64(&g_prealloc_mapped_bytes, delta)
	} $else $if prealloc_limits ? {
		C.v_prealloc_atomic_add_i64(&g_prealloc_mapped_bytes, delta)
	}
}

// prealloc_stats_add_used adds `delta` to the live bumped-bytes counter.
// It is a no-op unless `-d prealloc_stats` is set.
@[if prealloc_stats ?]
fn prealloc_stats_add_used(delta i64) {
	C.v_prealloc_atomic_add_i64(&g_prealloc_used_bytes, delta)
}

// prealloc_stats_after_bump adds the bytes a bump allocation really moved,
// including the alignment padding before it. That padding is part of
// vmemory_block_used(), so leaving it out lets a scope rewind subtract more
// than was ever added and wrap the live counter.
@[inline]
fn prealloc_stats_after_bump(prev &u8, mb &VMemoryBlock) {
	$if prealloc_stats ? {
		prealloc_stats_add_used(i64(mb.current) - i64(prev))
	}
}

// prealloc_stats_add_block adds `delta` to the live block counter. It is
// inlined to nothing unless -d prealloc_stats is set.
@[inline]
fn prealloc_stats_add_block(delta i64) {
	$if prealloc_stats ? {
		C.v_prealloc_atomic_add_i64(&g_prealloc_block_count, delta)
	}
}

// prealloc_limit_allows reports whether mapping `additional` more bytes would
// stay within the configured cap. Pool reuse does not call this: pooled blocks
// are already counted in mapped_bytes, so they must not be rejected by a cap
// that only limits newly mapped storage.
@[inline]
fn prealloc_limit_allows(additional i64, report_limit bool) bool {
	$if prealloc_limits ? {
		limit := C.v_prealloc_atomic_load_i64(&g_prealloc_limit_bytes)
		if limit > 0 {
			mapped := C.v_prealloc_atomic_load_i64(&g_prealloc_mapped_bytes)
			if additional > limit - mapped {
				// A fallible allocation reports the rejection through its return value.
				if report_limit {
					prealloc_report_limit_hit(mapped, additional, limit)
				}
				return false
			}
		}
	}
	return true
}

// prealloc_set_limit caps the mapped arena storage at `bytes`. Zero removes
// the cap. The limit is checked only when a new block must be mapped, matching
// bumpalo semantics: shrinking it does not invalidate the current block.
// Call this before starting other threads; concurrent setters are not ordered.
@[unsafe]
pub fn prealloc_set_limit(bytes i64) {
	$if prealloc_limits ? {
		clamped := if bytes < 0 { i64(0) } else { bytes }
		current := C.v_prealloc_atomic_load_i64(&g_prealloc_limit_bytes)
		C.v_prealloc_atomic_add_i64(&g_prealloc_limit_bytes, clamped - current)
	}
}

// prealloc_limit returns the current mapped-storage cap, or zero when
// unlimited or when the program was built without `-d prealloc_limits`.
pub fn prealloc_limit() i64 {
	$if prealloc_limits ? {
		return C.v_prealloc_atomic_load_i64(&g_prealloc_limit_bytes)
	} $else {
		return 0
	}
}

// Round suggested caps up to 4 KiB, independently of the system page size.
const prealloc_cap_page = u64(4096)

// prealloc_cap_max bounds a suggestion to 4 EiB: the largest power of two that
// still fits the signed argument of prealloc_set_limit.
const prealloc_cap_max = u64(1) << 62

// prealloc_suggested_cap returns a mapped-storage cap for an observed reach:
// a quarter of headroom above `reach`, rounded up to a 4 KiB page, so the
// result can be passed to prealloc_set_limit. A zero reach suggests no cap.
// Values too large to grow saturate at 4 EiB.
@[inline]
fn prealloc_suggested_cap(reach u64) u64 {
	$if prealloc_stats ?|| prealloc_limits ? {
		if reach == 0 {
			return 0
		}
		if reach >= prealloc_cap_max {
			return prealloc_cap_max
		}
		target := reach + (reach + 3) / 4
		if target >= prealloc_cap_max {
			return prealloc_cap_max
		}
		return (target + prealloc_cap_page - 1) / prealloc_cap_page * prealloc_cap_page
	} $else {
		return 0
	}
}

// prealloc_report_limit_hit prints the state of a cap that just rejected an
// allocation. It writes to stderr directly instead of building a message, so
// the panic path does not reenter the arena it is reporting on.
@[if prealloc_limits ?]
fn prealloc_report_limit_hit(mapped i64, additional i64, limit i64) {
	// Use the same snapshot as the rejection. The rejected mapping has not
	// been added to the counter yet. Both counts are nonnegative i64 values.
	suggested := prealloc_suggested_cap(u64(mapped) + u64(additional))
	C.fprintf(C.stderr, c'prealloc: allocation limit exceeded: mapped: %lld bytes, limit: %lld bytes, requested mapping: %lld bytes, suggested cap >= %lld KB\n', mapped, limit, additional, i64(suggested / 1024))
}

// PreallocStats is a process-wide snapshot of instrumented arena allocations.
// Counters are populated only when the program is built with `-d prealloc_stats`.
pub struct PreallocStats {
pub:
	enabled          bool
	allocation_count u64 // cumulative malloc calls, as before
	allocated_bytes  u64 // cumulative bytes requested, as before
	mapped_bytes     u64 // storage still backed by the OS, incl. the recycle pool
	used_bytes       u64 // bytes bumped into live blocks (approximate with threads)
	block_count      u64 // live VMemoryBlock structs
}

// prealloc_stats_snapshot returns allocation totals across every prealloc
// thread and scoped arena in the process.
pub fn prealloc_stats_snapshot() PreallocStats {
	$if prealloc_stats ? {
		return PreallocStats{
			enabled:          true
			allocation_count: u64(C.v_prealloc_atomic_load_i64(&g_prealloc_allocation_count))
			allocated_bytes:  u64(C.v_prealloc_atomic_load_i64(&g_prealloc_allocated_bytes))
			mapped_bytes:     u64(C.v_prealloc_atomic_load_i64(&g_prealloc_mapped_bytes))
			used_bytes:       u64(C.v_prealloc_atomic_load_i64(&g_prealloc_used_bytes))
			block_count:      u64(C.v_prealloc_atomic_load_i64(&g_prealloc_block_count))
		}
	} $else {
		return PreallocStats{}
	}
}

@[heap]
struct VMemoryBlock {
mut:
	current &u8 = 0 // 8
	stop    &u8 = 0 // 8
	start   &u8 = 0 // 8
	// zero_until is the end of the region known to be zero (fresh mmap pages).
	// Calloc-sized bumps inside it need no memset.
	zero_until &u8 = 0 // 8
	// floor is the lowest address that a realloc may resize in place. An arena
	// temporary mark raises it, so memory from before the mark never grows into
	// or shrinks out of the memory that ending the mark rewinds.
	floor    &u8             = 0 // 8
	previous &VMemoryBlock   = 0 // 8
	next     &VMemoryBlock   = 0 // 8
	scope    &VPreallocScope = 0
	// Independent of the active scope chain. Protected by g_prealloc_live.lock.
	live_prev      &VMemoryBlock = 0
	live_next      &VMemoryBlock = 0
	min_block_size int
	// Runtime bookkeeping can temporarily bypass this thread's arena. Keep the
	// state on its TLS root so bootstrap compilers need no additional TLS global.
	heap_scope_depth int
	is_scope         bool
	mmap_allocated   bool
	// main_thread is set on the blocks of the main thread's arena, including
	// scopes nested in it. Worker arenas leave it clear: each worker maps its
	// own arena, so transparent huge pages multiply their resident memory.
	main_thread bool
	id          int // 4
	mallocs     int // 4
}

@[heap]
struct VPreallocRange {
mut:
	start uint
	stop  uint
}

// VCleanupEntry holds an explicit destructor registered on a prealloc scope.
// Entries come from libc malloc so they survive while the arena is torn down.
struct VCleanupEntry {
mut:
	cb   fn (voidptr)
	arg  voidptr
	next &VCleanupEntry = 0
}

@[heap]
struct VPreallocScope {
mut:
	previous &VMemoryBlock = 0
	first    &VMemoryBlock = 0
	// cleanup_head is LIFO; see prealloc_scope_on_cleanup.
	cleanup_head &VCleanupEntry = 0
	// saved_next holds the blocks that followed `previous` when this scope was
	// linked after it: a reentered parent scope keeps rewound blocks there.
	// Unlinking the scope restores them instead of dropping them from the chain.
	saved_next  &VMemoryBlock = 0
	min_address uint
	max_address uint
	ranges      &VPreallocRange = 0
	ranges_len  int
	ranges_cap  int
	// Accessed through the C `_i32` atomics (`&scope.refs` etc.) as 4-byte ints; keep
	// them i32 so the pointer passed to the atomic matches the C `int32_t*` and the
	// atomic operates on the real shared field (not a bridged temporary).
	refs           i32
	free_requested i32
	abandoned      i32
	finalized      i32
}

@[unsafe]
fn prealloc_scope_add_block(scope &VPreallocScope, block &VMemoryBlock) {
	if scope == unsafe { nil } || block == unsafe { nil } {
		return
	}
	unsafe {
		if scope.ranges_len == scope.ranges_cap {
			new_cap := if scope.ranges_cap == 0 { 8 } else { scope.ranges_cap * 2 }
			ranges := &VPreallocRange(C.realloc(scope.ranges, uint(new_cap) * sizeof(VPreallocRange)))
			vmemory_abort_on_nil(ranges, int(new_cap) * int(sizeof(VPreallocRange)))
			scope.ranges = ranges
			scope.ranges_cap = new_cap
		}
		start := uint(block.start)
		stop := uint(block.stop)
		mut insert := scope.ranges_len
		for insert > 0 && scope.ranges[insert - 1].start > start {
			scope.ranges[insert] = scope.ranges[insert - 1]
			insert--
		}
		scope.ranges[insert] = VPreallocRange{
			start: start
			stop:  stop
		}
		scope.ranges_len++
		if start < scope.min_address {
			scope.min_address = start
		}
		if stop > scope.max_address {
			scope.max_address = stop
		}
	}
}

// prealloc_scope_remove_block forgets `block`'s address range, before the
// block is freed while its scope lives on.
@[unsafe]
fn prealloc_scope_remove_block(scope &VPreallocScope, block &VMemoryBlock) {
	if scope == unsafe { nil } || block == unsafe { nil } {
		return
	}
	unsafe {
		start := uint(block.start)
		for i in 0 .. scope.ranges_len {
			if scope.ranges[i].start == start {
				for j := i; j + 1 < scope.ranges_len; j++ {
					scope.ranges[j] = scope.ranges[j + 1]
				}
				scope.ranges_len--
				break
			}
		}
		// Ranges are sorted by start and never overlap.
		if scope.ranges_len > 0 {
			scope.min_address = scope.ranges[0].start
			scope.max_address = scope.ranges[scope.ranges_len - 1].stop
		}
	}
}

fn vmemory_abort_on_nil(p voidptr, bytes int) {
	if unsafe { p == 0 } {
		$if freestanding {
			// This path must not allocate or depend on libc's stdio buffers.
			v_memory_panic = true
			eprint('could not allocate ')
			mut digits := [24]u8{}
			mut position := digits.len
			mut magnitude := if bytes < 0 { uint(0) - uint(bytes) } else { uint(bytes) }
			for {
				position--
				digits[position] = u8(magnitude % 10) + `0`
				magnitude /= 10
				if magnitude == 0 { break }
			}
			if bytes < 0 { eprint('-') }
			bare_eprint(&digits[position], u64(digits.len - position))
			eprint(' bytes\n')
		} $else {
			C.fprintf(C.stderr, c'could not allocate %td bytes\n', bytes)
		}
		exit(1)
	}
}

@[inline]
fn vmemory_effective_align(align int) int {
	default_align := int(prealloc_default_align)
	if align > default_align {
		return align
	}
	return default_align
}

@[inline; unsafe]
fn vmemory_align_up(ptr &u8, align int) &u8 {
	if align <= 1 {
		return ptr
	}
	addr := u64(ptr)
	alignment := u64(align)
	if alignment & (alignment - 1) == 0 {
		return unsafe { &u8((addr + alignment - 1) & ~(alignment - 1)) }
	}
	offset := addr % alignment
	if offset == 0 {
		return ptr
	}
	return unsafe { &u8(i64(addr + alignment - offset)) }
}

fn vmemory_block_used(mb &VMemoryBlock) i64 {
	return unsafe { i64(mb.current) - i64(mb.start) }
}

fn vmemory_block_size(mb &VMemoryBlock) i64 {
	return unsafe { i64(mb.stop) - i64(mb.start) }
}

@[unsafe]
fn prealloc_trace_scope(action &char, scope &VPreallocScope) {
	$if trace_prealloc ? {
		if scope == unsafe { nil } {
			C.fprintf(C.stderr, c'[trace_prealloc] scope %s scope=%p\n', action, scope)
			return
		}
		unsafe {
			mut blocks := 0
			mut used := i64(0)
			mut size := i64(0)
			mut mallocs := 0
			mut mb := scope.first
			for mb != 0 {
				blocks++
				used += vmemory_block_used(mb)
				size += vmemory_block_size(mb)
				mallocs += mb.mallocs
				mb = mb.next
			}
			C.fprintf(C.stderr, c'[trace_prealloc] scope %s scope=%p previous=%p first=%p blocks=%d used=%lld size=%lld mallocs=%d\n', action, scope, scope.previous, scope.first, blocks, used, size, mallocs)
		}
	}
}

@[unsafe]
fn vmemory_block_new(prev &VMemoryBlock, at_least int, align int) &VMemoryBlock {
	mb := unsafe { vmemory_block_new_sized(prev, at_least, align, int(prealloc_block_size), true) }
	if mb == unsafe { nil } {
		panic('prealloc allocation limit exceeded')
	}
	return mb
}

// prealloc_advise_hugepage sets the Linux transparent-huge-page advice for an
// arena block. Only the main thread's arena requests huge pages: worker arenas
// opt out explicitly, so a system-wide `always` THP policy does not grow them
// either. Blocks below the huge page size cannot contain one, so no advice is
// needed for them. The advice is advisory; failure is harmless.
@[inline]
fn prealloc_advise_hugepage(start voidptr, block_size int, main_thread bool) {
	$if linux && !freestanding && !vinix {
		if block_size >= 2 * 1024 * 1024 {
			// MADV_HUGEPAGE (14) cuts TLB misses on the main thread's large arenas;
			// MADV_NOHUGEPAGE (15) keeps worker arenas on regular pages, including a
			// recycled block that was hinted while the main thread owned it.
			C.madvise(start, uint(block_size), if main_thread { 14 } else { 15 })
		}
	}
}

// prealloc_block_set_main_thread moves a block of a reused scope to the huge page
// policy of the arena that the scope now belongs to. Storage from libc's
// allocator is left alone: its pages outlive the block and hold other data.
@[inline; unsafe]
fn prealloc_block_set_main_thread(block &VMemoryBlock, main_thread bool) {
	unsafe {
		mut mb := block
		if mb.main_thread == main_thread {
			return
		}
		mb.main_thread = main_thread
		if mb.mmap_allocated {
			prealloc_advise_hugepage(mb.start, int(vmemory_block_size(mb)), main_thread)
		}
	}
}

@[unsafe]
fn vmemory_block_new_sized(prev &VMemoryBlock, at_least int, align int, min_block_size int, report_limit bool) &VMemoryBlock {
	vmem_block_size := sizeof(VMemoryBlock)
	mut v := unsafe { &VMemoryBlock(C.calloc(1, vmem_block_size)) }
	vmemory_abort_on_nil(v, vmem_block_size)
	if unsafe { prev != 0 } {
		v.id = prev.id + 1
	}
	// A base block starts a thread's arena: the first base block ever created
	// belongs to the main thread. Scopes and grown blocks inherit the arena of
	// the block they extend, so a worker's arenas never inherit the hint.
	mut main_thread := false
	$if linux && !freestanding && !vinix {
		if unsafe { prev == 0 } {
			main_thread = C.v_prealloc_atomic_cas_i32(&g_prealloc_main_arena_claimed, 0, 1) != 0
		} else {
			main_thread = unsafe { prev.main_thread }
		}
	}
	v.main_thread = main_thread

	v.previous = prev
	if unsafe { prev != 0 } {
		prev.next = v
		v.is_scope = prev.is_scope
	}
	effective_min_block_size := if min_block_size > 0 {
		min_block_size
	} else {
		int(prealloc_block_size)
	}
	v.min_block_size = effective_min_block_size
	base_block_size := if at_least < effective_min_block_size {
		effective_min_block_size
	} else {
		at_least
	}
	mut block_size := if align > 0 {
		if base_block_size % align == 0 {
			base_block_size
		} else {
			base_block_size + align - (base_block_size % align)
		}
	} else {
		base_block_size
	}
	$if prealloc_trace_malloc ? {
		C.fprintf(C.stderr, c'vmemory_block_new id: %d, block_size: %lld, at_least: %lld, align: %lld\n', v.id, block_size, at_least, align)
	}

	fixed_align := if align <= 1 { 1 } else { align }
	// A pooled block is already counted in mapped_bytes; only fresh storage
	// obtained from the OS adds to the live mapped total.
	mut from_pool := false
	mut fresh_mmap := false
	$if windows {
		if !prealloc_limit_allows(i64(block_size), report_limit) {
			C.free(v)
			return unsafe { nil }
		}
		v.start = unsafe { C._aligned_malloc(block_size, fixed_align) }
	} $else {
		$if !freestanding && !vinix {
			if fixed_align <= int(prealloc_default_align) {
				$if !prealloc_no_recycle ? {
					pooled, pooled_size := unsafe { prealloc_block_pool_take(block_size) }
					if pooled != unsafe { nil } {
						// A larger pooled block is already resident; the extra bytes
						// cost nothing and the block returns to the pool whole.
						v.start = unsafe { &u8(pooled) }
						v.mmap_allocated = true
						from_pool = true
						block_size = pooled_size
						// A pooled block keeps the advice of the arena that freed it,
						// so bind it to this arena's owner again.
						prealloc_advise_hugepage(v.start, block_size, v.main_thread)
						$if prealloc_memset ? {
							unsafe { C.memset(v.start, int($d('prealloc_memset_value', 0)), block_size) }
						}
					}
				}
				if unsafe { v.start == 0 } {
					if !prealloc_limit_allows(i64(block_size), report_limit) {
						C.free(v)
						return unsafe { nil }
					}
					mut mmap_ptr := unsafe {
						C.mmap(0, uint(block_size), C.PROT_READ | C.PROT_WRITE, C.MAP_ANONYMOUS | C.MAP_PRIVATE, -1, 0)
					}
					$if !prealloc_no_recycle ? {
						if mmap_ptr == C.MAP_FAILED && C.errno == C.ENOMEM {
							// Cached blocks still count against process memory limits.
							// Release them when none is large enough for this request,
							// then retry before falling back to libc allocation.
							unsafe { prealloc_block_pool_free() }
							mmap_ptr = unsafe {
								C.mmap(0, uint(block_size), C.PROT_READ | C.PROT_WRITE, C.MAP_ANONYMOUS | C.MAP_PRIVATE, -1, 0)
							}
						}
					}
					if mmap_ptr != C.MAP_FAILED {
						v.start = &u8(mmap_ptr)
						v.mmap_allocated = true
						fresh_mmap = true
						prealloc_advise_hugepage(v.start, block_size, v.main_thread)
					}
				}
			}
		}
		if unsafe { v.start == 0 } {
			if !prealloc_limit_allows(i64(block_size), report_limit) {
				C.free(v)
				return unsafe { nil }
			}
			if fixed_align == 1 {
				v.start = unsafe { C.malloc(block_size) }
			} else {
				v.start = unsafe { C.aligned_alloc(fixed_align, block_size) }
			}
		}
	}
	vmemory_abort_on_nil(v.start, block_size)
	// With -d track_heap, report the block as one live allocation. The hook is
	// a no-op when the flag is off.
	_ht_alloc(v.start, block_size)
	$if prealloc_memset ? {
		unsafe { C.memset(v.start, int($d('prealloc_memset_value', 0)), block_size) }
	}
	v.stop = unsafe { &u8(i64(v.start) + block_size) }
	unsafe { prealloc_register_block(v) }
	v.current = v.start
	v.zero_until = if fresh_mmap { v.stop } else { v.start }
	$if prealloc_memset ? {
		// The debug memset may fill with a non-zero pattern.
		v.zero_until = v.start
	}
	if !from_pool {
		prealloc_stats_add_mapped(i64(block_size))
	}
	prealloc_stats_add_block(1)
	$if trace_prealloc ? {
		if v.is_scope {
			C.fprintf(C.stderr, c'[trace_prealloc] block alloc block=%p previous=%p id=%d size=%lld at_least=%lld align=%lld start=%p stop=%p\n', v, prev, v.id, block_size, at_least, align, v.start, v.stop)
		}
	}
	return v
}

@[inline; unsafe]
fn vmemory_block_current_or_new() &VMemoryBlock {
	unsafe {
		// The current block is thread-local. Fresh workers need a base arena
		// even when their first operation is a scoped allocation.
		mut mb := g_memory_block
		if _unlikely_(mb == nil) {
			mb = vmemory_block_init_thread()
		}
		return mb
	}
}

// prealloc_heap_begin selects ordinary heap allocation for runtime bookkeeping
// on this thread. End every scope in LIFO order, before invoking user callbacks
// or changing/freeing the current arena. Allocations released or resized inside
// this scope must also belong to the ordinary heap, not a preallocated arena.
@[inline; unsafe]
pub fn prealloc_heap_begin() voidptr {
	unsafe {
		mut block := vmemory_block_current_or_new()
		block.heap_scope_depth++
		return block
	}
}

// prealloc_heap_end restores the allocation policy saved by prealloc_heap_begin.
// The token is valid only on the same thread while its arena remains current.
@[inline; unsafe]
pub fn prealloc_heap_end(token voidptr) {
	unsafe {
		mut block := g_memory_block
		if block == nil || voidptr(block) != token || block.heap_scope_depth == 0 {
			panic('invalid prealloc heap scope')
		}
		block.heap_scope_depth--
	}
}

@[inline]
fn prealloc_heap_active() bool {
	block := g_memory_block
	return block != unsafe { nil } && block.heap_scope_depth != 0
}

// Keep thread initialization and block growth out of the allocation fast path.
@[noinline; unsafe]
fn vmemory_block_init_thread() &VMemoryBlock {
	unsafe {
		mut mb := vmemory_block_new(nil, int(prealloc_block_size), 0)
		g_memory_block = mb
		return mb
	}
}

@[noinline; unsafe]
fn vmemory_block_grow(previous &VMemoryBlock, n int, align int, report_limit bool) ?&VMemoryBlock {
	unsafe {
		was_scope := previous.is_scope
		scope := previous.scope
		// A scope reentered by prealloc_scope_reenter keeps the blocks it grew into
		// before, rewound. Continue in the next one that fits instead of mapping and
		// faulting in a fresh block.
		old_next := previous.next
		if was_scope && scope != 0 {
			mut candidate := old_next
			for candidate != 0 && candidate.is_scope && candidate.scope == scope {
				aligned := vmemory_align_up(candidate.current, align)
				if i64(candidate.stop) - i64(aligned) >= n {
					g_memory_block = candidate
					return candidate
				}
				candidate = candidate.next
			}
		}
		mut min_block_size := if previous.min_block_size > 0 {
			previous.min_block_size
		} else {
			int(prealloc_block_size)
		}
		if was_scope && min_block_size < int(prealloc_scope_block_size) * 4 {
			// Scopes that outgrow one block tend to keep growing: doubling
			// the block size (256K..4M) turns a 100-block scope into ~10
			// blocks, cutting refill and map/unmap churn per batch.
			min_block_size *= 2
		}
		mut mb := vmemory_block_new_sized(previous, n, align, min_block_size, report_limit)
		if mb == unsafe { nil } {
			return none
		}
		mb.is_scope = was_scope
		mb.scope = scope
		// Keep any reusable blocks after the new one: the scope frees its chain.
		if old_next != 0 && was_scope && old_next.is_scope && old_next.scope == scope {
			mb.next = old_next
			old_next.previous = mb
		}
		if scope != 0 {
			prealloc_scope_add_block(scope, mb)
		}
		g_memory_block = mb
		return mb
	}
}

@[inline; unsafe]
fn vmemory_block_malloc(n int, align int) &u8 {
	return unsafe { vmemory_block_malloc_aligned(n, vmemory_effective_align(align)) }
}

// Byte buffers can use alignment 1; general allocations retain the default alignment.
@[inline; unsafe]
fn vmemory_block_malloc_aligned(n int, align int) &u8 {
	unsafe {
		// Read the thread-local block pointer ONCE per call: it only stores
		// which block is current, and the bump updates go through the block
		// itself. Thread-local access can be a library call (cc -O0 TLS,
		// pthread-key emulation), so the fast path must not repeat it.
		mut mb := vmemory_block_current_or_new()
		if _unlikely_(mb.heap_scope_depth != 0) {
			// Over-aligned memdup uses its ordinary aligned allocation path.
			return vcalloc_heap(n)
		}
		$if prealloc_trace_malloc ? {
			C.fprintf(C.stderr, c'vmemory_block_malloc g_memory_block.id: %d, n: %lld align: %d\n', mb.id, n, align)
		}
		mut prev := mb.current
		mut current := vmemory_align_up(mb.current, align)
		remaining := i64(mb.stop) - i64(current)
		if _unlikely_(remaining < n) {
			mb = vmemory_block_grow(mb, n, align, true) or {
				panic('prealloc allocation limit exceeded')
				return unsafe { nil }
			}
			prev = mb.current
			current = vmemory_align_up(mb.current, align)
		}
		res := &u8(current)
		mb.current = current
		mb.current += n
		prealloc_stats_after_bump(prev, mb)
		$if prealloc_stats ? {
			mb.mallocs++
			C.v_prealloc_atomic_add_i64(&g_prealloc_allocation_count, 1)
			C.v_prealloc_atomic_add_i64(&g_prealloc_allocated_bytes, i64(n))
		} $else {
			$if trace_prealloc ? {
				mb.mallocs++
			}
		}
		$if prealloc_trace_malloc ? {
			if mb.is_scope {
				used := vmemory_block_used(mb)
				size := vmemory_block_size(mb)
				C.fprintf(C.stderr, c'[trace_prealloc] alloc block=%p ptr=%p size=%lld align=%lld used=%lld/%lld mallocs=%d\n', mb, res, n, align, used, size, mb.mallocs)
			}
		}
		return res
	}
}

@[unsafe]
fn vmemory_block_free(mb &VMemoryBlock) {
	unsafe { prealloc_unregister_block(mb) }
	if C.v_prealloc_atomic_load_i32(&g_prealloc_keep_freed) != 0 {
		// The process is about to end (see prealloc_keep_freed_memory): keep the
		// block mapped. Its header is still released: nothing refers to it once
		// its scope is freed, and LeakSanitizer reports it as a leak otherwise.
		C.free(mb)
		return
	}
	$if trace_prealloc ? {
		if mb.is_scope {
			C.fprintf(C.stderr, c'[trace_prealloc] block free block=%p id=%d start=%p used=%lld size=%lld mallocs=%d\n', mb, mb.id, mb.start, vmemory_block_used(mb), vmemory_block_size(mb), mb.mallocs)
		}
	}
	$if windows {
		// Warning! On windows, we always use _aligned_free to free memory.
		C._aligned_free(mb.start)
		_ht_free(mb.start)
	} $else {
		$if !freestanding && !vinix {
			if mb.mmap_allocated {
				size := vmemory_block_size(mb)
				mut recycled := false
				$if !prealloc_no_recycle ? {
					recycled = unsafe { prealloc_block_pool_put(mb.start, int(size)) }
				}
				if !recycled {
					$if prealloc_trace_recycle ? {
						C.fprintf(C.stderr, c'[recycle-miss] size=%lld\n', size)
					}
					C.munmap(mb.start, uint(size))
					// Recycled blocks stay mapped, so they remain counted until
					// prealloc_block_pool_free releases them.
					prealloc_stats_add_mapped(-size)
				}
				// The tracker sees the block freed on reuse or on unmap.
				_ht_free(mb.start)
			} else {
				C.free(mb.start)
				prealloc_stats_add_mapped(-i64(vmemory_block_size(mb)))
				_ht_free(mb.start)
			}
		} $else {
			C.free(mb.start)
			prealloc_stats_add_mapped(-i64(vmemory_block_size(mb)))
			_ht_free(mb.start)
		}
	}
	prealloc_stats_add_used(-i64(vmemory_block_used(mb)))
	prealloc_stats_add_block(-1)
	C.free(mb)
}

@[unsafe]
fn vmemory_block_free_after(marker &VMemoryBlock) {
	if marker == unsafe { nil } {
		return
	}
	unsafe {
		mut mb := marker.next
		marker.next = nil
		vmemory_block_free_chain(mb)
	}
}

@[unsafe]
fn vmemory_block_free_chain(first &VMemoryBlock) {
	unsafe {
		mut mb := first
		for mb != 0 {
			next := mb.next
			vmemory_block_free(mb)
			mb = next
		}
	}
}

// prealloc_thread_cleanup releases the current thread's arena. Generated
// wrappers call it after void-returning spawned work.
@[unsafe]
pub fn prealloc_thread_cleanup() {
	unsafe {
		for g_memory_block != nil {
			block := g_memory_block
			g_memory_block = g_memory_block.previous
			vmemory_block_free(block)
		}
	}
}

/////////////////////////////////////////////////

@[unsafe]
fn prealloc_vinit() {
	$if prealloc_trace_vinit ? {
		C.fprintf(C.stderr, c'prealloc_vinit started\n')
	}
	unsafe {
		// Global initializers can allocate before builtin_init. Keep their root
		// attached so thread/process cleanup also releases those early blocks.
		vmemory_block_current_or_new()
		at_exit(prealloc_vcleanup) or {}
	}
}

@[unsafe]
fn prealloc_vcleanup() {
	$if prealloc_trace_vcleanup ? {
		C.fprintf(C.stderr, c'prealloc_vcleanup started\n')
	}
	$if prealloc_stats ? {
		// Note: we do 2 loops here, because string interpolation
		// in the first loop may still use g_memory_block
		// The second loop however should *not* allocate at all.
		mut nr_mallocs := i64(0)
		mut total_used := i64(0)
		mut mb := g_memory_block
		for unsafe { mb != 0 } {
			nr_mallocs += mb.mallocs
			used := i64(mb.current) - i64(mb.start)
			total_used += used
			remaining := i64(mb.stop) - i64(mb.current)
			size := i64(mb.stop) - i64(mb.start)
			C.fprintf(C.stderr, c'> freeing mb: %16p, mb.id: %3d | size: %10lld | rem: %10lld | start: %16p | current: %16p | used: %10lld bytes | mallocs: %6d\n', mb, mb.id, size, remaining, mb.start, mb.current, used, mb.mallocs)
			mb = mb.previous
		}
		C.fprintf(C.stderr, c'> nr_mallocs: %lld, total_used: %lld bytes\n', nr_mallocs, total_used)
		mapped := C.v_prealloc_atomic_load_i64(&g_prealloc_mapped_bytes)
		limit := C.v_prealloc_atomic_load_i64(&g_prealloc_limit_bytes)
		reach := if mapped > 0 { u64(mapped) } else { u64(0) }
		suggested := prealloc_suggested_cap(reach)
		C.fprintf(C.stderr, c'> mapped: %lld bytes, limit: %lld bytes, suggested cap >= %lld KB\n', mapped, limit, i64(suggested / 1024))
	}
	$if prealloc_dump ? {
		C.fprintf(C.stderr, c'prealloc_vcleanup dumping memory contents ...\n')
		mut start := g_memory_block
		unsafe {
			for start.previous != 0 {
				start = start.previous
			}
			C.fprintf(C.stderr, c'prealloc_vcleanup      start: %p\n', start)
			C.fprintf(C.stderr, c'prealloc_vcleanup   start.id: %d\n', start.id)
			C.fprintf(C.stderr, c'prealloc_vcleanup start.next: %p\n', start.next)

			mut total_used := u64(0)
			path := $d('memdumpfile', 'memdump.bin')
			C.fprintf(C.stderr, c'prealloc_vcleanup dumping process memory to path: %s\n', path.str)
			stream := C.fopen(path.str, c'wb')
			mut mb := start
			for {
				used := u64(mb.current) - u64(mb.start)
				total_used += used
				C.fprintf(C.stderr, c'prealloc_vcleanup dumping mb: %p, mb.id: %d, used: %10lld bytes\n', mb, mb.id, used)

				mut ptr := mb.start
				mut remaining_bytes := int(used)
				mut x := int(0)
				for remaining_bytes > 0 {
					x = int(C.fwrite(ptr, 1, remaining_bytes, stream))
					ptr += x
					remaining_bytes -= x
				}

				if mb.next == 0 {
					break
				}
				mb = mb.next
			}
			C.fclose(stream)
			C.fprintf(C.stderr, c'prealloc_vcleanup total dump size in bytes: %lld\n', total_used)
		}
	}
	if g_prealloc_keep_at_exit {
		return
	}
	unsafe {
		prealloc_thread_cleanup()
		prealloc_block_pool_free()
	}
}

// prealloc_keep_memory_at_exit makes the exit handler leave the arenas of the
// main thread mapped. The OS reclaims them at process exit with less work than
// unmapping each block. Only call it from programs that end with the process.
@[unsafe]
pub fn prealloc_keep_memory_at_exit() {
	g_prealloc_keep_at_exit = true
}

// prealloc_keep_freed_memory makes the arena blocks freed from now on stay
// mapped as well, on every thread. Call it once the process is about to end
// and little will be allocated any more: returning the blocks of the last
// stages to the OS costs page-table work for every resident page, and the OS
// reclaims the whole address space at exit with less. Nothing is reused after
// this call, so it also implies prealloc_keep_memory_at_exit. Release threads
// that are still freeing blocks read the flag atomically; whichever value one
// of them sees, its block is either returned or kept, both of which are fine.
@[unsafe]
pub fn prealloc_keep_freed_memory() {
	C.v_prealloc_atomic_store_i32(&g_prealloc_keep_freed, 1)
	g_prealloc_keep_at_exit = true
}

// prealloc_scope_begin starts a nested arena on the current thread. All V
// allocations after this call use the nested arena until `prealloc_scope_end`.
// The returned scope can be passed across threads and later freed with
// `prealloc_scope_free_after`, which is useful when a response buffer outlives
// the request handler thread.
@[unsafe]
pub fn prealloc_scope_begin() voidptr {
	unsafe {
		scope := &VPreallocScope(C.calloc(1, sizeof(VPreallocScope)))
		vmemory_abort_on_nil(scope, sizeof(VPreallocScope))
		scope.previous = vmemory_block_current_or_new()
		scope.saved_next = scope.previous.next
		scope.first = vmemory_block_new_sized(scope.previous, int(prealloc_scope_block_size), 0, int(prealloc_scope_block_size), true)
		if scope.first == unsafe { nil } {
			C.free(scope)
			panic('prealloc allocation limit exceeded')
		}
		scope.first.is_scope = true
		scope.first.scope = scope
		scope.min_address = uint(scope.first.start)
		scope.max_address = uint(scope.first.stop)
		prealloc_scope_add_block(scope, scope.first)
		g_memory_block = scope.first
		prealloc_trace_scope(c'begin', scope)
		return scope
	}
}

@[unsafe]
pub fn prealloc_scope_checkpoint(label &char) {
	$if trace_prealloc ? {
		unsafe {
			if g_memory_block == 0 || !g_memory_block.is_scope {
				return
			}
			mut blocks := 0
			mut used := i64(0)
			mut size := i64(0)
			mut mallocs := 0
			mut first := g_memory_block
			for first.previous != 0 && first.previous.is_scope {
				first = first.previous
			}
			mut mb := first
			for mb != 0 {
				blocks++
				used += vmemory_block_used(mb)
				size += vmemory_block_size(mb)
				mallocs += mb.mallocs
				mb = mb.next
			}
			C.fprintf(C.stderr, c'[trace_prealloc] checkpoint label=%s first=%p current=%p blocks=%d used=%lld size=%lld mallocs=%d\n', label, first, g_memory_block, blocks, used, size, mallocs)
		}
	}
}

// prealloc_scope_on_cleanup registers `cb(arg)` to run when `scope_ptr` is
// finally freed (end / free_after / last release). Callbacks run LIFO and
// must not allocate from the scope being torn down. Reentering a scope drops
// registered callbacks without running them, since their arguments are
// invalidated. Abandoning a scope also drops them without running. Callbacks
// registered from inside a destructor are dropped (freed, not run) to keep the
// teardown finite. Without the define the registration call is a no-op.
@[if prealloc_cleanup ?]
pub fn prealloc_scope_on_cleanup(scope_ptr voidptr, cb fn (voidptr), arg voidptr) {
	$if prealloc {
		if scope_ptr == unsafe { nil } {
			return
		}
		unsafe {
			scope := &VPreallocScope(scope_ptr)
			entry := &VCleanupEntry(C.malloc(sizeof(VCleanupEntry)))
			vmemory_abort_on_nil(entry, sizeof(VCleanupEntry))
			entry.cb = cb
			entry.arg = arg
			entry.next = scope.cleanup_head
			scope.cleanup_head = entry
		}
	}
}

@[unsafe]
fn prealloc_scope_run_cleanup(scope &VPreallocScope) {
	mut entry := scope.cleanup_head
	scope.cleanup_head = unsafe { nil }
	for entry != unsafe { nil } {
		next := entry.next
		entry.cb(entry.arg)
		C.free(entry)
		entry = next
	}
	// A callback may have registered another one; drop it without running so
	// teardown stays finite and no entry is leaked.
	prealloc_scope_clear_cleanup(scope)
}

@[unsafe]
fn prealloc_scope_clear_cleanup(scope &VPreallocScope) {
	mut entry := scope.cleanup_head
	scope.cleanup_head = unsafe { nil }
	for entry != unsafe { nil } {
		next := entry.next
		C.free(entry)
		entry = next
	}
}

@[unsafe]
fn prealloc_scope_free_blocks(scope &VPreallocScope) {
	if scope == unsafe { nil } {
		return
	}
	unsafe {
		prealloc_scope_run_cleanup(scope)
		if scope.previous != 0 {
			prealloc_scope_unlink(scope)
		}
		vmemory_block_free_chain(scope.first)
	}
}

@[unsafe]
fn prealloc_scope_request_free(scope &VPreallocScope, abandoned bool) {
	if scope == unsafe { nil } {
		return
	}
	unsafe {
		if abandoned {
			C.v_prealloc_atomic_store_i32(&scope.abandoned, 1)
		}
		C.v_prealloc_atomic_store_i32(&scope.free_requested, 1)
		prealloc_scope_finish_if_ready(scope)
	}
}

@[unsafe]
fn prealloc_scope_finish_if_ready(scope &VPreallocScope) {
	if scope == unsafe { nil } {
		return
	}
	unsafe {
		if C.v_prealloc_atomic_load_i32(&scope.free_requested) == 0 {
			return
		}
		if C.v_prealloc_atomic_load_i32(&scope.refs) != 0 {
			return
		}
		if C.v_prealloc_atomic_cas_i32(&scope.finalized, 0, 1) == 0 {
			return
		}
		if C.v_prealloc_atomic_load_i32(&scope.abandoned) == 0 {
			prealloc_scope_free_blocks(scope)
		} else {
			// Ownership was transferred to user code; callbacks would destroy
			// values the new owner still needs.
			prealloc_scope_clear_cleanup(scope)
		}
		C.free(scope.ranges)
		C.free(scope)
	}
}

// prealloc_scope_unlink detaches the scope's blocks from the block it was
// linked after, and reattaches the blocks that followed that block before.
@[unsafe]
fn prealloc_scope_unlink(scope &VPreallocScope) {
	unsafe {
		previous := scope.previous
		saved_next := scope.saved_next
		previous.next = saved_next
		if saved_next != 0 {
			saved_next.previous = previous
		}
		scope.saved_next = nil
	}
}

@[unsafe]
fn prealloc_scope_detach_current(scope &VPreallocScope) {
	if scope == unsafe { nil } {
		return
	}
	unsafe {
		previous := scope.previous
		if previous != 0 {
			prealloc_scope_unlink(scope)
		}
		if g_memory_block != 0 && g_memory_block.is_scope && g_memory_block.scope == scope {
			g_memory_block = previous
		}
		scope.previous = nil
	}
}

// prealloc_scope_retain_current keeps the current scoped arena alive after the
// owner calls `prealloc_scope_end`/`prealloc_scope_free_after`. It is used by
// generated `spawn` wrappers so detached threads can safely receive arguments
// allocated in a request arena.
@[unsafe]
pub fn prealloc_scope_retain_current() voidptr {
	$if prealloc {
		unsafe {
			if g_memory_block == 0 || !g_memory_block.is_scope || g_memory_block.scope == 0 {
				return nil
			}
			scope := g_memory_block.scope
			C.v_prealloc_atomic_add_i32(&scope.refs, 1)
			$if trace_prealloc ? {
				prealloc_trace_scope(c'retain', scope)
			}
			return scope
		}
	} $else {
		return unsafe { nil }
	}
}

@[unsafe]
pub fn prealloc_scope_release(scope_ptr voidptr) {
	$if prealloc {
		if scope_ptr == unsafe { nil } {
			return
		}
		unsafe {
			scope := &VPreallocScope(scope_ptr)
			C.v_prealloc_atomic_add_i32(&scope.refs, -1)
			$if trace_prealloc ? {
				prealloc_trace_scope(c'release', scope)
			}
			prealloc_scope_finish_if_ready(scope)
		}
	}
}

// prealloc_scope_end frees a nested arena and restores the current thread arena
// to the state before `prealloc_scope_begin`.
@[unsafe]
pub fn prealloc_scope_end(scope_ptr voidptr) {
	if scope_ptr == unsafe { nil } {
		return
	}
	unsafe {
		scope := &VPreallocScope(scope_ptr)
		prealloc_trace_scope(c'end', scope)
		prealloc_scope_detach_current(scope)
		prealloc_scope_request_free(scope, false)
	}
}

// prealloc_scope_leave restores the current thread arena without freeing the
// scoped blocks. Call this before another thread takes ownership of the scope.
@[unsafe]
pub fn prealloc_scope_leave(scope_ptr voidptr) {
	if scope_ptr == unsafe { nil } {
		return
	}
	unsafe {
		scope := &VPreallocScope(scope_ptr)
		prealloc_trace_scope(c'leave', scope)
		prealloc_scope_detach_current(scope)
	}
}

// prealloc_scope_reenter makes a scope that was left (see
// `prealloc_scope_leave`) current again with all of its blocks rewound, so a
// caller that processes a sequence of batches can reuse memory that is already
// mapped instead of freeing the scope and faulting in a new one for every batch.
// Blocks beyond the first `keep_bytes` are freed. Everything allocated in the
// scope before is invalidated. The calling thread may differ from the one that
// left the scope; the scope then grows through the calling thread's arena
// caches. It returns false,
// leaving the scope untouched, when the scope is still current, retained by
// another owner, or already being freed; the caller then starts a new scope.
@[unsafe]
pub fn prealloc_scope_reenter(scope_ptr voidptr, keep_bytes int) bool {
	$if prealloc {
		if scope_ptr == unsafe { nil } {
			return false
		}
		unsafe {
			mut scope := &VPreallocScope(scope_ptr)
			if scope.previous != 0 || scope.first == 0
				|| C.v_prealloc_atomic_load_i32(&scope.refs) != 0
				|| C.v_prealloc_atomic_load_i32(&scope.free_requested) != 0
				|| C.v_prealloc_atomic_load_i32(&scope.abandoned) != 0
				|| C.v_prealloc_atomic_load_i32(&scope.finalized) != 0 {
				return false
			}
			parent := vmemory_block_current_or_new()
			// Pointers from the previous batch are invalid after rewind, so any
			// registered callbacks would reference dead values.
			prealloc_scope_clear_cleanup(scope)
			// Keep the first blocks, up to `keep_bytes`, for reuse; free the rest.
			mut kept := int(0)
			mut last_kept := &VMemoryBlock(nil)
			mut mb := scope.first
			for mb != 0 && mb.is_scope && mb.scope == scope {
				size := int(vmemory_block_size(mb))
				if last_kept != 0 && kept + size > keep_bytes {
					break
				}
				prealloc_stats_add_used(-i64(vmemory_block_used(mb)))
				mb.current = mb.start
				// Rewound storage may be dirty, so calloc must zero it again.
				mb.zero_until = mb.start
				mb.floor = mb.start
				prealloc_block_set_main_thread(mb, parent.main_thread)
				kept += size
				last_kept = mb
				mb = mb.next
			}
			if mb != 0 {
				last_kept.next = nil
				for mb != 0 && mb.is_scope && mb.scope == scope {
					next := mb.next
					prealloc_scope_remove_block(scope, mb)
					vmemory_block_free(mb)
					mb = next
				}
			}
			scope.previous = parent
			scope.saved_next = parent.next
			parent.next = scope.first
			scope.first.previous = parent
			g_memory_block = scope.first
			prealloc_trace_scope(c'reenter', scope)
			return true
		}
	}
	return false
}

// prealloc_scope_rejoin makes a scope that was left (see `prealloc_scope_leave`)
// current again without rewinding it, so its earlier allocations stay valid.
// Allocation continues in the last block of the scope that holds data. It
// returns false, leaving the scope untouched, when the scope is still current
// or is being freed.
@[unsafe]
fn prealloc_scope_rejoin(scope_ptr voidptr) bool {
	$if prealloc {
		if scope_ptr == unsafe { nil } {
			return false
		}
		unsafe {
			mut scope := &VPreallocScope(scope_ptr)
			if scope.previous != 0 || scope.first == 0
				|| C.v_prealloc_atomic_load_i32(&scope.free_requested) != 0
				|| C.v_prealloc_atomic_load_i32(&scope.abandoned) != 0
				|| C.v_prealloc_atomic_load_i32(&scope.finalized) != 0 {
				return false
			}
			parent := vmemory_block_current_or_new()
			mut mb := scope.first
			for mb != 0 && mb.is_scope && mb.scope == scope {
				prealloc_block_set_main_thread(mb, parent.main_thread)
				mb = mb.next
			}
			scope.previous = parent
			scope.saved_next = parent.next
			parent.next = scope.first
			scope.first.previous = parent
			g_memory_block = prealloc_scope_tail(scope)
			prealloc_trace_scope(c'rejoin', scope)
			return true
		}
	}
	return false
}

// prealloc_scope_tail returns the last block of `scope` that holds data, or
// its first block. The blocks after it are empty, so this is where the scope
// continues to allocate when it is not the current one.
@[unsafe]
fn prealloc_scope_tail(scope &VPreallocScope) &VMemoryBlock {
	unsafe {
		mut tail := scope.first
		mut mb := scope.first
		for mb != 0 && mb.is_scope && mb.scope == scope {
			if mb.current != mb.start {
				tail = mb
			}
			mb = mb.next
		}
		return tail
	}
}

// prealloc_scope_rewind_to releases the memory that `scope` allocated after
// `cursor` in `block`, keeping its blocks for reuse. A nil `block` rewinds the
// whole scope. When the scope is current, allocation continues at the mark.
@[unsafe]
fn prealloc_scope_rewind_to(scope &VPreallocScope, block &VMemoryBlock, cursor &u8) {
	unsafe {
		mut mb := scope.first
		if block != 0 {
			if !block.is_scope || block.scope != scope || i64(cursor) < i64(block.start)
				|| i64(cursor) > i64(block.current) {
				panic('arena: temporary scope mark does not belong to this arena')
			}
			prealloc_stats_add_used(i64(cursor) - i64(block.current))
			block.current = cursor
			if i64(block.zero_until) > i64(cursor) {
				block.zero_until = cursor
			}
			// Marks still open start at or below `cursor`.
			if i64(block.floor) > i64(cursor) {
				block.floor = cursor
			}
			mb = block.next
		}
		for mb != 0 && mb.is_scope && mb.scope == scope {
			prealloc_stats_add_used(-i64(vmemory_block_used(mb)))
			mb.current = mb.start
			mb.zero_until = mb.start
			mb.floor = mb.start
			mb = mb.next
		}
		cur := g_memory_block
		if cur != 0 && cur.is_scope && cur.scope == scope {
			g_memory_block = if block != 0 { block } else { scope.first }
		}
	}
}

// prealloc_scope_suspend temporarily makes the parent of the active nested
// arena current. The returned state must be passed to
// `prealloc_scope_resume` before the nested arena is left or freed.
@[unsafe]
pub fn prealloc_scope_suspend(scope_ptr voidptr) voidptr {
	if scope_ptr == unsafe { nil } {
		return unsafe { nil }
	}
	unsafe {
		scope := &VPreallocScope(scope_ptr)
		current := g_memory_block
		if current == nil || current.scope != scope || scope.previous == nil {
			return nil
		}
		parent := scope.previous
		parent.next = nil
		scope.first.previous = nil
		scope.previous = nil
		g_memory_block = parent
		return current
	}
}

// prealloc_scope_resume restores a nested arena suspended with
// `prealloc_scope_suspend`, attaching it after any parent blocks allocated
// while it was suspended.
@[unsafe]
pub fn prealloc_scope_resume(scope_ptr voidptr, state voidptr) {
	if scope_ptr == unsafe { nil } || state == unsafe { nil } {
		return
	}
	unsafe {
		scope := &VPreallocScope(scope_ptr)
		current := &VMemoryBlock(state)
		parent := g_memory_block
		if current.scope != scope || scope.previous != nil || parent == nil {
			return
		}
		parent.next = scope.first
		scope.first.previous = parent
		scope.previous = parent
		g_memory_block = current
	}
}

// prealloc_scope_owns reports whether ptr points into an allocation block owned
// by scope_ptr. It lets arena users promote only escaping fields instead of
// deep-cloning every object reachable from a scoped operation.
@[inline; unsafe]
pub fn prealloc_scope_owns(scope_ptr voidptr, ptr voidptr) bool {
	if scope_ptr == unsafe { nil } || ptr == unsafe { nil } {
		return false
	}
	unsafe {
		scope := &VPreallocScope(scope_ptr)
		address := uint(ptr)
		if address < scope.min_address || address >= scope.max_address {
			return false
		}
		mut lo := 0
		mut hi := scope.ranges_len
		for lo < hi {
			mid := lo + (hi - lo) / 2
			if scope.ranges[mid].start <= address {
				lo = mid + 1
			} else {
				hi = mid
			}
		}
		if lo == 0 {
			return false
		}
		// Read the field in place: copying the @[heap] range struct into a local
		// would heap-allocate on every probe, and callers probe once per AST node.
		return address < scope.ranges[lo - 1].stop
	}
}

// prealloc_scope_unowned_interval returns the bounds `lo` and `hi` of the widest
// address interval around ptr that holds no block of scope_ptr, or `0, 0` when
// scope_ptr owns ptr. A caller probing many nearby pointers of a settled scope
// can skip prealloc_scope_owns for every one that falls in `[lo, hi)`.
@[unsafe]
pub fn prealloc_scope_unowned_interval(scope_ptr voidptr, ptr voidptr) (uint, uint) {
	if scope_ptr == unsafe { nil } {
		return 0, ~uint(0)
	}
	unsafe {
		scope := &VPreallocScope(scope_ptr)
		address := uint(ptr)
		mut lo := 0
		mut hi := scope.ranges_len
		for lo < hi {
			mid := lo + (hi - lo) / 2
			if scope.ranges[mid].start <= address {
				lo = mid + 1
			} else {
				hi = mid
			}
		}
		if lo > 0 && address < scope.ranges[lo - 1].stop {
			return 0, 0
		}
		gap_lo := if lo > 0 { scope.ranges[lo - 1].stop } else { uint(0) }
		gap_hi := if lo < scope.ranges_len { scope.ranges[lo].start } else { ~uint(0) }
		return gap_lo, gap_hi
	}
}

// prealloc_scope_address_range returns the lowest and one-past-highest
// addresses of the blocks owned by scope_ptr, so callers probing many pointers
// can reject most of them before the per-block search in prealloc_scope_owns.
@[inline; unsafe]
pub fn prealloc_scope_address_range(scope_ptr voidptr) (uint, uint) {
	if scope_ptr == unsafe { nil } {
		return 0, 0
	}
	unsafe {
		scope := &VPreallocScope(scope_ptr)
		return scope.min_address, scope.max_address
	}
}

// prealloc_scope_allocated_size returns the total bytes in the allocation blocks
// owned by scope_ptr. The scope must be settled: no thread may add or remove blocks
// during the query. A nil scope returns zero; size overflow saturates at uint's max.
@[unsafe]
pub fn prealloc_scope_allocated_size(scope_ptr voidptr) uint {
	if scope_ptr == unsafe { nil } {
		return 0
	}
	unsafe {
		scope := &VPreallocScope(scope_ptr)
		mut total := uint(0)
		for i in 0 .. scope.ranges_len {
			bytes := scope.ranges[i].stop - scope.ranges[i].start
			if bytes > ~uint(0) - total {
				return ~uint(0)
			}
			total += bytes
		}
		return total
	}
}

// prealloc_scope_abandon restores the current thread arena and intentionally
// leaks the scoped blocks. It is only for APIs that transfer request state to
// user code without providing a close hook yet.
@[unsafe]
pub fn prealloc_scope_abandon(scope_ptr voidptr) {
	if scope_ptr == unsafe { nil } {
		return
	}
	unsafe {
		scope := &VPreallocScope(scope_ptr)
		prealloc_trace_scope(c'abandon', scope)
		prealloc_scope_leave(scope_ptr)
		prealloc_scope_request_free(scope, true)
	}
}

// prealloc_scope_free_after frees a nested arena from a marker without touching
// the caller's thread-local arena pointer. Use this when another thread finishes
// sending data that was allocated in the request thread.
@[unsafe]
pub fn prealloc_scope_free_after(scope_ptr voidptr) {
	if scope_ptr == unsafe { nil } {
		return
	}
	unsafe {
		scope := &VPreallocScope(scope_ptr)
		prealloc_trace_scope(c'free-after', scope)
		prealloc_scope_request_free(scope, false)
	}
}

// A suspended or retained scope can outlive its link to the active thread.
// Index live blocks independently so v_realloc can distinguish them from
// ordinary heap allocations. Only block creation, release and lookup take the
// lock. Bump allocation and scope switches do not touch the index.
struct VPreallocLiveBlocks {
mut:
	lock i32
	head &VMemoryBlock = 0
}

__global g_prealloc_live VPreallocLiveBlocks

@[inline]
fn prealloc_live_lock() {
	for C.v_prealloc_atomic_cas_i32(&g_prealloc_live.lock, 0, 1) == 0 {
	}
}

@[inline]
fn prealloc_live_unlock() {
	// The GCC store fallback is acquire-only. A successful CAS also releases.
	C.v_prealloc_atomic_cas_i32(&g_prealloc_live.lock, 1, 0)
}

@[unsafe]
fn prealloc_register_block(mb &VMemoryBlock) {
	prealloc_live_lock()
	unsafe {
		mb.live_next = g_prealloc_live.head
		if mb.live_next != nil {
			mb.live_next.live_prev = mb
		}
		g_prealloc_live.head = mb
	}
	prealloc_live_unlock()
}

@[unsafe]
fn prealloc_unregister_block(mb &VMemoryBlock) {
	prealloc_live_lock()
	unsafe {
		if mb.live_prev == nil {
			g_prealloc_live.head = mb.live_next
		} else {
			mb.live_prev.live_next = mb.live_next
		}
		if mb.live_next != nil {
			mb.live_next.live_prev = mb.live_prev
		}
	}
	prealloc_live_unlock()
}

// The caller keeps the allocation alive. Only the range, not the block
// pointer, may escape the lock. -1 denotes memory outside every live block.
@[unsafe]
fn prealloc_block_available(ptr &u8) int {
	mut available := -1
	prealloc_live_lock()
	unsafe {
		mut mb := g_prealloc_live.head
		for mb != nil {
			if uint(ptr) >= uint(mb.start) && uint(ptr) < uint(mb.stop) {
				available = int(uint(mb.stop) - uint(ptr))
				break
			}
			mb = mb.live_next
		}
	}
	prealloc_live_unlock()
	return available
}

@[inline; unsafe]
fn prealloc_malloc(n int) &u8 {
	return unsafe { vmemory_block_malloc(n, 0) }
}

@[unsafe]
fn prealloc_realloc(old_data &u8, old_size int, new_size int) &u8 {
	unsafe {
		mut mb := g_memory_block
		if mb != nil && old_data != nil && old_size >= 0 && new_size >= 0
			&& old_data + old_size == mb.current && old_data >= mb.floor {
			new_end := old_data + new_size
			if new_end <= mb.stop {
				mb.current = new_end
				// Rewinding into storage the bumped region had already passed
				// invalidates the known-zero boundary: bytes past the new end
				// may hold old data, so calloc must zero them again even when
				// the block came from fresh mmap pages.
				if i64(mb.zero_until) > i64(new_end) {
					mb.zero_until = new_end
				}
				$if prealloc_stats ? {
					mb.mallocs++
					C.v_prealloc_atomic_add_i64(&g_prealloc_allocation_count, 1)
					C.v_prealloc_atomic_add_i64(&g_prealloc_allocated_bytes, i64(new_size))
					prealloc_stats_add_used(i64(new_size - old_size))
				} $else {
					$if trace_prealloc ? {
						mb.mallocs++
					}
				}
				return old_data
			}
		}
	}
	new_ptr := unsafe { vmemory_block_malloc(new_size, 0) }
	min_size := if old_size < new_size { old_size } else { new_size }
	// Growing an empty buffer passes a nil `old_data`; memcpy requires a valid
	// pointer even for a zero-length copy.
	if old_data != unsafe { nil } && min_size > 0 {
		unsafe { C.memcpy(new_ptr, old_data, min_size) }
	}
	// realloc invalidates the old buffer once its contents have been copied.
	if old_size > 0 {
		unsafe { prealloc_discard_pages(old_data, uint(old_size)) }
	}
	return new_ptr
}

@[inline; unsafe]
fn prealloc_calloc(n int) &u8 {
	new_ptr := unsafe { vmemory_block_malloc(n, 0) }
	unsafe {
		mb := g_memory_block
		// Fresh mmap pages are already zero; only recycled or rewound storage
		// needs a memset.
		if i64(new_ptr) + i64(n) > i64(mb.zero_until) {
			C.memset(new_ptr, 0, n)
		}
	}
	return new_ptr
}

@[unsafe]
fn prealloc_malloc_align(n int, align int) &u8 {
	return unsafe { vmemory_block_malloc(n, align) }
}

// vmemory_block_try_malloc_aligned mirrors the bump fast path but returns
// none instead of aborting when the limit prevents a new block.
@[inline; unsafe]
fn vmemory_block_try_malloc_aligned(n int, align int) ?&u8 {
	unsafe {
		mut mb := vmemory_block_current_or_new()
		$if prealloc_trace_malloc ? {
			C.fprintf(C.stderr, c'vmemory_block_try_malloc g_memory_block.id: %d, n: %lld align: %d\n', mb.id, n, align)
		}
		mut prev := mb.current
		mut current := vmemory_align_up(mb.current, align)
		remaining := i64(mb.stop) - i64(current)
		if remaining < n {
			mb = vmemory_block_grow(mb, n, align, false) or { return none }
			prev = mb.current
			current = vmemory_align_up(mb.current, align)
		}
		res := &u8(current)
		mb.current = current
		mb.current += n
		prealloc_stats_after_bump(prev, mb)
		$if prealloc_stats ? {
			mb.mallocs++
			C.v_prealloc_atomic_add_i64(&g_prealloc_allocation_count, 1)
			C.v_prealloc_atomic_add_i64(&g_prealloc_allocated_bytes, i64(n))
		} $else {
			$if trace_prealloc ? {
				mb.mallocs++
			}
		}
		return res
	}
}

// prealloc_try_malloc allocates `n` bytes from the current arena, or returns
// none when `-d prealloc_limits` is set and a new block would exceed the cap.
// A zero-length request also returns none. The ordinary `malloc` keeps
// aborting on exhaustion; this is the recoverable variant.
@[unsafe]
pub fn prealloc_try_malloc(n int) ?&u8 {
	$if prealloc {
		if n <= 0 {
			return none
		}
		return unsafe { vmemory_block_try_malloc_aligned(n, vmemory_effective_align(0)) }
	} $else {
		return none
	}
}

// prealloc_try_calloc is the zeroing variant of prealloc_try_malloc.
@[unsafe]
pub fn prealloc_try_calloc(n int) ?&u8 {
	ptr := unsafe { prealloc_try_malloc(n) } or { return none }
	unsafe {
		mb := g_memory_block
		if i64(ptr) + i64(n) > i64(mb.zero_until) {
			C.memset(ptr, 0, n)
		}
	}
	return ptr
}

// PreallocChunk describes one allocation block owned by a prealloc scope.
pub struct PreallocChunk {
pub:
	start    voidptr
	used     u64
	capacity u64
}

// PreallocChunkIter walks the blocks of a settled prealloc scope without
// allocating. Do not mutate the scope while the iterator is in use.
pub struct PreallocChunkIter {
mut:
	scope   voidptr
	current voidptr
}

// prealloc_scope_chunk_iter returns an iterator over the blocks of `scope_ptr`.
// The scope must be settled: no thread may add or remove blocks during iteration.
@[unsafe]
pub fn prealloc_scope_chunk_iter(scope_ptr voidptr) PreallocChunkIter {
	$if prealloc {
		if scope_ptr == unsafe { nil } {
			return PreallocChunkIter{}
		}
		unsafe {
			scope := &VPreallocScope(scope_ptr)
			return PreallocChunkIter{
				scope:   scope_ptr
				current: scope.first
			}
		}
	} $else {
		return PreallocChunkIter{}
	}
}

// next returns the next block of the scope, or none when the walk is done.
@[unsafe]
pub fn (mut it PreallocChunkIter) next() ?PreallocChunk {
	$if prealloc {
		if it.current == unsafe { nil } {
			return none
		}
		unsafe {
			scope := &VPreallocScope(it.scope)
			mut mb := &VMemoryBlock(it.current)
			for mb != 0 && (!mb.is_scope || mb.scope != scope) {
				mb = mb.next
			}
			if mb == 0 {
				it.current = unsafe { nil }
				return none
			}
			chunk := PreallocChunk{
				start:    mb.start
				used:     u64(vmemory_block_used(mb))
				capacity: u64(vmemory_block_size(mb))
			}
			it.current = mb.next
			return chunk
		}
	} $else {
		return none
	}
}

// prealloc_current_chunk_capacity returns the free bytes in the calling
// thread's current allocation block, or zero when no block is initialized.
pub fn prealloc_current_chunk_capacity() u64 {
	$if prealloc {
		unsafe {
			mb := g_memory_block
			if mb == unsafe { nil } {
				return 0
			}
			return u64(i64(mb.stop) - i64(mb.current))
		}
	} $else {
		return 0
	}
}

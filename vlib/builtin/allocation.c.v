@[has_globals]
module builtin

const memory_failure_message = 'memory allocation failure'

// v_memory_panic will be true, *only* when a call to malloc/realloc/vcalloc etc could not succeed.
// In that situation, functions that are registered with at_exit(), should be able to limit their
// activity accordingly, by checking this flag.
// The V compiler itself for example registers a function with at_exit(), for showing timers.
// Without a way to distinguish, that we are in a memory panic, that would just display a second panic,
// which would be less clear to the user.
__global v_memory_panic = false

@[noreturn]
fn _memory_panic(fname string, size int) {
	v_memory_panic = true
	// Note: do not use string interpolation here at all, since string interpolation itself allocates
	eprint(fname)
	eprint('(')
	$if freestanding || vinix || v2_native_windows_pe_minimal ? {
		eprint('size') // TODO: use something more informative here
	} $else {
		C.fprintf(C.stderr, c'%p', voidptr(size))
	}
	if size < 0 {
		eprint(' < 0')
	}
	eprintln(')')
	if g_panic_state.top != unsafe { nil } && !g_panic_state.memory_record_active {
		panic_allocation_failure(memory_failure_message)
	}
	$if freestanding {
		// Panic formatting can allocate and fail recursively during OOM.
		eprintln('memory allocation failure')
		exit(1)
	}
	panic(memory_failure_message)
}

__global total_m = i64(0)

// Opt-in heap allocation hooks, enabled with `-d track_heap`. When the flag is
// set, every heap allocation calls `vheap_alloc(ptr, size)` and every free calls
// `vheap_free(ptr)`; link an external profiler / leak tracker that implements
// them to observe live allocations at runtime. The `@[if track_heap ?]` attribute
// compiles the hooks to no-ops (zero cost) when the flag is off.
//
// With -prealloc the hooks are reported at *block* granularity instead:
// vheap_alloc fires when an arena block is mapped (or taken from the recycle
// pool) and vheap_free when it is returned or recycled. Individual bump
// allocations inside the block are not reported, so trackers should treat a
// block as one live allocation.
//
// The free hook only fires on the manual-free path, so under a GC the
// collector reclaims blocks with no matching hook and they would be reported
// as permanently live. Reject that combination at C compile time rather than
// emit misleading stats. The guard is emitted as C preprocessor code so
// `-cross` can still preserve conditional C.
#if defined(CUSTOM_DEFINE_track_heap) && (defined(_VGCBOEHM) || defined(CUSTOM_DEFINE_gcboehm))
#error "-d track_heap requires manual memory management; rebuild with -gc none"
#endif

#if defined(CUSTOM_DEFINE_track_heap) && defined(CUSTOM_DEFINE_vgc)
#error "-d track_heap requires manual memory management; rebuild with -gc none"
#endif

fn C.vheap_alloc(p voidptr, n u64)
fn C.vheap_free(p voidptr)

$if android {
	fn C.posix_memalign(memptr &voidptr, alignment uint, size uint) i32
}

@[if track_heap ?]
fn _ht_alloc(p &u8, n int) {
	// A failed request creates no live allocation for a profiler to record.
	if p != unsafe { nil } { C.vheap_alloc(p, u64(n)) }
}

@[if track_heap ?]
fn _ht_free(p voidptr) {
	C.vheap_free(p)
}

// malloc dynamically allocates a `n` bytes block of memory on the heap.
// malloc returns a `byteptr` pointing to the memory address of the allocated space.
// unlike the `calloc` family of functions - malloc will not zero the memory block.
@[inline; unsafe]
pub fn malloc(n int) &u8 {
	$if trace_malloc ? {
		total_m += n
		C.fprintf(C.stderr, c'_v_malloc %6d total %10d\n', n, total_m)
		// print_backtrace()
	}
	if n < 0 {
		_memory_panic(@FN, n)
	} else if n == 0 {
		return &u8(unsafe { nil })
	}
	mut res := &u8(unsafe { nil })
	$if !prealloc && !no_builtin_arena ? {
		// A scoped arena of the current thread (see arena_notd_no_builtin_arena.c.v)
		// serves first. Under -prealloc the arena's scope already is the current
		// block, so the direct prealloc path below is the same hop.
		if _unlikely_(C.atomic_load_u32(&g_arena_hooks_ready) != 0) {
			res = g_arena_alloc_hook(n, 0)
			if res != 0 {
				return res
			}
		}
	}
	$if checked_unsafe && !gcboehm && !vgc && !prealloc ? {
		return cu_alloc(n)
	}
	$if prealloc {
		return unsafe { prealloc_malloc(n) }
	} $else $if vgc ? {
		unsafe {
			res = &u8(vgc_malloc(uint(n)))
		}
	} $else $if gcboehm ? {
		unsafe {
			res = C.GC_MALLOC(n)
		}
	} $else $if freestanding {
		// todo: is this safe to call malloc there? We export __malloc as malloc and it uses dlmalloc behind the scenes
		// so theoretically it is safe
		res = unsafe { __malloc(uint(n)) }
	} $else {
		$if windows {
			// Warning! On windows, we always use _aligned_malloc to allocate memory.
			// This ensures that we can later free the memory with _aligned_free
			// without needing to track whether the memory was originally allocated
			// by malloc or _aligned_malloc.
			res = unsafe { C._aligned_malloc(n, 1) }
		} $else {
			res = unsafe { C.malloc(n) }
		}
	}
	if res == 0 {
		_memory_panic(@FN, n)
	}
	$if debug_malloc ? {
		// Fill in the memory with something != 0 i.e. `M`, so it is easier to spot
		// when the calling code wrongly relies on it being zeroed.
		unsafe { C.memset(res, 0x4D, n) }
	}
	_ht_alloc(res, n)
	return res
}

// malloc_noscan allocates n bytes that do not contain garbage-collected pointers.
@[inline; unsafe]
pub fn malloc_noscan(n int) &u8 {
	$if trace_malloc ? {
		total_m += n
		C.fprintf(C.stderr, c'malloc_noscan %6d total %10d\n', n, total_m)
		// print_backtrace()
	}
	if n < 0 {
		_memory_panic(@FN, n)
	}
	mut res := &u8(unsafe { nil })
	$if !prealloc && !no_builtin_arena ? {
		if _unlikely_(C.atomic_load_u32(&g_arena_hooks_ready) != 0) {
			res = g_arena_alloc_hook(n, 0)
			if res != 0 {
				return res
			}
		}
	}
	$if checked_unsafe && !gcboehm && !vgc && !prealloc ? {
		return cu_alloc(n)
	}
	$if prealloc {
		return unsafe { prealloc_malloc(n) }
	} $else $if vgc ? {
		unsafe {
			res = &u8(vgc_malloc_noscan(uint(n)))
		}
	} $else $if gcboehm ? {
		$if gcboehm_opt ? {
			unsafe {
				res = C.GC_MALLOC_ATOMIC(n)
			}
		} $else {
			unsafe {
				res = C.GC_MALLOC(n)
			}
		}
	} $else $if freestanding {
		res = unsafe { __malloc(uint(n)) }
	} $else {
		$if windows {
			// Warning! On windows, we always use _aligned_malloc to allocate memory.
			// This ensures that we can later free the memory with _aligned_free
			// without needing to track whether the memory was originally allocated
			// by malloc or _aligned_malloc.
			res = unsafe { C._aligned_malloc(n, 1) }
		} $else {
			res = unsafe { C.malloc(n) }
		}
	}
	if res == 0 {
		_memory_panic(@FN, n)
	}
	$if debug_malloc ? {
		// Fill in the memory with something != 0 i.e. `M`, so it is easier to spot
		// when the calling code wrongly relies on it being zeroed.
		unsafe { C.memset(res, 0x4D, n) }
	}
	_ht_alloc(res, n)
	return res
}

// String contents contain bytes only, including when a string view starts at an
// unaligned offset. Keep normal allocator hooks and tracing on their existing path.
@[inline; unsafe]
fn malloc_string_buffer(n int) &u8 {
	$if prealloc && !trace_malloc ? {
		if n < 0 {
			_memory_panic('malloc_noscan', n)
		}
		return unsafe { vmemory_block_malloc_aligned(n, 1) }
	}
	$if vgc && !trace_malloc ? {
		// Callers overwrite the bytes they use, as with malloc_noscan under the
		// other collectors, so skip vgc's zero fill on the noscan span. An active
		// scoped arena keeps its malloc_noscan path.
		$if !no_builtin_arena ? {
			if _unlikely_(C.atomic_load_u32(&g_arena_hooks_ready) != 0) {
				return unsafe { malloc_noscan(n) }
			}
		}
		if n < 0 {
			_memory_panic('malloc_noscan', n)
		} else if n == 0 {
			return &u8(unsafe { nil })
		}
		return unsafe { &u8(vgc_malloc_noscan_opts(uint(n), false)) }
	}
	return unsafe { malloc_noscan(n) }
}

// For string builders that overwrite every byte (including the terminator) of
// the n-byte buffer. Under VGC the buffer lives on a noscan span, so leftover
// bytes are never traced; other backends keep the zeroing allocator.
@[inline; unsafe]
fn malloc_string_buffer_uninit(n int) &u8 {
	$if prealloc && !builtin_arena ?&& !trace_malloc ? {
		if n < 0 {
			_memory_panic('malloc_noscan_uninit', n)
		}
		return unsafe { vmemory_block_malloc_aligned(n, 1) }
	}
	return unsafe { malloc_noscan_uninit(n) }
}

@[inline; unsafe]
fn malloc_uninit(n int) &u8 {
	if n < 0 {
		_memory_panic(@FN, n)
	} else if n == 0 {
		return &u8(unsafe { nil })
	}
	$if vgc ? {
		return unsafe { &u8(vgc_malloc_typed_opts(uint(n), 0, 0, false)) }
	}
	return malloc(n)
}

@[inline; unsafe]
fn malloc_noscan_uninit(n int) &u8 {
	if n < 0 {
		_memory_panic(@FN, n)
	} else if n == 0 {
		return &u8(unsafe { nil })
	}
	$if vgc ? {
		return unsafe { &u8(vgc_malloc_noscan_opts(uint(n), false)) }
	}
	return malloc_noscan(n)
}

@[inline]
fn __at_least_one(how_many u64) u64 {
	// handle the case for allocating memory for empty structs, which have sizeof(EmptyStruct) == 0
	// in this case, just allocate a single byte, avoiding the panic for malloc(0)
	if how_many == 0 {
		return 1
	}
	return how_many
}

// malloc_uncollectable dynamically allocates a `n` bytes block of memory
// on the heap, which will NOT be garbage-collected (but its contents will).
@[unsafe]
pub fn malloc_uncollectable(n int) &u8 {
	$if trace_malloc ? {
		total_m += n
		C.fprintf(C.stderr, c'malloc_uncollectable %6d total %10d\n', n, total_m)
		// print_backtrace()
	}
	if n < 0 {
		_memory_panic(@FN, n)
	}

	mut res := &u8(unsafe { nil })
	$if !prealloc && !no_builtin_arena ? {
		// Arena chunks are uncollectable with the Boehm GC too. Under -prealloc
		// the scope's current block is used directly below instead.
		if _unlikely_(C.atomic_load_u32(&g_arena_hooks_ready) != 0) {
			res = g_arena_alloc_hook(n, 0)
			if res != 0 {
				return res
			}
		}
	}
	$if checked_unsafe && !gcboehm && !vgc && !prealloc ? {
		return cu_alloc(n)
	}
	$if prealloc {
		return unsafe { prealloc_malloc(n) }
	} $else $if vgc ? {
		unsafe {
			res = &u8(vgc_malloc(uint(n)))
		}
	} $else $if gcboehm ? {
		unsafe {
			res = C.GC_MALLOC_UNCOLLECTABLE(n)
		}
	} $else $if freestanding {
		res = unsafe { __malloc(uint(n)) }
	} $else {
		$if windows {
			// Warning! On windows, we always use _aligned_malloc to allocate memory.
			// This ensures that we can later free the memory with _aligned_free
			// without needing to track whether the memory was originally allocated
			// by malloc or _aligned_malloc.
			res = unsafe { C._aligned_malloc(n, 1) }
		} $else {
			res = unsafe { C.malloc(n) }
		}
	}
	if res == 0 {
		_memory_panic(@FN, n)
	}
	$if debug_malloc ? {
		// Fill in the memory with something != 0 i.e. `M`, so it is easier to spot
		// when the calling code wrongly relies on it being zeroed.
		unsafe { C.memset(res, 0x4D, n) }
	}
	_ht_alloc(res, n)
	return res
}

// v_realloc resizes the memory block `b` with `n` bytes.
// The `b byteptr` must be a pointer to an existing memory block
// previously allocated with `malloc` or `vcalloc`.
// Please, see also realloc_data, and use it instead if possible.
@[unsafe]
pub fn v_realloc(b &u8, n int) &u8 {
	$if trace_realloc ? {
		C.fprintf(C.stderr, c'v_realloc %6d\n', n)
	}
	mut new_ptr := &u8(unsafe { nil })
	$if !prealloc && !no_builtin_arena ? {
		// Arena memory never reaches the C allocator; see arena_realloc.
		if _unlikely_(C.atomic_load_u32(&g_arena_hooks_ready) != 0) {
			new_ptr = g_arena_realloc_hook(b, -1, n)
			if new_ptr != 0 {
				return new_ptr
			}
		}
	}
	$if checked_unsafe && !gcboehm && !vgc && !prealloc ? {
		return cu_realloc(b, n)
	}
	$if prealloc {
		if !prealloc_heap_active() {
			if b == unsafe { nil } {
				return unsafe { malloc(n) }
			}
			// The old size is unknown here (unlike realloc_data). Copy at most the
			// bytes up to the end of the prealloc block that holds `b`, so growing
			// never reads past mapped memory; they include the whole old buffer.
			mut copy_len := n
			available := unsafe { prealloc_block_available(b) }
			if available >= 0 && available < copy_len {
				copy_len = available
			}
			new_ptr = unsafe { malloc(n) }
			// The new buffer can follow `b` in the same block, inside the copied range.
			// The old buffer ends before it, so stop there and let the ranges overlap.
			gap := u64(new_ptr) - u64(b)
			if u64(new_ptr) > u64(b) && gap < u64(copy_len) {
				copy_len = int(gap)
			}
			if copy_len > 0 {
				unsafe { C.memmove(new_ptr, b, copy_len) }
			}
			// Only realloc_data knows how many bytes it can safely copy.
			panic('v_realloc with -prealloc requires known old size; use realloc_data')
		}
	}
	$if vgc ? {
		new_ptr = unsafe { &u8(vgc_realloc(b, uint(n))) }
	} $else $if gcboehm ? {
		new_ptr = unsafe { C.GC_REALLOC(b, n) }
	} $else {
		$if windows {
			// Warning! On windows, we always use _aligned_realloc to reallocate memory.
			// This ensures that we can later free the memory with _aligned_free
			// without needing to track whether the memory was originally allocated
			// by malloc or _aligned_malloc/_aligned_realloc.
			new_ptr = unsafe { C._aligned_realloc(b, n, 1) }
		} $else {
			new_ptr = unsafe { C.realloc(b, n) }
		}
	}
	if new_ptr == 0 {
		_memory_panic(@FN, n)
	}
	// realloc(nil, …) means "allocate", not "free then allocate" (the stbi
	// STBI_REALLOC path forwards null `b` here), so only report a free when there
	// was a real prior block — mirrors the nil guard in free().
	if b != unsafe { nil } {
		_ht_free(b)
	}
	_ht_alloc(new_ptr, n)
	return new_ptr
}

// realloc_data resizes the memory block pointed by `old_data` to `new_size`
// bytes. `old_data` must be a pointer to an existing memory block, previously
// allocated with `malloc` or `vcalloc`, of size `old_data`.
// realloc_data returns a pointer to the new location of the block.
// Note: if you know the old data size, it is preferable to call `realloc_data`,
// instead of `v_realloc`, at least during development, because `realloc_data`
// can make debugging easier, when you compile your program with
// `-d debug_realloc`.
@[unsafe]
pub fn realloc_data(old_data &u8, old_size int, new_size int) &u8 {
	$if trace_realloc ? {
		C.fprintf(C.stderr, c'realloc_data old_size: %6d new_size: %6d\n', old_size, new_size)
	}
	$if prealloc {
		if !prealloc_heap_active() {
			return unsafe { prealloc_realloc(old_data, old_size, new_size) }
		}
	}
	$if !no_builtin_arena ? {
		// Arena memory never reaches the C allocator; see arena_realloc.
		if _unlikely_(C.atomic_load_u32(&g_arena_hooks_ready) != 0) {
			arena_ptr := g_arena_realloc_hook(old_data, old_size, new_size)
			if arena_ptr != 0 {
				return arena_ptr
			}
		}
	}
	$if checked_unsafe && !gcboehm && !vgc && !prealloc && !freestanding && !v_bare_libc ? {
		return cu_realloc(old_data, new_size)
	}
	$if debug_realloc ? {
		// Note: this is slower, but helps debugging memory problems.
		// The main idea is to always force reallocating:
		// 1) allocate a new memory block
		// 2) copy the old to the new
		// 3) fill the old with 0x57 (`W`)
		// 4) free the old block
		// => if there is still a pointer to the old block somewhere
		//    it will point to memory that is now filled with 0x57.
		unsafe {
			new_ptr := malloc(new_size)
			min_size := if old_size < new_size { old_size } else { new_size }
			C.memcpy(new_ptr, old_data, min_size)
			C.memset(old_data, 0x57, old_size)
			free(old_data)
			return new_ptr
		}
	}
	mut nptr := &u8(unsafe { nil })
	$if vgc ? {
		nptr = unsafe { &u8(vgc_realloc(old_data, uint(new_size))) }
	} $else $if gcboehm ? {
		nptr = unsafe { C.GC_REALLOC(old_data, new_size) }
	} $else $if v_bare_libc ? {
		// Keep libc's realloc symbol and allocation domain intact for C callers.
		nptr = unsafe { C.realloc(old_data, new_size) }
	} $else $if freestanding {
		// the freestanding runtime (builtin/freestanding.c.v or linux_bare)
		// provides realloc/1 in place of the libc call
		nptr = unsafe { &u8(realloc(old_data, uint(new_size))) }
	} $else {
		$if windows {
			// Warning! On windows, we always use _aligned_realloc to reallocate memory.
			// This ensures that we can later free the memory with _aligned_free
			// without needing to track whether the memory was originally allocated
			// by malloc or _aligned_malloc/_aligned_realloc.
			nptr = unsafe { C._aligned_realloc(old_data, new_size, 1) }
		} $else {
			nptr = unsafe { C.realloc(old_data, new_size) }
		}
	}
	if nptr == 0 {
		_memory_panic(@FN, int(new_size))
	}
	// realloc(nil, …) means "allocate"; don't report a free with no prior block.
	if old_data != unsafe { nil } {
		_ht_free(old_data)
	}
	_ht_alloc(nptr, int(new_size))
	return nptr
}

// checked_zero_allocation rejects an unsuccessful nonempty backing allocation
// before the result reaches zeroing, allocation hooks, or user code.
@[inline]
fn checked_zero_allocation(ptr voidptr, n int) &u8 {
	if _unlikely_(isnil(ptr)) && n > 0 { _memory_panic('vcalloc', n) }
	return unsafe { &u8(ptr) }
}

// vcalloc dynamically allocates a zeroed `n` bytes block of memory on the heap.
// vcalloc returns a `byteptr` pointing to the memory address of the allocated space.
// vcalloc checks for negative values given in `n`.
@[inline]
pub fn vcalloc(n int) &u8 {
	return vcalloc_impl(n, true)
}

// vcalloc_impl shares V's zeroed allocation path with explicit heap allocators.
// use_arena is a constant at each call site; opting out never changes thread-local state.
@[inline]
fn vcalloc_impl(n int, use_arena bool) &u8 {
	return vcalloc_scoped_impl(n, use_arena, true, false)
}

// vcalloc_heap allocates zeroed, scanned memory through the configured GC or
// manual heap, bypassing scoped arenas and preallocation. It does not change
// the current allocator and does not root the returned pointer for the caller.
// Keep a live reference while using it. Zero returns nil; negative sizes panic.
@[inline]
pub fn vcalloc_heap(n int) &u8 {
	return vcalloc_scoped_impl(n, false, false, false)
}

// vcalloc_heap_nothrow allocates like vcalloc_heap and returns nil if allocation fails.
pub fn vcalloc_heap_nothrow(n int) &u8 {
	return vcalloc_scoped_impl(n, false, false, true)
}

@[inline]
fn vcalloc_scoped_impl(n int, use_arena bool, use_prealloc bool, can_fail bool) &u8 {
	$if trace_vcalloc ? {
		total_m += n
		C.fprintf(C.stderr, c'vcalloc %6d total %10d\n', n, total_m)
	}
	if n < 0 {
		_memory_panic('vcalloc', n)
	} else if n == 0 {
		return &u8(unsafe { nil })
	}
	$if !prealloc && !no_builtin_arena ? {
		if use_arena && _unlikely_(C.atomic_load_u32(&g_arena_hooks_ready) != 0) {
			arena_ptr := g_arena_alloc_hook(n, 0)
			if arena_ptr != 0 {
				// Reset arenas reuse their memory, so it is not zeroed.
				unsafe { C.memset(arena_ptr, 0, n) }
				return arena_ptr
			}
		}
	}
	$if checked_unsafe && !gcboehm && !vgc && !prealloc ? {
		return cu_calloc(n, can_fail)
	}
	$if prealloc {
		if use_prealloc {
			return unsafe { prealloc_calloc(n) }
		}
	}
	mut ptr := &u8(unsafe { nil })
	$if vgc ? {
		ptr = unsafe { &u8(vgc_calloc(uint(n))) }
	} $else $if gcboehm ? {
		ptr = unsafe { C.GC_MALLOC(n) }
	} $else {
		$if windows {
			// Warning! On windows, we always use _aligned_malloc to allocate memory.
			// This ensures that we can later free the memory with _aligned_free
			// without needing to track whether the memory was originally allocated
			// by malloc or _aligned_malloc/_aligned_realloc/_aligned_recalloc.
			ptr = unsafe { C._aligned_malloc(n, 1) }
		} $else $if freestanding {
			// route through the freestanding runtime instead of the libc calloc
			ptr = unsafe { &u8(__calloc(1, uint(n))) }
		} $else {
			ptr = unsafe { C.calloc(1, n) }
		}
	}
	// Fallible callers must see nil before zeroing or reporting a live allocation.
	if _unlikely_(isnil(ptr)) {
		if !can_fail { _memory_panic('vcalloc', n) }
		return unsafe { nil }
	}
	$if !vgc ?&& !gcboehm ? {
		$if windows {
			unsafe { C.memset(ptr, 0, n) }
		}
		_ht_alloc(ptr, n)
	}
	return ptr
}

// special versions of the above that allocate memory which is not scanned
// for pointers (but is collected) when the Boehm garbage collection is used
@[inline]
pub fn vcalloc_noscan(n int) &u8 {
	$if trace_vcalloc ? {
		total_m += n
		C.fprintf(C.stderr, c'vcalloc_noscan %6d total %10d\n', n, total_m)
	}
	$if prealloc {
		return unsafe { prealloc_calloc(n) }
	} $else $if vgc ? {
		if n < 0 {
			_memory_panic(@FN, n)
		}
		return checked_zero_allocation(unsafe { vgc_calloc_noscan(uint(n)) }, n)
	} $else $if gcboehm ? {
		if n < 0 {
			_memory_panic(@FN, n)
		}
		$if !no_builtin_arena ? {
			if _unlikely_(C.atomic_load_u32(&g_arena_hooks_ready) != 0) && n > 0 {
				arena_ptr := g_arena_alloc_hook(n, 0)
				if arena_ptr != 0 {
					unsafe { C.memset(arena_ptr, 0, n) }
					return arena_ptr
				}
			}
		}
		$if gcboehm_opt ? {
			res := checked_zero_allocation(unsafe { C.GC_MALLOC_ATOMIC(n) }, n)
			if n > 0 { unsafe { C.memset(res, 0, n) } }
			return res
		} $else {
			return checked_zero_allocation(unsafe { C.GC_MALLOC(n) }, n)
		}
	} $else {
		return unsafe { vcalloc(n) }
	}
	return &u8(unsafe { nil }) // not reached, TODO: remove when V's checker is improved
}

// free allows for manually freeing memory allocated at the address `ptr`.
@[unsafe]
pub fn free(ptr voidptr) {
	unsafe { free_impl(ptr, true) }
}

// vfree_heap releases memory from vcalloc_heap using the configured GC/manual
// release policy, bypassing preallocation's free no-op. It does not change the
// current allocator. Only pass a live ordinary-heap allocation, once; nil is valid.
// GC modes retain their normal free policy, and arenas still own their storage.
@[unsafe]
pub fn vfree_heap(ptr voidptr) {
	unsafe { free_impl(ptr, false) }
}

@[inline; unsafe]
fn free_impl(ptr voidptr, use_prealloc bool) {
	$if trace_free ? {
		C.fprintf(C.stderr, c'free ptr: %p\n', ptr)
	}
	$if builtin_free_nop ? {
		return
	}
	if ptr == unsafe { 0 } {
		$if trace_free_nulls ? {
			C.fprintf(C.stderr, c'free null ptr\n', ptr)
		}
		$if trace_free_nulls_break ? {
			break_if_debugger_attached()
		}
		return
	}
	// `none__` is a process-wide singleton IError used by option/results to
	// represent "no error object". Self-hosted builds can still route that
	// sentinel through explicit cleanup paths under `-gc none`, so ignore it.
	none_err := &C.IError(&none__)
	if ptr == none_err._object {
		return
	}
	// `error_sentinel` is likewise a cached, non-owning singleton IError (see
	// chan_option_result.v). Under `-autofree`, const cleanup frees every IError
	// const's boxed object, and the sentinel can also be copied/re-exported
	// (`const my_err = error_sentinel`), so guard its shared object here to avoid
	// a double free / dangling singleton, exactly as for `none__` above.
	sentinel_err := &C.IError(&error_sentinel)
	if ptr == sentinel_err._object {
		return
	}
	$if prealloc {
		if use_prealloc && !prealloc_heap_active() { return }
	}
	$if vgc ? {
		// VGC: explicit free is optional (GC will collect unreachable objects).
		// But hint the allocator for faster reuse.
		vgc_free(ptr)
	} $else $if gcboehm ? {
		// It is generally better to leave it to Boehm's gc to free things.
		// Calling C.GC_FREE(ptr) was tried initially, but does not work
		// well with programs that do manual management themselves.
		//
		// The exception is doing leak detection for manual memory management:
		$if gcboehm_leak ? {
			$if !no_builtin_arena ? {
				// Arena memory is released in bulk by its arena.
				if _unlikely_(C.atomic_load_u32(&g_arena_hooks_ready) != 0) && g_arena_owns_hook(ptr) {
					return
				}
			}
			unsafe { C.GC_FREE(ptr) }
		}
	} $else {
		$if !no_builtin_arena ? {
			// Arena memory is released in bulk by its arena.
			if _unlikely_(C.atomic_load_u32(&g_arena_hooks_ready) != 0) && g_arena_owns_hook(ptr) {
				return
			}
		}
		// Manual memory management: this is the only path that actually returns
		// the block to the C allocator, and it mirrors where _ht_alloc fires, so
		// report the free here (after the nil / none__ / nop / GC guards above).
		_ht_free(ptr)
		$if checked_unsafe && !prealloc ? {
			cu_free(ptr)
		} $else $if freestanding {
			unsafe { __free(ptr) }
		} $else $if windows {
			// Warning! On windows, we always use _aligned_free to free memory.
			unsafe { C._aligned_free(ptr) }
		} $else {
			C.free(ptr)
		}
	}
}

@[unsafe]
fn free_unaliased(ptr voidptr) {
	$if builtin_free_nop ? {
		return
	}
	$if prealloc {
		if !prealloc_heap_active() { return }
	}
	$if gcboehm ? {
		$if !no_builtin_arena ? {
			// Scoped arena allocations are released in bulk, including unique buffers.
			if _unlikely_(C.atomic_load_u32(&g_arena_hooks_ready) != 0) && g_arena_owns_hook(ptr) {
				return
			}
		}
		C.GC_FREE(ptr)
	} $else {
		free(ptr)
	}
}

// memdup dynamically allocates a `sz` bytes block of memory on the heap
// memdup then copies the contents of `src` into the allocated space and
// returns a pointer to the newly allocated space.
@[inline; unsafe]
pub fn memdup(src voidptr, sz int) voidptr {
	$if trace_memdup ? {
		C.fprintf(C.stderr, c'memdup size: %10d\n', sz)
	}
	if sz == 0 {
		return vcalloc(1)
	}
	$if vgc ? {
		return vgc_memdup(src, sz)
	}
	unsafe {
		mem := malloc(sz)
		return C.memcpy(mem, src, sz)
	}
}

// memdup_noscan copies `sz` bytes into newly allocated pointer-free storage.
@[inline; unsafe]
pub fn memdup_noscan(src voidptr, sz int) voidptr {
	$if trace_memdup ? {
		C.fprintf(C.stderr, c'memdup_noscan size: %10d\n', sz)
	}
	if sz == 0 {
		return vcalloc_noscan(1)
	}
	$if vgc ? {
		return vgc_memdup_noscan(src, sz)
	}
	unsafe {
		mem := malloc_noscan(sz)
		return C.memcpy(mem, src, sz)
	}
}

// memdup_uncollectable dynamically allocates a `sz` bytes block of memory
// on the heap, which will NOT be garbage-collected (but its contents will).
// memdup_uncollectable then copies the contents of `src` into the allocated
// space and returns a pointer to the newly allocated space.
@[unsafe]
pub fn memdup_uncollectable(src voidptr, sz int) voidptr {
	$if trace_memdup ? {
		C.fprintf(C.stderr, c'memdup_uncollectable size: %10d\n', sz)
	}
	if sz == 0 {
		return vcalloc(1)
	}
	unsafe {
		mem := malloc_uncollectable(sz)
		return C.memcpy(mem, src, sz)
	}
}

// memdup_align dynamically allocates a memory block of `sz` bytes on the heap,
// copies the contents from `src` into the allocated space, and returns a pointer
// to the newly allocated memory. The returned pointer is aligned to the specified `align` boundary.
// VGC allocations remain scanned, including when alignment produces an interior pointer.
//   - `align` must be a power of two and at least 1
//   - `sz` must be non-negative
//   - The memory regions should not overlap
@[unsafe]
pub fn memdup_align(src voidptr, sz int, align int) voidptr {
	$if trace_memdup ? {
		C.fprintf(C.stderr, c'memdup_align size: %10d align: %10d\n', sz, align)
	}
	if sz == 0 {
		return vcalloc(1)
	}
	n := sz
	$if trace_malloc ? {
		total_m += n
		C.fprintf(C.stderr, c'_v_memdup_align %6d total %10d\n', n, total_m)
		// print_backtrace()
	}
	if n < 0 {
		_memory_panic(@FN, n)
	}
	$if !prealloc && !no_builtin_arena ? {
		if _unlikely_(C.atomic_load_u32(&g_arena_hooks_ready) != 0) {
			arena_ptr := g_arena_alloc_hook(n, align)
			if arena_ptr != 0 {
				return C.memcpy(arena_ptr, src, sz)
			}
		}
	}
	$if checked_unsafe && !gcboehm && !vgc && !prealloc ? {
		return C.memcpy(cu_alloc_aligned(n, align, false), src, sz)
	}
	mut res := &u8(unsafe { nil })
	$if prealloc {
		if !prealloc_heap_active() {
			res = prealloc_malloc_align(n, align)
		}
	}
	if res == unsafe { nil } {
		$if vgc ? {
			// VGC traces and frees interior pointers within the scanned allocation.
			alignment := uint(align)
			base := vgc_malloc(uint(n) + alignment - 1)
			if base != unsafe { nil } {
				res = unsafe { &u8((uint(base) + alignment - 1) & ~(alignment - 1)) }
			}
		} $else $if gcboehm ? {
			unsafe {
				res = C.GC_memalign(align, n)
			}
		} $else $if vinix {
			// The Vinix kernel's libc has no aligned_alloc(). Only GC and prealloc
			// builds, which Vinix does not use, call this.
			panic('memdup_align is not implemented on Vinix')
		} $else $if freestanding {
			$if native && linux {
				res = unsafe { bmem_aligned_alloc(u64(n), u64(align)) }
			} $else {
				res = unsafe { __malloc_align(uint(n), uint(align)) }
			}
		} $else {
			$if windows {
				// Warning! On windows, we always use _aligned_malloc to allocate memory.
				// This ensures that we can later free the memory with _aligned_free
				// without needing to track whether the memory was originally allocated
				// by malloc or _aligned_malloc.
				res = unsafe { C._aligned_malloc(n, align) }
			} $else $if android {
				// Android before API 28 lacks aligned_alloc. posix_memalign also
				// requires a multiple of the pointer size for smaller alignments.
				mut alignment := uint(align)
				if alignment > 0 && alignment < sizeof(voidptr) {
					alignment = sizeof(voidptr)
				}
				mut block := voidptr(0)
				if C.posix_memalign(&block, alignment, uint(n)) == 0 {
					res = &u8(block)
				}
			} $else {
				res = unsafe { C.aligned_alloc(align, n) }
			}
		}
	}
	if res == 0 {
		_memory_panic(@FN, n)
	}
	$if debug_malloc ? {
		// Fill in the memory with something != 0 i.e. `M`, so it is easier to spot
		// when the calling code wrongly relies on it being zeroed.
		unsafe { C.memset(res, 0x4D, n) }
	}
	// The aligned allocation bypasses malloc, so
	// report it like malloc does; otherwise the later free() of an aligned heap
	// literal (HEAP_align) would emit vheap_free for an untracked pointer.
	_ht_alloc(res, n)
	return C.memcpy(res, src, sz)
}

// GCHeapUsage contains stats about the current heap usage of your program. The fields mean
// the same with `-gc boehm` and `-gc vgc`; they are 0 with `-gc none`.
pub struct GCHeapUsage {
pub:
	heap_size      uint // the heap memory obtained from the OS, without the part returned to it
	free_bytes     uint // the part of heap_size in free blocks
	total_bytes    uint // the bytes allocated since the program started
	unmapped_bytes uint // free heap memory that was returned to the OS
	bytes_since_gc uint // the bytes allocated since the last collection
}

// gc_heap_usage returns the info about heap usage.
pub fn gc_heap_usage() GCHeapUsage {
	$if vgc ? {
		heap_size, free_bytes, total_bytes, unmapped, bytes_since := vgc_heap_usage()
		return GCHeapUsage{
			heap_size:      heap_size
			free_bytes:     free_bytes
			total_bytes:    total_bytes
			unmapped_bytes: unmapped
			bytes_since_gc: bytes_since
		}
	} $else $if gcboehm ? {
		mut res := GCHeapUsage{}
		C.GC_get_heap_usage_safe(&res.heap_size, &res.free_bytes, &res.unmapped_bytes,
			&res.bytes_since_gc, &res.total_bytes)
		return res
	} $else {
		return GCHeapUsage{}
	}
}

// gc_memory_use returns the total memory use in bytes by all allocated blocks: the heap_size
// of gc_heap_usage() without its free_bytes.
pub fn gc_memory_use() uint {
	$if vgc ? {
		return vgc_memory_use()
	} $else $if gcboehm ? {
		return C.GC_get_memory_use()
	} $else {
		return 0
	}
}

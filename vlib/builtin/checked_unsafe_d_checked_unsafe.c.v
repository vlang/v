@[has_globals]
module builtin

#include "@VEXEROOT/vlib/builtin/checked_unsafe_lock.h"

fn C.checked_unsafe_lock_acquire()
fn C.checked_unsafe_lock_release()

// The native backends have no C translation unit for the helpers above, so they
// call the platform's zero-initialized lock directly, under private names that
// cannot clash with a program's own declarations.
@[c: 'os_unfair_lock_lock']
fn C.cu_os_unfair_lock_lock(lock voidptr)

@[c: 'os_unfair_lock_unlock']
fn C.cu_os_unfair_lock_unlock(lock voidptr)

@[c: 'AcquireSRWLockExclusive']
fn C.cu_acquire_srw_lock(lock voidptr)

@[c: 'ReleaseSRWLockExclusive']
fn C.cu_release_srw_lock(lock voidptr)

@[c: 'pthread_mutex_lock']
fn C.cu_pthread_mutex_lock(lock voidptr) i32

@[c: 'pthread_mutex_unlock']
fn C.cu_pthread_mutex_unlock(lock voidptr) i32

// Checked-unsafe allocator: the manual-memory half of `-checked-unsafe`
// (`-d checked_unsafe`). See RFC vlang/rfcs#41 and vlang/v#34304.
//
// Every block allocated through V's malloc family in a checked build carries a
// header just below the payload. free() validates the header, poisons the
// payload and keeps the block quarantined, so a double free or an invalid free
// panics deterministically instead of corrupting the heap.
//
// The quarantine is bounded and never evicts, so stale pointers keep pointing
// at poisoned memory for the process lifetime (a bounded leak) and detection
// stays deterministic. Once it is full, later frees go straight to the platform
// allocator. The ring index is protected by the process-wide checked-unsafe
// lock; the per-block header checks do not need it, since a block is owned by
// the thread that frees it.

const cu_header_size = 32
const cu_live_magic = u64(0x5643_4c49_5645_4d45) // "VCLIVEME"
const cu_freed_magic = u64(0x5643_4652_4545_444d) // "VCFREEDM"
const cu_quarantine_slots = 1024

// CheckedHeader precedes every tracked payload. It is 32 bytes, so a 16-byte
// aligned platform allocation keeps the payload 16-byte aligned.
struct CheckedHeader {
mut:
	magic  u64
	lower  u64
	upper  u64
	offset u64
}

// Declared without initializers on purpose: V initializes globals in _vinit,
// and _vinit itself allocates, so an initializer would zero this state after
// the allocator has already used it. C zero-initializes it before any code.
__global (
	cu_quarantine     [cu_quarantine_slots]voidptr
	cu_quarantine_len u32
	// Storage of the native backends' lock, see cu_native_lock_ptr.
	cu_native_lock    [18]u64
)

// cu_native_lock_ptr returns the native backends' lock, which holds a
// `pthread_mutex_t`. Native object files do not align every global, while a
// contended wait on a misaligned lock is an error, so align the address here.
@[inline]
fn cu_native_lock_ptr() voidptr {
	return unsafe { voidptr((u64(&cu_native_lock[0]) + 15) & ~u64(15)) }
}

// cu_lock acquires the process-wide checked-unsafe lock.
@[inline]
fn cu_lock() {
	$if native ? {
		$if macos {
			C.cu_os_unfair_lock_lock(cu_native_lock_ptr())
		} $else $if windows {
			C.cu_acquire_srw_lock(cu_native_lock_ptr())
		} $else {
			C.cu_pthread_mutex_lock(cu_native_lock_ptr())
		}
	} $else {
		C.checked_unsafe_lock_acquire()
	}
}

// cu_unlock releases the process-wide checked-unsafe lock.
@[inline]
fn cu_unlock() {
	$if native ? {
		$if macos {
			C.cu_os_unfair_lock_unlock(cu_native_lock_ptr())
		} $else $if windows {
			C.cu_release_srw_lock(cu_native_lock_ptr())
		} $else {
			C.cu_pthread_mutex_unlock(cu_native_lock_ptr())
		}
	} $else {
		C.checked_unsafe_lock_release()
	}
}

// cu_panic reports a checked-unsafe violation through V's normal panic path.
@[noreturn]
fn cu_panic(msg string) {
	panic('checked-unsafe: ' + msg)
}

// cu_header returns the header of `ptr`, which must be a tracked payload.
@[inline]
fn cu_header(ptr voidptr) &CheckedHeader {
	addr := unsafe { u64(ptr) - u64(cu_header_size) }
	return unsafe { &CheckedHeader(voidptr(addr)) }
}

@[inline]
fn cu_platform_malloc(n int) &u8 {
	$if windows {
		return unsafe { &u8(C._aligned_malloc(n, 1)) }
	} $else {
		return unsafe { &u8(C.malloc(n)) }
	}
}

@[inline]
fn cu_platform_free(ptr voidptr) {
	$if windows {
		unsafe { C._aligned_free(ptr) }
	} $else {
		C.free(ptr)
	}
}

@[inline]
fn cu_platform_realloc(ptr voidptr, n int) voidptr {
	$if windows {
		return unsafe { C._aligned_realloc(ptr, n, 1) }
	} $else {
		return unsafe { C.realloc(ptr, n) }
	}
}

// Reserve the one-past address that cu_checked_index associates with this block.
// Otherwise an adjacent C allocation (including panic records) can occupy it.
fn cu_block_size(n int, align int, can_fail bool) int {
	if n < 0 || align < 1 || n > max_int - cu_header_size - align {
		if can_fail { return 0 }
		_memory_panic('checked allocation', n)
	}
	return n + cu_header_size + align
}

// cu_alloc allocates `n` bytes with a live header.
fn cu_alloc(n int) &u8 {
	return cu_alloc_aligned(n, 1, false)
}

fn cu_alloc_aligned(n int, align int, can_fail bool) &u8 {
	size := cu_block_size(n, align, can_fail)
	if size == 0 { return unsafe { nil } }
	base := cu_platform_malloc(size)
	if base == unsafe { nil } {
		if can_fail { return unsafe { nil } }
		_memory_panic('malloc', n)
	}
	// Keep the header immediately before the payload and remember any leading padding.
	mask := u64(align - 1)
	addr := unsafe { u64(base) + u64(cu_header_size) }
	offset := ((addr + mask) & ~mask) - addr
	payload := unsafe { base + int(offset) + cu_header_size }
	h := cu_header(payload)
	h.magic = cu_live_magic
	h.lower = unsafe { u64(payload) }
	h.upper = h.lower + u64(n)
	h.offset = offset
	_ht_alloc(payload, n)
	cu_lock()
	cu_registry_insert(h.lower, h.upper)
	cu_unlock()
	return payload
}

// cu_calloc allocates `n` zeroed bytes with a live header.
fn cu_calloc(n int, can_fail bool) &u8 {
	res := cu_alloc_aligned(n, 1, can_fail)
	if isnil(res) { return res }
	unsafe { C.memset(res, 0, n) }
	return res
}

// cu_realloc resizes a tracked block in place, validating the old header first.
fn cu_realloc(b &u8, n int) &u8 {
	if b == unsafe { nil } {
		return cu_alloc(n)
	}
	h := cu_header(voidptr(b))
	if h.magic != cu_live_magic {
		cu_panic(if h.magic == cu_freed_magic {
			'realloc of a freed pointer'
		} else {
			'realloc of a pointer that was not allocated by V'
		})
	}
	if h.lower != unsafe { u64(b) } {
		cu_panic('realloc of an interior pointer')
	}
	size := cu_block_size(n, 1, false)
	old_lower := h.lower
	old_upper := h.upper
	_ht_free(voidptr(b))
	if h.offset != 0 {
		// The header is not the platform allocation base for a padded block.
		copy := cu_alloc(n)
		old_size := int(old_upper - old_lower)
		unsafe { C.memcpy(copy, b, if n < old_size { n } else { old_size }) }
		cu_free(b)
		return copy
	}
	cu_lock()
	new_base := cu_platform_realloc(voidptr(h), size)
	if new_base == unsafe { nil } {
		cu_unlock()
		_memory_panic('realloc', n)
	}
	nh := unsafe { &CheckedHeader(new_base) }
	nh.magic = cu_live_magic
	nh.lower = unsafe { u64(nh) + u64(cu_header_size) }
	nh.upper = nh.lower + u64(n)
	nh.offset = 0
	cu_registry_remove(old_lower, old_upper)
	cu_registry_insert(nh.lower, nh.upper)
	cu_unlock()
	payload := unsafe { &u8(nh) + cu_header_size }
	_ht_alloc(payload, n)
	return payload
}

// cu_free validates and poisons a tracked block, then quarantines it.
fn cu_free(ptr voidptr) {
	if ptr == unsafe { nil } {
		return
	}
	// Resolve the pointer in the registry first: the lookup only reads our own
	// table, while reading a header just below an arbitrary pointer could fault.
	cu_lock()
	r := cu_registry_find(unsafe { u64(ptr) })
	cu_unlock()
	if r.kind == .none {
		$if checked_unsafe_allow_foreign_free ? {
			cu_platform_free(ptr)
		} $else {
			cu_panic('free of a pointer that was not allocated by V (use -d checked_unsafe_allow_foreign_free to pass foreign memory through)')
		}
		return
	}
	if r.kind == .freed {
		cu_panic('double free or use after free')
	}
	if unsafe { u64(ptr) } != r.lower {
		cu_panic('free of an interior pointer')
	}
	h := cu_header(ptr)
	if h.magic != cu_live_magic {
		cu_panic('corrupt allocation header')
	}
	lower := r.lower
	upper := r.upper
	unsafe { C.memset(ptr, 0xFD, int(upper - lower)) }
	h.magic = cu_freed_magic
	h.upper = h.lower
	cu_lock()
	cu_registry_mark_freed(lower, upper)
	cu_quarantine_push_locked(ptr, lower, upper)
	cu_unlock()
}

// cu_quarantine_push_locked keeps a freed block unreachable for as long as
// possible. The caller holds the checked-unsafe lock. When the ring is full the
// block is returned to the platform allocator and its range is forgotten,
// because the memory may be reused.
fn cu_quarantine_push_locked(ptr voidptr, lower u64, upper u64) {
	idx := cu_quarantine_len
	if idx < u32(cu_quarantine_slots) {
		cu_quarantine[int(idx)] = ptr
		cu_quarantine_len = idx + 1
	} else {
		cu_registry_remove(lower, upper)
		// Recover the platform allocation base, including any leading padding.
		h := cu_header(ptr)
		cu_platform_free(unsafe { voidptr(u64(h) - h.offset) })
	}
}

// v_checked_malloc is the native backends' checked allocation entry point.
// The i64 parameters match the libc externs that SSA redirects here. Explicit
// `C.malloc`/`C.free` calls are not redirected.
@[markused]
pub fn v_checked_malloc(n i64) voidptr {
	return unsafe { voidptr(cu_alloc(int(n))) }
}

// v_checked_calloc returns `count * size` zeroed bytes, or nil on overflow.
@[markused]
pub fn v_checked_calloc(count i64, size i64) voidptr {
	total := count * size
	if count < 0 || size < 0 || (count != 0 && total / count != size) {
		return unsafe { nil }
	}
	return unsafe { voidptr(cu_calloc(int(total), false)) }
}

// v_checked_realloc resizes a block of the checked allocator.
@[markused]
pub fn v_checked_realloc(ptr voidptr, n i64) voidptr {
	return unsafe { voidptr(cu_realloc(&u8(ptr), int(n))) }
}

// v_checked_aligned_alloc returns `n` bytes at a multiple of `align`.
@[markused]
pub fn v_checked_aligned_alloc(align i64, n i64) voidptr {
	return unsafe { voidptr(cu_alloc_aligned(int(n), int(align), false)) }
}

// v_checked_posix_memalign stores `n` bytes at a multiple of `align` in `out`,
// and returns a C error number, like posix_memalign.
@[markused]
pub fn v_checked_posix_memalign(out &voidptr, align u64, n u64) i32 {
	res := cu_alloc_aligned(int(n), int(align), true)
	if isnil(res) {
		return 12 // ENOMEM
	}
	unsafe {
		*out = voidptr(res)
	}
	return 0
}

// v_checked_free releases a block through the checked allocator, which
// validates its header first. Foreign memory needs
// -d checked_unsafe_allow_foreign_free, like the C backend.
@[markused]
pub fn v_checked_free(ptr voidptr) {
	cu_free(ptr)
}

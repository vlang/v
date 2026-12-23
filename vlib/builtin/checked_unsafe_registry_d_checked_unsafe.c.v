@[has_globals]
module builtin

// Live-range registry for checked-unsafe builds.
//
// Every tracked allocation is recorded in a page-bucketed table, so an
// arbitrary pointer can be resolved to the allocation that contains it. This
// turns "not allocated by V" into "interior pointer" or "use after free", and
// it is the substrate for access-site checks (cu_check_read/cu_check_write).
//
// The page table is static, while range nodes live in chunks allocated from the
// platform allocator (never the checked allocator, so there is no recursion).
// Everything is protected by the checked-unsafe lock. Nodes are recycled once
// quarantined blocks are released; if a chunk cannot be allocated, new ranges
// are not recorded and checks degrade to "unknown pointer", never to a false
// panic.

const cu_page_shift = 12
const cu_page_slots = 1 << 16
const cu_range_chunk_shift = 16
const cu_range_chunk_nodes = 1 << cu_range_chunk_shift
const cu_range_max_chunks = 256

enum CuRangeKind {
	none
	live
	freed
}

struct CheckedRange {
mut:
	lower u64
	upper u64
	next  u32 // 1-based node index; 0 terminates the chain
	freed u32
}

struct CuRangeLookup {
	kind  CuRangeKind
	lower u64
	upper u64
}

// Declared without initializers on purpose: V initializes globals in _vinit,
// and _vinit itself allocates, so an initializer would zero this state after
// the allocator has already used it. C zero-initializes it before any code.
__global (
	cu_page_heads     [cu_page_slots]u32
	cu_range_chunks   [cu_range_max_chunks]&CheckedRange
	cu_range_pool_len u32
	cu_range_free     u32
)

@[inline]
fn cu_range_get(idx u32) CheckedRange {
	chunk := int((idx - 1) >> cu_range_chunk_shift)
	offset := int((idx - 1) & u32(cu_range_chunk_nodes - 1))
	// Deliberately a dereference, not `ptr[offset]`: pointer indexing is
	// instrumented with cu_checked_index in checked builds, which would try to
	// take the registry lock recursively.
	return unsafe { *(cu_range_chunks[chunk] + offset) }
}

@[inline]
fn cu_range_put(idx u32, r CheckedRange) {
	chunk := int((idx - 1) >> cu_range_chunk_shift)
	offset := int((idx - 1) & u32(cu_range_chunk_nodes - 1))
	unsafe {
		*(cu_range_chunks[chunk] + offset) = r
	}
}

fn cu_range_new() u32 {
	if cu_range_free != 0 {
		idx := cu_range_free
		cu_range_free = cu_range_get(idx).next
		return idx
	}
	chunk := int(cu_range_pool_len >> cu_range_chunk_shift)
	offset := int(cu_range_pool_len & u32(cu_range_chunk_nodes - 1))
	if offset == 0 {
		if chunk >= cu_range_max_chunks {
			return 0
		}
		chunk_bytes := int(sizeof(CheckedRange)) * cu_range_chunk_nodes
		mem := cu_platform_malloc(chunk_bytes)
		if mem == unsafe { nil } {
			return 0
		}
		unsafe { C.memset(mem, 0, chunk_bytes) }
		cu_range_chunks[chunk] = unsafe { &CheckedRange(voidptr(mem)) }
	}
	cu_range_pool_len++
	return cu_range_pool_len
}

fn cu_range_release(idx u32) {
	mut r := cu_range_get(idx)
	r.next = cu_range_free
	cu_range_put(idx, r)
	cu_range_free = idx
}

// cu_registry_insert records [lower, upper) under every page it spans.
// The caller holds the checked-unsafe lock.
fn cu_registry_insert(lower u64, upper u64) {
	if lower == 0 || upper <= lower {
		return
	}
	mut page := lower >> cu_page_shift
	last := (upper - 1) >> cu_page_shift
	for page <= last {
		idx := cu_range_new()
		if idx == 0 {
			return
		}
		slot := int(page & u64(cu_page_slots - 1))
		cu_range_put(idx, CheckedRange{
			lower: lower
			upper: upper
			next:  cu_page_heads[slot]
			freed: 0
		})
		cu_page_heads[slot] = idx
		page++
	}
}

// cu_registry_mark_freed marks the range as freed but keeps it findable, so a
// stale pointer into it is reported as use-after-free.
// The caller holds the checked-unsafe lock.
fn cu_registry_mark_freed(lower u64, upper u64) {
	if lower == 0 || upper <= lower {
		return
	}
	mut page := lower >> cu_page_shift
	last := (upper - 1) >> cu_page_shift
	for page <= last {
		slot := int(page & u64(cu_page_slots - 1))
		mut idx := cu_page_heads[slot]
		for idx != 0 {
			mut r := cu_range_get(idx)
			if r.lower == lower {
				r.freed = 1
				cu_range_put(idx, r)
			}
			idx = r.next
		}
		page++
	}
}

// cu_registry_remove unlinks a range and returns its nodes to the pool.
// The caller holds the checked-unsafe lock.
fn cu_registry_remove(lower u64, upper u64) {
	if lower == 0 || upper <= lower {
		return
	}
	mut page := lower >> cu_page_shift
	last := (upper - 1) >> cu_page_shift
	for page <= last {
		slot := int(page & u64(cu_page_slots - 1))
		mut prev := u32(0)
		mut idx := cu_page_heads[slot]
		for idx != 0 {
			r := cu_range_get(idx)
			nxt := r.next
			if r.lower == lower {
				if prev == 0 {
					cu_page_heads[slot] = nxt
				} else {
					mut pr := cu_range_get(prev)
					pr.next = nxt
					cu_range_put(prev, pr)
				}
				cu_range_release(idx)
			} else {
				prev = idx
			}
			idx = nxt
		}
		page++
	}
}

// cu_registry_find resolves `ptr` to the tracked range containing it.
// The caller holds the checked-unsafe lock.
fn cu_registry_find(ptr u64) CuRangeLookup {
	slot := int((ptr >> cu_page_shift) & u64(cu_page_slots - 1))
	mut idx := cu_page_heads[slot]
	for idx != 0 {
		r := cu_range_get(idx)
		if ptr >= r.lower && ptr < r.upper {
			return CuRangeLookup{
				kind:  if r.freed != 0 { .freed } else { .live }
				lower: r.lower
				upper: r.upper
			}
		}
		idx = r.next
	}
	return CuRangeLookup{
		kind: .none
	}
}

fn cu_check_access(ptr voidptr, size int, write bool) {
	// A zero-length access touches nothing: C allows a null pointer then,
	// as in memcpy(dst, src, 0).
	if size <= 0 {
		return
	}
	if ptr == unsafe { nil } {
		cu_panic('null pointer access')
	}
	addr := unsafe { u64(ptr) }
	cu_lock()
	r := cu_registry_find(addr)
	cu_unlock()
	if r.kind == .none {
		// Stack, C memory or an untracked allocation: V knows no bounds here.
		return
	}
	if r.kind == .freed {
		cu_panic('use of freed memory')
	}
	if addr > r.upper || u64(size) > r.upper - addr {
		cu_panic(if write { 'out of bounds memory write' } else { 'out of bounds memory read' })
	}
}

// cu_check_read panics unless `size` bytes at `ptr` are readable inside a live
// tracked allocation. Untracked pointers (stack, C memory) are accepted.
@[markused]
pub fn cu_check_read(ptr voidptr, size int) {
	cu_check_access(ptr, size, false)
}

// cu_check_write panics unless `size` bytes at `ptr` are writable inside a live
// tracked allocation. Untracked pointers (stack, C memory) are accepted.
@[markused]
pub fn cu_check_write(ptr voidptr, size int) {
	cu_check_access(ptr, size, true)
}

// cu_check_write_or_null is cu_check_write for a buffer that may be null, like
// that of `getcwd`, which then allocates the result itself.
@[markused]
pub fn cu_check_write_or_null(ptr voidptr, size int) {
	if ptr != unsafe { nil } {
		cu_check_access(ptr, size, true)
	}
}

// cu_checked_offset validates that `size` bytes at `base + offset` lie inside
// the live tracked allocation that contains `base`, and returns that address.
// The check is anchored at `base`, so an offset that walks out of one object
// into another is rejected even when the final address is itself in a live
// range. Untracked bases (stack, C memory, string literals) are accepted
// unchanged.
@[inline; markused]
pub fn cu_checked_offset(base voidptr, offset u64, size u64, is_write bool) voidptr {
	addr := unsafe { u64(base) }
	if addr == 0 {
		cu_panic('null pointer access')
	}
	cu_lock()
	mut r := cu_registry_find(addr)
	if r.kind == .none && addr > 0 {
		// A one-past-the-end base still belongs to the range that ends there.
		boundary := cu_registry_find(addr - 1)
		if boundary.kind != .none && boundary.upper == addr {
			r = boundary
		}
	}
	cu_unlock()
	end := addr + offset
	if end < addr {
		cu_panic('pointer index overflow')
	}
	if r.kind == .none {
		return unsafe { voidptr(end) }
	}
	if r.kind == .freed {
		cu_panic('use of freed memory')
	}
	if end < r.lower || end > r.upper || size > r.upper - end {
		cu_panic(if is_write { 'out of bounds memory write' } else { 'out of bounds memory read' })
	}
	return unsafe { voidptr(end) }
}

// cu_checked_index validates `index` for a pointer access `ptr[index]` and
// returns it unchanged, so it can be used as the subscript of an lvalue access
// without breaking assignability. Bounds are checked against the allocation
// that contains `ptr`, not against the address the index lands on, so an index
// that walks out of one object into another is rejected, like Fil-C's
// capability checks.
@[inline; markused]
pub fn cu_checked_index(ptr voidptr, index i64, elem_size i64) i64 {
	if elem_size <= 0 {
		return index
	}
	addr := unsafe { u64(ptr) }
	cu_lock()
	mut r := cu_registry_find(addr)
	if r.kind == .none && addr > 0 {
		// A one-past-the-end base still belongs to the range that ends there.
		boundary := cu_registry_find(addr - 1)
		if boundary.kind != .none && boundary.upper == addr {
			r = boundary
		}
	}
	cu_unlock()
	if r.kind == .none {
		// Stack, C memory or an untracked allocation: V knows no bounds here.
		return index
	}
	if r.kind == .freed {
		cu_panic('use of freed memory')
	}
	elem := u64(elem_size)
	mut start := u64(0)
	if index >= 0 {
		off := u64(index) * elem
		if off / elem != u64(index) {
			cu_panic('pointer index overflow')
		}
		start = addr + off
		if start < addr {
			cu_panic('pointer index overflow')
		}
	} else {
		// The magnitude is computed in unsigned arithmetic, so it is correct for
		// the minimum i64 too.
		mag := u64(0) - u64(index)
		back := mag * elem
		if back / elem != mag || back > addr {
			cu_panic('pointer index overflow')
		}
		start = addr - back
	}
	if start < r.lower || start > r.upper || elem > r.upper - start {
		cu_panic('out of bounds pointer access')
	}
	return index
}

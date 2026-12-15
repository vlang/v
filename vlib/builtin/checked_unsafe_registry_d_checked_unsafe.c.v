@[has_globals]
module builtin

// Live-range registry for checked-unsafe builds.
//
// Every tracked allocation is recorded in a page-bucketed table, so an
// arbitrary pointer can be resolved to the allocation that contains it. This
// turns "not allocated by V" into "interior pointer" or "use after free", and
// it is the substrate for access-site checks (cu_check_read/cu_check_write).
//
// The table is static (no allocation, so it cannot recurse into the checked
// allocator), bounded, and protected by the checked-unsafe lock. When the node
// pool is exhausted, new ranges are simply not recorded: checks degrade to
// "unknown pointer", never to a false panic.

const cu_page_shift = 12
const cu_page_slots = 1 << 16
const cu_range_slots = 1 << 17

enum CuRangeKind {
	none
	live
	freed
}

struct CheckedRange {
mut:
	lower u64
	upper u64
	next  u32 // 1-based pool index; 0 terminates the chain
	freed u32
}

struct CuRangeLookup {
	kind  CuRangeKind
	lower u64
	upper u64
}

__global cu_page_heads = [cu_page_slots]u32{}
__global cu_range_pool = [cu_range_slots]CheckedRange{}
__global cu_range_pool_len = u32(0)
__global cu_range_free = u32(0) // 1-based free-list head; 0 = empty

fn cu_range_new() u32 {
	if cu_range_free != 0 {
		idx := cu_range_free
		cu_range_free = cu_range_pool[int(idx) - 1].next
		return idx
	}
	if cu_range_pool_len >= u32(cu_range_slots) {
		return 0
	}
	cu_range_pool_len++
	return cu_range_pool_len
}

fn cu_range_release(idx u32) {
	cu_range_pool[int(idx) - 1].next = cu_range_free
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
		cu_range_pool[int(idx) - 1] = CheckedRange{
			lower: lower
			upper: upper
			next:  cu_page_heads[slot]
			freed: 0
		}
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
			if cu_range_pool[int(idx) - 1].lower == lower {
				cu_range_pool[int(idx) - 1].freed = 1
			}
			idx = cu_range_pool[int(idx) - 1].next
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
			nxt := cu_range_pool[int(idx) - 1].next
			if cu_range_pool[int(idx) - 1].lower == lower {
				if prev == 0 {
					cu_page_heads[slot] = nxt
				} else {
					cu_range_pool[int(prev) - 1].next = nxt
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
		r := cu_range_pool[int(idx) - 1]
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
	if ptr == unsafe { nil } {
		cu_panic('null pointer access')
	}
	if size <= 0 {
		return
	}
	addr := unsafe { u64(ptr) }
	C.checked_unsafe_lock_acquire()
	r := cu_registry_find(addr)
	C.checked_unsafe_lock_release()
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

// cu_checked_index validates `index` for a pointer access `ptr[index]` and
// returns it unchanged, so it can be used as the subscript of an lvalue access
// without breaking assignability. Bounds are checked against the allocation
// that contains `ptr`, not against the address the index lands on, so an index
// that walks out of one object into another is rejected, like Fil-C's
// capability checks.
@[markused]
pub fn cu_checked_index(ptr voidptr, index i64, elem_size i64) i64 {
	if elem_size <= 0 {
		return index
	}
	addr := unsafe { u64(ptr) }
	C.checked_unsafe_lock_acquire()
	mut r := cu_registry_find(addr)
	if r.kind == .none && addr > 0 {
		// A one-past-the-end base still belongs to the range that ends there.
		boundary := cu_registry_find(addr - 1)
		if boundary.kind != .none && boundary.upper == addr {
			r = boundary
		}
	}
	C.checked_unsafe_lock_release()
	if r.kind == .none {
		// Stack, C memory or an untracked allocation: V knows no bounds here.
		return index
	}
	if r.kind == .freed {
		cu_panic('use of freed memory')
	}
	start := i128(addr) + i128(index) * i128(elem_size)
	if start < i128(r.lower) || start + i128(elem_size) > i128(r.upper) {
		cu_panic('out of bounds pointer access')
	}
	return index
}

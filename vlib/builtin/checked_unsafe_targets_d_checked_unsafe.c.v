@[has_globals]
module builtin

// Indirect-call target table for checked-unsafe builds.
//
// The native SSA builder registers the address of every emitted V function at
// the start of main, then seals the table. An indirect call checks its target
// against the table first, so a corrupted function pointer cannot jump into
// the middle of a function, into data, or into the stack.
//
// Registration is bounded and never rejects a valid target: if the table
// overflows, or the program never registers (a library with no main), the
// checks accept every target. Like the live-range registry, the table is
// static, so no allocation happens while the program is starting.

const cu_call_targets_max = 1 << 16
const cu_call_target_pages_max = 1 << 10

// The states of the target table.
const cu_call_targets_open = 0
const cu_call_targets_sealed = 1
const cu_call_targets_overflow = 2

// Declared without initializers on purpose: V initializes globals in _vinit,
// and _vinit runs after main has registered the targets. C zero-initializes
// the table before any code.
__global (
	cu_call_targets          [cu_call_targets_max]u64
	cu_call_targets_len      u32
	cu_call_targets_state    u8
	cu_call_target_page_lo   [cu_call_target_pages_max]u64
	cu_call_target_page_hi   [cu_call_target_pages_max]u64
	cu_call_target_pages_len u32
)

// cu_call_target_register adds `target` to the table. Called once per V
// function from main, before any indirect call runs.
@[markused]
pub fn cu_call_target_register(target voidptr) {
	if cu_call_targets_state != cu_call_targets_open {
		return
	}
	if cu_call_targets_len >= cu_call_targets_max {
		cu_call_targets_state = cu_call_targets_overflow
		return
	}
	cu_call_targets[int(cu_call_targets_len)] = u64(target)
	cu_call_targets_len++
}

// cu_call_targets_sift_down restores the max-heap property at `root` for the
// heap ending at `end`. It indexes the global table directly: a slice of a
// fixed array is not a mutable view of it.
fn cu_call_targets_sift_down(root int, end int) {
	mut r := root
	for {
		child := 2 * r + 1
		if child > end {
			break
		}
		if child + 1 <= end && cu_call_targets[child] < cu_call_targets[child + 1] {
			child++
		}
		if cu_call_targets[r] >= cu_call_targets[child] {
			break
		}
		tmp := cu_call_targets[r]
		cu_call_targets[r] = cu_call_targets[child]
		cu_call_targets[child] = tmp
		r = child
	}
}

// cu_call_targets_sort sorts the registered targets in place, so the binary
// search sees them in order.
fn cu_call_targets_sort() {
	n := int(cu_call_targets_len)
	mut start := n / 2 - 1
	for start >= 0 {
		cu_call_targets_sift_down(start, n - 1)
		start--
	}
	mut end := n - 1
	for end > 0 {
		tmp := cu_call_targets[0]
		cu_call_targets[0] = cu_call_targets[end]
		cu_call_targets[end] = tmp
		end--
		cu_call_targets_sift_down(0, end)
	}
}

// cu_call_targets_seal sorts the registered targets and enables the checks.
// It runs after the last registration.
@[markused]
pub fn cu_call_targets_seal() {
	if cu_call_targets_state != cu_call_targets_open {
		return
	}
	if cu_call_targets_len < 2 {
		cu_call_targets_state = cu_call_targets_sealed
		return
	}
	cu_call_targets_sort()
	cu_call_targets_state = cu_call_targets_sealed
}

// cu_call_target_register_page allows indirect calls into the executable page
// [start, start + size), where the closure allocator writes its thunks. It is
// called before any thunk in the page is handed out, and pages are append-only.
@[markused]
pub fn cu_call_target_register_page(start voidptr, size int) {
	if size <= 0 || cu_call_target_pages_len >= cu_call_target_pages_max {
		return
	}
	idx := int(cu_call_target_pages_len)
	lo := u64(start)
	cu_call_target_page_lo[idx] = lo
	cu_call_target_page_hi[idx] = lo + u64(size)
	cu_call_target_pages_len++
}

// cu_check_call_target panics when `target` is not the address of a V
// function. It is called before every indirect call in checked code.
@[markused]
pub fn cu_check_call_target(target voidptr) {
	if cu_call_targets_state != cu_call_targets_sealed {
		return
	}
	addr := u64(target)
	mut lo := u32(0)
	mut hi := cu_call_targets_len
	for lo < hi {
		mid := lo + (hi - lo) / 2
		entry := cu_call_targets[int(mid)]
		if entry == addr {
			return
		}
		if entry < addr {
			lo = mid + 1
		} else {
			hi = mid
		}
	}
	// Closure calls target machine-code thunks that the closure allocator
	// copies into its own executable pages at runtime.
	for i in 0 .. int(cu_call_target_pages_len) {
		if addr >= cu_call_target_page_lo[i] && addr < cu_call_target_page_hi[i] {
			return
		}
	}
	cu_panic('invalid indirect call target')
}

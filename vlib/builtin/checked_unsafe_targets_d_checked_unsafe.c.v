@[has_globals]
module builtin

// Indirect-call target table for checked-unsafe builds.
//
// The native SSA builder registers the address of every emitted V function and
// the range of the program's V globals at the start of main, then seals the
// table. An indirect call checks its target first, so a corrupted function
// pointer cannot jump into the middle of a V function, into V globals, or into
// a V allocation.
//
// A valid target is never rejected. Only addresses known to be bad are: V
// cannot know every C function, `dlsym` result, closure thunk or JIT-compiled
// function, so any other address is accepted. If the table overflows, or the
// program never registers (a library with no main), every target is accepted.
// Like the live-range registry, the table is static, so no allocation happens
// while the program is starting.

const cu_call_targets_max = 1 << 16
// No supported system maps code this low, so these are integers, not addresses.
const cu_call_target_min_addr = u64(1 << 16)

// The states of the target table.
const cu_call_targets_open = 0
const cu_call_targets_sealed = 1
const cu_call_targets_overflow = 2

// Declared without initializers on purpose: V initializes globals in _vinit,
// and _vinit runs after main has registered the targets. C zero-initializes
// the table before any code.
__global (
	cu_call_targets       [cu_call_targets_max]u64
	cu_call_targets_len   u32
	cu_call_targets_state u8
	cu_call_data_lower    u64
	cu_call_data_upper    u64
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
		mut child := 2 * r + 1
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

// cu_call_targets_set_data records the range of the program's V globals, from
// `first` to the end of `last`, which is `last_size` bytes long. The native
// backends emit them contiguously, so nothing callable lies in between.
@[markused]
pub fn cu_call_targets_set_data(first voidptr, last voidptr, last_size int) {
	cu_call_data_lower = u64(first)
	cu_call_data_upper = u64(last) + u64(last_size)
}

// cu_check_call_target panics when `target` cannot be the address of a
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
	mut bad := addr < cu_call_target_min_addr
		|| (addr >= cu_call_data_lower && addr < cu_call_data_upper)
	if cu_call_targets_len > 0 {
		// The native backends emit all V functions contiguously, so an address
		// between the first and the last one is inside a function body.
		bad = bad || (addr > cu_call_targets[0]
			&& addr < cu_call_targets[int(cu_call_targets_len) - 1])
	}
	if !bad {
		cu_lock()
		bad = cu_registry_find(addr).kind != .none
		cu_unlock()
	}
	if bad {
		cu_panic('invalid indirect call target')
	}
}

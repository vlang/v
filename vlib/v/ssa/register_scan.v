module ssa

// RegisterScan allocates a bank of interchangeable register slots. Each backend
// maps slots to physical registers and records the final homes before emission.
pub struct RegisterScan {
mut:
	free       [32]int
	free_len   int
	active     [32]ActiveInterval
	active_len int
}

struct ActiveInterval {
	value int
	end   int
	uses  int
	slot  int
}

// new_register_scan starts a linear scan with up to 32 available registers.
pub fn new_register_scan(count int) RegisterScan {
	assert count > 0 && count <= 32
	mut scan := RegisterScan{ free_len: count }
	for i in 0 .. count {
		scan.free[i] = count - i - 1
	}
	return scan
}

fn (a ActiveInterval) spills_before(b ActiveInterval) bool {
	return a.uses < b.uses || (a.uses == b.uses && a.end > b.end)
}

// allocate visits half-open intervals in start order. Returns the chosen slot
// and the evicted value, with -1 for a spill or no eviction respectively.
pub fn (mut scan RegisterScan) allocate(value int, start int, end int, uses int) (int, int) {
	mut kept := 0
	for i in 0 .. scan.active_len {
		prev := scan.active[i]
		if prev.end <= start {
			scan.free[scan.free_len] = prev.slot
			scan.free_len++
		} else {
			scan.active[kept] = prev
			kept++
		}
	}
	scan.active_len = kept
	mut index := kept
	mut victim := -1
	mut slot := -1
	if scan.free_len > 0 {
		scan.free_len--
		slot = scan.free[scan.free_len]
		scan.active_len++
	} else {
		index = 0
		for i in 1 .. kept {
			if scan.active[i].spills_before(scan.active[index]) {
				index = i
			}
		}
		old := scan.active[index]
		if !old.spills_before(ActiveInterval{ uses: uses, end: end }) {
			return -1, -1
		}
		slot = old.slot
		victim = old.value
	}
	scan.active[index] = ActiveInterval{ value: value, end: end, uses: uses, slot: slot }
	return slot, victim
}

// LiveRange describes a span of instruction positions in layout order.
pub struct LiveRange {
pub:
	start int
	end   int
}

// live_range_end keeps a value defined before a loop alive through its back
// edge if it is read inside the loop. Edges arrive in increasing latch order.
pub fn live_range_end(start int, last_use int, back_edges []LiveRange) int {
	mut end := last_use
	for edge in back_edges {
		if start < edge.start && edge.start <= end && edge.end > end {
			end = edge.end
		}
	}
	return end
}

@[has_globals]
module builtin

// Experimental race detector written in V. Enabled with `-d vrace`.
// See doc/vrace.md and https://github.com/vlang/v/issues/33387.

const vrace_max_threads = 64
const vrace_shadow_size = 16384
const vrace_release_size = 1024

struct VRaceClock {
	c [vrace_max_threads]u64
}

struct VRaceEntry {
	used bool
	addr u64
	r    VRaceClock
	w    VRaceClock
}

struct VRaceRelease {
	used bool
	addr u64
	c    VRaceClock
}

__global vrace_state i32
__global vrace_silent bool
__global vrace_reports u64
// No initializers: C zero-initialises globals, while a fixed-array literal
// would be emitted as one huge compound literal copied on the stack.
__global vrace_thread_ids [vrace_max_threads]u64
__global vrace_clocks [vrace_max_threads]VRaceClock
__global vrace_shadow [vrace_shadow_size]VRaceEntry
__global vrace_releases [vrace_release_size]VRaceRelease

fn vrace_clock_tick(mut c &VRaceClock, slot int) {
	c.c[slot]++
}

fn vrace_clock_merge(mut dst &VRaceClock, src &VRaceClock) {
	for i in 0 .. vrace_max_threads {
		if src.c[i] > dst.c[i] {
			dst.c[i] = src.c[i]
		}
	}
}

fn vrace_clock_le(a &VRaceClock, b &VRaceClock) bool {
	for i in 0 .. vrace_max_threads {
		if a.c[i] > b.c[i] {
			return false
		}
	}
	return true
}

fn vrace_slot(tid u64) int {
	for i in 0 .. vrace_max_threads {
		if vrace_thread_ids[i] == tid {
			return i
		}
	}
	for i in 0 .. vrace_max_threads {
		if vrace_thread_ids[i] == 0 {
			vrace_thread_ids[i] = tid
			return i
		}
	}
	return int(tid % u64(vrace_max_threads))
}

fn vrace_shadow_idx(addr u64) int {
	return int((addr >> 3) % u64(vrace_shadow_size))
}

// vrace_shadow_entry returns the 2-way slot for addr: the matching entry, a
// free one, or the primary slot to evict. Two ways halve the direct-mapped
// collision rate without a much larger table.
fn vrace_shadow_entry(addr u64) &VRaceEntry {
	idx := vrace_shadow_idx(addr)
	mut entry := &vrace_shadow[idx]
	if entry.used && entry.addr == addr {
		return entry
	}
	alt := &vrace_shadow[(idx + vrace_shadow_size / 2) % vrace_shadow_size]
	if alt.used && alt.addr == addr {
		return alt
	}
	if !entry.used {
		return entry
	}
	if !alt.used {
		return alt
	}
	return entry
}

fn vrace_release_idx(addr u64) int {
	return int((addr >> 3) % u64(vrace_release_size))
}

fn vrace_report(addr u64, tid u64, is_write bool) {
	if vrace_silent {
		return
	}
	vrace_lock()
	was_silent := vrace_silent
	vrace_silent = true
	vrace_reports++
	vrace_unlock()
	kind := if is_write { 'write' } else { 'read' }
	// Printing itself can be instrumented; suppress nested reports.
	eprintln('vrace: data race on ${kind} at 0x${addr:x} by thread ${tid}')
	vrace_lock()
	vrace_silent = was_silent
	vrace_unlock()
}

// vrace_read reports a read of addr to the detector.
@[markused]
pub fn vrace_read(addr voidptr) {
	vrace_access(addr, false)
}

// vrace_write reports a write of addr to the detector.
@[markused]
pub fn vrace_write(addr voidptr) {
	vrace_access(addr, true)
}

// vrace_readrange reports a read of len bytes starting at addr.
@[markused]
pub fn vrace_readrange(addr voidptr, len int) {
	// One shadow entry covers an aligned word, so visit words, not bytes.
	mut i := 0
	for i < len {
		vrace_access(voidptr(u64(addr) + u64(i)), false)
		i += 8
	}
}

// vrace_writerange reports a write of len bytes starting at addr.
@[markused]
pub fn vrace_writerange(addr voidptr, len int) {
	mut i := 0
	for i < len {
		vrace_access(voidptr(u64(addr) + u64(i)), true)
		i += 8
	}
}

fn vrace_access(addr voidptr, is_write bool) {
	a := u64(addr) & ~u64(7)
	tid := vrace_current_thread_id()
	vrace_lock()
	slot := vrace_slot(tid)
	mut cur := vrace_clocks[slot]
	vrace_clock_tick(mut &cur, slot)
	mut entry := vrace_shadow_entry(a)
	same := entry.used && entry.addr == a
	if !same {
		entry.used = true
		entry.addr = a
		entry.r = VRaceClock{}
		entry.w = VRaceClock{}
	}
	mut report := false
	if same {
		if is_write {
			if !vrace_clock_le(&entry.w, &cur) || !vrace_clock_le(&entry.r, &cur) {
				report = true
			}
			entry.w = cur
		} else {
			if !vrace_clock_le(&entry.w, &cur) {
				report = true
			}
			vrace_clock_merge(mut &entry.r, &cur)
		}
	} else if is_write {
		entry.w = cur
	} else {
		entry.r = cur
	}
	vrace_clocks[slot] = cur
	vrace_unlock()
	// Formatting and stderr I/O must not happen while holding the global lock.
	if report {
		vrace_report(a, tid, is_write)
	}
}

// vrace_release publishes the calling thread's clock on addr.
@[markused]
pub fn vrace_release(addr voidptr) {
	a := u64(addr) & ~u64(7)
	tid := vrace_current_thread_id()
	vrace_lock()
	slot := vrace_slot(tid)
	idx := vrace_release_idx(a)
	mut rel := &vrace_releases[idx]
	if !rel.used || rel.addr != a {
		rel.used = true
		rel.addr = a
		rel.c = VRaceClock{}
	}
	vrace_clock_merge(mut &rel.c, &vrace_clocks[slot])
	vrace_unlock()
}

// vrace_acquire merges the clock published on addr into the calling thread.
@[markused]
pub fn vrace_acquire(addr voidptr) {
	a := u64(addr) & ~u64(7)
	tid := vrace_current_thread_id()
	vrace_lock()
	slot := vrace_slot(tid)
	idx := vrace_release_idx(a)
	rel := &vrace_releases[idx]
	if rel.used && rel.addr == a {
		vrace_clock_merge(mut &vrace_clocks[slot], &rel.c)
	}
	vrace_unlock()
}

// vrace_thread_exit releases the calling thread's slot. Generated thread
// wrappers call it when a spawned thread finishes, so a later thread that
// reuses the OS thread ID starts with a fresh clock.
@[markused]
pub fn vrace_thread_exit() {
	tid := vrace_current_thread_id()
	vrace_lock()
	for i in 0 .. vrace_max_threads {
		if vrace_thread_ids[i] == tid {
			vrace_thread_ids[i] = 0
			vrace_clocks[i] = VRaceClock{}
			break
		}
	}
	vrace_unlock()
}

// vrace_reset clears the detector's tables and clocks. It is meant for tests
// that need a predictable shadow state; no other goroutine may be running.
pub fn vrace_reset() {
	vrace_lock()
	for i in 0 .. vrace_shadow_size {
		vrace_shadow[i] = VRaceEntry{}
	}
	for i in 0 .. vrace_release_size {
		vrace_releases[i] = VRaceRelease{}
	}
	for i in 0 .. vrace_max_threads {
		vrace_thread_ids[i] = 0
		vrace_clocks[i] = VRaceClock{}
	}
	vrace_unlock()
}

// vrace_disable suppresses reports until vrace_enable is called.
@[markused]
pub fn vrace_disable() {
	vrace_lock()
	vrace_silent = true
	vrace_unlock()
}

// vrace_enable resumes reporting after vrace_disable.
@[markused]
pub fn vrace_enable() {
	vrace_lock()
	vrace_silent = false
	vrace_unlock()
}

// vrace_report_count returns the number of races reported so far.
@[markused]
pub fn vrace_report_count() u64 {
	vrace_lock()
	n := vrace_reports
	vrace_unlock()
	return n
}

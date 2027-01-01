// Copyright (c) 2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// GC-reachability style goroutine leak detection, inspired by Go's
// goroutineleakprofile (golang/go#74609).
//
// A goroutine blocked on a channel cannot make progress unless some live
// goroutine can still reach that channel (to send, receive or close it).
// Iteratively marking channels reachable from live goroutines, and goroutines
// waiting on marked channels, finds the blocked goroutines whose primitive is
// unreachable from every live goroutine. Those goroutines are leaked forever.
//
// V's Boehm GC does not scan goroutine stacks, so stack references cannot be
// discovered automatically. This module therefore tracks the runtime's explicit
// synchronization edges (channel creator, fn_arg, wait queues) and lets callers
// declare additional stack references with leak_add_holder / leak_release_root.
// Detection is opt-in and inert unless V_GOROUTINE_LEAK_PROFILE=1 or
// set_leak_profile(true) is called.
@[has_globals]
module goroutines

import os
import strings

// Leak describes a goroutine that is blocked forever on an unreachable
// synchronization primitive.
pub struct Leak {
	pub     gid       int    // goroutine id
	pub     reason    string // wait_reason recorded by gopark
	pub     primitive string // 'nil chan' or 'chan #N (recvq|sendq)'
}

// LeakReport is the result of a leak analysis.
pub struct LeakReport {
	pub     leaks []Leak
}

// LeakChan is one channel tracked by the reachability analysis.
struct LeakChan {
	c &Chan
mut:
	creator &Goroutine = unsafe { nil }
	holders []int // goroutine ids explicitly declared to hold c
}

__global leak_tracing = false
__global leak_mu = SpinLock{}
__global leak_chans = []LeakChan{}

// leak_profile_enabled reports whether goroutine leak detection is active.
// V_GOROUTINE_LEAK_PROFILE=1 enables it at startup; set_leak_profile toggles
// it later.
pub fn leak_profile_enabled() bool {
	return leak_tracing
}

// set_leak_profile enables or disables leak detection and resets the tracked
// channel registry. It is intended for tests and one-shot diagnostics; toggling
// it does not retroactively register channels created while disabled.
pub fn set_leak_profile(enabled bool) {
	leak_mu.acquire()
	leak_chans.clear()
	leak_mu.release()
	leak_tracing = enabled
}

// leak_add_holder declares that the goroutine with id gid currently holds a
// reference to channel c on its stack. gid must be a non-negative goroutine id.
// Without this declaration a stack-only reference cannot be seen by V.
pub fn leak_add_holder(gid int, c &Chan) {
	if !leak_tracing || gid < 0 || c == unsafe { nil } {
		return
	}
	leak_mu.acquire()
	defer { leak_mu.release() }
	idx := leak_entry_idx_unlocked(c, true)
	for holder in leak_chans[idx].holders {
		if holder == gid {
			return
		}
	}
	leak_chans[idx].holders << gid
}

// leak_release_root declares that the creator of c has dropped its reference
// to c. The implicit creator -> channel reachability edge is removed, so a
// goroutine parked on c will be reported if no live goroutine holds c.
pub fn leak_release_root(c &Chan) {
	if !leak_tracing || c == unsafe { nil } {
		return
	}
	leak_mu.acquire()
	defer { leak_mu.release() }
	idx := leak_entry_idx_unlocked(c, false)
	if idx >= 0 {
		leak_chans[idx].creator = unsafe { nil }
	}
}

// report_leaks prints the current leak report when profiling is enabled and
// returns it. With profiling disabled it returns an empty report without
// inspecting scheduler state.
pub fn report_leaks() LeakReport {
	r := leak_report()
	if leak_tracing && r.len() > 0 {
		print(r.format())
	}
	return r
}

// leak_report computes the goroutines blocked forever on unreachable
// synchronization primitives. It returns an empty report unless profiling is
// enabled. The returned Leak entries are sorted by goroutine id; primitive
// numbers refer to the order in which channels were tracked.
pub fn leak_report() LeakReport {
	if !leak_tracing {
		return LeakReport{}
	}

	// Snapshot the channel registry and the goroutine table under their locks.
	leak_mu.acquire()
	chans := leak_chans.clone()
	leak_mu.release()

	allgs_mu.acquire()
	gs := allgs.clone()
	allgs_mu.release()

	// Collect the goroutines parked on each channel's wait queues.
	// Pointer-keyed maps are used because `==` on references compares struct
	// contents rather than addresses in V.
	mut wait_queues := []map[voidptr]string{cap: chans.len}
	for _ in 0 .. chans.len {
		wait_queues << map[voidptr]string{}
	}
	for i, entry in chans {
		mut c := entry.c
		c.mu.acquire()
		for sg := c.recvq.first; sg != unsafe { nil }; sg = sg.next {
			if sg.g != unsafe { nil } {
				wait_queues[i][voidptr(sg.g)] = 'recvq'
			}
		}
		for sg := c.sendq.first; sg != unsafe { nil }; sg = sg.next {
			if sg.g != unsafe { nil } {
				wait_queues[i][voidptr(sg.g)] = 'sendq'
			}
		}
		c.mu.release()
	}
	mut blocked_chan := map[voidptr]int{}
	for ci, wq in wait_queues {
		for gp, _ in wq {
			blocked_chan[gp] = ci
		}
	}

	// Live roots: runnable/running goroutines, plus goroutines parked on
	// primitives this analysis does not model (e.g. netpoll, timers, custom
	// gopark reasons), which may be woken by external events.
	mut live_g := map[voidptr]bool{}
	mut live_gids := map[int]bool{}
	mut gid_by_ptr := map[voidptr]int{}
	for g in gs {
		gid_by_ptr[voidptr(g)] = int(g.id)
		if is_unblocked_root(g) {
			live_g[voidptr(g)] = true
			live_gids[int(g.id)] = true
		}
	}
	// main_g is created in init() and is not stored in allgs.
	if gsched.main_g != unsafe { nil } {
		mgp := voidptr(gsched.main_g)
		gid_by_ptr[mgp] = int(gsched.main_g.id)
		if is_unblocked_root(gsched.main_g) {
			live_g[mgp] = true
			live_gids[int(gsched.main_g.id)] = true
		}
	}

	// Fixpoint: a live goroutine reaches a channel it can operate on, and a
	// reachable channel can wake every goroutine waiting on it.
	mut live_c := []bool{len: chans.len}
	for {
		mut changed := false
		for ci, entry in chans {
			if !live_c[ci] && chan_has_live_holder(entry, live_g, live_gids, gs) {
				live_c[ci] = true
				changed = true
			}
		}
		for ci, reachable in live_c {
			if !reachable {
				continue
			}
			for gp, _ in wait_queues[ci] {
				if !live_g[gp] {
					live_g[gp] = true
					if gp in gid_by_ptr {
						live_gids[gid_by_ptr[gp]] = true
					}
					changed = true
				}
			}
		}
		if !changed {
			break
		}
	}

	mut leaks := []Leak{}
	for g in gs {
		if g.status != .waiting || live_g[voidptr(g)] || !is_chan_wait_reason(g.wait_reason) {
			continue
		}
		mut primitive := 'unknown chan'
		if g.wait_reason.contains('(nil chan)') {
			primitive = 'nil chan'
		} else if voidptr(g) in blocked_chan {
			ci := blocked_chan[voidptr(g)]
			primitive = 'chan #${ci} (${wait_queues[ci][voidptr(g)]})'
		}
		leaks << Leak{
			gid:       int(g.id)
			reason:    g.wait_reason
			primitive: primitive
		}
	}
	leaks.sort(a.gid < b.gid)
	return LeakReport{ leaks: leaks }
}

// format renders the report as a human-readable summary.
pub fn (r LeakReport) format() string {
	if r.leaks.len == 0 {
		return 'no goroutine leaks detected'
	}
	mut b := strings.new_builder(128)
	b.write_string('goroutine leak report (${r.leaks.len} leaked):\n')
	for leak in r.leaks {
		b.write_string('  goroutine ${leak.gid}: ${leak.reason} on ${leak.primitive}\n')
	}
	return b.str()
}

// len returns the number of leaked goroutines in the report.
pub fn (r LeakReport) len() int {
	return r.leaks.len
}

// init_leak_tracing enables leak tracking when requested by the environment.
// Called from the module's single init() in init.v.
fn init_leak_tracing() {
	leak_tracing = os.getenv('V_GOROUTINE_LEAK_PROFILE') == '1'
}

// leak_track_new_chan records a newly created channel together with its
// creating goroutine; called from chan_make only when leak tracing is enabled.
fn leak_track_new_chan(c &Chan) {
	leak_mu.acquire()
	defer { leak_mu.release() }
	// get_current_g is @[unsafe]: it reinterprets the thread-local G pointer.
	// Storing &Chan/&Goroutine references also requires unsafe in this tree.
	creator := unsafe { get_current_g() }
	unsafe {
		leak_chans << LeakChan{
			c:       c
			creator: creator
		}
	}
}

// leak_entry_idx_unlocked finds c in leak_chans, appending it when create is
// true. The caller must hold leak_mu.
fn leak_entry_idx_unlocked(c &Chan, create bool) int {
	for i, entry in leak_chans {
		if voidptr(entry.c) == voidptr(c) {
			return i
		}
	}
	if !create {
		return -1
	}
	// Storing a &Chan reference in the registry requires unsafe in this tree.
	unsafe {
		leak_chans << LeakChan{ c: c }
	}
	return leak_chans.len - 1
}

// is_chan_wait_reason reports whether reason describes a permanent channel
// block modeled by this analysis.
fn is_chan_wait_reason(reason string) bool {
	return reason == 'chan send' || reason == 'chan receive'
		|| reason == 'chan send (nil chan)' || reason == 'chan receive (nil chan)'
}

// is_unblocked_root reports whether g is runnable or parked on an unmodeled
// primitive that may be woken externally.
fn is_unblocked_root(g &Goroutine) bool {
	if g == unsafe { nil } {
		return false
	}
	return match g.status {
		.runnable, .running { true }
		.waiting { !is_chan_wait_reason(g.wait_reason) }
		else { false }
	}
}

// chan_has_live_holder reports whether any live goroutine can still operate on
// entry.c, through its creator link, an explicit holder declaration, or fn_arg.
fn chan_has_live_holder(entry LeakChan, live_g map[voidptr]bool,
	live_gids map[int]bool, gs []&Goroutine) bool {
	if entry.creator != unsafe { nil } && live_g[voidptr(entry.creator)] {
		return true
	}
	for gid in entry.holders {
		if live_gids[gid] {
			return true
		}
	}
	for g in gs {
		if g.fn_arg == voidptr(entry.c) && live_g[voidptr(g)] {
			return true
		}
	}
	return false
}

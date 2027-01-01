// Copyright (c) 2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module goroutines

import time

// LeakTestArg carries a channel without putting its address in fn_arg.
struct LeakTestArg {
	c &Chan
}

fn leak_test_find_leak(r LeakReport, gid int) bool {
	for leak in r.leaks {
		if leak.gid == gid {
			return true
		}
	}
	return false
}

fn leak_test_entry(r LeakReport, gid int) Leak {
	for leak in r.leaks {
		if leak.gid == gid {
			return leak
		}
	}
	assert false, 'expected a leak report entry for goroutine ${gid}'
	return Leak{}
}

fn leak_test_add_parked(gid u64, c &Chan, recv bool) &Goroutine {
	mut g := &Goroutine{
		id:          gid
		status:      .waiting
		wait_reason: if recv { 'chan receive' } else { 'chan send' }
	}
	mut sg := &Sudog{
		g: g
		c: voidptr(c)
	}
	// Match chan.v's pattern for mutating fields through a &Chan parameter.
	mut ch := unsafe { c }
	ch.mu.acquire()
	if recv {
		ch.recvq.enqueue(sg)
	} else {
		ch.sendq.enqueue(sg)
	}
	ch.mu.release()
	return g
}

fn leak_test_begin() (int, bool) {
	set_leak_profile(true)
	allgs_mu.acquire()
	base_len := allgs.len
	allgs_mu.release()
	return base_len, gc_is_enabled()
}

fn leak_test_finish(base_len int, gc_was_enabled bool) {
	allgs_mu.acquire()
	allgs = allgs[..base_len]
	allgs_mu.release()
	set_leak_profile(false)
	if gc_was_enabled {
		gc_enable()
	}
}

@[unsafe]
fn leak_test_parked_recv(arg voidptr) &Goroutine {
	allgs_mu.acquire()
	defer { allgs_mu.release() }
	for g in allgs {
		if g.status == .waiting && g.wait_reason == 'chan receive' && g.fn_arg == arg {
			return g
		}
	}
	return unsafe { nil }
}

fn leak_test_g_alive(gp &Goroutine) bool {
	allgs_mu.acquire()
	defer { allgs_mu.release() }
	for g in allgs {
		if voidptr(g) == voidptr(gp) && g.status != .dead {
			return true
		}
	}
	return false
}

fn test_leak_report_format_and_len() {
	empty := LeakReport{}
	assert empty.len() == 0
	assert empty.format() == 'no goroutine leaks detected'
	report := LeakReport{
		leaks: [Leak{
			gid:       7
			reason:    'chan receive'
			primitive: 'chan #0 (recvq)'
		}]
	}
	assert report.len() == 1
	assert report.format().contains('goroutine 7: chan receive on chan #0 (recvq)')
}

fn test_leak_disabled_is_inert() {
	set_leak_profile(false)
	assert !leak_profile_enabled()
	allgs_mu.acquire()
	base_len := allgs.len
	allgs_mu.release()
	c := chan_make(int(sizeof(int)), 0)
	g := leak_test_add_parked(900001, c, true)
	allgs_mu.acquire()
	allgs << g
	allgs_mu.release()
	defer {
		allgs_mu.acquire()
		allgs = allgs[..base_len]
		allgs_mu.release()
	}
	assert leak_report().len() == 0
	assert report_leaks().len() == 0
}

fn test_leak_unreachable_chan() {
	base_len, gc_was := leak_test_begin()
	defer { leak_test_finish(base_len, gc_was) }

	c := chan_make(int(sizeof(int)), 0)
	g := leak_test_add_parked(900002, c, true)
	leak_release_root(c)
	allgs_mu.acquire()
	allgs << g
	allgs_mu.release()

	report := leak_report()
	entry := leak_test_entry(report, 900002)
	assert entry.reason == 'chan receive'
	assert entry.primitive == 'chan #0 (recvq)'
	assert report.format().contains('goroutine 900002')
}

fn test_leak_reachable_chan() {
	base_len, gc_was := leak_test_begin()
	defer { leak_test_finish(base_len, gc_was) }

	// main_g is running and created c, so c is reachable and the waiter is not
	// permanently blocked.
	c := chan_make(int(sizeof(int)), 0)
	g := leak_test_add_parked(900003, c, true)
	allgs_mu.acquire()
	allgs << g
	allgs_mu.release()

	assert !leak_test_find_leak(leak_report(), 900003)
}

fn test_leak_transitive_reachability() {
	base_len, gc_was := leak_test_begin()
	defer { leak_test_finish(base_len, gc_was) }

	c1 := chan_make(int(sizeof(int)), 0)
	c2 := chan_make(int(sizeof(int)), 0)
	leak_release_root(c1)
	leak_release_root(c2)
	g1 := leak_test_add_parked(900004, c1, true)
	g2 := leak_test_add_parked(900005, c2, false)
	// g1 holds c2 on its stack; once c1 is unreachable, g1 cannot wake g2.
	leak_add_holder(int(g1.id), c2)
	mut live := &Goroutine{
		id:     900006
		status: .runnable
	}
	allgs_mu.acquire()
	allgs << g1
	allgs << g2
	allgs << live
	allgs_mu.release()

	r1 := leak_report()
	assert leak_test_find_leak(r1, 900004)
	assert leak_test_find_leak(r1, 900005)
	assert !leak_test_find_leak(r1, 900006)

	// A live goroutine holding c2 makes c2 reachable, so g2 is not a leak.
	leak_add_holder(int(live.id), c2)
	r2 := leak_report()
	assert leak_test_find_leak(r2, 900004)
	assert !leak_test_find_leak(r2, 900005)
}

fn test_leak_nil_chan() {
	base_len, gc_was := leak_test_begin()
	defer { leak_test_finish(base_len, gc_was) }

	g := &Goroutine{
		id:          900007
		status:      .waiting
		wait_reason: 'chan receive (nil chan)'
	}
	allgs_mu.acquire()
	allgs << g
	allgs_mu.release()

	r := leak_report()
	entry := leak_test_entry(r, 900007)
	assert entry.primitive == 'nil chan'
	assert entry.reason == 'chan receive (nil chan)'
}

fn leak_test_blocked_recv(arg voidptr) {
	// Reinterpret the goroutine's voidptr argument as our test struct.
	a := unsafe { &LeakTestArg(arg) }
	mut value := 0
	chan_recv(a.c, voidptr(&value), true)
}

fn test_leak_parked_goroutine() {
	base_len, gc_was := leak_test_begin()
	if gc_was {
		gc_disable()
	}
	allgs_mu.acquire()
	allgs = allgs[..base_len]
	allgs_mu.release()
	defer { leak_test_finish(base_len, gc_was) }

	c := chan_make(int(sizeof(int)), 0)
	arg := &LeakTestArg{ c: c }
	goroutine_create(voidptr(leak_test_blocked_recv), voidptr(arg), 0)

	// The first worker goroutine can have id 0 (like main_g), so identify the
	// parked goroutine by its pointer rather than by a non-zero id sentinel.
	mut parked := unsafe { &Goroutine(nil) }
	for _ in 0 .. 200 {
		parked = unsafe { leak_test_parked_recv(voidptr(arg)) }
		if parked != unsafe { nil } {
			break
		}
		time.sleep(time.millisecond)
	}
	assert parked != unsafe { nil }, 'goroutine did not park on the channel'
	// main_g created c and still holds it: no leak yet.
	assert !leak_test_find_leak(leak_report(), int(parked.id))

	// Simulate main dropping its last reference to c. The local c is kept only
	// so the test can close the channel and clean up the waiter afterwards.
	leak_release_root(c)
	r := leak_report()
	entry := leak_test_entry(r, int(parked.id))
	assert entry.reason == 'chan receive'
	assert entry.primitive == 'chan #0 (recvq)'

	// Unblock the waiter so the test leaves no permanently parked goroutine.
	chan_close(c)
	mut cleaned := false
	for _ in 0 .. 200 {
		if !leak_test_g_alive(parked) {
			cleaned = true
			break
		}
		time.sleep(time.millisecond)
	}
	assert cleaned, 'parked goroutine did not exit after close'
}

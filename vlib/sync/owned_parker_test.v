// vtest ownership
// vtest vflags: -ownership
module main

import sync
import sync.arc
import time

fn test_owned_parker_scope() {
	owner := sync.new_owned_parker()
	mut p := owner.get()
	p.unpark(sync.thread_id())
	p.park()
	p.unpark(0)
}

fn test_owned_parker_early_drop() {
	mut owner := sync.new_owned_parker()
	owner.drop()
	owner.drop()
}

fn owned_parker_worker(owner arc.Arc[sync.OwnedParker], ready chan u64) arc.Arc[sync.OwnedParker] {
	mut p := owner.get().get()
	ready <- sync.thread_id()
	p.park()
	return owner
}

fn run_owned_parker_worker() arc.Weak[sync.OwnedParker] {
	owner := arc.new(sync.new_owned_parker())
	ready := chan u64{cap: 1}
	t := spawn owned_parker_worker(owner.clone(), ready)
	tid := <-ready
	mut p := owner.get().get()
	sw := time.new_stopwatch()
	mut registered := false
	for sw.elapsed() < 2 * time.second {
		registered = p.has_waiter_for_test(tid)
		if registered {
			break
		}
		time.sleep(time.millisecond)
	}
	p.unpark(tid)
	mut returned := t.wait()
	returned.drop()
	assert registered
	assert owner.strong_count() == 1
	return owner.downgrade()
}

fn test_owned_parker_wake_and_join() {
	weak := run_owned_parker_worker()
	assert weak.upgrade() == none
}

fn shared_parker_worker(shared owner sync.OwnedParker, tid u64) {
	lock owner {
		mut p := owner.get()
		p.unpark(tid)
	}
}

fn test_shared_parker_survives_worker_exit() {
	shared owner := sync.new_owned_parker()
	t := spawn shared_parker_worker(shared owner, sync.thread_id())
	t.wait()
	lock owner {
		mut p := owner.get()
		p.park()
	}
}

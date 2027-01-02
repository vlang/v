// vtest vflags: -gc vgc
// vtest build: !race?
// vtest retry: 3
// A busy machine can take more than the second after which vgc gives up stopping a thread.
// A collection must keep what every thread uses, also a thread that is blocked, that runs without
// allocating, that never allocated, that did not start yet, or that ended and was not joined. vgc
// used to wait 1 ms for the threads to stop at an allocation, and then collected without them.
import os
import sync
import sync.stdatomic
import time

const kept_value = 4242
const reused_value = 1

struct StopNode {
mut:
	v    int
	next &StopNode = unsafe { nil }
	pad  [4]int
}

struct StopShared {
mut:
	a     []&StopNode
	b     []&StopNode
	empty &StopNode = unsafe { nil }
	stop  u64
	ready sync.Semaphore
	go    sync.Semaphore
}

@[noinline]
fn make_stop_node(v int) &StopNode {
	return &StopNode{
		v: v
	}
}

fn new_stop_shared(n int) &StopShared {
	mut s := &StopShared{}
	s.ready.init(0)
	s.go.init(0)
	s.empty = make_stop_node(7)
	for _ in 0 .. n {
		s.a << make_stop_node(kept_value)
		s.b << s.empty
	}
	return s
}

// collect_and_reuse collects, then fills the slots that were freed with nodes of another value.
@[noinline]
fn collect_and_reuse(rounds int) {
	mut sum := 0
	mut fastest := time.infinite
	for round in 0 .. rounds {
		sw := time.new_stopwatch()
		gc_collect()
		elapsed := sw.elapsed()
		if elapsed < fastest {
			fastest = elapsed
		}
		if round > 0 {
			// The last round allocated more than 2 MB. A collection that ran counts from 0 again; one
			// that could not stop a thread frees nothing and keeps counting.
			assert gc_heap_usage().bytes_since_gc < 1024 * 1024
		}
		mut head := make_stop_node(reused_value)
		for _ in 0 .. 50_000 {
			mut n := make_stop_node(reused_value)
			n.next = head
			head = n
		}
		sum += head.v
	}
	assert sum == rounds * reused_value
	// It takes milliseconds. A thread that stopped by itself runs on when it sees that the
	// collection ended; it must not take the second after which vgc gives up waiting for it.
	// One round can be slow on a busy machine, but such a wait would delay all of them.
	assert fastest < 500 * time.millisecond
}

// move_nodes moves every node from a to b and back until it is told to stop. A node is always in
// one of the two arrays or in the variable p. Returns how many nodes were lost.
fn move_nodes(mut s StopShared, allocate_first bool) int {
	if allocate_first {
		s.empty = make_stop_node(7)
	}
	s.ready.post()
	for stdatomic.load_u64(&s.stop) == 0 {
		for i in 0 .. s.a.len {
			p := s.a[i]
			s.a[i] = s.empty
			s.b[i] = p
		}
		for i in 0 .. s.a.len {
			p := s.b[i]
			s.b[i] = s.empty
			s.a[i] = p
		}
	}
	mut lost := 0
	for n in s.a {
		if n.v != kept_value {
			lost++
		}
	}
	return lost
}

fn lost_while_moving(allocate_first bool) int {
	mut s := new_stop_shared(2000)
	t := spawn move_nodes(mut s, allocate_first)
	s.ready.wait()
	collect_and_reuse(20)
	stdatomic.store_u64(&s.stop, 1)
	return t.wait()
}

fn test_a_busy_thread_that_does_not_allocate_keeps_its_objects() {
	$if vgc ? {
		assert lost_while_moving(true) == 0
	}
}

fn test_a_busy_thread_that_never_allocated_keeps_its_objects() {
	$if vgc ? {
		assert lost_while_moving(false) == 0
	}
}

fn count_lost(nodes &&StopNode, n int) int {
	mut lost := 0
	for i in 0 .. n {
		if unsafe { nodes[i].v } != kept_value {
			lost++
		}
	}
	return lost
}

// hold_nodes keeps 1000 nodes on its stack only, below the frames of its earlier allocations.
@[noinline]
fn hold_nodes(mut s StopShared, depth int) int {
	if depth > 0 {
		return hold_nodes(mut s, depth - 1) + depth - depth
	}
	mut nodes := [1000]&StopNode{init: make_stop_node(kept_value)}
	s.ready.post()
	s.go.wait()
	return count_lost(&nodes[0], nodes.len)
}

fn blocked_holder(mut s StopShared) int {
	s.empty = make_stop_node(7)
	return hold_nodes(mut s, 8)
}

fn test_a_blocked_thread_keeps_its_objects() {
	$if vgc ? {
		mut s := new_stop_shared(0)
		t := spawn blocked_holder(mut s)
		s.ready.wait()
		collect_and_reuse(5)
		s.go.post()
		lost := t.wait()
		assert lost == 0
	}
}

// take_nodes takes the nodes out of the shared array, and never allocates.
fn take_nodes(mut s StopShared) int {
	mut nodes := [1000]&StopNode{init: s.empty}
	for i in 0 .. nodes.len {
		nodes[i] = s.a[i]
		s.a[i] = s.empty
	}
	s.ready.post()
	s.go.wait()
	return count_lost(&nodes[0], nodes.len)
}

fn test_a_blocked_thread_that_never_allocated_keeps_its_objects() {
	$if vgc ? {
		mut s := new_stop_shared(1000)
		t := spawn take_nodes(mut s)
		s.ready.wait()
		collect_and_reuse(5)
		s.go.post()
		lost := t.wait()
		assert lost == 0
	}
}

// sync starts the threads of a WaitGroup in a C file of its own.
fn test_a_blocked_thread_of_a_waitgroup_keeps_its_objects() {
	$if vgc ? {
		mut s := new_stop_shared(1000)
		mut lost := &StopShared{}
		mut wg := sync.new_waitgroup()
		wg.go(fn [mut s, mut lost] () {
			n := take_nodes(mut s)
			stdatomic.store_u64(&lost.stop, u64(n))
		})
		s.ready.wait()
		collect_and_reuse(5)
		s.go.post()
		wg.wait()
		assert stdatomic.load_u64(&lost.stop) == 0
	}
}

fn collect_in_a_thread() int {
	collect_and_reuse(5)
	return 1
}

@[noinline]
fn hold_nodes_and_join() int {
	mut nodes := [1000]&StopNode{init: make_stop_node(kept_value)}
	t := spawn collect_in_a_thread()
	t.wait()
	return count_lost(&nodes[0], nodes.len)
}

fn test_the_main_thread_keeps_its_objects_while_it_joins() {
	$if vgc ? {
		assert hold_nodes_and_join() == 0
	}
}

fn return_node() &StopNode {
	return make_stop_node(kept_value)
}

fn test_the_result_of_an_ended_thread_is_kept_until_it_is_joined() {
	$if vgc ? {
		mut threads := []thread &StopNode{}
		for _ in 0 .. 50 {
			threads << spawn return_node()
		}
		time.sleep(100 * time.millisecond)
		collect_and_reuse(5)
		for t in threads {
			node := t.wait()
			assert node.v == kept_value
		}
	}
}

fn check_argument(node &StopNode, mut s StopShared) {
	if node.v != kept_value {
		stdatomic.add_u64(&s.stop, 1)
	}
	s.ready.post()
}

fn collect_until_told(mut s StopShared) {
	for stdatomic.load_u64(&s.stop) == 0 {
		collect_and_reuse(1)
	}
	s.ready.post()
}

fn test_the_argument_of_a_starting_thread_is_kept() {
	$if vgc ? {
		mut collector := new_stop_shared(0)
		mut s := new_stop_shared(0)
		spawn collect_until_told(mut collector)
		for _ in 0 .. 500 {
			spawn check_argument(make_stop_node(kept_value), mut s)
		}
		for _ in 0 .. 500 {
			s.ready.wait()
		}
		stdatomic.store_u64(&collector.stop, 1)
		collector.ready.wait()
		assert stdatomic.load_u64(&s.stop) == 0
	}
}

fn wait_for_go(mut s StopShared, i int) int {
	node := make_stop_node(kept_value + i)
	s.ready.post()
	s.go.wait()
	return node.v - i
}

fn test_more_than_64_threads_can_allocate() {
	$if vgc ? {
		mut s := new_stop_shared(0)
		mut threads := []thread int{}
		for i in 0 .. 200 {
			threads << spawn wait_for_go(mut s, i)
		}
		for _ in 0 .. 200 {
			s.ready.wait()
		}
		collect_and_reuse(3)
		for _ in 0 .. 200 {
			s.go.post()
		}
		for t in threads {
			value := t.wait()
			assert value == kept_value
		}
	}
}

fn sleep_for(d time.Duration) time.Duration {
	sw := time.new_stopwatch()
	time.sleep(d)
	return sw.elapsed()
}

fn test_a_collection_does_not_end_a_sleep() {
	$if vgc ? {
		t := spawn sleep_for(300 * time.millisecond)
		for _ in 0 .. 20 {
			time.sleep(5 * time.millisecond)
			gc_collect()
		}
		slept := t.wait()
		assert slept >= 299 * time.millisecond
	}
}

struct CollectLoop {
mut:
	done      u64
	timed_out u64
}

// collect_until_done collects again and again, for at most a minute.
fn collect_until_done(mut c CollectLoop) {
	sw := time.new_stopwatch()
	for stdatomic.load_u64(&c.done) == 0 {
		gc_collect()
		if sw.elapsed() > time.minute {
			stdatomic.store_u64(&c.timed_out, 1)
			return
		}
	}
}

fn test_a_thread_runs_between_collections_that_follow_each_other() {
	$if vgc ? {
		// vgc used to keep a stopped thread waiting for as long as the next collection started at
		// once, here until the other thread gave up.
		// Collections of 32 MB take long enough that the waiting thread sleeps between its looks.
		mut ballast := [][]u8{}
		for _ in 0 .. 512 {
			ballast << []u8{len: 64 * 1024, init: 7}
		}
		mut keep := []&StopNode{}
		for i in 0 .. 20000 {
			keep << make_stop_node(i)
		}
		mut c := &CollectLoop{}
		t := spawn collect_until_done(mut c)
		time.sleep(50 * time.millisecond)
		for _ in 0 .. 20 {
			keep << make_stop_node(kept_value)
			gc_collect()
		}
		stdatomic.store_u64(&c.done, 1)
		t.wait()
		assert stdatomic.load_u64(&c.timed_out) == 0
		assert count_lost(&keep[20000], 20) == 0
		assert ballast.len == 512
	}
}

fn test_a_forked_child_can_collect() {
	$if vgc ?&& !windows {
		// The other thread is blocked in the parent, and does not exist in the child.
		mut s := new_stop_shared(0)
		t := spawn wait_for_go(mut s, 0)
		s.ready.wait()
		pid := os.fork()
		if pid == 0 {
			collect_and_reuse(3)
			// Here both the thread that forked and a new one have to stop for a collection.
			ok := lost_while_moving(true) == 0 && hold_nodes_and_join() == 0
			C._exit(if ok { 0 } else { 3 })
		}
		mut status := i32(-1)
		assert C.waitpid(pid, &status, 0) == pid
		s.go.post()
		t.wait()
		assert status == 0
	}
}

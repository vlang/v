// vtest vflags: -gc vgc
// vtest build: !race?
// vtest retry: 3
// A busy machine can take more than the second after which vgc gives up stopping a thread.
// The parts of stopping the threads that only vgc's own state shows.
@[has_globals]
module builtin

#include "@VEXEROOT/vlib/builtin/testdata/vgc_stop_threads.h"

fn C.alarm(seconds u32) u32
fn C.vgc_test_register_kinds() int
fn C.vgc_test_hold_in_register(kind int, inverted uint, held &u32, go &u32)
fn C.vgc_test_open_handles() int
fn C.vgc_test_fail_to_start() int
fn C.vgc_test_stop_lock_is_private() int
fn C.vgc_test_stop_keeps_errno() int
fn C.vgc_test_child_keeps_no_lock() int
fn C.vgc_test_collector_blocks_signals() int
fn C.vgc_test_blocks_signals() int
fn C.vgc_test_signals_wait_for_the_end() int
fn C.vgc_test_send_signals(f fn (), done &u32)
fn C.vgc_test_watch_exit()
fn C.vgc_test_count_signals()
fn C.vgc_test_signal_counted_thread() int
fn C.vgc_test_blocked_at_exit() int
fn C.vgc_test_forget_xstate() int
fn C.vgc_test_read_byte(fd int, started &u32) int
fn C.vgc_test_block_stop_signal(block int)
fn C.vgc_test_run_on_signal_stack(f fn ()) int
fn C.vgc_test_ctor_thread_result() int
fn C.vgc_test_cancel_and_spin(started &u32, go &u32) int

fn test_a_collection_that_cannot_stop_a_thread_frees_nothing() {
	$if vgc ? {
		mut gate := &VgcStopGate{}
		t := spawn vgc_test_stay_inside(mut gate)
		vgc_test_wait_for(&gate.inside)
		garbage := vgc_test_garbage()
		cycles := vgc_heap.gc_cycle
		skipped := vgc_heap.gc_skipped
		gc_collect()
		assert vgc_heap.gc_skipped == skipped + 1
		assert vgc_heap.gc_cycle == cycles
		assert vgc_test_allocated(garbage) == garbage.len
		// The threads run on, and the next collection works.
		C.vgc_atomic_store_u32(&gate.go, 1)
		t.wait()
		gc_collect()
		assert vgc_heap.gc_skipped == skipped + 1
		assert vgc_heap.gc_cycle == cycles + 1
		// The objects were garbage all along. A word on the stack can look like one or two.
		assert vgc_test_allocated(garbage) < garbage.len / 2
	}
}

struct VgcStopGate {
mut:
	inside u32
	go     u32
	slot   int
}

fn vgc_test_wait_for(flag &u32) {
	mut round := 0
	for C.vgc_atomic_load_u32(flag) == 0 {
		round++
		C.vgc_backoff(round)
	}
}

// vgc_test_stay_inside stays inside vgc, where the collector must not stop it.
fn vgc_test_stay_inside(mut gate VgcStopGate) {
	idx := vgc_enter()
	C.vgc_atomic_store_u32(&gate.inside, 1)
	vgc_test_wait_for(&gate.go)
	vgc_leave(idx)
}

// vgc_test_garbage returns the inverted addresses of objects that nothing refers to. They are
// large, so each has a span of its own, which the next collection sweeps.
@[noinline]
fn vgc_test_garbage() [32]uint {
	mut inverted := [32]uint{}
	for i in 0 .. inverted.len {
		inverted[i] = ~uint(vgc_malloc(50_000))
	}
	return inverted
}

// vgc_test_allocated returns how many of the objects were not freed.
@[noinline]
fn vgc_test_allocated(inverted [32]uint) int {
	mut n := 0
	for i in inverted {
		if vgc_test_is_allocated(i) {
			n++
		}
	}
	return n
}

@[noinline]
fn vgc_test_is_allocated(inverted uint) bool {
	span := vgc_find_span(voidptr(~inverted))
	return span != unsafe { nil } && span.in_use && span.alloc_count > 0
}

fn vgc_test_own_slot() int {
	return C.vgc_get_cache_idx()
}

fn test_threads_give_their_slots_back() {
	$if vgc ? {
		used := vgc_heap.ncaches
		for _ in 0 .. 300 {
			t := spawn vgc_test_own_slot()
			slot := t.wait()
			assert slot > 0
		}
		// They ran one after the other. A thread can be joined before its slot is free.
		assert vgc_heap.ncaches <= used + 4
		for i in 1 .. vgc_heap.ncaches {
			cache := unsafe { &vgc_heap.caches[i] }
			if !cache.registered {
				assert cache.thread_id == 0
			}
		}
	}
}

fn test_the_calls_of_vgc_are_balanced() {
	$if vgc ? {
		idx := C.vgc_get_cache_idx()
		cache := unsafe { &vgc_heap.caches[idx] }
		assert cache.in_vgc == 0
		p := vgc_malloc(100)
		assert cache.in_vgc == 0
		q := vgc_realloc(p, 50000)
		assert cache.in_vgc == 0
		vgc_free(q)
		vgc_free(voidptr(idx + 1)) // no object of the heap
		_ = vgc_malloc_noscan(3)
		_ = vgc_malloc_noscan(50000)
		assert vgc_get_obj_size(voidptr(idx + 1)) == 0
		assert !vgc_is_heap_ptr(1)
		gc_collect()
		gc_disable()
		gc_collect()
		gc_enable()
		assert cache.in_vgc == 0
	}
}

fn test_a_root_block_keeps_what_it_points_to() {
	$if vgc ? {
		first := vgc_root_alloc(voidptr(32 * sizeof(uint)))
		middle := vgc_root_alloc(voidptr(1))
		last := vgc_root_alloc(voidptr(1))
		objects := vgc_test_garbage()
		vgc_test_store(first, objects)
		gc_collect()
		assert vgc_test_allocated(objects) == objects.len
		// The list stays whole, whichever block leaves it.
		vgc_root_free(middle)
		gc_collect()
		assert vgc_test_allocated(objects) == objects.len
		vgc_root_free(last)
		gc_collect()
		assert vgc_test_allocated(objects) == objects.len
		vgc_root_free(first)
		assert vgc_heap.roots == unsafe { nil }
		gc_collect()
		assert vgc_test_allocated(objects) < objects.len / 2
	}
}

// vgc_test_store stores the addresses in a block.
@[noinline]
fn vgc_test_store(block voidptr, inverted [32]uint) {
	for i in 0 .. inverted.len {
		unsafe {
			(&uint(block))[i] = ~inverted[i]
		}
	}
}

fn test_the_lock_of_the_collector() {
	$if vgc ? {
		assert C.vgc_test_stop_lock_is_private() == 1
		assert C.vgc_test_stop_keeps_errno() == 1
		assert C.vgc_test_child_keeps_no_lock() == 1
	}
}

fn test_a_thread_that_cannot_start_leaves_no_root_block() {
	$if vgc ? {
		roots := vgc_heap.roots
		// The caller must get an error: 0 would mean that the thread runs.
		assert C.vgc_test_fail_to_start() != 0
		assert voidptr(vgc_heap.roots) == voidptr(roots)
	}
}

fn vgc_test_hold(kind int, inverted uint, mut gate VgcStopGate) {
	C.vgc_test_hold_in_register(kind, inverted, &gate.inside, &gate.go)
}

fn test_the_registers_of_a_stopped_thread_are_roots() {
	$if vgc ? {
		vgc_test_registers(C.vgc_test_register_kinds())
		if C.vgc_test_forget_xstate() != 0 {
			// Without the upper halves.
			vgc_test_registers(2)
		}
	}
}

fn vgc_test_registers(kinds int) {
	$if vgc ? {
		for kind in 0 .. kinds {
			objects := vgc_test_garbage()
			// One thread holds the last object, the others are garbage.
			mut gate := &VgcStopGate{}
			t := spawn vgc_test_hold(kind, objects[31], mut gate)
			vgc_test_wait_for(&gate.inside)
			skipped := vgc_heap.gc_skipped
			gc_collect()
			held := vgc_test_is_allocated(objects[31])
			left := vgc_test_allocated(objects)
			C.vgc_atomic_store_u32(&gate.go, 1)
			t.wait()
			assert vgc_heap.gc_skipped == skipped
			assert held, 'kind ${kind}'
			assert left < objects.len / 2, 'kind ${kind}'
		}
	}
}

fn test_threads_leave_no_handles_open() {
	$if vgc ? {
		for round in 0 .. 2 {
			before := C.vgc_test_open_handles()
			for _ in 0 .. 200 {
				t := spawn vgc_test_own_slot()
				t.wait()
			}
			// The first round can open some for good, and other threads can open a few.
			if round == 1 {
				after := C.vgc_test_open_handles()
				assert after - before < 100
			}
		}
	}
}

fn vgc_test_block(mut gate VgcStopGate) {
	C.vgc_atomic_store_u32(&gate.inside, 1)
	vgc_test_wait_for(&gate.go)
}

fn test_a_thread_does_not_inherit_a_blocked_stop_signal() {
	$if vgc ? {
		mut gate := &VgcStopGate{}
		C.vgc_test_block_stop_signal(1)
		t := spawn vgc_test_block(mut gate)
		vgc_test_wait_for(&gate.inside)
		C.vgc_test_block_stop_signal(0)
		skipped := vgc_heap.gc_skipped
		cycles := vgc_heap.gc_cycle
		gc_collect()
		C.vgc_atomic_store_u32(&gate.go, 1)
		t.wait()
		assert vgc_heap.gc_skipped == skipped
		assert vgc_heap.gc_cycle == cycles + 1
	}
}

fn test_a_collection_returns_after_the_threads_that_stopped_by_themselves_saw_its_end() {
	$if vgc ? {
		// Where a signal stops it, the thread waits in the handler, and sleeps between its looks at
		// the flag once the collection takes long enough: here a few megabytes to mark.
		mut keep := [][]u8{}
		for _ in 0 .. 4000 {
			keep << []u8{len: 1024}
		}
		mut gate := &VgcStopGate{}
		t := spawn vgc_test_block(mut gate)
		vgc_test_wait_for(&gate.inside)
		mut still_waiting := u32(0)
		for _ in 0 .. 10 {
			gc_collect()
			still_waiting += C.vgc_atomic_load_u32(&vgc_heap.gc_waiting)
		}
		C.vgc_atomic_store_u32(&gate.go, 1)
		t.wait()
		assert still_waiting == 0
		assert keep.len == 4000
	}
}

__global vgc_test_gate VgcStopGate

// vgc_test_in_handler stays on the signal stack for a while, longer than the collector waits
// before it asks again.
fn vgc_test_in_handler() {
	C.vgc_atomic_store_u32(&vgc_test_gate.inside, 1)
	start := C.vgc_now_ns()
	for C.vgc_now_ns() - start < 100_000_000 {
		C.vgc_backoff(1)
	}
}

fn vgc_test_handle_signal(node &VgcTestNode) int {
	C.vgc_test_run_on_signal_stack(vgc_test_in_handler)
	// Outside vgc: the thread stops only when it is asked again.
	vgc_test_wait_for(&vgc_test_gate.go)
	return node.value
}

struct VgcTestNode {
	value int
	pad   [6]int
}

fn test_no_signal_handler_runs_on_the_threads_that_collect() {
	$if vgc ? {
		assert C.vgc_test_collector_blocks_signals() == 1
	}
}

fn test_a_signal_handler_runs_only_after_the_collection_released_everything() {
	$if vgc ? {
		assert C.vgc_test_signals_wait_for_the_end() == 1
	}
}

fn test_no_signal_handler_runs_during_a_fork() {
	$if vgc ?&& !windows {
		assert C.vgc_test_blocks_signals() == 0
		vgc_before_fork()
		during := C.vgc_test_blocks_signals()
		vgc_after_fork()
		assert during == 1
		assert C.vgc_test_blocks_signals() == 0
		pid := C.fork()
		if pid == 0 {
			C._exit(if C.vgc_test_blocks_signals() == 0 { 7 } else { 8 })
		}
		mut status := i32(-1)
		assert C.waitpid(pid, &status, 0) == pid
		assert (status >> 8) == 7
		assert C.vgc_test_blocks_signals() == 0
	}
}

fn test_no_signal_handler_runs_while_a_thread_holds_cache_lock() {
	$if vgc ?&& !windows {
		idx := vgc_enter()
		vgc_lock_caches(idx)
		during := C.vgc_test_blocks_signals()
		C.vgc_unlock_caches(&vgc_heap.cache_lock)
		vgc_leave(idx)
		assert during == 1
		assert C.vgc_test_blocks_signals() == 0
	}
}

fn vgc_test_try_a_taken_lock() int {
	held := u32(1)
	got := C.vgc_try_lock_caches(&held)
	return if got == 0 && C.vgc_test_blocks_signals() == 0 { 1 } else { 0 }
}

fn test_a_thread_that_waits_for_cache_lock_takes_signals() {
	$if vgc ? {
		assert vgc_test_try_a_taken_lock() == 1
	}
}

// A signal handler can run before the thread has a slot, and allocate.
fn test_a_thread_that_a_signal_handler_registered_gets_no_second_slot() {
	$if vgc ? {
		idx := C.vgc_get_cache_idx()
		slots := vgc_heap.ncaches
		mut lo := uint(0)
		mut hi := uint(0)
		C.vgc_prepare_thread(&lo, &hi)
		assert C.vgc_get_cache_idx() == idx
		got := vgc_register_thread()
		in_vgc := unsafe { vgc_heap.caches[got].in_vgc }
		vgc_leave(got)
		assert got == idx
		assert in_vgc == 1
		assert vgc_heap.ncaches == slots
		assert C.vgc_test_blocks_signals() == 0
	}
}

// The system clears the index of an exiting thread before it tells vgc about the exit.
fn test_a_thread_that_lost_its_index_finds_its_slot() {
	$if vgc ?&& !windows {
		idx := C.vgc_get_cache_idx()
		slots := vgc_heap.ncaches
		skipped := vgc_heap.gc_skipped
		C.vgc_set_cache_idx(-1)
		// With a second slot, the collector would stop its own thread, or wait for it.
		C.alarm(150)
		gc_collect()
		// A collection holds this lock while it waits for the thread.
		C.vgc_mutex_lock(&vgc_heap.cache_lock)
		C.vgc_set_cache_idx(-1)
		got := vgc_enter()
		C.vgc_mutex_unlock(&vgc_heap.cache_lock)
		vgc_leave(got)
		C.alarm(0)
		assert got == idx
		assert C.vgc_get_cache_idx() == idx
		assert vgc_heap.ncaches == slots
		assert vgc_heap.gc_skipped == skipped
		assert unsafe { vgc_heap.caches[idx].in_vgc } == 0
	}
}

fn test_a_thread_without_an_id_does_not_get_the_slot_of_another_one() {
	$if vgc ? {
		// No collection can start meanwhile: it would wait for this thread.
		idx := vgc_enter()
		mut cache := unsafe { &vgc_heap.caches[idx] }
		id := cache.thread_id
		known := vgc_find_slot(id)
		cache.thread_id = 0
		unknown := vgc_find_slot(0)
		cache.thread_id = id
		vgc_leave(idx)
		assert known == idx
		assert unknown == -1
	}
}

// vgc_test_lose_index allocates without the index of its slot, and returns the slot.
fn vgc_test_lose_index() int {
	idx := C.vgc_get_cache_idx()
	C.vgc_set_cache_idx(-1)
	p := vgc_malloc(16)
	return if p != unsafe { nil } && C.vgc_get_cache_idx() == idx { idx } else { -1 }
}

fn test_a_thread_that_found_its_slot_gives_it_back() {
	$if vgc ?&& !windows {
		t := spawn vgc_test_lose_index()
		idx := t.wait()
		assert idx >= 0
		assert !unsafe { vgc_heap.caches[idx].registered }
	}
}

fn C.pthread_getspecific(key C.pthread_key_t) voidptr

// vgc_test_exit_twice reports whether the exit callback is still set once the slot is free.
fn vgc_test_exit_twice() bool {
	mut set := false
	$if !windows && !tinyc {
		idx := C.vgc_get_cache_idx()
		// A signal handler that allocates at the start of the exit does that.
		C.vgc_watch_thread_exit(idx)
		vgc_unregister_thread(idx)
		set = C.pthread_getspecific(C.vgc_thread_exit_key) != unsafe { nil }
	}
	return set
}

// Another thread can have the slot when the callback runs again.
fn test_the_exit_callback_does_not_run_for_a_slot_that_is_free() {
	$if vgc ? {
		t := spawn vgc_test_exit_twice()
		set := t.wait()
		assert !set
	}
}

// vgc_test_collects reports whether f starts a collection when one is due.
fn vgc_test_collects(f fn () voidptr) bool {
	cycles := vgc_heap.gc_cycle
	C.vgc_atomic_store_u64(&vgc_heap.next_gc, 0)
	p := f()
	return p != unsafe { nil } && vgc_heap.gc_cycle > cycles
}

fn test_every_kind_of_allocation_starts_a_collection_that_is_due() {
	$if vgc ? {
		// Above vgc_max_small_size, an allocation always checks.
		size := uint(100_000)
		scan := vgc_malloc(100)
		noscan := vgc_malloc_noscan(100)
		mut typed := vgc_malloc_typed(1000, 1, 1)
		// Only the first object of a span gives the span its pointer map.
		for !vgc_find_span(typed).has_ptrmap {
			typed = vgc_malloc_typed(1000, 1, 1)
		}
		unknown := unsafe { C.malloc(100) }
		assert vgc_test_collects(fn [size] () voidptr {
			return vgc_malloc(size)
		})
		assert vgc_test_collects(fn [size] () voidptr {
			return vgc_malloc_noscan(size)
		})
		for old in [scan, noscan, typed, unknown] {
			assert vgc_test_collects(fn [old, size] () voidptr {
				return vgc_realloc(old, size)
			})
		}
		unsafe { C.free(unknown) }
	}
}

fn vgc_test_exit_watched() int {
	C.vgc_test_watch_exit()
	return 7
}

fn test_no_signal_handler_runs_on_a_thread_that_lost_its_slot() {
	$if vgc ?&& !windows {
		t := spawn vgc_test_exit_watched()
		value := t.wait()
		assert value == 7
		assert C.vgc_test_blocked_at_exit() == 1
	}
}

fn vgc_test_wait_at_safepoint(mut gate VgcStopGate) int {
	C.vgc_test_count_signals()
	C.vgc_atomic_store_u32(&gate.inside, u32(C.vgc_get_cache_idx() + 1))
	vgc_test_wait_for(&gate.go)
	vgc_safepoint()
	return 7
}

// The collector scans the stack of a waiting thread only once: a handler must not allocate there.
fn test_no_signal_handler_runs_while_a_thread_waits_for_a_collection() {
	$if vgc ?&& !windows {
		mut gate := &VgcStopGate{}
		t := spawn vgc_test_wait_at_safepoint(mut gate)
		vgc_test_wait_for(&gate.inside)
		cache := unsafe { &vgc_heap.caches[int(gate.inside) - 1] }
		// What a collection does, without the signal that stops the thread.
		idx := vgc_enter()
		vgc_lock_caches(idx)
		epoch := vgc_heap.gc_stop_epoch + 1
		C.vgc_atomic_store_u32(&vgc_heap.gc_stop_epoch, epoch)
		C.vgc_atomic_store_u32(&vgc_heap.gc_stop_flag, 1)
		C.vgc_atomic_store_u32(&gate.go, 1)
		for C.vgc_atomic_load_u32(&cache.stop_epoch) != epoch {
			C.vgc_backoff(99)
		}
		before := C.vgc_test_signal_counted_thread()
		start := C.vgc_now_ns()
		for C.vgc_now_ns() - start < 20_000_000 {
			C.vgc_backoff(99)
		}
		during := C.vgc_test_signal_counted_thread()
		C.vgc_atomic_store_u32(&vgc_heap.gc_stop_flag, 0)
		C.vgc_unlock_caches(&vgc_heap.cache_lock)
		vgc_leave(idx)
		value := t.wait()
		assert value == 7
		assert before == 0
		assert during == 0
		assert C.vgc_test_signal_counted_thread() > 0
	}
}

fn vgc_test_return_seven() int {
	return 7
}

fn vgc_test_start_threads(done &u32) int {
	mut wrong := 0
	for C.vgc_atomic_load_u32(done) == 0 {
		a := spawn vgc_test_return_seven()
		b := spawn vgc_test_return_seven()
		if a.wait() != 7 || b.wait() != 7 {
			wrong++
		}
	}
	return wrong
}

// The handlers also run on threads that are about to get their slot, or to lose it.
fn test_signal_handlers_that_collect_run_while_threads_start_and_exit() {
	$if vgc ?&& !windows {
		done := &u32(unsafe { C.calloc(1, sizeof(u32)) })
		skipped := vgc_heap.gc_skipped
		C.alarm(150)
		t := spawn vgc_test_start_threads(done)
		C.vgc_test_send_signals(gc_collect, done)
		wrong := t.wait()
		C.alarm(0)
		unsafe { C.free(done) }
		assert wrong == 0
		assert vgc_heap.gc_skipped == skipped
	}
}

fn test_a_signal_handler_that_interrupted_vgc_does_not_collect() {
	$if vgc ? {
		cycles := vgc_heap.gc_cycle
		idx := vgc_enter()
		// A collection waits for this lock.
		C.vgc_mutex_lock(&vgc_heap.free_spans_lock)
		$if !windows {
			C.alarm(150)
		}
		gc_collect()
		C.vgc_mutex_unlock(&vgc_heap.free_spans_lock)
		vgc_leave(idx)
		$if !windows {
			C.alarm(0)
		}
		assert vgc_heap.gc_cycle == cycles
		gc_collect()
		assert vgc_heap.gc_cycle == cycles + 1
	}
}

fn test_a_thread_on_a_signal_stack_stops_after_its_handler() {
	$if vgc ?&& !windows {
		C.vgc_atomic_store_u32(&vgc_test_gate.inside, 0)
		C.vgc_atomic_store_u32(&vgc_test_gate.go, 0)
		t := spawn vgc_test_handle_signal(&VgcTestNode{ value: 77 })
		vgc_test_wait_for(&vgc_test_gate.inside)
		skipped := vgc_heap.gc_skipped
		cycles := vgc_heap.gc_cycle
		gc_collect()
		C.vgc_atomic_store_u32(&vgc_test_gate.go, 1)
		value := t.wait()
		assert value == 77
		assert vgc_heap.gc_skipped == skipped
		assert vgc_heap.gc_cycle == cycles + 1
	}
}

fn vgc_test_open_thread() u64 {
	return C.vgc_thread_open()
}

fn test_a_thread_that_is_gone_loses_its_slot() {
	$if vgc ? {
		t := spawn vgc_test_open_thread()
		ended := t.wait()
		// The system can take a moment to end a thread that was joined.
		start := C.vgc_now_ns()
		for C.vgc_now_ns() - start < 100_000_000 {
			C.vgc_backoff(1000)
		}
		// A slot that nobody gave back.
		slot := vgc_heap.ncaches
		assert C.vgc_os_recommit(unsafe { &vgc_heap.caches[slot] }, sizeof(VGC_Cache)) != 0
		mut cache := unsafe { &vgc_heap.caches[slot] }
		cache.thread_id = ended
		cache.registered = true
		vgc_heap.ncaches++
		skipped := vgc_heap.gc_skipped
		cycles := vgc_heap.gc_cycle
		gc_collect()
		assert vgc_heap.gc_skipped == skipped
		assert vgc_heap.gc_cycle == cycles + 1
		assert !cache.registered
	}
}

fn vgc_test_block_with_slot(mut gate VgcStopGate) {
	gate.slot = C.vgc_get_cache_idx()
	vgc_test_block(mut gate)
}

fn test_a_thread_on_an_unknown_stack_is_not_stopped() {
	$if vgc ?&& (windows || macos) {
		mut gate := &VgcStopGate{}
		t := spawn vgc_test_block_with_slot(mut gate)
		vgc_test_wait_for(&gate.inside)
		// As if the thread had switched to a fiber.
		mut cache := unsafe { &vgc_heap.caches[gate.slot] }
		base, end := cache.stack_base, cache.stack_end
		cache.stack_base, cache.stack_end = uint(4096), uint(8192)
		skipped := vgc_heap.gc_skipped
		gc_collect()
		cache.stack_base, cache.stack_end = base, end
		C.vgc_atomic_store_u32(&gate.go, 1)
		t.wait()
		assert vgc_heap.gc_skipped == skipped + 1
	}
}

// Without the header, the calls go to the copies in pthread_helper.o, as with a cached v.workers.
$if !windows {
	#flag @VEXEROOT/vlib/v/pthread_helper.o
}

@[typedef]
struct C.pthread_t {}

fn C.v_pthread_zero() C.pthread_t
fn C.v_pthread_create_with_stack(worker &C.pthread_t, stack_size uint, start fn (voidptr) voidptr, arg voidptr) int
fn C.pthread_join(worker C.pthread_t, retval &voidptr) int

// vgc_test_block_in_helper waits without allocating: only vgc_pthread_create registers it.
fn vgc_test_block_in_helper(arg voidptr) voidptr {
	mut gate := unsafe { &VgcStopGate(arg) }
	C.vgc_atomic_store_u32(&gate.inside, 1)
	vgc_test_wait_for(&gate.go)
	return unsafe { nil }
}

fn test_a_thread_that_the_pthread_helper_starts_is_registered_before_it_runs() {
	$if vgc ?&& !windows {
		mut gate := &VgcStopGate{}
		before := vgc_test_registered_threads()
		mut id := C.v_pthread_zero()
		assert C.v_pthread_create_with_stack(&id, 1 << 20, vgc_test_block_in_helper, gate) == 0
		vgc_test_wait_for(&gate.inside)
		during := vgc_test_registered_threads()
		C.vgc_atomic_store_u32(&gate.go, 1)
		C.pthread_join(id, unsafe { nil })
		assert during == before + 1
	}
}

// vgc_test_rescue ends the fake collection after 2 s, if the main thread still waits for it.
fn vgc_test_rescue(mut gate VgcStopGate) bool {
	start := C.vgc_now_ns()
	C.vgc_atomic_store_u32(&gate.inside, 1)
	for C.vgc_atomic_load_u32(&gate.go) == 0 {
		if C.vgc_now_ns() - start > 2_000_000_000 {
			C.vgc_atomic_store_u32(&vgc_heap.gc_stop_flag, 0)
			return true
		}
		C.vgc_backoff(99)
	}
	return false
}

// A signal handler that allocates while its thread is inside vgc must not wait for a collection:
// the code it interrupted can hold a lock that the collector needs.
fn test_a_signal_handler_inside_vgc_does_not_wait_for_a_collection() {
	$if vgc ? {
		mut gate := &VgcStopGate{}
		t := spawn vgc_test_rescue(mut gate)
		// Once it runs, it does not enter vgc again, where the fake collection would stop it.
		vgc_test_wait_for(&gate.inside)
		// What the interrupted code and its handler look like to vgc.
		idx := vgc_enter()
		inner := vgc_enter()
		C.vgc_atomic_store_u32(&vgc_heap.gc_stop_flag, 1)
		vgc_safepoint_at(inner)
		C.vgc_atomic_store_u32(&vgc_heap.gc_stop_flag, 0)
		C.vgc_atomic_store_u32(&gate.go, 1)
		vgc_leave(inner)
		vgc_leave(idx)
		rescued := t.wait()
		assert !rescued
	}
}

const C.VGC_TEST_HAS_CONTEXTS int

fn C.vgc_test_run_on_own_context(f fn (voidptr), arg voidptr)

fn vgc_test_block_on_own_context(arg voidptr) {
	mut gate := unsafe { &VgcStopGate(arg) }
	C.vgc_atomic_store_u32(&gate.inside, 1)
	vgc_test_wait_for(&gate.go)
}

fn vgc_test_own_context(mut gate VgcStopGate) {
	C.vgc_test_run_on_own_context(vgc_test_block_on_own_context, gate)
}

// A thread on a stack of its own cannot be scanned: the collection is skipped, nothing freed.
fn test_a_thread_on_a_stack_of_its_own_skips_the_collection() {
	$if vgc ?&& linux {
		if C.VGC_TEST_HAS_CONTEXTS == 0 {
			return
		}
		mut gate := &VgcStopGate{}
		t := spawn vgc_test_own_context(mut gate)
		vgc_test_wait_for(&gate.inside)
		skipped := vgc_heap.gc_skipped
		gc_collect()
		C.vgc_atomic_store_u32(&gate.go, 1)
		t.wait()
		assert vgc_heap.gc_skipped == skipped + 1
	}
}

fn vgc_test_registered_threads() int {
	mut n := 0
	for i in 0 .. vgc_heap.ncaches {
		cache := unsafe { &vgc_heap.caches[i] }
		if cache.registered {
			n++
		}
	}
	return n
}

fn test_a_forked_child_has_only_the_thread_that_forked() {
	$if vgc ?&& !windows {
		mut gate := &VgcStopGate{}
		t := spawn vgc_test_block(mut gate)
		vgc_test_wait_for(&gate.inside)
		assert vgc_test_registered_threads() >= 2
		pid := C.fork()
		if pid == 0 {
			C._exit(vgc_test_registered_threads())
		}
		mut status := i32(-1)
		assert C.waitpid(pid, &status, 0) == pid
		C.vgc_atomic_store_u32(&gate.go, 1)
		t.wait()
		assert (status >> 8) == 1
	}
}

fn test_a_forked_child_does_not_wait_for_a_thread_of_the_parent() {
	$if vgc ?&& !windows {
		// As a thread of the parent that was looking at the flag when the fork came: it is counted,
		// and does not exist in the child.
		C.vgc_atomic_add_u32(&vgc_heap.gc_waiting, 1)
		pid := C.fork()
		if pid == 0 {
			C._exit(int(C.vgc_atomic_load_u32(&vgc_heap.gc_waiting)))
		}
		C.vgc_atomic_add_u32(&vgc_heap.gc_waiting, u32(0xffffffff))
		mut status := i32(-1)
		assert C.waitpid(pid, &status, 0) == pid
		assert (status >> 8) == 0
	}
}

// A panic or a crash inside vgc starts a program that prints the backtrace. The thread can hold any
// of vgc's locks then.
fn test_a_fork_inside_vgc_does_not_wait_for_a_lock_that_the_thread_holds() {
	$if vgc ?&& !windows {
		locks := [&vgc_heap.cache_lock, &vgc_heap.lock, unsafe { &vgc_heap.central[0].lock },
			&vgc_heap.free_spans_lock, &vgc_heap.root_lock]
		for lock_ in locks {
			idx := vgc_enter()
			depth := unsafe { vgc_heap.caches[idx].in_vgc }
			C.vgc_mutex_lock(lock_)
			// A fork that waits for the lock never returns: the alarm ends the test then.
			C.alarm(150)
			pid := C.fork()
			if pid == 0 {
				C._exit(if unsafe { vgc_heap.caches[idx].in_vgc } == depth { 7 } else { 8 })
			}
			C.alarm(0)
			after := unsafe { vgc_heap.caches[idx].in_vgc }
			still_held := C.vgc_mutex_trylock(lock_) == 0
			C.vgc_mutex_unlock(lock_)
			vgc_leave(idx)
			mut status := i32(-1)
			assert C.waitpid(pid, &status, 0) == pid
			assert (status >> 8) == 7
			assert after == depth
			assert still_held
		}
		// A fork outside vgc still takes and releases them all.
		cycles := vgc_heap.gc_cycle
		gc_collect()
		assert vgc_heap.gc_cycle == cycles + 1
	}
}

// vgc_test_hold_lock holds a lock of vgc for a while, and sets gate.go just before it lets go.
fn vgc_test_hold_lock(lock_ &u32, mut gate VgcStopGate) {
	idx := vgc_enter()
	C.vgc_mutex_lock(lock_)
	C.vgc_atomic_store_u32(&gate.inside, 1)
	for _ in 0 .. 100 {
		C.vgc_backoff(1000)
	}
	C.vgc_atomic_store_u32(&gate.go, 1)
	C.vgc_mutex_unlock(lock_)
	vgc_leave(idx)
}

fn test_a_fork_waits_for_a_lock_that_another_thread_holds() {
	$if vgc ?&& !windows {
		locks := [&vgc_heap.cache_lock, &vgc_heap.lock, unsafe { &vgc_heap.central[0].lock },
			&vgc_heap.free_spans_lock, &vgc_heap.root_lock]
		for lock_ in locks {
			mut gate := &VgcStopGate{}
			t := spawn vgc_test_hold_lock(lock_, mut gate)
			vgc_test_wait_for(&gate.inside)
			pid := C.fork()
			if pid == 0 {
				// The child has a copy of the memory at the time of the fork.
				C._exit(if gate.go == 1 && C.vgc_mutex_trylock(lock_) != 0 { 7 } else { 8 })
			}
			mut status := i32(-1)
			assert C.waitpid(pid, &status, 0) == pid
			t.wait()
			assert (status >> 8) == 7
		}
	}
}

fn vgc_test_read(fd int, mut gate VgcStopGate) int {
	return C.vgc_test_read_byte(fd, &gate.inside)
}

fn test_a_collection_does_not_end_a_read() {
	$if vgc ?&& !windows {
		mut fds := [2]i32{}
		assert C.pipe(&fds[0]) == 0
		mut gate := &VgcStopGate{}
		t := spawn vgc_test_read(int(fds[0]), mut gate)
		vgc_test_wait_for(&gate.inside)
		for _ in 0 .. 20 {
			gc_collect()
			C.vgc_backoff(1000)
		}
		assert C.write(fds[1], c'x', 1) == 1
		got := t.wait()
		assert got == 1
		C.close(fds[0])
		C.close(fds[1])
	}
}

fn test_a_thread_that_a_constructor_starts_before_vgc_init_runs() {
	$if vgc ? {
		// The constructor's pthread_create sets up the heap: without that, the program crashes
		// before main.
		assert C.vgc_test_ctor_thread_result() == 1
	}
}

// vgc_test_leave_while_stopping is inside vgc when the collection starts and leaves it then. With
// the stop signal blocked, vgc_leave is the only place where it can stop on Linux and BSD.
fn vgc_test_leave_while_stopping(mut gate VgcStopGate) {
	C.vgc_test_block_stop_signal(1)
	idx := vgc_enter()
	C.vgc_atomic_store_u32(&gate.inside, 1)
	vgc_test_wait_for(&vgc_heap.gc_stop_flag)
	vgc_leave(idx)
	// The signal stays blocked until the collection is over: a pending one would stop the thread.
	for C.vgc_atomic_load_u32(&vgc_heap.gc_stop_flag) != 0 {
		C.vgc_backoff(64)
	}
	C.vgc_test_block_stop_signal(0)
}

fn test_a_thread_that_leaves_vgc_during_a_stop_stops_there() {
	$if vgc ? {
		mut gate := &VgcStopGate{}
		t := spawn vgc_test_leave_while_stopping(mut gate)
		vgc_test_wait_for(&gate.inside)
		skipped := vgc_heap.gc_skipped
		cycles := vgc_heap.gc_cycle
		gc_collect()
		t.wait()
		assert vgc_heap.gc_skipped == skipped
		assert vgc_heap.gc_cycle == cycles + 1
	}
}

fn vgc_test_spin_with_a_cancel_request(mut gate VgcStopGate) int {
	return C.vgc_test_cancel_and_spin(&gate.inside, &gate.go)
}

fn test_a_cancel_request_does_not_act_while_the_thread_is_stopped() {
	$if vgc ? {
		// A thread inside vgc keeps the collection waiting for about a second, while the other one
		// waits in the stop signal's handler.
		mut inside := &VgcStopGate{}
		holder := spawn vgc_test_stay_inside(mut inside)
		vgc_test_wait_for(&inside.inside)
		mut gate := &VgcStopGate{}
		t := spawn vgc_test_spin_with_a_cancel_request(mut gate)
		vgc_test_wait_for(&gate.inside)
		gc_collect()
		C.vgc_atomic_store_u32(&inside.go, 1)
		holder.wait()
		C.vgc_atomic_store_u32(&gate.go, 1)
		finished := t.wait()
		assert finished == 1
	}
}

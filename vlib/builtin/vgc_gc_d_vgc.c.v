// vgc_gc_d_vgc.c.v - V Garbage Collector: Mark, sweep, and orchestration
// Translated from Go's runtime GC (mgc.go, mgcmark.go, mgcsweep.go, mgcwork.go, mgcpacer.go)
// Concurrent tri-color mark-and-sweep with parallel marking.

@[has_globals]
module builtin

#include "@VEXEROOT/vlib/builtin/vgc_scan.h"

fn C.v_vgc_mark_global_arrays()
fn C.vgc_data_ranges(lo &uint, hi &uint, max int) int
fn C.vgc_read_candidate(address voidptr) uint
fn C.vgc_ctz64(mask u64) u8
fn C.vgc_current_fake_stack() voidptr
fn C.vgc_real_stack_address(fake_stack voidptr, address uint) uint
fn C.vgc_fake_frame_range(fake_stack voidptr, address uint, begin &uint, end &uint) uint

// ============================================================
// GC Orchestration (translated from Go's runtime.gcStart, gcMarkDone, gcMarkTermination)
// ============================================================

// vgc_gc_start triggers a garbage collection cycle.
// Translated from Go's gcStart() in mgc.go.
// Flow: sweep termination (STW) -> mark (parallel) -> mark termination (STW) -> sweep (concurrent)
fn vgc_gc_start() {
	// Above 1, the caller is a signal handler that interrupted this thread inside vgc. The thread
	// can hold a lock that a collection waits for.
	if unsafe { vgc_heap.caches[C.vgc_get_cache_idx()].in_vgc } > 1 {
		return
	}
	// Only one GC at a time
	mut expected := vgc_phase_off
	if !C.vgc_atomic_cas_u32(&vgc_heap.gc_phase, &expected, vgc_phase_mark) {
		return
	}
	// The helpers have to run before the threads of the program are stopped, because the system
	// takes locks to start a thread, which a stopped thread could hold. And they have to run before
	// cache_lock is taken: an exiting thread can wait for that with such a lock held.
	vgc_start_mark_workers()
	// Threads cannot register or exit while their stacks are scanned.
	C.vgc_mutex_lock(&vgc_heap.cache_lock)
	// The collection runs below a frame that holds this thread's callee-saved registers, so
	// that pointers the callers only kept in registers are seen by the stack scan.
	skipped := vgc_heap.gc_skipped
	C.vgc_call_with_registers_spilled(vgc_gc_run, unsafe { nil })
	report := skipped == 0 && vgc_heap.gc_skipped == 1
	C.vgc_end_collection(&vgc_heap.cache_lock, &vgc_heap.gc_phase)
	if report {
		// Only now: a stopped thread could hold the lock of stderr.
		C.fputs(c'vgc: skipped a collection, because a thread did not stop within a second (reported once)\n',
			C.stderr)
	}
}

// vgc_collect runs a full collection now (gc_collect()), unless the collector is disabled.
// When another thread is collecting already, it waits for that collection instead. In a signal
// handler that interrupted vgc, it does nothing.
fn vgc_collect() {
	if C.vgc_atomic_load_u32(&vgc_heap.gc_enabled) == 0 {
		return
	}
	idx := vgc_enter()
	vgc_gc_start()
	vgc_leave(idx)
}

// vgc_enable turns the automatic and the explicit collections on or off (gc_enable() and
// gc_disable()).
fn vgc_enable(on bool) {
	C.vgc_atomic_store_u32(&vgc_heap.gc_enabled, if on { u32(1) } else { u32(0) })
}

fn vgc_is_enabled() bool {
	return C.vgc_atomic_load_u32(&vgc_heap.gc_enabled) != 0
}

// vgc_lock_settings takes cache_lock without blocking a registered thread
// that the collector is waiting to stop. The caller must release the lock
// before allocating or entering another safepoint.
fn vgc_lock_settings() {
	mut round := 0
	for C.vgc_try_lock_caches(&vgc_heap.cache_lock) == 0 {
		if C.vgc_atomic_load_u32(&vgc_heap.gc_stop_flag) != 0 {
			vgc_safepoint()
			round = 0
		} else {
			round++
			C.vgc_backoff(round)
		}
	}
}

// vgc_set_percent publishes the setting and its trigger under the same lock
// held by vgc_gc_start throughout a collection. Only a collection adapts the floor.
fn vgc_set_percent(percent int) {
	if percent < 0 || u64(percent) > u64(max_i32) {
		return
	}
	vgc_lock_settings()
	vgc_heap.gc_percent = percent
	vgc_publish_trigger(C.vgc_atomic_load_u64(&vgc_heap.heap_marked))
	C.vgc_unlock_caches(&vgc_heap.cache_lock)
}

// vgc_set_min_heap pins the effective floor just like an explicit VGC_MIN_HEAP.
fn vgc_set_min_heap(min_heap u64) {
	vgc_lock_settings()
	vgc_heap.gc_min_heap = min_heap
	vgc_heap.gc_floor = min_heap
	vgc_heap.gc_floor_pinned = true
	vgc_publish_trigger(C.vgc_atomic_load_u64(&vgc_heap.heap_marked))
	C.vgc_unlock_caches(&vgc_heap.cache_lock)
}

// vgc_stop_limit_ns bounds the wait for the other threads to stop. The system stops a thread
// within microseconds, also one that is blocked. It takes longer for a thread that keeps the stop
// signal blocked, that runs on a stack that vgc does not know, that the system does not interrupt
// (in some disk accesses), or that a debugger holds.
const vgc_stop_limit_ns = u64(1_000_000_000)
// vgc_stop_retry_ns is the time after which a thread that did not stop is asked again.
const vgc_stop_retry_ns = u64(5_000_000)

// vgc_must_stop reports whether the collector still waits for the thread with cache index i.
fn vgc_must_stop(i int, self_idx int, epoch u32) bool {
	return i != self_idx && unsafe { vgc_heap.caches[i].registered }
		&& C.vgc_atomic_load_u32(&vgc_heap.caches[i].stop_epoch) != epoch
}

// vgc_request_stop asks the system to stop the thread with cache index i. Where that is a signal,
// or when the thread is inside vgc, the thread stops by itself soon and acknowledges `epoch`.
fn vgc_request_stop(i int, epoch u32) {
	mut cache := unsafe { &vgc_heap.caches[i] }
	mut sp := uint(0)
	stack_lo := if cache.stack_base < cache.stack_end { cache.stack_base } else { cache.stack_end }
	stack_hi := if cache.stack_base < cache.stack_end { cache.stack_end } else { cache.stack_base }
	state := C.vgc_suspend_thread(cache.thread_id, &cache.in_vgc, stack_lo, stack_hi, &sp)
	if state > 0 {
		cache.suspended = true
		vgc_set_stack_range(i, sp)
		C.vgc_atomic_store_u32(&cache.stop_epoch, epoch)
	} else if state < 0 {
		// The thread is gone, and vgc was not told. Its stack must not be read.
		vgc_release_slot(i)
	}
}

// vgc_stop_threads stops every other registered thread, and reports whether it could. The caller
// holds cache_lock, so no thread registers or exits meanwhile, and has set gc_stop_flag, so a
// thread also stops when it leaves vgc.
fn vgc_stop_threads(self_idx int, epoch u32) bool {
	for i in 0 .. vgc_heap.ncaches {
		if vgc_must_stop(i, self_idx, epoch) {
			if C.vgc_stop_available() == 0 {
				return false
			}
			vgc_request_stop(i, epoch)
		}
	}
	mut deadline := u64(0)
	mut retry := u64(0)
	mut round := 0
	for i in 0 .. vgc_heap.ncaches {
		for vgc_must_stop(i, self_idx, epoch) {
			round++
			if round >= 16 {
				// Read the clock only once spinning did not suffice.
				now := C.vgc_now_ns()
				if deadline == 0 {
					deadline = now + vgc_stop_limit_ns
					retry = now + vgc_stop_retry_ns
				} else if now >= deadline {
					return false
				} else if now >= retry {
					retry = now + vgc_stop_retry_ns
					vgc_request_stop(i, epoch)
				}
			}
			C.vgc_backoff(round)
		}
	}
	return true
}

// vgc_resume_threads lets every thread run on. It returns once the threads that stopped by themselves
// have seen it, or after vgc_stop_limit_ns: they sleep between their looks at the flag, and a
// collection that started before a thread looked again would keep that thread stopped.
fn vgc_resume_threads() {
	C.vgc_atomic_store_u32(&vgc_heap.gc_stop_flag, 0)
	for i in 0 .. vgc_heap.ncaches {
		mut cache := unsafe { &vgc_heap.caches[i] }
		if cache.suspended {
			cache.suspended = false
			C.vgc_resume_thread(cache.thread_id)
		}
	}
	mut deadline := u64(0)
	mut round := 0
	for C.vgc_atomic_load_u32(&vgc_heap.gc_waiting) != 0 {
		round++
		if round >= 16 {
			now := C.vgc_now_ns()
			if deadline == 0 {
				deadline = now + vgc_stop_limit_ns
			} else if now >= deadline {
				break
			}
		}
		C.vgc_backoff(round)
	}
	C.vgc_end_stop()
}

// vgc_gc_run collects. This thread's stack is scanned from regs, where its registers are saved,
// upwards: the frames below are the collector's, and they hold copies of the stack and arena
// bounds, which can be the address of an object.
// While the other threads are stopped, one of them can hold any lock of the C library or of the
// system's loader. Nothing here may allocate from the C heap, start a thread or print until
// vgc_resume_threads. The locks of vgc itself are free: a thread is never stopped inside vgc
// except at a safepoint.
fn vgc_gc_run(_ voidptr, regs voidptr) {
	// Phase timers, filled and printed only with -d vgc_phase_stats.
	mut t := [5]u64{}
	// === Phase 1: Sweep Termination (STW) ===
	// Ensure any previous sweep is complete
	vgc_sweep_finish()

	// Stop the world for root scanning
	self_idx := C.vgc_get_cache_idx()
	mut epoch := C.vgc_atomic_load_u32(&vgc_heap.gc_stop_epoch) + 1
	if epoch == 0 {
		epoch = 1
	}
	C.vgc_begin_stop()
	C.vgc_atomic_store_u32(&vgc_heap.gc_stop_epoch, epoch)
	C.vgc_atomic_store_u32(&vgc_heap.gc_stop_flag, 1)
	if !vgc_stop_threads(self_idx, epoch) {
		// The objects that the running thread uses are not known: free nothing.
		vgc_heap.gc_skipped++
		vgc_resume_threads()
		vgc_finish_mark_workers(2)
		// Let the heap grow before the next attempt, which can take as long.
		live := vgc_heap_live()
		C.vgc_atomic_store_u64(&vgc_heap.next_gc, live + live / 2 + 64 * 1024 * 1024)
		return
	}

	$if vgc_phase_stats ? {
		t[0] = C.vgc_now_ns()
	}
	// Clear mark bits on all spans (prepare for new cycle)
	vgc_clear_mark_bits()
	$if vgc_phase_stats ? {
		t[1] = C.vgc_now_ns()
	}

	// === Phase 2: Mark (parallel) ===
	// Enable write barrier (for concurrent correctness)
	C.vgc_atomic_store_u32(&vgc_heap.wb_enabled, 1)

	// The thread starting GC does not pass through a safepoint.
	vgc_refresh_stack_range_for_sp(self_idx, uint(regs))

	// Scan roots: stacks + globals (conservative scanning)
	vgc_mark_roots()

	// Parallel mark: drain the work queue
	vgc_finish_mark_workers(1)

	// === Phase 3: Mark Termination (brief STW) ===
	C.vgc_atomic_store_u32(&vgc_heap.gc_phase, vgc_phase_mark_term)

	// Final drain of work queue
	vgc_drain_mark_work()

	// Disable write barrier
	C.vgc_atomic_store_u32(&vgc_heap.wb_enabled, 0)
	$if vgc_phase_stats ? {
		t[2] = C.vgc_now_ns()
	}

	// The live heap is what we actually found alive, plus what the threads allocate from now on
	// (see vgc_heap_live). The sweep below walks all spans and reads the same mark bits, so it
	// adds up the marked bytes: reset the counter here, and update_trigger reads the final value.
	C.vgc_atomic_store_u64(&vgc_heap.heap_marked, u64(0))
	C.vgc_atomic_store_u64(&vgc_heap.live_at_gc, vgc_live_sum())

	// === Phase 4: Sweep ===
	vgc_heap.sweep_gen++
	C.vgc_atomic_store_u32(&vgc_heap.sweep_done, 0)
	C.vgc_atomic_store_u32(&vgc_heap.gc_phase, vgc_phase_sweep)

	// Sweep synchronously - it's fast and avoids race conditions
	vgc_do_sweep()

	$if vgc_phase_stats ? {
		t[3] = C.vgc_now_ns()
	}

	// Update GC trigger for next cycle (translated from Go's gcController.endCycle)
	vgc_update_trigger()

	$if vgc_phase_stats ? {
		t[4] = C.vgc_now_ns()
	}

	vgc_heap.gc_cycle++
	C.vgc_atomic_store_u64(&vgc_heap.alloc_at_gc, vgc_total_alloc())
	// Resume the threads only now. Nothing marks the objects that they allocate, so they
	// must not allocate before the sweep is done, and the sweep must not change a span
	// while a thread allocates from it.
	vgc_resume_threads()

	$if vgc_phase_stats ? {
		// This thread still holds cache_lock, so an allocation here (string interpolation makes
		// one) could start another collection and wait for that lock forever.
		C.fprintf(C.stderr, c'vgc phase ns: clear %.0f mark %.0f sweep %.0f trigger %.0f\n',
			f64(t[1] - t[0]), f64(t[2] - t[1]), f64(t[3] - t[2]), f64(t[4] - t[3]))
	}
	_ = t
}

// ============================================================
// Mark phase (translated from Go's mgcmark.go)
// ============================================================

// Clear all mark bits before a new GC cycle
fn vgc_clear_mark_bits() {
	// Keep the arena table still while walking it.
	C.vgc_mutex_lock(&vgc_heap.lock)
	mut arena := 0
	mut page := uint(0)
	for {
		span, next_arena, next_page := vgc_next_span(arena, page)
		if span == unsafe { nil } {
			break
		}
		arena = next_arena
		page = next_page
		if !span.in_use {
			continue
		}
		if span.mark_bits != unsafe { nil } {
			bitmap_size := (span.nelems + 7) / 8
			unsafe { C.memset(span.mark_bits, 0, bitmap_size) }
		}
		scanned := unsafe { span.scanned_bits }
		if scanned != unsafe { nil } {
			bitmap_size := (span.nelems + 7) / 8
			unsafe { C.memset(scanned, 0, bitmap_size) }
			unsafe {
				(&VGC_Span(span)).queued = false
				(&VGC_Span(span)).hit = false
				(&VGC_Span(span)).rep_addr = 0
			}
		}
	}
	$if vgc_greentea ? {
		// A previous cycle may have left spans on the queue if a collection
		// aborted. Reset it; mark bits above were cleared for all spans.
		vgc_spanq_reset()
	}
	C.vgc_mutex_unlock(&vgc_heap.lock)
}

// Conservative root scanning: scan the globals, registered global arrays and thread stacks.
// Translated from Go's markroot() / scanblock() - but using conservative scanning
// since V compiles to C and we don't have precise type info at runtime.
fn vgc_mark_roots() {
	vgc_mark_data_segments()
	C.v_vgc_mark_global_arrays()
	// No thread is inside vgc_root_alloc or vgc_root_free, so the list is whole.
	for block := vgc_heap.roots; block != unsafe { nil }; block = block.next {
		start := uint(block) + sizeof(VGC_RootBlock)
		vgc_scan_range(start, start + block.size)
	}
	// Scan each registered thread's stack
	for i in 0 .. vgc_heap.ncaches {
		cache := unsafe { &vgc_heap.caches[i] }
		if !cache.registered {
			continue
		}
		if cache.stack_lo > 0 && cache.stack_hi > 0 && cache.stack_hi > cache.stack_lo {
			vgc_scan_stack_range(cache.stack_lo, cache.stack_hi, cache.stack_lo, cache.stack_hi,
				cache.fake_stack)
			if cache.fake_stack != unsafe { nil } {
				// The spill buffer itself can be in a fake frame. Scan its saved
				// registers too, including references to the callers' fake frames.
				mut frame_lo := uint(0)
				mut frame_hi := uint(0)
				real := C.vgc_fake_frame_range(cache.fake_stack, cache.stack_marker, &frame_lo,
					&frame_hi)
				if real != 0 && real >= cache.stack_lo && real <= cache.stack_hi {
					vgc_scan_stack_range(frame_lo, frame_hi, cache.stack_lo, cache.stack_hi,
						cache.fake_stack)
				}
			}
		}
		if cache.suspended {
			// A thread that stopped by itself has its registers on its stack.
			C.vgc_scan_thread_registers(cache.thread_id, vgc_scan_registers, cache)
		}
		// The thread keeps packing small objects into its tiny block.
		if cache.tiny != 0 {
			vgc_shade(cache.tiny)
		}
	}
}

// vgc_scan_registers scans [lo, hi), the registers of the suspended thread with the cache `arg`.
@[markused]
fn vgc_scan_registers(lo voidptr, hi voidptr, arg voidptr) {
	cache := unsafe { &VGC_Cache(arg) }
	vgc_scan_stack_range(uint(lo), uint(hi), cache.stack_lo, cache.stack_hi, cache.fake_stack)
}

// vgc_mark_data_segments scans the writable segments of the executable: every global and
// const, including the ones that are initialized at run time and point into the GC heap.
// vgc's own globals are left out. They hold the bounds of the stacks and of the arenas, which
// can be the address of an object (the first one in an arena that starts where a stack ends),
// and the spans that the caches allocate from, but no pointer that the program holds. The only
// objects that they keep alive are the tiny blocks, which vgc_mark_roots marks itself.
fn vgc_mark_data_segments() {
	skip_lo := [uint(&vgc_heap), uint(&vgc_arena_lo), uint(&vgc_arena_hi)]!
	skip_hi := [uint(&vgc_heap) + sizeof(VGC_Heap), uint(&vgc_arena_lo) + sizeof(uint),
		uint(&vgc_arena_hi) + sizeof(uint)]!
	for i in 0 .. vgc_heap.ndata {
		vgc_scan_range_skipping(vgc_heap.data_lo[i], vgc_heap.data_hi[i], &skip_lo[0], &skip_hi[0],
			skip_lo.len)
	}
}

// vgc_scan_range_skipping scans [lo, hi) without the nskip ranges [skip_lo[k], skip_hi[k]).
fn vgc_scan_range_skipping(lo uint, hi uint, skip_lo &uint, skip_hi &uint, nskip int) {
	if lo >= hi {
		return
	}
	if nskip == 0 {
		vgc_scan_range(lo, hi)
		return
	}
	s_lo := unsafe { skip_lo[0] }
	s_hi := unsafe { skip_hi[0] }
	rest_lo := unsafe { &skip_lo[1] }
	rest_hi := unsafe { &skip_hi[1] }
	if s_hi <= lo || s_lo >= hi {
		vgc_scan_range_skipping(lo, hi, rest_lo, rest_hi, nskip - 1)
		return
	}
	vgc_scan_range_skipping(lo, s_lo, rest_lo, rest_hi, nskip - 1)
	vgc_scan_range_skipping(s_hi, hi, rest_lo, rest_hi, nskip - 1)
}

// Scan a memory range conservatively, looking for pointers into the GC heap.
// Each word-aligned value that looks like a heap pointer is treated as a root.
// Translated from Go's scanblock() with conservative pointer finding.
fn vgc_scan_range(lo uint, hi uint) {
	// Align to word boundaries
	start := (lo + sizeof(uint) - 1) & ~(uint(sizeof(uint)) - 1)
	mut addr := start
	word := sizeof(uint)
	// Fetch eight words per iteration. Shading still validates each candidate,
	// but the loads are adjacent so gcc/clang can keep them in flight, which is
	// the portable form of the GreenTea "scan a range in order" idea.
	chunk := word * 8
	for addr + chunk <= hi {
		vgc_shade(C.vgc_read_candidate(voidptr(addr)))
		vgc_shade(C.vgc_read_candidate(voidptr(addr + word)))
		vgc_shade(C.vgc_read_candidate(voidptr(addr + word * 2)))
		vgc_shade(C.vgc_read_candidate(voidptr(addr + word * 3)))
		vgc_shade(C.vgc_read_candidate(voidptr(addr + word * 4)))
		vgc_shade(C.vgc_read_candidate(voidptr(addr + word * 5)))
		vgc_shade(C.vgc_read_candidate(voidptr(addr + word * 6)))
		vgc_shade(C.vgc_read_candidate(voidptr(addr + word * 7)))
		addr += chunk
	}
	for addr + word <= hi {
		val := C.vgc_read_candidate(voidptr(addr))
		if val != 0 {
			vgc_shade(val)
		}
		addr += word
	}
}

// ASan keeps escaped locals in fake frames outside the physical stack. The
// physical stack and saved registers contain references to those frames. Only
// visit frames whose corresponding real frame is still inside the active stack.
fn vgc_scan_stack_range(lo uint, hi uint, stack_lo uint, stack_hi uint, fake_stack voidptr) {
	vgc_scan_range(lo, hi)
	if fake_stack == unsafe { nil } {
		return
	}
	mut addr := (lo + sizeof(uint) - 1) & ~(uint(sizeof(uint)) - 1)
	for addr + sizeof(uint) <= hi {
		candidate := C.vgc_read_candidate(voidptr(addr))
		if candidate != 0 {
			mut frame_lo := uint(0)
			mut frame_hi := uint(0)
			real := C.vgc_fake_frame_range(fake_stack, candidate, &frame_lo, &frame_hi)
			if real != 0 && real >= stack_lo && real <= stack_hi {
				// Do not recurse: a fake frame can contain references to itself.
				vgc_scan_range(frame_lo, frame_hi)
			}
		}
		addr += sizeof(uint)
	}
}

// Shade marks an object grey (discovered but not yet scanned).
// Translated from Go's shade() in mgcmark.go.
fn vgc_shade(addr uint) {
	if addr < vgc_arena_lo || addr >= vgc_arena_hi {
		return
	}
	span := vgc_find_span(voidptr(addr))
	if span == unsafe { nil } || !span.in_use {
		return
	}
	if span.elem_size == 0 {
		return
	}
	// Find which object this address belongs to
	obj_idx := u32((addr - span.base) / uint(span.elem_size))
	if obj_idx >= span.nelems {
		return
	}
	// Check if object is allocated
	if span.alloc_bits == unsafe { nil } || C.vgc_bitmap_get(span.alloc_bits, obj_idx) == 0 {
		return
	}
	// Mark it (grey -> will be scanned). Parallel workers use a 32-bit
	// compare-and-swap on the mark bitmap; the single-worker path keeps the
	// cheaper plain byte read-modify-write.
	if span.mark_bits != unsafe { nil } {
		obj_addr := span.base + uint(obj_idx) * uint(span.elem_size)
		parallel := vgc_heap.gc_nworkers > 1
		mut newly := false
		if parallel {
			newly = C.vgc_bitmap_atomic_test_set(span.mark_bits, obj_idx) == 0
		} else {
			newly = C.vgc_bitmap_test_and_set(span.mark_bits, obj_idx) == 0
		}
		if newly && !span.noscan {
			$if vgc_greentea ? {
				vgc_spanq_add(span, obj_addr)
			} $else {
				vgc_work_put(obj_addr)
			}
		}
	}
}

// vgc_mark_worker waits for the order of vgc_finish_mark_workers, then drains
// shared mark work until the main thread signals that it has drained its own
// queue and the queue is empty. Mark bits are set atomically; only the shared
// work queue needs work_lock.
fn vgc_mark_worker() {
	C.vgc_atomic_add_u32(&vgc_heap.gc_workers_up, 1)
	mut round := 0
	for C.vgc_atomic_load_u32(&vgc_heap.gc_worker_go) == 0 {
		round++
		C.vgc_backoff(round)
	}
	if C.vgc_atomic_load_u32(&vgc_heap.gc_worker_go) == 2 {
		// The collection was given up.
		C.vgc_atomic_add_u32(&vgc_heap.gc_workers_done, 1)
		return
	}
	round = 0
	for {
		obj_addr := vgc_work_get()
		if obj_addr == 0 {
			if C.vgc_atomic_load_u32(&vgc_heap.gc_mark_done) != 0 {
				break
			}
			round++
			C.vgc_backoff(round)
			continue
		}
		round = 0
		$if vgc_mark_stats ? {
			C.vgc_counter_add_atomic(&vgc_heap.gc_work_gets, u64(1))
		}
		vgc_scan_work_obj(obj_addr)
	}
	C.vgc_atomic_add_u32(&vgc_heap.gc_workers_done, 1)
}

// vgc_start_mark_workers starts helper workers when built with
// -d vgc_parallel_mark. The default stays single-threaded: helper threads
// contend on the shared work queue, which is only a win for large
// pointer-rich heaps. vgc_greentea also stays single-threaded, since its
// span queue is not yet protected by work_lock.
// It returns when they run. They wait for vgc_finish_mark_workers.
fn vgc_start_mark_workers() {
	mut nworkers := 1
	$if vgc_parallel_mark ? {
		$if !vgc_greentea ? {
			nworkers = C.vgc_num_cpus()
			if nworkers < 2 {
				nworkers = 2
			} else if nworkers > 4 {
				nworkers = 4
			}
		}
	}
	C.vgc_atomic_store_u32(&vgc_heap.gc_workers_up, 0)
	C.vgc_atomic_store_u32(&vgc_heap.gc_worker_go, 0)
	C.vgc_atomic_store_u32(&vgc_heap.gc_workers_done, 0)
	C.vgc_atomic_store_u32(&vgc_heap.gc_mark_done, 0)
	mut started := 0
	for _ in 1 .. nworkers {
		started += C.vgc_start_thread(vgc_mark_worker)
	}
	vgc_heap.gc_nworkers = started + 1
	mut round := 0
	for C.vgc_atomic_load_u32(&vgc_heap.gc_workers_up) < u32(started) {
		round++
		C.vgc_backoff(round)
	}
}

// vgc_finish_mark_workers tells the helper workers to mark until the queue stays empty (order = 1)
// or to quit (order = 2), and waits for them.
fn vgc_finish_mark_workers(order u32) {
	C.vgc_atomic_store_u32(&vgc_heap.gc_worker_go, order)
	if order == 1 {
		vgc_drain_mark_work()
	}
	C.vgc_atomic_store_u32(&vgc_heap.gc_mark_done, 1)
	mut round := 0
	for C.vgc_atomic_load_u32(&vgc_heap.gc_workers_done) < u32(vgc_heap.gc_nworkers - 1) {
		round++
		C.vgc_backoff(round)
	}
}

// vgc_scan_work_obj scans one grey object and shades its referents.
fn vgc_scan_work_obj(obj_addr uint) {
	span := vgc_find_span(voidptr(obj_addr))
	if span == unsafe { nil } || span.noscan {
		return
	}
	$if vgc_mark_stats ? {
		C.vgc_counter_add_atomic(&vgc_heap.gc_spans_visited, u64(1))
		C.vgc_counter_add_atomic(&vgc_heap.gc_objs_scanned, u64(1))
	}
	if span.has_ptrmap {
		vgc_scan_precise(obj_addr, span.ptrmap, span.ptr_words)
	} else {
		vgc_scan_range(obj_addr, obj_addr + uint(span.elem_size))
	}
}

// Drain the mark work queue - scan grey objects and mark their referents.
// Uses precise pointer maps when available (from vgc_malloc_typed),
// falls back to conservative scanning otherwise.
fn vgc_drain_mark_work() {
	$if vgc_greentea ? {
		vgc_drain_spanq()
		return
	}
	for {
		obj_addr := vgc_work_get()
		if obj_addr == 0 {
			break
		}
		$if vgc_mark_stats ? {
			C.vgc_counter_add_atomic(&vgc_heap.gc_work_gets, u64(1))
		}
		vgc_scan_work_obj(obj_addr)
	}
}

// Precise pointer scanning: use the pointer bitmap to scan only
// word offsets known to contain pointers. Much faster than conservative.
fn vgc_scan_precise(obj_addr uint, ptrmap u64, ptr_words u8) {
	mut mask := ptrmap
	word_size := sizeof(uint)
	// One count-trailing-zeros per pointer word, rather than a six-step
	// binary search. vgc_ctz64 lowers to a single instruction on gcc/clang
	// and MSVC x64; the portable fallback is a short shift loop for tcc.
	for mask != 0 {
		bit := C.vgc_ctz64(mask)
		ptr_addr := obj_addr + uint(bit) * word_size
		val := C.vgc_read_candidate(voidptr(ptr_addr))
		if val != 0 {
			vgc_shade(val)
		}
		mask &= mask - 1
	}
}

// ============================================================
// GreenTea span work queue (behind -d vgc_greentea)
// ============================================================

// vgc_spanq_reset empties the span queue at the start of a cycle.
fn vgc_spanq_reset() {
	unsafe {
		vgc_heap.spanq_head = unsafe { nil }
		vgc_heap.spanq_tail = unsafe { nil }
	}
	vgc_heap.spanq_len = 0
}

// vgc_spanq_add records a newly seen object in its span and enqueues the
// span at most once (FIFO). While the span waits, more objects are seen;
// one dequeue then scans them all in address order. `next` is the queue
// link only while `queued` is set.
fn vgc_spanq_add(span &VGC_Span, obj_addr uint) {
	if obj_addr < span.base {
		return
	}
	obj_idx := u32((obj_addr - span.base) / uint(span.elem_size))
	if obj_idx >= span.nelems {
		return
	}
	C.vgc_counter_add_atomic(&vgc_heap.gc_work_puts, u64(1))
	mut mspan := unsafe { &VGC_Span(span) }
	if span.queued {
		// A second object was seen while the span waited. Go's `hit` flag:
		// with two or more objects the full bitmap pass is worth it.
		mspan.hit = true
		return
	}
	mspan.queued = true
	mspan.hit = false
	mspan.rep_addr = obj_addr
	unsafe {
		if vgc_heap.spanq_tail != unsafe { nil } {
			vgc_heap.spanq_tail.next = span
		} else {
			vgc_heap.spanq_head = span
		}
		vgc_heap.spanq_tail = span
		span.next = unsafe { nil }
	}
	vgc_heap.spanq_len++
	C.vgc_counter_add_atomic(&vgc_heap.gc_span_enqueues, u64(1))
}

// vgc_spanq_take dequeues the oldest span (FIFO).
fn vgc_spanq_take() &VGC_Span {
	span := unsafe { vgc_heap.spanq_head }
	if span == unsafe { nil } {
		return unsafe { nil }
	}
	unsafe {
		vgc_heap.spanq_head = span.next
		if vgc_heap.spanq_head == unsafe { nil } {
			vgc_heap.spanq_tail = unsafe { nil }
		}
		(&VGC_Span(span)).queued = false
		span.next = unsafe { nil }
	}
	vgc_heap.spanq_len--
	C.vgc_counter_add_atomic(&vgc_heap.gc_span_dequeues, u64(1))
	return span
}

// vgc_scan_obj scans one object using its span's precise map or conservative fallback.
fn vgc_scan_obj(span &VGC_Span, obj_addr uint) {
	if span.noscan {
		return
	}
	C.vgc_counter_add_atomic(&vgc_heap.gc_spans_visited, u64(1))
	C.vgc_counter_add_atomic(&vgc_heap.gc_objs_scanned, u64(1))
	if span.has_ptrmap {
		vgc_scan_precise(obj_addr, span.ptrmap, span.ptr_words)
	} else {
		vgc_scan_range(obj_addr, obj_addr + uint(span.elem_size))
	}
}

// vgc_drain_spanq drains the span queue, scanning each pending object once in
// ascending address order. A span whose `hit` is false has a single pending
// object, so the representative is scanned directly (Go's single-object fast path).
fn vgc_drain_spanq() {
	for {
		span := vgc_spanq_take()
		if span == unsafe { nil } {
			break
		}
		C.vgc_counter_add_atomic(&vgc_heap.gc_work_gets, u64(1))
		scanned := unsafe { span.scanned_bits }
		if scanned == unsafe { nil } {
			continue
		}
		if !span.hit && span.rep_addr != 0 {
			// Single pending object: skip the bitmap pass. Save the
			// representative before scanning: scanning can shade a
			// same-span child and re-enqueue this span, replacing
			// rep_addr. Mark the original scanned before its
			// references are shaded so the child keeps its own entry.
			orig := span.rep_addr
			orig_idx := u32((orig - span.base) / uint(span.elem_size))
			unsafe {
				C.vgc_bitmap_set(scanned, orig_idx)
			}
			vgc_scan_obj(span, orig)
			C.vgc_counter_add_atomic(&vgc_heap.gc_single_obj_spans, u64(1))
			continue
		}
		seen := unsafe { span.mark_bits }
		nobjs := span.nelems
		nobjs_scanned := u32(0)
		for idx in 0 .. nobjs {
			if seen == unsafe { nil } || C.vgc_bitmap_get(seen, idx) == 0
				|| C.vgc_bitmap_get(scanned, idx) != 0 {
				continue
			}
			C.vgc_bitmap_set(scanned, idx)
			nobjs_scanned++
			vgc_scan_obj(span, span.base + uint(idx) * uint(span.elem_size))
		}
		if nobjs_scanned > 1 {
			C.vgc_counter_add_atomic(&vgc_heap.gc_multi_obj_spans, u64(1))
		} else if nobjs_scanned == 1 {
			C.vgc_counter_add_atomic(&vgc_heap.gc_single_obj_spans, u64(1))
		}
	}
}

// ============================================================
// Work queue (translated from Go's mgcwork.go)
// ============================================================

@[inline]
fn vgc_can_use_work_fastpath() bool {
	return vgc_heap.ncaches <= 1 && vgc_heap.gc_nworkers <= 1
}

// vgc_work_put_locked queues an object with work_lock already held. The
// caller holds the queue lock; mark bits are now updated atomically.
fn vgc_work_put_locked(addr uint) {
	mut buf := vgc_heap.work_full
	if buf == unsafe { nil } || buf.nobj >= 256 {
		mut new_buf := vgc_heap.work_empty
		if new_buf != unsafe { nil } {
			unsafe { vgc_heap.work_empty = new_buf.next }
		} else {
			new_buf = unsafe { &VGC_WorkBuf(C.vgc_os_alloc(uint(sizeof(VGC_WorkBuf)))) }
			if new_buf == unsafe { nil } {
				return
			}
		}
		unsafe {
			new_buf.nobj = 0
			new_buf.next = vgc_heap.work_full
			vgc_heap.work_full = new_buf
		}
		buf = new_buf
	}
	unsafe {
		buf.obj[buf.nobj] = addr
		buf.nobj++
	}
	$if vgc_mark_stats ? {
		C.vgc_counter_add_atomic(&vgc_heap.gc_work_puts, u64(1))
	}
}

// Add a pointer to the mark work queue
fn vgc_work_put(addr uint) {
	if vgc_can_use_work_fastpath() {
		mut buf := vgc_heap.work_full
		if buf == unsafe { nil } || buf.nobj >= 256 {
			mut new_buf := vgc_heap.work_empty
			if new_buf != unsafe { nil } {
				unsafe {
					vgc_heap.work_empty = new_buf.next
				}
			} else {
				new_buf = unsafe { &VGC_WorkBuf(C.vgc_os_alloc(uint(sizeof(VGC_WorkBuf)))) }
				if new_buf == unsafe { nil } {
					return
				}
			}
			unsafe {
				new_buf.nobj = 0
				new_buf.next = vgc_heap.work_full
				vgc_heap.work_full = new_buf
			}
			buf = new_buf
		}
		unsafe {
			buf.obj[buf.nobj] = addr
			buf.nobj++
		}
		$if vgc_mark_stats ? {
			C.vgc_counter_add_atomic(&vgc_heap.gc_work_puts, u64(1))
		}
		return
	}

	C.vgc_mutex_lock(&vgc_heap.work_lock)
	vgc_work_put_locked(addr)
	C.vgc_mutex_unlock(&vgc_heap.work_lock)
}

// Get a pointer from the mark work queue
fn vgc_work_get() uint {
	if vgc_can_use_work_fastpath() {
		mut buf := vgc_heap.work_full
		if buf == unsafe { nil } || buf.nobj == 0 {
			return 0
		}
		unsafe {
			buf.nobj--
			addr := buf.obj[buf.nobj]
			if buf.nobj == 0 {
				vgc_heap.work_full = buf.next
				buf.next = vgc_heap.work_empty
				vgc_heap.work_empty = buf
			}
			return addr
		}
	}

	C.vgc_mutex_lock(&vgc_heap.work_lock)

	mut buf := vgc_heap.work_full
	if buf == unsafe { nil } || buf.nobj == 0 {
		C.vgc_mutex_unlock(&vgc_heap.work_lock)
		return 0
	}

	unsafe {
		buf.nobj--
		addr := buf.obj[buf.nobj]

		// If buffer is empty, move to empty list
		if buf.nobj == 0 {
			vgc_heap.work_full = buf.next
			buf.next = vgc_heap.work_empty
			vgc_heap.work_empty = buf
		}

		C.vgc_mutex_unlock(&vgc_heap.work_lock)
		return addr
	}
}

// ============================================================
// Write barrier (translated from Go's gcWriteBarrier / wbBufFlush)
// ============================================================

// Write barrier: called when a pointer field is written during mark phase.
// Uses Dijkstra-style insertion barrier - shade the new pointer.
fn vgc_write_barrier(new_val voidptr) {
	if C.vgc_atomic_load_u32(&vgc_heap.wb_enabled) == 0 {
		return
	}
	if new_val == unsafe { nil } {
		return
	}
	// Shade the new pointer (mark it grey)
	vgc_shade(uint(new_val))
}

// ============================================================
// Sweep phase (translated from Go's mgcsweep.go)
// ============================================================

// Sweep all spans synchronously.
fn vgc_do_sweep() {
	// The sweep files every span again, by the free slots it leaves in it: a span that a
	// thread filled becomes partial when some of its objects are garbage, and its slots are
	// reused instead of a new span.
	for span_class in 0 .. vgc_num_span_classes {
		central := unsafe { &vgc_heap.central[span_class] }
		C.vgc_mutex_lock(&central.lock)
		unsafe {
			vgc_heap.central[span_class].partial = nil
			vgc_heap.central[span_class].full = nil
		}
		C.vgc_mutex_unlock(&central.lock)
	}
	vgc_sweep_spans()
	C.vgc_atomic_store_u32(&vgc_heap.sweep_done, 1)
}

// vgc_sweep_spans sweeps and files every span that the current sweep has not handled yet.
fn vgc_sweep_spans() {
	// Keep the arena table still while walking it.
	C.vgc_mutex_lock(&vgc_heap.lock)
	mut arena := 0
	mut page := uint(0)
	for {
		span, next_arena, next_page := vgc_next_span(arena, page)
		if span == unsafe { nil } {
			break
		}
		arena = next_arena
		page = next_page
		vgc_sweep_and_file_span(span)
	}
	C.vgc_mutex_unlock(&vgc_heap.lock)
}

// vgc_sweep_and_file_span sweeps a span that no thread allocates from, and puts it on the
// free list when it is empty, or on its central list.
fn vgc_sweep_and_file_span(span &VGC_Span) {
	span_class := int(span.class_idx) * 2 + if span.noscan { 1 } else { 0 }
	central := unsafe { &vgc_heap.central[span_class] }
	C.vgc_mutex_lock(&central.lock)
	// A thread allocates from a cached span; it is swept after the thread gives it back. A
	// span that a thread gave back during this sweep is on a list already.
	if !span.in_use || span.cached_by != 0 || span.sweep_gen == vgc_heap.sweep_gen {
		if span.in_use {
			// The marked objects of a span that is not swept are live too.
			vgc_count_span_marks(span)
		}
		C.vgc_mutex_unlock(&central.lock)
		return
	}
	mut mspan := unsafe { &VGC_Span(span) }
	mspan.sweep_gen = vgc_heap.sweep_gen
	vgc_sweep_span(span)
	if span.in_use && span.class_idx > 0 {
		vgc_central_file_span(span_class, mut mspan)
	}
	C.vgc_mutex_unlock(&central.lock)
}

// Sweep a single span: free unmarked objects.
// Translated from Go's mspan.sweep() in mgcsweep.go.
fn vgc_sweep_span(span &VGC_Span) {
	if span.alloc_bits == unsafe { nil } || span.mark_bits == unsafe { nil } {
		return
	}

	nbytes := (span.nelems + 7) / 8
	mut freed := u32(0)
	mut new_free_index := span.nelems // will be set to lowest freed index
	mut kept_bits := u64(0)

	// Sweep whole 64-bit bitmap words at a time. The bit arithmetic is the
	// same as the byte loop below, but a live span usually has no garbage in
	// a word, so the per-byte branch and write disappear.
	mut b := u32(0)
	for b + 8 <= nbytes {
		mut alloc_word := u64(0)
		mut mark_word := u64(0)
		C.memcpy(&alloc_word, unsafe { span.alloc_bits + b }, 8)
		C.memcpy(&mark_word, unsafe { span.mark_bits + b }, 8)
		kept := alloc_word & mark_word
		kept_bits += u64(vgc_popcount64(kept))
		// allocated but not marked = garbage
		garbage := alloc_word & ~mark_word
		if garbage != 0 {
			freed += vgc_popcount64(garbage)
			// Clear the garbage bits from alloc bitmap
			C.memcpy(unsafe { span.alloc_bits + b }, &kept, 8)
			// Track lowest freed index for free_index hint
			if b * 8 < new_free_index {
				new_free_index = b * 8
			}
		}
		b += 8
	}
	for b < nbytes {
		alloc_byte := unsafe { span.alloc_bits[b] }
		mark_byte := unsafe { span.mark_bits[b] }
		kept_byte := alloc_byte & mark_byte
		kept_bits += u64(C.vgc_popcount8(kept_byte))
		garbage := alloc_byte & ~mark_byte
		if garbage != 0 {
			freed += u32(C.vgc_popcount8(garbage))
			unsafe {
				span.alloc_bits[b] = kept_byte
			}
			if b * 8 < new_free_index {
				new_free_index = b * 8
			}
		}
		b++
	}

	vgc_add_marked(span, kept_bits)

	if freed > 0 {
		unsafe {
			(&VGC_Span(span)).alloc_count -= freed
			if new_free_index < span.free_index {
				(&VGC_Span(span)).free_index = new_free_index
			}
		}
	}

	// If span is completely empty, recycle it to the free span pool
	if span.alloc_count == 0 && span.npages > 0 {
		mut mspan := unsafe { &VGC_Span(span) }
		vgc_put_free_span(mut mspan)
	}
}

// vgc_count_span_marks adds the marked objects of a span that the sweep skips to heap_marked. It
// only reads the bitmap: a thread may be allocating from the span.
fn vgc_count_span_marks(span &VGC_Span) {
	if span.mark_bits == unsafe { nil } {
		return
	}
	nbytes := (span.nelems + 7) / 8
	mut marked := u64(0)
	mut b := u32(0)
	for b + 8 <= nbytes {
		mut mark_word := u64(0)
		C.memcpy(&mark_word, unsafe { span.mark_bits + b }, 8)
		marked += u64(vgc_popcount64(mark_word))
		b += 8
	}
	for b < nbytes {
		marked += u64(C.vgc_popcount8(unsafe { span.mark_bits[b] }))
		b++
	}
	vgc_add_marked(span, marked)
}

// vgc_add_marked adds nmarked objects of a span to heap_marked, the live heap that the current
// collection found. The last bitmap byte may have bits past nelems, so the count is clamped.
fn vgc_add_marked(span &VGC_Span, nmarked u64) {
	count := if nmarked > span.nelems { u64(span.nelems) } else { nmarked }
	if count > 0 {
		C.vgc_atomic_add_u64(&vgc_heap.heap_marked, count * u64(span.elem_size))
	}
}

// vgc_popcount64 counts the set bits of a 64-bit word with 64-bit SWAR.
// GCC and Clang recognise the sequence and emit a single popcnt when the
// target has one; TinyCC keeps the portable arithmetic.
fn vgc_popcount64(x u64) u32 {
	mut y := x
	y = y - ((y >> 1) & u64(0x5555555555555555))
	y = (y & u64(0x3333333333333333)) + ((y >> 2) & u64(0x3333333333333333))
	y = (y + (y >> 4)) & u64(0x0F0F0F0F0F0F0F0F)
	return u32((y * u64(0x0101010101010101)) >> 56)
}

// Ensure all sweeping from previous cycle is done
fn vgc_sweep_finish() {
	if C.vgc_atomic_load_u32(&vgc_heap.sweep_done) == 0 && vgc_heap.gc_cycle > 0 {
		// Sweep any remaining spans
		vgc_sweep_spans()
		C.vgc_atomic_store_u32(&vgc_heap.sweep_done, 1)
	}
}

// ============================================================
// GC Pacer (translated from Go's mgcpacer.go gcController)
// ============================================================

// Update the GC trigger point for the next cycle.
// Translated from Go's gcControllerState.endCycle() / heapGoal().
// Uses GOGC logic: trigger when heap grows to (1 + GOGC/100) * marked
fn vgc_update_trigger() {
	marked := C.vgc_atomic_load_u64(&vgc_heap.heap_marked)
	if !vgc_heap.gc_floor_pinned {
		vgc_heap.gc_floor = vgc_adapt_floor(vgc_heap.gc_floor, marked, vgc_heap.gc_min_heap)
	}
	vgc_publish_trigger(marked)
}

// vgc_publish_trigger requires cache_lock. The allocation path reads next_gc atomically.
fn vgc_publish_trigger(marked u64) {
	goal := vgc_heap_goal(marked, vgc_heap.gc_percent, vgc_heap.gc_floor)
	C.vgc_atomic_store_u64(&vgc_heap.next_gc, goal)
}

// vgc_adapt_floor moves the effective minimum threshold `floor` after a collection
// that marked `marked` bytes, following the live heap: it doubles (up to `cap`, the
// configured minimum threshold) while the live heap grows into the floor, and halves
// (down to vgc_floor_min, and never below four times the live heap) while the live
// heap stays far below the floor. Between a quarter and a half of the floor it does
// not move, so it cannot oscillate.
fn vgc_adapt_floor(floor u64, marked u64, cap u64) u64 {
	if marked >= floor / 2 {
		doubled := if floor > max_u64 / 2 { max_u64 } else { floor * 2 }
		return if doubled < cap { doubled } else { cap }
	}
	if marked <= floor / 4 {
		// In this branch marked <= max_u64 / 4, so marked * 4 cannot overflow.
		mut next := floor / 2
		if marked * 4 > next {
			next = marked * 4
		}
		if next < vgc_floor_min {
			next = vgc_floor_min
		}
		return if next < floor { next } else { floor }
	}
	return floor
}

// vgc_heap_goal computes marked * (100 + percent) / 100 without overflowing.
// Split off the remainder first. Its product fits because percent is at most max_i32.
fn vgc_heap_goal(marked u64, percent int, min_heap u64) u64 {
	factor := u64(percent) + 100
	tail := marked % 100 * factor / 100
	if marked / 100 > (max_u64 - tail) / factor {
		return max_u64
	}
	goal := marked / 100 * factor + tail
	return if goal < min_heap { min_heap } else { goal }
}

// ============================================================
// Heap usage reporting
// ============================================================

// vgc_heap_usage returns heap_size, free_bytes, total_bytes, unmapped_bytes and bytes_since_gc,
// with the meanings of Boehm's GC_get_heap_usage_safe():
// - heap_size: the heap memory obtained from the OS, without the part returned to it. vgc gets
//   it in arenas, and gives the pages of every span that a collection empties back to the OS.
// - free_bytes: the part of heap_size in free blocks: the arenas' parts that no span was carved
//   from yet. Like Boehm's heap blocks that were never allocated, they are mapped but untouched.
// - total_bytes: the bytes allocated since the program started.
// - unmapped_bytes: the pages of the free spans, which went back to the OS.
// - bytes_since_gc: the bytes allocated since the last collection.
fn vgc_heap_usage() (uint, uint, uint, uint, uint) {
	obtained := C.vgc_atomic_load_u64(&vgc_heap.arena_bytes)
	used := C.vgc_atomic_load_u64(&vgc_heap.arena_used)
	unmapped := C.vgc_atomic_load_u64(&vgc_heap.unmapped_bytes)
	total := vgc_total_alloc()
	at_gc := C.vgc_atomic_load_u64(&vgc_heap.alloc_at_gc)
	heap_size := if obtained > unmapped { obtained - unmapped } else { u64(0) }
	free := if obtained > used { obtained - used } else { u64(0) }
	since_gc := if total > at_gc { total - at_gc } else { u64(0) }
	return uint(heap_size), uint(free), uint(total), uint(unmapped), uint(since_gc)
}

// vgc_memory_use returns the heap memory in use: the pages of the spans that are not free, which
// is heap_size - free_bytes, as with Boehm's GC_get_memory_use().
fn vgc_memory_use() uint {
	used := C.vgc_atomic_load_u64(&vgc_heap.arena_used)
	unmapped := C.vgc_atomic_load_u64(&vgc_heap.unmapped_bytes)
	return if used > unmapped { uint(used - unmapped) } else { uint(0) }
}

// VGCMarkStats holds GreenTea baseline metrics for the object-queue marker.
// It is the P0 density proxy: with the current object queue, spans_visited
// counts span visits (one per dequeued scanable object), so objs_scanned /
// spans_visited is ~1. A span queue (P1) should push it above 1 on
// high-fanout heaps. The default object-queue marker only counts with
// -d vgc_mark_stats, so the default collector pays nothing for them; the
// GreenTea span queue (-d vgc_greentea) always counts.
pub struct VGCMarkStats {
pub:
	work_puts     u64 // objects enqueued for scanning
	work_gets     u64 // objects dequeued for scanning
	spans_visited u64 // dequeued objects whose span was scanable
	objs_scanned  u64 // objects actually scanned
	gc_cycles     u64 // completed GC cycles
	span_enqueues u64 // spans enqueued (GreenTea)
	span_dequeues u64 // spans dequeued (GreenTea)
	multi_spans   u64 // spans scanned with more than one object
	single_spans  u64 // spans scanned via the representative fast path
}

// vgc_mark_stats returns the current GreenTea baseline counters. Without
// -d vgc_mark_stats or -d vgc_greentea, the mark counters stay zero.
pub fn vgc_mark_stats() VGCMarkStats {
	return VGCMarkStats{
		work_puts:     C.vgc_counter_load(&vgc_heap.gc_work_puts)
		work_gets:     C.vgc_counter_load(&vgc_heap.gc_work_gets)
		spans_visited: C.vgc_counter_load(&vgc_heap.gc_spans_visited)
		objs_scanned:  C.vgc_counter_load(&vgc_heap.gc_objs_scanned)
		gc_cycles:     C.vgc_atomic_load_u64(&vgc_heap.gc_cycle)
		span_enqueues: C.vgc_counter_load(&vgc_heap.gc_span_enqueues)
		span_dequeues: C.vgc_counter_load(&vgc_heap.gc_span_dequeues)
		multi_spans:   C.vgc_counter_load(&vgc_heap.gc_multi_obj_spans)
		single_spans:  C.vgc_counter_load(&vgc_heap.gc_single_obj_spans)
	}
}

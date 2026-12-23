// vtest build: (linux || macos || windows) && !musl? && !self_ubuntu_musl_ci? // needs ucontext or fibers
// vtest vflags: -d is_coroutine -gc none
module coroutines

// Probe is a coroutine payload: it records the value the coroutine reads,
// the value it writes back, and whether it saw itself on a coroutine stack.
struct Probe {
mut:
	input  int
	output int
	runs   int
	active bool
}

// probe_task doubles its input and records the coroutine state it observed.
fn probe_task(arg voidptr) voidptr {
	mut p := unsafe { &Probe(arg) }
	p.runs++
	p.active = coroutine_active()
	p.output = p.input * 2
	return unsafe { nil }
}

fn test_active_reports_the_main_thread_as_not_a_coroutine() {
	assert !coroutine_active()
}

fn test_spawned_coroutine_runs_on_the_next_turn() {
	mut p := Probe{ input: 21 }
	assert coroutine_try_spawn(probe_task, voidptr(&p))
	// Queued, not run: the scheduler only advances when sleep drives it.
	assert p.runs == 0
	sleep(0)
	assert p.runs == 1
	assert p.active
	assert p.output == 42
	// The main thread is no longer inside the coroutine once it has exited.
	assert !coroutine_active()
}

struct Stepper {
mut:
	steps int
	done  bool
}

// stepper_task yields after every step, so it resumes across several turns.
fn stepper_task(arg voidptr) voidptr {
	mut s := unsafe { &Stepper(arg) }
	for _ in 0 .. 4 {
		s.steps++
		sleep(0)
	}
	s.done = true
	return unsafe { nil }
}

fn test_coroutine_yields_and_resumes_across_turns() {
	mut s := Stepper{}
	assert coroutine_try_spawn(stepper_task, voidptr(&s))
	mut turns := 0
	for !s.done && turns < 64 {
		sleep(0)
		turns++
	}
	assert s.done
	assert s.steps == 4
}

struct Nested {
mut:
	trace []string
	inner bool
}

fn nested_inner(arg voidptr) voidptr {
	mut n := unsafe { &Nested(arg) }
	n.trace << 'inner'
	n.inner = true
	return unsafe { nil }
}

fn nested_outer(arg voidptr) voidptr {
	mut n := unsafe { &Nested(arg) }
	n.trace << 'outer-start'
	assert coroutine_try_spawn(nested_inner, arg)
	n.trace << 'outer-yield'
	sleep(0)
	n.trace << 'outer-end'
	return unsafe { nil }
}

fn test_nested_coroutines_run_in_order() {
	mut n := Nested{}
	assert coroutine_try_spawn(nested_outer, voidptr(&n))
	mut turns := 0
	for n.trace.len < 4 && turns < 64 {
		sleep(0)
		turns++
	}
	assert n.trace == ['outer-start', 'outer-yield', 'inner', 'outer-end']
	assert n.inner
}

fn test_detached_go_runs_when_sleep_drives_the_scheduler() {
	// The coroutine can outlive this frame, so the payload is on the heap. This test
	// builds without a GC, and frees it.
	mut p := &Probe{ input: 5 }
	defer { unsafe { free(p) } }
	go probe_task(voidptr(p))
	// A detached go call queues the work; it cannot run before sleep yields.
	assert p.runs == 0
	mut turns := 0
	for p.runs == 0 && turns < 64 {
		sleep(0)
		turns++
	}
	assert p.runs == 1
	assert p.output == 10
}

fn test_finished_coroutine_is_not_run_again() {
	mut p := Probe{ input: 1 }
	assert coroutine_try_spawn(probe_task, voidptr(&p))
	sleep(0)
	assert p.runs == 1
	sleep(0)
	assert p.runs == 1
}

fn test_dead_coroutine_slot_is_reused() {
	mut first := Probe{ input: 2 }
	mut second := Probe{ input: 3 }
	assert coroutine_try_spawn(probe_task, voidptr(&first))
	sleep(0)
	assert first.output == 4
	assert coroutine_try_spawn(probe_task, voidptr(&second))
	sleep(0)
	assert second.output == 6
}

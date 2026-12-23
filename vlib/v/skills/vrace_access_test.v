// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -d vrace -gc none
@[has_globals]
module main

import sync

__global vrace_test_word u64

$if vrace ? {
	const number = 120
	const text = 'literal'

	enum State {
		x
		y
	}

	fn one() int {
		return 1
	}

	fn test_blank_reads_of_constants_and_functions() {
		_ = number
		_ = text
		_ = State.x
		_ = one
		f := one
		_ = f
		assert f() == 1
	}

	fn write_global() {
		vrace_test_word = 2
		vrace_thread_exit()
	}

	fn test_global_access_hooks() {
		vrace_reset()
		t := spawn write_global()
		// Join avoids a real data race. The detector has no implicit join edge.
		t.wait()
		_ = vrace_test_word
		assert vrace_report_count() == 1
		vrace_reset()
		other := spawn write_global()
		other.wait()
		vrace_test_word += 1
		assert vrace_report_count() == 1
	}

	fn counted_index(mut calls []int) int {
		calls[0]++
		return 0
	}

	fn test_access_hooks_do_not_replay_indexes_or_address_map_temporaries() {
		mut calls := [0]
		mut values := [1, 2]
		values[counted_index(mut calls)] = 3
		assert calls == [1]
		assert values == [3, 2]
		m := {
			'x': 1
		}
		_ = m['x']
	}

	fn receive_word(gate chan bool) {
		_ = <-gate
		_ = vrace_test_word
		vrace_thread_exit()
	}

	fn wait_for_word(sem &sync.Semaphore) {
		sem.wait()
		_ = vrace_test_word
		vrace_thread_exit()
	}

	fn lock_word(m &sync.Mutex) {
		m.lock()
		_ = vrace_test_word
		m.unlock()
		vrace_thread_exit()
	}

	fn finish_word(wg &sync.WaitGroup) {
		vrace_test_word = 1
		wg.done()
		vrace_thread_exit()
	}

	fn test_synchronized_global_access_hooks() {
		vrace_reset()
		gate := chan bool{}
		t := spawn receive_word(gate)
		vrace_test_word = 1
		gate <- true
		t.wait()
		assert vrace_report_count() == 0
		vrace_reset()
		sem := sync.new_semaphore()
		u := spawn wait_for_word(sem)
		vrace_test_word = 2
		sem.post()
		u.wait()
		assert vrace_report_count() == 0
		vrace_reset()
		m := sync.new_mutex()
		m.lock()
		w := spawn lock_word(m)
		vrace_test_word = 3
		m.unlock()
		w.wait()
		assert vrace_report_count() == 0
		vrace_reset()
		wg := sync.new_waitgroup()
		wg.add(1)
		x := spawn finish_word(wg)
		wg.wait()
		_ = vrace_test_word
		x.wait()
		assert vrace_report_count() == 0
		assert !vrace_capacity_exceeded()
	}
}

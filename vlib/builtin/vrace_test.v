// vtest vflags: -d vrace -gc none
module builtin

import sync

fn test_vrace_without_flag_is_harmless() {}

$if vrace ? {
	fn vrace_test_access(addr voidptr, write bool) {
		if write {
			vrace_write(addr)
		} else {
			vrace_read(addr)
		}
		vrace_thread_exit()
	}

	fn vrace_test_acquire_write(addr voidptr, token voidptr) {
		vrace_acquire(token)
		vrace_write(addr)
		vrace_thread_exit()
	}

	// vrace_test_word returns zeroed storage for the accesses of a test, which
	// frees it. A local whose address a `spawn` argument takes would move to the
	// heap as well, but nothing would free it in this `-gc none` test.
	fn vrace_test_word() voidptr {
		return unsafe { vcalloc(8) }
	}

	fn test_vrace_reports_unsynchronised_writes() {
		vrace_reset()
		value := vrace_test_word()
		defer { unsafe { free(value) } }
		vrace_write(value)
		t := spawn vrace_test_access(value, true)
		t.wait()
		assert vrace_report_count() == 1
		assert !vrace_capacity_exceeded()
	}

	fn test_vrace_reports_read_write_conflict() {
		vrace_reset()
		value := vrace_test_word()
		defer { unsafe { free(value) } }
		vrace_read(value)
		t := spawn vrace_test_access(value, true)
		t.wait()
		assert vrace_report_count() == 1
	}

	fn test_vrace_concurrent_reads_are_quiet() {
		vrace_reset()
		value := vrace_test_word()
		defer { unsafe { free(value) } }
		vrace_read(value)
		t := spawn vrace_test_access(value, false)
		t.wait()
		assert vrace_report_count() == 0
	}

	fn test_vrace_release_acquire_orders_accesses() {
		vrace_reset()
		value := vrace_test_word()
		defer { unsafe { free(value) } }
		token := vrace_test_word()
		defer { unsafe { free(token) } }
		vrace_write(value)
		vrace_release(token)
		t := spawn vrace_test_acquire_write(value, token)
		t.wait()
		assert vrace_report_count() == 0
	}

	fn test_vrace_adjacent_tokens_do_not_share_an_edge() {
		vrace_reset()
		value := vrace_test_word()
		defer { unsafe { free(value) } }
		tokens := vrace_test_word()
		defer { unsafe { free(tokens) } }
		vrace_write(value)
		vrace_release(tokens)
		t := spawn vrace_test_acquire_write(value, unsafe { &u8(tokens) + 1 })
		t.wait()
		assert vrace_report_count() == 1
	}

	fn test_vrace_unaligned_range_includes_its_last_word() {
		vrace_reset()
		mut storage := [3]u64{}
		aligned := (u64(unsafe { &storage }) + 7) & ~u64(7)
		// No data is dereferenced: these are addresses inside storage.
		vrace_writerange(voidptr(aligned + 7), 2)
		t := spawn vrace_test_access(voidptr(aligned + 8), false)
		t.wait()
		assert vrace_report_count() == 1
	}

	fn test_vrace_empty_ranges_do_not_record_accesses() {
		vrace_reset()
		value := vrace_test_word()
		defer { unsafe { free(value) } }
		vrace_writerange(value, 0)
		vrace_writerange(value, -1)
		t := spawn vrace_test_access(value, false)
		t.wait()
		assert vrace_report_count() == 0
	}

	fn test_vrace_suppression_preserves_access_history() {
		vrace_reset()
		value := vrace_test_word()
		defer { unsafe { free(value) } }
		vrace_disable()
		vrace_write(value)
		t := spawn vrace_test_access(value, true)
		t.wait()
		assert vrace_report_count() == 0
		vrace_enable()
		vrace_read(value)
		assert vrace_report_count() == 1
	}

	fn test_vrace_retired_identity_does_not_inherit_history() {
		vrace_reset()
		value := vrace_test_word()
		defer { unsafe { free(value) } }
		vrace_write(value)
		vrace_thread_exit()
		// Model a new thread lifetime with the same operating-system ID.
		vrace_read(value)
		assert vrace_report_count() == 1
	}

	fn test_vrace_reports_exhausted_thread_capacity() {
		vrace_reset()
		value := vrace_test_word()
		defer { unsafe { free(value) } }
		vrace_read(value)
		for _ in 0 .. vrace_max_threads {
			t := spawn vrace_test_access(value, false)
			t.wait()
		}
		assert vrace_capacity_exceeded()
		assert vrace_report_count() == 0
		vrace_reset()
		assert !vrace_capacity_exceeded()
		assert vrace_report_count() == 0
	}

	fn test_vrace_reset_clears_report_suppression() {
		vrace_reset()
		vrace_disable()
		vrace_reset()
		value := vrace_test_word()
		defer { unsafe { free(value) } }
		vrace_write(value)
		t := spawn vrace_test_access(value, true)
		t.wait()
		assert vrace_report_count() == 1
	}

	struct VraceTextBox {
	mut:
		text string
	}

	fn vrace_thread_write(addr voidptr) {
		vrace_write(addr)
	}

	fn vrace_thread_synced_write(addr voidptr, gate chan bool) {
		_ = <-gate
		vrace_acquire(addr)
		vrace_write(addr)
	}

	fn test_vrace_detects_unsynchronised_writes() {
		vrace_reset()
		mut value := 0
		before := vrace_report_count()
		t := spawn vrace_thread_write(&value)
		vrace_write(&value)
		t.wait()
		assert vrace_report_count() > before
	}

	fn vrace_gated_worker(addr voidptr, gate chan bool) {
		_ = <-gate
		vrace_write(addr)
	}

	fn test_vrace_channel_handoff_hides_race() {
		vrace_reset()
		mut value := 0
		before := vrace_report_count()
		gate := chan bool{}
		t := spawn vrace_gated_worker(&value, gate)
		vrace_write(&value)
		gate <- true
		t.wait()
		assert vrace_report_count() == before
	}

	fn vrace_locked_worker(addr voidptr, m &sync.Mutex) {
		m.lock()
		vrace_write(addr)
		m.unlock()
	}

	fn test_vrace_mutex_handoff_hides_race() {
		vrace_reset()
		mut value := 0
		mutex := sync.new_mutex()
		before := vrace_report_count()
		t := spawn vrace_locked_worker(&value, mutex)
		mutex.lock()
		vrace_write(&value)
		mutex.unlock()
		t.wait()
		assert vrace_report_count() == before
	}

	fn vrace_sem_worker(addr voidptr, sem &sync.Semaphore) {
		sem.wait()
		vrace_write(addr)
	}

	fn test_vrace_semaphore_handoff_hides_race() {
		vrace_reset()
		mut value := 0
		mut sem := &sync.Semaphore{}
		sem.init(0)
		before := vrace_report_count()
		t := spawn vrace_sem_worker(&value, sem)
		vrace_write(&value)
		sem.post()
		t.wait()
		assert vrace_report_count() == before
	}

	fn vrace_text_len(s string) int {
		return s.len
	}

	fn test_vrace_string_read_reports_race() {
		vrace_reset()
		mut box := VraceTextBox{
			text: 'initial'
		}
		// Record a write without mutating the string. Join before checking the
		// read so reset never runs while a worker is still using the detector.
		t := spawn vrace_test_access(&box.text, true)
		t.wait()
		before := vrace_report_count()
		assert vrace_text_len(box.text) == 7
		assert vrace_report_count() == before + 1
	}

	fn vrace_next_index(mut calls []int) int {
		calls[0]++
		return 0
	}

	fn test_vrace_write_evaluates_index_once() {
		vrace_reset()
		mut calls := [0]
		mut items := [1]
		items[vrace_next_index(mut calls)]++
		assert calls[0] == 1
		assert items[0] == 2
	}

	fn test_vrace_release_acquire_hides_synchronised_writes() {
		vrace_reset()
		mut value := 0
		gate := chan bool{}
		before := vrace_report_count()
		vrace_write(&value)
		vrace_release(&value)
		t := spawn vrace_thread_synced_write(&value, gate)
		gate <- true
		t.wait()
		assert vrace_report_count() == before
	}

	fn test_vrace_range_helpers_agree_with_single_access() {
		mut buf := [4]int{}
		before := vrace_report_count()
		vrace_writerange(&buf, int(sizeof(buf)))
		vrace_readrange(&buf, int(sizeof(buf)))
		assert vrace_report_count() == before
	}
}

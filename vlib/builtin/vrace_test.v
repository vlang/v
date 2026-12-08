module builtin

import sync
import time

// The experimental V race detector tests exist only with `-d vrace`.
fn test_vrace_noop_without_flag() {}

$if vrace ? {
	fn vrace_thread_write(addr voidptr) {
		vrace_write(addr)
	}

	fn vrace_thread_synced_write(addr voidptr, gate chan bool) {
		_ = <-gate
		vrace_acquire(addr)
		vrace_write(addr)
	}

	fn test_vrace_detects_unsynchronised_writes() {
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

	fn test_vrace_release_acquire_hides_synchronised_writes() {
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

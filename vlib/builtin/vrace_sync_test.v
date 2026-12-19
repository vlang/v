// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -d vrace -gc none
module builtin

// These tests hand accesses over through sync primitives. With -gc none nothing
// frees a channel, so LeakSanitizer would fail the AddressSanitizer jobs on them;
// they live apart from vrace_test.v, which those jobs keep running.
import sync

fn test_vrace_sync_without_flag_is_harmless() {}

$if vrace ? {
	fn vrace_thread_synced_write(addr voidptr, gate chan bool) {
		_ = <-gate
		vrace_acquire(addr)
		vrace_write(addr)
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
}

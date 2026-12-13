// vtest vflags: -d vrace -gc none
module builtin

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
}

module builtin

// Native primitives for the experimental V race detector on Unix-like hosts.
// The bodies are compiled only with `-d vrace`.
$if vrace ? {
	fn C.__sync_lock_test_and_set(target &i32, value i32) i32
	fn C.pthread_self() u64

	fn vrace_lock() {
		for C.__sync_lock_test_and_set(&vrace_state, 1) != 0 {
		}
	}

	fn vrace_unlock() {
		C.__sync_lock_test_and_set(&vrace_state, 0)
	}

	fn vrace_current_thread_id() u64 {
		return C.pthread_self()
	}
}

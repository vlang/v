module builtin

// Native primitives for the experimental V race detector on Unix-like hosts.
// The bodies are compiled only with `-d vrace`.
$if vrace ? {
	fn C.__sync_lock_test_and_set(target &i32, value i32) i32
	fn C.__sync_lock_release(target &i32)

	// pthread_t is a pointer on Darwin/BSD and an unsigned long on Linux.
	$if macos || freebsd || netbsd || openbsd || dragonfly {
		fn C.pthread_self() voidptr
	} $else {
		fn C.pthread_self() usize
	}

	fn vrace_lock() {
		for C.__sync_lock_test_and_set(&vrace_state, 1) != 0 {
		}
	}

	fn vrace_unlock() {
		// __sync_lock_test_and_set is only an acquire barrier; unlocking must
		// publish the detector's writes to the next thread.
		C.__sync_lock_release(&vrace_state)
	}

	fn vrace_current_thread_id() u64 {
		$if macos || freebsd || netbsd || openbsd || dragonfly {
			return u64(C.pthread_self())
		} $else {
			return u64(C.pthread_self())
		}
	}
}

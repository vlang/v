module builtin

// Native primitives for the experimental V race detector on Unix-like hosts.
$if vrace ? {
	#include <pthread.h>
	#flag -pthread

	// These builtins work in GCC, Clang and TinyCC. The 0/1 lock uses fetch-or
	// as exchange-to-one and fetch-and as exchange-to-zero.
	fn C.__atomic_fetch_or(target &i32, value i32, order int) i32
	fn C.__atomic_fetch_and(target &i32, value i32, order int) i32

	fn vrace_lock() {
		for C.__atomic_fetch_or(&vrace_state, 1, 2) != 0 {
		}
	}

	fn vrace_unlock() {
		// 2 is acquire and 3 is release in the compiler atomic ABI.
		C.__atomic_fetch_and(&vrace_state, 0, 3)
	}

	fn vrace_current_thread_id() u64 {
		return u64(C.pthread_self())
	}
}

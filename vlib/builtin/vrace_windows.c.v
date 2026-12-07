module builtin

// Native primitives for the experimental V race detector. The bodies are
// compiled only with `-d vrace`; without that flag this file declares nothing.
$if vrace ? {
	#include <windows.h>

	fn C.InterlockedExchange(target voidptr, value i32) i32
	fn C.GetCurrentThreadId() u32
	fn C.YieldProcessor()

	fn vrace_lock() {
		for C.InterlockedExchange(voidptr(&vrace_state), 1) != 0 {
			C.YieldProcessor()
		}
	}

	fn vrace_unlock() {
		C.InterlockedExchange(voidptr(&vrace_state), 0)
	}

	fn vrace_current_thread_id() u64 {
		return u64(C.GetCurrentThreadId())
	}
}

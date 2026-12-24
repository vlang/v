module builtin

// The V thread runtime over kernel32: V's thread lowering calls the
// v_bare_thread_* ABI (see the C preamble), and this file supplies it for the
// Windows bare runtime. Threads are created suspended so the parent publishes
// the handle before the worker reads it, and a detached worker closes its own
// handle and frees its context when it exits.
$if freestanding && windows && !v_bare_no_startup ? {
	type BareThreadStart = fn (voidptr) voidptr

	struct BareWinThread {
	mut:
		start    BareThreadStart
		arg      voidptr
		result   voidptr
		handle   voidptr
		detached u32
	}

	@[export: 'v_bare_thread_fail'; markused; noreturn]
	fn bare_thread_fail() {
		bare_panic('failed to create a thread')
	}

	fn bare_win_thread_entry(context voidptr) u32 {
		mut thread := unsafe { &BareWinThread(context) }
		thread.result = thread.start(thread.arg)
		if thread.detached != 0 {
			C.CloseHandle(thread.handle)
			unsafe { __free(thread) }
		}
		return 0
	}

	@[export: 'v_bare_thread_create'; markused]
	fn bare_thread_create(start BareThreadStart, arg voidptr, requested_stack uint, detached i32, error_code &i32) voidptr {
		mut thread := unsafe { &BareWinThread(__calloc(1, sizeof(BareWinThread))) }
		if thread == unsafe { nil } {
			unsafe { *error_code = i32(12) } // ENOMEM
			return unsafe { nil }
		}
		thread.start = start
		thread.arg = arg
		thread.detached = u32(detached != 0)
		mut thread_id := u32(0)
		// CREATE_SUSPENDED (4) keeps the worker from running before the handle is stored.
		thread.handle = C.CreateThread(unsafe { nil }, requested_stack, bare_win_thread_entry,
			thread, 4, &thread_id)
		if thread.handle == unsafe { nil } {
			code := int(C.GetLastError())
			unsafe { __free(thread) }
			unsafe { *error_code = i32(code) }
			return unsafe { nil }
		}
		C.ResumeThread(thread.handle)
		unsafe { *error_code = 0 }
		if detached != 0 {
			return unsafe { nil }
		}
		return thread
	}

	@[export: 'v_bare_thread_join'; markused]
	fn bare_thread_join(handle voidptr) voidptr {
		if handle == unsafe { nil } {
			bare_thread_fail()
		}
		mut thread := unsafe { &BareWinThread(handle) }
		C.WaitForSingleObject(thread.handle, i32(-1))
		result := thread.result
		C.CloseHandle(thread.handle)
		unsafe { __free(thread) }
		return result
	}

	@[export: 'v_bare_thread_detach'; markused]
	fn bare_thread_detach(handle voidptr) {
		// A detached worker owns its handle and context and releases them on exit.
		if handle == unsafe { nil } {
			return
		}
	}
}

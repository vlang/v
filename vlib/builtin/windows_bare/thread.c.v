module builtin

// The worker and caller each own one reference. Either can release first,
// so a short-lived worker can finish before CreateThread returns its handle.
$if freestanding && windows && !v_bare_no_startup ? {
	type BareThreadStart = fn (voidptr) voidptr

	struct BareWinThread {
	mut:
		start  BareThreadStart
		arg    voidptr
		result voidptr
		handle voidptr
		refs   i32
	}

	@[export: 'v_bare_thread_fail'; markused; noreturn]
	fn bare_thread_fail() {
		bare_panic('freestanding thread operation failed')
	}

	fn bare_win_thread_release(mut thread BareWinThread) {
		if C.v_prealloc_atomic_add_i32(&thread.refs, -1) != 0 {
			return
		}
		C.CloseHandle(thread.handle)
		// A successful join has already taken ownership of the result.
		unsafe {
			if thread.result != nil {
				__free(thread.result)
			}
			__free(thread)
		}
	}

	fn bare_win_thread_entry(context voidptr) u32 {
		mut thread := unsafe { &BareWinThread(context) }
		thread.result = thread.start(thread.arg)
		bare_win_thread_release(mut thread)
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
		thread.refs = 2
		thread.handle = C.CreateThread(unsafe { nil }, requested_stack, bare_win_thread_entry,
			thread, 0, unsafe { nil })
		if thread.handle == unsafe { nil } {
			code := int(C.GetLastError())
			unsafe { __free(thread) }
			unsafe { *error_code = i32(code) }
			return unsafe { nil }
		}
		unsafe { *error_code = 0 }
		if detached != 0 {
			bare_win_thread_release(mut thread)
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
		if C.WaitForSingleObject(thread.handle, i32(-1)) != 0 {
			bare_win_thread_release(mut thread)
			bare_thread_fail()
		}
		result := thread.result
		thread.result = unsafe { nil }
		bare_win_thread_release(mut thread)
		return result
	}

	@[export: 'v_bare_thread_detach'; markused]
	fn bare_thread_detach(handle voidptr) {
		if handle != unsafe { nil } {
			mut thread := unsafe { &BareWinThread(handle) }
			bare_win_thread_release(mut thread)
		}
	}
}

module builtin

// i386 has no signal-driven cancellation runtime. Deferred cancellation is
// delivered as a signal, so the shield is always off and cleanup records are
// inert until the signal layer owns cancellation. The entry points still exist
// because stdio and the native call wrappers are compiled against them.
// The private lock helpers below normally live in pthread_d_freestanding.c.v,
// which needs the full pthread ABI.
$if linux && i386 && freestanding && !v_bare_no_startup ? {
	struct BareCancelCleanup {
	mut:
		previous &BareCancelCleanup = unsafe { nil }
		function uint
		argument uint
	}

	fn bare_cancel_shield_enter() u32 {
		return 0
	}

	fn bare_cancel_shield_leave(_ u32) {}

	fn bare_pthread_testcancel() {}

	fn bare_cancel_cleanup_push(mut cleanup BareCancelCleanup, function uint, argument uint) {
		cleanup.function = function
		cleanup.argument = argument
	}

	fn bare_cancel_cleanup_pop(cleanup &BareCancelCleanup) {}

	fn bare_cancel_syscall(number i64, a uint, b uint, c uint, d uint, e uint, f uint) i64 {
		// Nothing can interrupt the syscall; i386 wrappers pass 0 for the
		// sixth argument.
		_ = f
		return i64(sys_call5(uint(number), a, b, c, d, e))
	}

	fn bare_compat_exchange(word &u32, value u32) u32 {
		mut old := bare_load_u32(word)
		for !bare_cas_u32(word, old, value) {
			old = bare_load_u32(word)
		}
		return old
	}

	fn bare_compat_load_uint(address &uint) uint {
		return uint(bare_load_u32(unsafe { &u32(address) }))
	}

	fn bare_compat_store_uint(address &uint, value uint) {
		bare_store_u32(unsafe { &u32(address) }, value)
	}

	fn bare_compat_lock(word &u32) {
		if bare_cas_u32(word, 0, 1) { return }
		for bare_compat_exchange(word, 2) != 0 {
			bf_futex_wait(word, 2, -1)
		}
	}

	fn bare_compat_unlock(word &u32) {
		if bare_compat_exchange(word, 0) == 2 {
			bf_futex_wake(word, 1)
		}
	}

	// native_calls_d_freestanding.c.v is amd64/arm64-only; the signal layer
	// needs only its kernel-error normalizer. On i386 the C errno is
	// bf_last_errno_cell (see pthread_i386_abi.c), so errors also land there.
	fn bare_native_result(result u64) i64 {
		value := i64(result)
		if value < 0 && value >= -4095 {
			bare_signal_errno_set(i32(-value))
			return -1
		}
		return value
	}
}

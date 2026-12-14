module builtin

fn test_linux_syscall_result_has_native_width() {
	$if linux {
		// typeof inspects the C declaration without executing a syscall.
		width := unsafe { sizeof(typeof(C.syscall(-1))) }
		assert width == sizeof(voidptr)
	}
}

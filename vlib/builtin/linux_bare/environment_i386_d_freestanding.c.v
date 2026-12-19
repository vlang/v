module builtin

// The i386 bare runtime reuses the portable C environment layer; the raw
// syscall adapter behind its lock is the i386 branch in libc_compat.h.
$if linux && i386 && freestanding && !v_bare_no_startup ? {
	#flag @DIR/libc_environment.c

	// The C services layer that also publishes program_invocation_name is
	// amd64/arm64-only; the V runtime itself only needs the kernel arguments.
	@[export: 'v_freestanding_program_names'; markused]
	fn bare_program_names(argc i32, argv uint) {
		g_main_argc = int(argc)
		g_main_argv = voidptr(argv)
	}
}

module builtin

// The i386 runtime serves the C stdio ABI from its own stream implementation
// (stdio_d_freestanding.c.v) and the C signal ABI (signal, sigaction, raise,
// ...) from its own sigaction layout and restorer.
$if linux && i386 && freestanding && !v_bare_no_startup ? {
	// O_TMPFILE and the other GNU file flags are behind _GNU_SOURCE.
	#flag -D_GNU_SOURCE=1
	#flag @DIR/libc_stdio.c
	#flag @DIR/libc_signal_abi.c
}

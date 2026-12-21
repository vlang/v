module builtin

// The i386 runtime serves the C signal ABI (signal, sigaction, raise, ...)
// from its own sigaction layout and restorer.
$if linux && i386 && freestanding && !v_bare_no_startup ? {
	#flag -D_GNU_SOURCE=1
	#flag @DIR/libc_signal_abi.c
}

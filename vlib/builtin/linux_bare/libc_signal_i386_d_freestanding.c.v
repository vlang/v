module builtin

// The i386 freestanding signal runtime (signals_d_freestanding.c.v) calls the
// native sigaction glue that lives in libc_signal_abi.c. That translation unit
// already carries the i386 legacy-sigaction branch, so link it for i386 too.
$if linux && i386 && freestanding && !v_bare_no_startup ? {
	#flag @DIR/libc_signal_abi.c
}

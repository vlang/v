module builtin

// Threads, mutexes and semaphores come from V's bare runtime; this C file
// only keeps the remaining C runtime pieces (errno, strerror, timespec
// conversion for clock_gettime/nanosleep) that the ABI still calls.
$if linux && i386 && freestanding && !v_bare_no_startup ? {
	#flag @DIR/pthread_i386_abi.c
	// The bare runtime defines memset and friends itself; without this the C
	// compiler may lower its own loops into calls to those definitions.
	#flag -fno-builtin
}

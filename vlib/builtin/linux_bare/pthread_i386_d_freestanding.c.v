module builtin

// The i386 bare runtime has no thread layer yet. The sync module's libc
// fallback still references the pthread and semaphore entry points for its
// global mutexes, so a single-threaded freestanding program supplies minimal
// implementations.
$if linux && i386 && freestanding && !v_bare_no_startup ? {
	#include "@DIR/pthread_i386_abi.h"
	#flag @DIR/pthread_i386_abi.c
	// The bare runtime defines memset and friends itself; without this the C
	// compiler may lower its own loops into calls to those definitions.
	#flag -fno-builtin
}

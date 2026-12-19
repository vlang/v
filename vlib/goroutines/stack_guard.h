// Guarded stack allocation for goroutines on POSIX systems.
//
// A goroutine stack is a fixed-size mapping whose lowest page is PROT_NONE.
// Stacks grow down on the supported architectures, so overflowing the stack
// faults on the guard page instead of silently corrupting the neighbouring
// mapping.
//
// This is a static function in a header, included by the generated C, so the
// call site always sees a prototype: without one, a C compiler may assume an
// int return and truncate the pointer.

#ifndef _DEFAULT_SOURCE
#define _DEFAULT_SOURCE
#endif

#include <stddef.h>
#include <sys/mman.h>
#include <unistd.h>

#ifndef MAP_ANONYMOUS
#define MAP_ANONYMOUS MAP_ANON
#endif

#ifndef MAP_STACK
#define MAP_STACK 0
#endif

// v_goroutines_guarded_stack_alloc returns the lowest usable address of a
// `size` byte stack with a guard page below it, or NULL when the mapping
// fails. The memory lives for the process lifetime, like the stacks it
// replaces: goroutine stacks are reused through the scheduler's free lists.
static void *v_goroutines_guarded_stack_alloc(size_t size) {
	long page_size = sysconf(_SC_PAGESIZE);
	size_t page = page_size > 0 ? (size_t)page_size : 4096;
	size_t total = size + page;
	void *base = mmap(NULL, total, PROT_READ | PROT_WRITE,
		MAP_PRIVATE | MAP_ANONYMOUS | MAP_STACK, -1, 0);
	if (base == MAP_FAILED) {
		return NULL;
	}
	if (mprotect(base, page, PROT_NONE) != 0) {
		munmap(base, total);
		return NULL;
	}
	return (char *)base + page;
}

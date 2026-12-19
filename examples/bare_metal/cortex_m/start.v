module builtin

// The Cortex-M platform module for the QEMU lm3s6965evb board.
//
// On the targets the compiler knows, the C backend generates `_start`. A
// microcontroller has no such entry: the hardware reads the vector table at
// address 0, loads the initial stack pointer from its first word and jumps to
// the reset entry in its second. This module owns that entry instead
// (`-platform` marks the module as the process entry, so no C `_start` is
// generated beside it):
//
//   - Default_Handler traps every fault and exits with status 2.
//   - Reset_Handler copies .data from flash, zeroes .bss, calls main and exits.
//   - vector_table is placed in `.vectors` by link.ld.
//
// The ARM semihosting primitives and the linker-symbol accessors live in
// start.c: the C backend has no ARM inline assembly, so those few leaves stay
// in C while the startup logic is V.

#include <stdint.h>

#flag @DIR/start.c

@[c_extern]
fn C.semihost_write0(s &char)

@[c_extern]
fn C.semihost_exit(code int)

// Linker script symbols, exposed as addresses by start.c.
@[c_extern]
fn C.platform_sidata() &u32

@[c_extern]
fn C.platform_sdata() &u32

@[c_extern]
fn C.platform_edata() &u32

@[c_extern]
fn C.platform_sbss() &u32

@[c_extern]
fn C.platform_ebss() &u32

// main is the C entry the V program generates.
@[c_extern]
fn C.main(argc int, argv &&char) int

// _estack is a linker script symbol, not a function. Declaring it this way
// gives the generated C a declaration for it, so `&C._estack` in the vector
// table is the stack-top address the linker resolves.
@[c_extern]
fn C._estack()

// ---- output and exit hooks ----

// bare_print writes len bytes from buf through ARM semihosting, which QEMU and
// debug probes implement. SYS_WRITE0 takes a NUL-terminated string, so the
// buffer is written in chunks.
pub fn bare_print(buf &u8, len u64) {
	mut offset := 0
	for offset < int(len) {
		n := if int(len) - offset > 64 { 64 } else { int(len) - offset }
		mut chunk := [65]u8{}
		for i in 0 .. n {
			chunk[i] = unsafe { buf[offset + i] }
		}
		chunk[n] = 0
		C.semihost_write0(&char(&chunk[0]))
		offset += n
	}
}

fn bare_eprint(buf &u8, len u64) {
	bare_print(buf, len)
}

@[noreturn]
fn bare_panic(msg string) {
	bare_eprint(msg.str, u64(msg.len))
	C.semihost_exit(1)
	for {}
}

fn bare_backtrace() string {
	return 'backtraces are not available on Cortex-M'
}

@[noreturn]
fn __exit(code int) {
	C.semihost_exit(code)
	for {}
}

// ---- allocator ----

// A bump allocator over a static heap: free is a no-op and realloc copies.
// That is the usual firmware trade-off - no fragmentation, one offset of
// state, and a hard upper bound on memory use.

// heap is 32 KiB of 8-byte words, so every allocation is naturally aligned for
// 64-bit values.
__global heap = [4096]u64{}

__global heap_used = u32(0)

// __malloc returns an 8-byte aligned block, or nil when the heap is exhausted.
@[unsafe]
fn __malloc(size uint) voidptr {
	words := (u64(size) + 7) / 8
	if u64(heap_used) + words + 1 > u64(heap.len) {
		return unsafe { nil }
	}
	start := int(heap_used)
	heap[start] = u64(size)
	heap_used += u32(words + 1)
	return unsafe { voidptr(&heap[start + 1]) }
}

// __malloc_align over-allocates and aligns the returned pointer upwards; the
// wasted prefix is never reclaimed, which is fine for a bump heap.
@[unsafe]
fn __malloc_align(size uint, alignment uint) voidptr {
	if alignment == 0 || alignment & (alignment - 1) != 0 {
		return unsafe { nil }
	}
	if alignment <= 8 {
		return unsafe { __malloc(size) }
	}
	if size > ~uint(0) - alignment {
		return unsafe { nil }
	}
	raw := unsafe { __malloc(size + alignment) }
	if raw == unsafe { nil } {
		return unsafe { nil }
	}
	aligned := (u64(raw) + u64(alignment) - 1) & ~u64(alignment - 1)
	return voidptr(aligned)
}

// __free is a no-op: a bump heap cannot reclaim blocks.
@[unsafe]
fn __free(ptr voidptr) {}

// __calloc returns zeroed memory.
@[unsafe]
fn __calloc(count uint, size uint) voidptr {
	if size != 0 && count > ~uint(0) / size {
		return unsafe { nil }
	}
	total := count * size
	area := unsafe { __malloc(total) }
	if area != unsafe { nil } {
		mut p := unsafe { &u8(area) }
		for i in 0 .. int(total) {
			unsafe {
				p[i] = 0
			}
		}
	}
	return area
}

// ---- entry ----

// Default_Handler is the target of every fault vector. A fault must not hang
// the emulator, so it exits with a distinct status instead.
@[export: 'Default_Handler'; noreturn]
fn Default_Handler() {
	C.semihost_exit(2)
	for {}
}

// Reset_Handler is the entry the hardware jumps to after it has loaded the
// initial stack pointer. It initialises the C data, runs the program and ends
// the semihosting session with the program's status.
@[export: 'Reset_Handler'; noreturn]
fn Reset_Handler() {
	mut src := C.platform_sidata()
	mut dst := C.platform_sdata()
	edata := C.platform_edata()
	for dst < edata {
		unsafe {
			*dst = *src
			src++
			dst++
		}
	}
	mut bss := C.platform_sbss()
	ebss := C.platform_ebss()
	for bss < ebss {
		unsafe {
			*bss = 0
			bss++
		}
	}
	C.main(0, unsafe { nil })
	C.semihost_exit(0)
}

// vector_table is the Cortex-M exception table: the initial stack pointer,
// then one handler per exception. Reserved slots are zero. `@[cinit]` keeps it
// a static C initializer, and `_linker_section` puts it at address 0 through
// link.ld.
@[cinit; export: 'vector_table'; _linker_section: '.vectors']
__global vector_table = [
	voidptr(&C._estack),
	voidptr(Reset_Handler),
	voidptr(Default_Handler), // NMI
	voidptr(Default_Handler), // HardFault
	voidptr(Default_Handler), // MemManage
	voidptr(Default_Handler), // BusFault
	voidptr(Default_Handler), // UsageFault
	voidptr(0),
	voidptr(0),
	voidptr(0),
	voidptr(0),
	voidptr(Default_Handler), // SVCall
	voidptr(Default_Handler), // DebugMonitor
	voidptr(0),
	voidptr(Default_Handler), // PendSV
	voidptr(Default_Handler), // SysTick
]!

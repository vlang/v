module builtin

// The Cortex-M runtime writes through ARM semihosting, which QEMU and debug
// probes implement: the operation goes in r0, its argument in r1, and a
// breakpoint instruction hands control to the debug agent. It is the smallest
// portable output path for a board with no configured UART.

#flag @DIR/startup.c

@[c_extern]
fn C.semihost_write0(s &char)

@[c_extern]
fn C.semihost_exit(code int)

// bare_print writes len bytes from buf to standard output. Semihosting's
// SYS_WRITE0 takes a NUL-terminated string, so the buffer is written in chunks.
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

module mlkem

// Zeroization helpers used by the ML-KEM implementation.
//
// These mirror vpqc.subtle's volatile wipe without C interop so the module
// stays -Wimpure-v clean. Plain stores may be dead-store eliminated by an
// optimizing compiler; the calls sit at the end of key lifetimes where the
// buffers are not read again, which is the best a pure-V wipe can promise.

// wipe_bytes overwrites len bytes starting at ptr with zeros.
@[unsafe]
pub fn wipe_bytes(ptr voidptr, len int) {
	if ptr == unsafe { nil } || len <= 0 {
		return
	}
	unsafe {
		mut p := &u8(ptr)
		for i in 0 .. len {
			p[i] = 0
		}
	}
}

// zeroize overwrites every byte of buf with zero.
pub fn zeroize(mut buf []u8) {
	for i in 0 .. buf.len {
		buf[i] = 0
	}
}

// zeroize_i16 overwrites every element of buf with zero.
pub fn zeroize_i16(mut buf []i16) {
	for i in 0 .. buf.len {
		buf[i] = 0
	}
}

// zeroize_fixed32 overwrites a 32-byte fixed array with zeros.
pub fn zeroize_fixed32(mut buf [32]u8) {
	for i in 0 .. 32 {
		buf[i] = 0
	}
}

// zeroize_fixed64 overwrites a 64-byte fixed array with zeros.
pub fn zeroize_fixed64(mut buf [64]u8) {
	for i in 0 .. 64 {
		buf[i] = 0
	}
}

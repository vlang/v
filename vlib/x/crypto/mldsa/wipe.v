module mldsa

// Zeroization helpers used by the ML-DSA private key.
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

// zeroize_bytes overwrites every byte of buf with zero.
pub fn zeroize_bytes(mut buf []u8) {
	for i in 0 .. buf.len {
		buf[i] = 0
	}
}

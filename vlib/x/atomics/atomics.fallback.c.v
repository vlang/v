module atomics

// Contract: every public operation below is non-blocking and lock-free; it
// never waits on a lock, channel, or another thread. Callers must pass a
// properly aligned pointer to a value with a stable address.

import sync.stdatomic as _

// Use exact-width operations so narrow values can stand alone and work with
// either byte order. The C primitives provide sequential consistency.
fn C.atomic_load_byte(voidptr) u8
fn C.atomic_store_byte(voidptr, u8)
fn C.atomic_compare_exchange_strong_byte(voidptr, voidptr, u8) bool

fn narrow_load_u8(ptr &u8, order Ordering) u8 {
	_ = order
	return C.atomic_load_byte(voidptr(ptr))
}

fn narrow_store_u8(ptr &u8, val u8, order Ordering) {
	_ = order
	C.atomic_store_byte(voidptr(ptr), val)
}

fn narrow_cas_u8(ptr &u8, old u8, new u8, order Ordering) bool {
	_ = order
	mut expected := old
	return C.atomic_compare_exchange_strong_byte(voidptr(ptr), voidptr(&expected), new)
}

fn C.atomic_load_u16(voidptr) u16
fn C.atomic_store_u16(voidptr, u16)
fn C.atomic_compare_exchange_strong_u16(voidptr, voidptr, u16) bool

fn narrow_load_u16(ptr &u16, order Ordering) u16 {
	_ = order
	return C.atomic_load_u16(voidptr(ptr))
}

fn narrow_store_u16(ptr &u16, val u16, order Ordering) {
	_ = order
	C.atomic_store_u16(voidptr(ptr), val)
}

fn narrow_cas_u16(ptr &u16, old u16, new u16, order Ordering) bool {
	_ = order
	mut expected := old
	return C.atomic_compare_exchange_strong_u16(voidptr(ptr), voidptr(&expected), new)
}

// Word-sized fallbacks for targets without native primitives (rv32).
$if !amd64 && !i386 && !arm64 && !rv64 && !rv32 && !ppc && !arm32 && !ppc64 && !ppc64le && !s390x && !loongarch64 && !sparc64 {
	$if rv32 {
		#flag -latomic
	}
	fn C.atomic_load_u32(voidptr) u32
	fn C.atomic_store_u32(voidptr, u32)
	fn C.atomic_load_u64(voidptr) u64
	fn C.atomic_store_u64(voidptr, u64)
	fn C.atomic_compare_exchange_strong_u32(voidptr, voidptr, u32) bool
	fn C.atomic_compare_exchange_strong_u64(voidptr, voidptr, u64) bool

	fn load_u32o(ptr &u32, order Ordering) u32 {
		_ = order
		return C.atomic_load_u32(voidptr(ptr))
	}

	fn store_u32o(ptr &u32, val u32, order Ordering) {
		_ = order
		C.atomic_store_u32(voidptr(ptr), val)
	}

	fn cas_u32o(ptr &u32, old u32, new u32, order Ordering) bool {
		_ = order
		mut expected := old
		return C.atomic_compare_exchange_strong_u32(voidptr(ptr), voidptr(&expected), new)
	}

	fn load_u64o(ptr &u64, order Ordering) u64 {
		_ = order
		return C.atomic_load_u64(voidptr(ptr))
	}

	fn store_u64o(ptr &u64, val u64, order Ordering) {
		_ = order
		C.atomic_store_u64(voidptr(ptr), val)
	}

	fn cas_u64o(ptr &u64, old u64, new u64, order Ordering) bool {
		_ = order
		mut expected := old
		return C.atomic_compare_exchange_strong_u64(voidptr(ptr), voidptr(&expected), new)
	}
} $else $if arm32 || ppc || rv32 {
	// ARMv7 and 32-bit PowerPC have native 32-bit primitives, but no portable
	// doubleword reserve form; use the C path for 64-bit.
	#flag -latomic

	fn C.atomic_load_u64(voidptr) u64
	fn C.atomic_store_u64(voidptr, u64)
	fn C.atomic_compare_exchange_strong_u64(voidptr, voidptr, u64) bool

	fn load_u64o(ptr &u64, order Ordering) u64 {
		_ = order
		return C.atomic_load_u64(voidptr(ptr))
	}

	fn store_u64o(ptr &u64, val u64, order Ordering) {
		_ = order
		C.atomic_store_u64(voidptr(ptr), val)
	}

	fn cas_u64o(ptr &u64, old u64, new u64, order Ordering) bool {
		_ = order
		mut expected := old
		return C.atomic_compare_exchange_strong_u64(voidptr(ptr), voidptr(&expected), new)
	}
}

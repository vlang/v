module atomics

// Documented C fallback for architectures whose inline assembly V's C backend
// cannot lower. The existing C atomic headers and libatomic linkage are reused;
// this file does not remove or change any existing C atomic path.
// amd64, i386, arm64, rv64 and ppc have native primitives in atomics.<arch>.v.
// All orderings use the C sequentially consistent variants, which is stronger
// than requested and always semantically valid.

$if !amd64 && !i386 && !arm64 && !rv64 && !ppc {
	$if windows {
		#insert "@VEXEROOT/thirdparty/stdatomic/win/atomic.h"
	} $else {
		#insert "@VEXEROOT/thirdparty/stdatomic/nix/atomic.h"
		$if arm32 || rv32 {
			#flag -latomic
		}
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
} $else $if ppc {
	// 32-bit PowerPC has no doubleword reserve form; use the C path for 64-bit.
	#insert "@VEXEROOT/thirdparty/stdatomic/nix/atomic.h"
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

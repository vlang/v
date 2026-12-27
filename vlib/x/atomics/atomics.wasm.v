module atomics

// Contract: every public operation below is non-blocking and lock-free; it
// never waits on a lock, channel, or another thread. Callers must pass a
// properly aligned pointer to a value with a stable address.

$if wasm32 {
	// wasm32 builds without shared memory are single-threaded, so plain accesses
	// are atomic and the orderings have no effect. Threaded wasm (shared memory)
	// would need the wasm atomic instructions, which V does not emit yet.

	fn load_u32o(ptr &u32, order Ordering) u32 {
		_ = order
		return unsafe { *ptr }
	}

	fn store_u32o(ptr &u32, val u32, order Ordering) {
		_ = order
		unsafe { *ptr = val }
	}

	fn cas_u32o(ptr &u32, old u32, new u32, order Ordering) bool {
		_ = order
		if unsafe { *ptr } == old {
			unsafe { *ptr = new }
			return true
		}
		return false
	}

	fn load_u64o(ptr &u64, order Ordering) u64 {
		_ = order
		return unsafe { *ptr }
	}

	fn store_u64o(ptr &u64, val u64, order Ordering) {
		_ = order
		unsafe { *ptr = val }
	}

	fn cas_u64o(ptr &u64, old u64, new u64, order Ordering) bool {
		_ = order
		if unsafe { *ptr } == old {
			unsafe { *ptr = new }
			return true
		}
		return false
	}

	fn narrow_load_u8(ptr &u8, order Ordering) u8 {
		_ = order
		return unsafe { *ptr }
	}

	fn narrow_store_u8(ptr &u8, val u8, order Ordering) {
		_ = order
		unsafe { *ptr = val }
	}

	fn narrow_cas_u8(ptr &u8, old u8, new u8, order Ordering) bool {
		_ = order
		if unsafe { *ptr } == old {
			unsafe { *ptr = new }
			return true
		}
		return false
	}

	fn narrow_load_u16(ptr &u16, order Ordering) u16 {
		_ = order
		return unsafe { *ptr }
	}

	fn narrow_store_u16(ptr &u16, val u16, order Ordering) {
		_ = order
		unsafe { *ptr = val }
	}

	fn narrow_cas_u16(ptr &u16, old u16, new u16, order Ordering) bool {
		_ = order
		if unsafe { *ptr } == old {
			unsafe { *ptr = new }
			return true
		}
		return false
	}
}

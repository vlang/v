module atomics

// Ordering selects the memory-ordering constraint of an atomic operation.
// The un-suffixed legacy functions in this module always use .seq_cst.
pub enum Ordering {
	relaxed
	acquire
	release
	acq_rel
	seq_cst
}

// load atomically reads *ptr with the requested ordering.
// Non-blocking and lock-free; ptr must be properly aligned and stable.
// T must be i8, i16, i32, i64, u8, u16, u32, u64, int, uint, isize or usize.
pub fn load[T](ptr &T, order Ordering) T {
	$if T is i8 || T is u8 {
		return T(narrow_load_u8(&u8(ptr), order))
	} $else $if T is i16 || T is u16 {
		return T(narrow_load_u16(&u16(ptr), order))
	} $else $if T is i32 || T is u32 {
		return T(load_u32o(&u32(ptr), order))
	} $else $if T is i64 || T is u64 {
		return T(load_u64o(&u64(ptr), order))
	} $else $if T is int || T is uint || T is isize || T is usize {
		$if x64 {
			return T(load_u64o(&u64(ptr), order))
		} $else {
			return T(load_u32o(&u32(ptr), order))
		}
	} $else {
		return unsupported_atomic_type()
	}
}

// store atomically writes val to *ptr with the requested ordering.
// Non-blocking and lock-free; ptr must be properly aligned and stable.
// T must be i8, i16, i32, i64, u8, u16, u32, u64, int, uint, isize or usize.
pub fn store[T](ptr &T, val T, order Ordering) {
	$if T is i8 || T is u8 {
		narrow_store_u8(&u8(ptr), u8(val), order)
	} $else $if T is i16 || T is u16 {
		narrow_store_u16(&u16(ptr), u16(val), order)
	} $else $if T is i32 || T is u32 {
		store_u32o(&u32(ptr), u32(val), order)
	} $else $if T is i64 || T is u64 {
		store_u64o(&u64(ptr), u64(val), order)
	} $else $if T is int || T is uint || T is isize || T is usize {
		$if x64 {
			store_u64o(&u64(ptr), u64(val), order)
		} $else {
			store_u32o(&u32(ptr), u32(val), order)
		}
	} $else {
		unsupported_atomic_type()
	}
}

// cas atomically compares *ptr with old and stores new on equality.
// It returns true when the store happened. Both orderings use order.
// Non-blocking and lock-free; ptr must be properly aligned and stable.
pub fn cas[T](ptr &T, old T, new T, order Ordering) bool {
	$if T is i8 || T is u8 {
		return narrow_cas_u8(&u8(ptr), u8(old), u8(new), order)
	} $else $if T is i16 || T is u16 {
		return narrow_cas_u16(&u16(ptr), u16(old), u16(new), order)
	} $else $if T is i32 || T is u32 {
		return cas_u32o(&u32(ptr), u32(old), u32(new), order)
	} $else $if T is i64 || T is u64 {
		return cas_u64o(&u64(ptr), u64(old), u64(new), order)
	} $else $if T is int || T is uint || T is isize || T is usize {
		$if x64 {
			return cas_u64o(&u64(ptr), u64(old), u64(new), order)
		} $else {
			return cas_u32o(&u32(ptr), u32(old), u32(new), order)
		}
	} $else {
		return unsupported_atomic_type()
	}
}

// add atomically adds val to *ptr and returns the new value.
// Non-blocking (CAS retry loop); ptr must be properly aligned and stable.
pub fn add[T](ptr &T, val T, order Ordering) T {
	for {
		old := load(ptr, order)
		next := old + val
		if cas(ptr, old, next, order) {
			return next
		}
	}
}

// swap atomically stores val at *ptr and returns the previous value.
// Non-blocking (CAS retry loop); ptr must be properly aligned and stable.
pub fn swap[T](ptr &T, val T, order Ordering) T {
	for {
		old := load(ptr, order)
		if cas(ptr, old, val, order) {
			return old
		}
	}
}

// and atomically bitwise-ANDs *ptr with mask and returns the previous value.
// Non-blocking (CAS retry loop); ptr must be properly aligned and stable.
pub fn and[T](ptr &T, mask T, order Ordering) T {
	for {
		old := load(ptr, order)
		next := old & mask
		if cas(ptr, old, next, order) {
			return old
		}
	}
}

// or_ atomically bitwise-ORs *ptr with mask and returns the previous value.
// Non-blocking (CAS retry loop); ptr must be properly aligned and stable.
// The trailing underscore is required because `or` is a V keyword.
pub fn or_[T](ptr &T, mask T, order Ordering) T {
	for {
		old := load(ptr, order)
		next := old | mask
		if cas(ptr, old, next, order) {
			return old
		}
	}
}

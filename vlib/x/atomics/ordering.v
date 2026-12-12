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
// T must be i8, i16, i32, i64, u8, u16, u32 or u64.
pub fn load[T](ptr &T, order Ordering) T {
	$if T is i8 || T is u8 {
		return T(narrow_load_u8(unsafe { &u8(ptr) }, order))
	} $else $if T is i16 || T is u16 {
		return T(narrow_load_u16(unsafe { &u16(ptr) }, order))
	} $else $if T is i32 || T is u32 {
		return T(load_u32o(unsafe { &u32(ptr) }, order))
	} $else $if T is i64 || T is u64 {
		return T(load_u64o(unsafe { &u64(ptr) }, order))
	} $else {
		return unsupported_atomic_type()
	}
}

// store atomically writes val to *ptr with the requested ordering.
// T must be i8, i16, i32, i64, u8, u16, u32 or u64.
pub fn store[T](ptr &T, val T, order Ordering) {
	$if T is i8 || T is u8 {
		narrow_store_u8(unsafe { &u8(ptr) }, u8(val), order)
	} $else $if T is i16 || T is u16 {
		narrow_store_u16(unsafe { &u16(ptr) }, u16(val), order)
	} $else $if T is i32 || T is u32 {
		store_u32o(unsafe { &u32(ptr) }, u32(val), order)
	} $else $if T is i64 || T is u64 {
		store_u64o(unsafe { &u64(ptr) }, u64(val), order)
	} $else {
		unsupported_atomic_type()
	}
}

// cas atomically compares *ptr with old and stores new on equality.
// It returns true when the store happened. Both orderings use order.
pub fn cas[T](ptr &T, old T, new T, order Ordering) bool {
	$if T is i8 || T is u8 {
		return narrow_cas_u8(unsafe { &u8(ptr) }, u8(old), u8(new), order)
	} $else $if T is i16 || T is u16 {
		return narrow_cas_u16(unsafe { &u16(ptr) }, u16(old), u16(new), order)
	} $else $if T is i32 || T is u32 {
		return cas_u32o(unsafe { &u32(ptr) }, u32(old), u32(new), order)
	} $else $if T is i64 || T is u64 {
		return cas_u64o(unsafe { &u64(ptr) }, u64(old), u64(new), order)
	} $else {
		return unsupported_atomic_type()
	}
}

// add atomically adds val to *ptr and returns the new value.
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
pub fn swap[T](ptr &T, val T, order Ordering) T {
	for {
		old := load(ptr, order)
		if cas(ptr, old, val, order) {
			return old
		}
	}
}

// and atomically bitwise-ANDs *ptr with mask and returns the previous value.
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

// narrow_word returns the aligned 32-bit word containing ptr, plus the
// bit shift of the narrow value inside that word.
fn narrow_word(ptr &u8) (&u32, u32) {
	addr := u64(ptr)
	shift := u32(addr & 3) * 8
	word := unsafe { &u32(addr & ~u64(3)) }
	return word, shift
}

fn narrow_load_u8(ptr &u8, order Ordering) u8 {
	word, shift := narrow_word(ptr)
	value := load_u32o(word, order)
	return u8((value >> shift) & 0xff)
}

fn narrow_load_u16(ptr &u16, order Ordering) u16 {
	word, shift := narrow_word(unsafe { &u8(ptr) })
	value := load_u32o(word, order)
	return u16((value >> shift) & 0xffff)
}

fn narrow_store_u8(ptr &u8, val u8, order Ordering) {
	word, shift := narrow_word(ptr)
	mask := u32(0xff) << shift
	bits := u32(val) << shift
	for {
		old := load_u32o(word, .relaxed)
		if cas_u32o(word, old, (old & ~mask) | bits, order) {
			return
		}
	}
}

fn narrow_store_u16(ptr &u16, val u16, order Ordering) {
	word, shift := narrow_word(unsafe { &u8(ptr) })
	mask := u32(0xffff) << shift
	bits := u32(val) << shift
	for {
		old := load_u32o(word, .relaxed)
		if cas_u32o(word, old, (old & ~mask) | bits, order) {
			return
		}
	}
}

fn narrow_cas_u8(ptr &u8, old u8, new u8, order Ordering) bool {
	word, shift := narrow_word(ptr)
	mask := u32(0xff) << shift
	old_bits := u32(old) << shift
	new_bits := u32(new) << shift
	for {
		current := load_u32o(word, .relaxed)
		if (current & mask) != old_bits {
			return false
		}
		if cas_u32o(word, current, (current & ~mask) | new_bits, order) {
			return true
		}
	}
}

fn narrow_cas_u16(ptr &u16, old u16, new u16, order Ordering) bool {
	word, shift := narrow_word(unsafe { &u8(ptr) })
	mask := u32(0xffff) << shift
	old_bits := u32(old) << shift
	new_bits := u32(new) << shift
	for {
		current := load_u32o(word, .relaxed)
		if (current & mask) != old_bits {
			return false
		}
		if cas_u32o(word, current, (current & ~mask) | new_bits, order) {
			return true
		}
	}
}

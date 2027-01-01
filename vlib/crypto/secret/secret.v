module secret

// zeroize overwrites every byte of `buf` with zero.
// The wipe goes through an opaque C helper using a volatile pointer, so an
// optimizing compiler cannot remove the stores as dead writes.
// Only the first `buf.len` bytes are wiped; capacity beyond `len` (left behind
// by `trim`, for example) is untouched. It does not change `buf.len`, and it
// cannot reach copies of the data made elsewhere.
pub fn zeroize(mut buf []u8) {
	if buf.len == 0 {
		return
	}
	// unsafe: the slice owns `buf.len` writable bytes starting at `buf.data`.
	unsafe { wipe_memory(buf.data, usize(buf.len)) }
}

// zero_value overwrites all bytes of `value` with zero, including padding
// between fields. `T` must be a plain value type without references (numbers,
// bool, enums, fixed arrays, and structs made only of such values); passing a
// string, slice, map, pointer, or struct containing one is rejected. The wipe
// uses the same volatile C helper as zeroize.
pub fn zero_value[T](mut value T) {
	$if T is $int || T is $float || T is bool || T is $enum || T is $struct || T is $array_fixed {
		// isreftype is comptime-folded, so plain values pay nothing for this guard.
		assert !isreftype(T), 'crypto.secret.zero_value: T must not contain references'
		// unsafe: `value` is a plain value whose `sizeof(T)` bytes are writable.
		unsafe { wipe_memory(&value, usize(sizeof(T))) }
	} $else {
		$compile_error('crypto.secret.zero_value: T must be a plain value type without references')
	}
}

// with_secret calls `f` with `key` and wipes `key` on every exit path,
// including error returns and panics that unwind through `defer`.
// `f` must not retain a copy of `key` or of its backing array.
pub fn with_secret[T](mut key []u8, f fn (mut []u8) !T) !T {
	defer {
		zeroize(mut key)
	}
	return f(mut key) or { return err }
}

// with_two_secrets calls `f` with `key_a` and `key_b` and wipes both buffers
// on every exit path, including error returns and unwound panics.
pub fn with_two_secrets[T](mut key_a []u8, mut key_b []u8, f fn (mut []u8, mut []u8) !T) !T {
	defer {
		zeroize(mut key_a)
		zeroize(mut key_b)
	}
	return f(mut key_a, mut key_b) or { return err }
}

// with_secret_value calls `f` with `value` and wipes `value` on every exit
// path, including error returns and unwound panics. Use it for stack values
// such as fixed-size key arrays; zero_value applies the same type restrictions.
pub fn with_secret_value[T, R](mut value T, f fn (mut T) !R) !R {
	defer {
		zero_value(mut value)
	}
	return f(mut value) or { return err }
}

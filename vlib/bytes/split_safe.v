module bytes

// V raises one of these panics when an allocation cannot be satisfied.
const allocation_failure_messages = [
	'memory allocation failure',
	'arena: chunk reservation limit exceeded',
]
const allocation_error_message = 'bytes: memory allocation failure'

// split_safe returns copies of the parts of s separated by sep, or an error
// when an allocation fails. It has the same separator behavior as split.
pub fn split_safe(s []u8, sep []u8) ![][]u8 {
	return split_n_safe(s, sep, -1)
}

// split_n_safe returns at most n copied parts, with the unsplit remainder in
// the last part, or an error when an allocation fails. It has the same separator
// and count behavior as split_n.
pub fn split_n_safe(s []u8, sep []u8, n int) ![][]u8 {
	mut alloc_failed := false
	parts := split_n_parts_safe(s, sep, n, &alloc_failed)
	if alloc_failed {
		return error(allocation_error_message)
	}
	return parts
}

// split_after_safe splits s after each occurrence of sep, omitting a trailing
// empty field, or returns an error when an allocation fails. It has the same
// separator behavior as split_after.
pub fn split_after_safe(s []u8, sep []u8) ![][]u8 {
	return split_after_n_safe(s, sep, -1)
}

// split_after_n_safe splits s after each occurrence of sep into at most n copied
// parts, with the unsplit remainder in the last part, or returns an error when
// an allocation fails. A zero n returns no parts; a negative n returns all parts.
// An empty separator returns one copy of the entire input.
pub fn split_after_n_safe(s []u8, sep []u8, n int) ![][]u8 {
	mut alloc_failed := false
	parts := split_after_n_parts_safe(s, sep, n, &alloc_failed)
	if alloc_failed {
		return error(allocation_error_message)
	}
	return parts
}

// split_n_parts_safe mirrors split_n, converting only a memory allocation panic
// into a flag on alloc_failed. Other panics are re-raised.
fn split_n_parts_safe(s []u8, sep []u8, n int, alloc_failed &bool) [][]u8 {
	defer {
		if msg := recover() {
			if msg in allocation_failure_messages {
				// Write through the pointer to report the recovered allocation failure.
				unsafe { *alloc_failed = true }
			} else {
				panic(msg)
			}
		}
	}
	if n == 0 {
		return [][]u8{}
	}
	if sep.len == 0 {
		mut out := [][]u8{}
		for i, b in s {
			if n > 0 && out.len == n - 1 {
				out << s[i..].clone()
				break
			}
			out << [b]
		}
		return out
	}
	mut out := [][]u8{}
	mut start := 0
	mut done := 0
	for {
		if n > 0 && done >= n - 1 {
			break
		}
		idx := index(s[start..], sep)
		if idx < 0 {
			break
		}
		out << s[start..start + idx].clone()
		start += idx + sep.len
		done++
		if start > s.len {
			break
		}
	}
	out << s[start..].clone()
	return out
}

// split_after_n_parts_safe mirrors split_after (with an optional count limit),
// converting only a memory allocation panic into a flag on alloc_failed.
fn split_after_n_parts_safe(s []u8, sep []u8, n int, alloc_failed &bool) [][]u8 {
	defer {
		if msg := recover() {
			if msg in allocation_failure_messages {
				// Write through the pointer to report the recovered allocation failure.
				unsafe { *alloc_failed = true }
			} else {
				panic(msg)
			}
		}
	}
	if n == 0 {
		return [][]u8{}
	}
	if sep.len == 0 {
		return [s.clone()]
	}
	mut out := [][]u8{}
	mut start := 0
	mut done := 0
	mut append_tail := true
	for {
		if n > 0 && done >= n - 1 {
			break
		}
		if n < 0 && start >= s.len {
			append_tail = false
			break
		}
		idx := index(s[start..], sep)
		if idx < 0 {
			out << s[start..].clone()
			append_tail = false
			break
		}
		end := start + idx + sep.len
		out << s[start..end].clone()
		start = end
		done++
		if start > s.len {
			append_tail = false
			break
		}
	}
	if append_tail {
		out << s[start..].clone()
	}
	return out
}

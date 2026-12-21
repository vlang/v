module os

// realpath.v resolves paths component by component for the V-implemented
// runtimes. The bare and vlibc builds share this implementation; only the
// two filesystem primitives below differ, selected by the compile-time flags.

// Windows declares the other file-type constants without the symlink one.
const fsys_s_iflnk = u32(0xa000)

// Darwin's realpath bounds the unresolved spelling. Declared on every OS: the
// `-cross` C snapshot (vc/v.c) is generated on Linux, where a top-level `$if macos`
// is dropped, while the `$if macos` blocks that read it stay as `#if __APPLE__`.
const fsys_darwin_path_max = 1024

// fsys_realpath_stat reports the mode of path itself, not a symlink target.
fn fsys_realpath_stat(path string) (u32, int) {
	$if freestanding || syscalls {
		st, e := bf_stat(path, false)
		return st.mode, e
	} $else $if vlibc ? {
		st, e := vlibc_lstat(path)
		return st.mode, int(e)
	} $else {
		// Hosted builds resolve with libc's realpath and never call this.
		return 0, 1
	}
}

// fsys_realpath_readlink copies a symlink target into buf.
fn fsys_realpath_readlink(path string, buf &u8, size int) (int, int) {
	$if freestanding || syscalls {
		return bf_readlink(path, buf, size)
	} $else $if vlibc ? {
		n, e := vlibc_readlink(path, buf, size)
		return n, int(e)
	} $else {
		// Hosted builds resolve with libc's realpath and never call this.
		return -1, 1
	}
}

// fsys_real_path preserves the public real_path failure contract: the caller
// owns a copy of the original spelling when any component cannot be resolved.
@[manualfree]
fn fsys_real_path(fpath string) string {
	return fsys_resolve_path(fpath) or { fpath.clone() }
}

// Resolve components in filesystem order. In particular, a symlink's target
// must be read before processing a following `..`; abs_path is only lexical.
// Each kernel path is NUL terminated in `path`. `pending` owns the unresolved
// suffix, so replacing it during symlink expansion cannot borrow freed data.
@[manualfree]
fn fsys_resolve_path(fpath string) ?string {
	// Match the C-string API used by hosted real_path, including embedded NUL.
	mut input_len := fpath.len
	for i in 0 .. fpath.len {
		if fpath[i] == 0 {
			input_len = i
			break
		}
	}
	if input_len == 0 {
		return none
	}
	$if macos {
		// Darwin's realpath bounds the unresolved spelling, before folding dots.
		initial_separator := if fpath[0] == `/` { 1 } else { 0 }
		if input_len - initial_separator >= fsys_darwin_path_max { return none }
	}
	mut path := [max_path_buffer_size]u8{}
	path[0] = `/`
	mut length := 1
	if fpath[0] != `/` {
		cwd := getwd()
		defer { unsafe { cwd.free() } }
		if cwd.len == 0 || cwd[0] != `/` || cwd.len >= path.len {
			return none
		}
		// The checked length fits the fixed buffer, including its terminator.
		unsafe { vmemcpy(&path[0], cwd.str, cwd.len) }
		length = cwd.len
	}
	mut pending := []u8{len: input_len}
	unsafe { vmemcpy(pending.data, fpath.str, input_len) }
	defer { unsafe { pending.free() } }
	mut target := [max_path_buffer_size]u8{}
	mut cursor := 0
	mut links := 0
	// Hosted resolution permits 40 traversals on Linux and 33 on Darwin.
	// A limit also bounds cycles whose spellings keep growing (link -> dir/link).
	link_limit := $if macos { 33 } $else { 40 }
	for cursor < pending.len {
		if pending[cursor] == `/` {
			cursor++
			continue
		}
		start := cursor
		for cursor < pending.len && pending[cursor] != `/` {
			cursor++
		}
		component_len := cursor - start
		parent_len := length
		is_dot := pending[start] == `.` && (component_len == 1
			|| (component_len == 2 && pending[start + 1] == `.`))
		$if macos {
			// Darwin validates named entries, then folds dots even after a file.
			if is_dot {
				if component_len == 2 {
					for length > 1 && path[length - 1] != `/` { length-- }
					if length > 1 { length-- }
				}
				continue
			}
		}
		separator := if length == 1 { 0 } else { 1 }
		if component_len >= path.len - length - separator {
			return none
		}
		if separator != 0 {
			path[length] = `/`
			length++
		}
		// Both source and destination ranges are bounded above. A view of this
		// buffer is borrowed only for the synchronous stat/readlink syscalls.
		unsafe { vmemcpy(&path[length], &u8(pending.data) + start, component_len) }
		length += component_len
		path[length] = 0
		candidate := unsafe { tos(&path[0], length) }
		mut mode := u32(0)
		for {
			current, code := fsys_realpath_stat(candidate)
			if code == 4 { continue } // EINTR
			if code != 0 { return none }
			mode = current
			break
		}
		if mode & s_ifmt == fsys_s_iflnk {
			links++
			if links > link_limit { return none }
			mut count := 0
			for {
				n, code := fsys_realpath_readlink(candidate, &target[0], target.len)
				if code == 4 { continue }
				if code != 0 || n <= 0 || n >= target.len { return none }
				count = n
				break
			}
			remaining := pending.len - cursor
			if count > max_int - remaining { return none }
			$if macos {
				if count + remaining >= fsys_darwin_path_max { return none }
			}
			mut next := []u8{len: count + remaining}
			unsafe {
				vmemcpy(next.data, &target[0], count)
				vmemcpy(&u8(next.data) + count, &u8(pending.data) + cursor, remaining)
				pending.free()
				// Transfer ownership; next is not retained or freed separately.
				pending = next
			}
			cursor = 0
			length = if target[0] == `/` { 1 } else { parent_len }
			continue
		}
		$if !macos {
			if cursor < pending.len && mode & s_ifmt != s_ifdir {
				return none
			}
			// Stat dots before removing them, so a missing, non-directory or
			// unsearchable predecessor cannot disappear through normalization.
			if is_dot {
				length = parent_len
				if component_len == 2 {
					for length > 1 && path[length - 1] != `/` { length-- }
					if length > 1 { length-- }
				}
			}
		}
	}
	// This is the sole escaping allocation. Neither stack storage nor the
	// pending buffer is retained by the returned string.
	return unsafe { tos(&path[0], length).clone() }
}

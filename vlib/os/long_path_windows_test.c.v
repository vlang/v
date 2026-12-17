module os

fn C.GetShortPathNameW(&u16, &u16, u32) u32
fn C.CreateDirectoryW(&u16, voidptr) bool
fn C.RemoveDirectoryW(&u16) bool

fn test_get_long_path_expands_existing_short_name() {
	root := join_path(vtmp_dir(), 'long_path_units_${getpid()}')
	mkdir_all(root)!
	defer { rmdir_all(root) or {} }
	path := join_path(root, 'a filename with spaces.txt')
	write_file(path, 'content')!
	wide := path.to_wide()
	defer {
		// to_wide returns an owned allocation for the Win32 input buffer.
		unsafe { free(wide) }
	}
	short_buf := [4096]u16{}
	count := C.GetShortPathNameW(wide, unsafe { &short_buf[0] }, u32(short_buf.len))
	assert count > 0 && count < u32(short_buf.len)
	short_name := unsafe { string_from_wide2(&short_buf[0], int(count)) }
	if !short_name.contains('~') {
		// Filesystems with 8.3-name creation disabled cannot exercise expansion.
		return
	}
	assert get_long_path(short_name)! == path
}

fn test_get_long_path_fails_for_a_name_that_does_not_fit_its_buffer() {
	root := join_path(real_path(vtmp_dir()), 'long_path_buffer_${getpid()}')
	mkdir_all(root)!
	// Only names with this prefix can be longer than MAX_PATH on every Windows version.
	mut path := if root.starts_with('\\\\') { '\\\\?\\UNC' + root[1..] } else { '\\\\?\\' + root }
	mut dirs := []string{}
	mut all_made := true
	for path.len <= 4096 && all_made {
		path += '\\' + 'a~folder'.repeat(25)
		wide := path.to_wide()
		all_made = C.CreateDirectoryW(wide, unsafe { nil })
		unsafe { free(wide) }
		dirs << path
	}
	mut code := 0
	get_long_path(path) or { code = err.code() }
	// A failed assert skips what comes after it, so the folders go first.
	for dir in dirs.reverse() {
		wide := dir.to_wide()
		C.RemoveDirectoryW(wide)
		unsafe { free(wide) }
	}
	rmdir_all(root)!
	assert all_made
	assert code == int(C.ERROR_INSUFFICIENT_BUFFER)
}

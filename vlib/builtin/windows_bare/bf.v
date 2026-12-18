module builtin

// bf.v is the Windows member of the uniform freestanding os-syscall surface
// (`bf_*`): the os module calls these on every freestanding target, and this
// directory shapes the Win32 API into the same signatures, with error values
// normalized to the Linux numbers the os message tables use. Handles are
// kernel32 handles carried in an int (the standard streams are mapped to
// GetStdHandle); paths are converted between UTF-8 and UTF-16 at this boundary.

$if freestanding && windows {
	// bf_last_errno_cell stores the last normalized error, the freestanding
	// reading for os.last_error.
	__global bf_last_errno_cell = int(0)

	pub fn bf_last_errno() int {
		return bf_last_errno_cell
	}

	pub fn bf_set_last_errno(e int) {
		bf_last_errno_cell = e
	}

	// bf_norm_win32 maps a Win32 error code to the Linux errno number.
	fn bf_norm_win32(code u32) int {
		return match int(code) {
			2, 3 { 2 } // ERROR_FILE_NOT_FOUND, ERROR_PATH_NOT_FOUND
			5 { 13 } // ERROR_ACCESS_DENIED
			6 { 9 } // ERROR_INVALID_HANDLE
			8, 14 { 12 } // ERROR_NOT_ENOUGH_MEMORY, ERROR_OUTOFMEMORY
			15 { 2 } // ERROR_INVALID_DRIVE
			32 { 16 } // ERROR_SHARING_VIOLATION
			80, 183 { 17 } // ERROR_FILE_EXISTS, ERROR_ALREADY_EXISTS
			87 { 22 } // ERROR_INVALID_PARAMETER
			123 { 2 } // ERROR_INVALID_NAME
			145 { 39 } // ERROR_DIR_NOT_EMPTY
			206 { 36 } // ERROR_FILENAME_EXCED_RANGE
			267 { 20 } // ERROR_DIRECTORY
			else { 5 } // EIO for anything unmapped
		}
	}

	// bf_win_error records GetLastError() normalized for the bf surface.
	fn bf_win_error() int {
		e := bf_norm_win32(C.GetLastError())
		bf_last_errno_cell = e
		return e
	}

	// bf_handle_of_fd maps the standard descriptors to their console handles;
	// every other descriptor already is a Win32 handle.
	fn bf_handle_of_fd(fd int) voidptr {
		return match fd {
			0 { C.GetStdHandle(std_input_handle) }
			1 { C.GetStdHandle(std_output_handle) }
			2 { C.GetStdHandle(std_error_handle) }
			else { voidptr(fd) }
		}
	}

	// bf_flags maps the Windows CRT o_* numbers carried by os consts to
	// CreateFileW access and disposition values.
	fn bf_flags(flags u64) (u32, u32) {
		mut access := v_bare_generic_read
		if flags & u64(1) != 0 { // o_wronly
			access = v_bare_generic_write
		}
		if flags & u64(2) != 0 { // o_rdwr
			access = v_bare_generic_read | v_bare_generic_write
		}
		if flags & u64(8) != 0 { // o_append
			access = v_bare_file_append_data
		}
		mut disposition := v_bare_open_existing
		if flags & u64(0x0100) != 0 { // o_create
			if flags & u64(0x0200) != 0 { // o_trunc
				disposition = v_bare_create_always
			} else {
				disposition = v_bare_open_always
			}
		} else if flags & u64(0x0200) != 0 { // o_trunc
			disposition = v_bare_truncate_existing
		}
		if flags & u64(0x0400) != 0 && flags & u64(0x0100) != 0 { // o_excl | o_create
			disposition = v_bare_create_new
		}
		return access, disposition
	}

	pub fn bf_openat(path &u8, flags u64, mode u64) (int, int) {
		access, disposition := bf_flags(flags)
		wide := unsafe { path.vstring() }.to_wide()
		defer {
			unsafe { free(wide) }
		}
		handle := C.CreateFileW(wide, access, v_bare_file_share_read | v_bare_file_share_write |
			v_bare_file_share_delete, unsafe { nil }, disposition, v_bare_file_attribute_normal,
			unsafe { nil })
		if handle == v_bare_invalid_handle_value || handle == unsafe { nil } {
			return -1, bf_win_error()
		}
		return int(handle), 0
	}

	pub fn bf_openat_dir(path &u8) (int, int) {
		wide := unsafe { path.vstring() }.to_wide()
		defer {
			unsafe { free(wide) }
		}
		// FILE_FLAG_BACKUP_SEMANTICS lets CreateFileW open a directory.
		handle := C.CreateFileW(wide, v_bare_generic_read, v_bare_file_share_read |
			v_bare_file_share_write | v_bare_file_share_delete, unsafe { nil },
			v_bare_open_existing, v_bare_file_attribute_normal | u32(0x02000000), unsafe { nil })
		if handle == v_bare_invalid_handle_value || handle == unsafe { nil } {
			return -1, bf_win_error()
		}
		return int(handle), 0
	}

	pub fn bf_read(fd int, buf &u8, count int) (int, int) {
		if count <= 0 {
			return 0, 0
		}
		mut read := u32(0)
		if !C.ReadFile(bf_handle_of_fd(fd), buf, u32(count), &read, unsafe { nil }) {
			return -1, bf_win_error()
		}
		return int(read), 0
	}

	pub fn bf_write(fd int, buf &u8, count int) (int, int) {
		if count <= 0 {
			return 0, 0
		}
		mut written := u32(0)
		if !C.WriteFile(bf_handle_of_fd(fd), buf, u32(count), &written, unsafe { nil }) {
			return -1, bf_win_error()
		}
		return int(written), 0
	}

	pub fn bf_close(fd int) int {
		if fd <= 2 {
			return 0
		}
		if C.CloseHandle(voidptr(fd)) == 0 {
			return bf_win_error()
		}
		return 0
	}

	pub fn bf_lseek(fd int, offset i64, whence i64) (i64, int) {
		method := match whence {
			0 { v_bare_file_begin }
			2 { v_bare_file_end }
			else { v_bare_file_current }
		}
		mut new_pos := i64(0)
		if C.SetFilePointerEx(bf_handle_of_fd(fd), offset, &new_pos, method) == 0 {
			return i64(-1), bf_win_error()
		}
		return new_pos, 0
	}

	pub fn bf_getcwd(buf &u8, size int) (int, int) {
		if size <= 0 {
			return -1, 22
		}
		wide_size := u32(size)
		wide := &u16(__malloc(wide_size * u32(sizeof(u16))))
		if wide == unsafe { nil } {
			return -1, 12
		}
		defer {
			__free(wide)
		}
		n := C.GetCurrentDirectoryW(wide_size, wide)
		if n == 0 {
			return -1, bf_win_error()
		}
		text := string_from_wide2(wide, int(n))
		defer {
			text.free()
		}
		copied := if text.len < size { text.len } else { size - 1 }
		unsafe {
			vmemcpy(buf, text.str, copied)
			buf[copied] = 0
		}
		return copied, 0
	}

	pub fn bf_chdir(path string) int {
		wide := path.to_wide()
		defer {
			unsafe { free(wide) }
		}
		if C.SetCurrentDirectoryW(wide) == 0 {
			return bf_win_error()
		}
		return 0
	}

	pub fn bf_mkdir(path string, mode u64) int {
		wide := path.to_wide()
		defer {
			unsafe { free(wide) }
		}
		if C.CreateDirectoryW(wide, unsafe { nil }) == 0 {
			return bf_win_error()
		}
		return 0
	}

	pub fn bf_unlink(path string) int {
		wide := path.to_wide()
		defer {
			unsafe { free(wide) }
		}
		if !C.DeleteFileW(wide) {
			return bf_win_error()
		}
		return 0
	}

	pub fn bf_rmdir(path string) int {
		wide := path.to_wide()
		defer {
			unsafe { free(wide) }
		}
		if !C.RemoveDirectoryW(wide) {
			return bf_win_error()
		}
		return 0
	}

	pub fn bf_rename(src string, dst string) int {
		wide_src := src.to_wide()
		defer {
			unsafe { free(wide_src) }
		}
		wide_dst := dst.to_wide()
		defer {
			unsafe { free(wide_dst) }
		}
		if C.MoveFileExW(wide_src, wide_dst, v_bare_movefile_replace_existing) == 0 {
			return bf_win_error()
		}
		return 0
	}

	pub fn bf_readlink(path string, buf &u8, size int) (int, int) {
		// Reparse points are not resolved by the M1 runtime.
		return -1, 1
	}

	pub fn bf_fchmodat(path string, mode u64) int {
		return 0
	}

	pub fn bf_truncate(path string, len u64) int {
		fd, e := bf_openat(path.str, u64(2), u64(0)) // read-write
		if e != 0 {
			return e
		}
		defer {
			bf_close(fd)
		}
		mut new_pos := i64(0)
		if C.SetFilePointerEx(voidptr(fd), i64(len), &new_pos, v_bare_file_begin) == 0 {
			return bf_win_error()
		}
		if C.SetEndOfFile(voidptr(fd)) == 0 {
			return bf_win_error()
		}
		return 0
	}

	pub fn bf_nanosleep(ms i64) int {
		if ms > 0 {
			C.Sleep(u32(if ms > 0xffffffff { 0xffffffff } else { ms }))
		}
		return 0
	}

	pub fn bf_getpid() int {
		return int(C.GetCurrentProcessId())
	}

	pub fn bf_gettid() u64 {
		return u64(C.GetCurrentThreadId())
	}

	pub fn bf_getppid() int {
		return 0
	}

	// Process creation is not part of the M1 runtime: fork/exec/wait report
	// failure with the normalized errno cell set.
	pub fn bf_fork() int {
		bf_last_errno_cell = 38 // ENOSYS
		return -1
	}

	pub fn bf_wait4(pid int, status &int, options int, rusage voidptr) int {
		bf_last_errno_cell = 38
		return -1
	}

	pub fn bf_execve(path &char, argv voidptr, envp voidptr) int {
		bf_last_errno_cell = 38
		return -1
	}

	// VWinFileInformation matches BY_HANDLE_FILE_INFORMATION.
	struct VWinFileInformation {
		file_attributes    u32
		creation_time_low  u32
		creation_time_high u32
		access_time_low    u32
		access_time_high   u32
		write_time_low     u32
		write_time_high    u32
		volume_serial      u32
		file_size_high     u32
		file_size_low      u32
		number_of_links    u32
		file_index_high    u32
		file_index_low     u32
	}

	const v_bare_file_attribute_directory = u32(0x10)
	const v_bare_file_flag_backup_semantics = u32(0x02000000)
	const v_bare_file_flag_open_reparse_point = u32(0x00200000)
	// FILETIME counts 100ns units since 1601-01-01; Unix seconds since 1970.
	const v_bare_windows_to_unix_epoch = i64(11644473600)

	fn bf_filetime_to_unix(low u32, high u32) i64 {
		ticks := (i64(high) << 32) | i64(low)
		return ticks / 10_000_000 - v_bare_windows_to_unix_epoch
	}

	pub fn bf_stat(path string, follow bool) (FSysStat, int) {
		wide := path.to_wide()
		defer {
			unsafe { free(wide) }
		}
		open_flags := v_bare_file_attribute_normal |
			v_bare_file_flag_backup_semantics |
			if follow { u32(0) } else { v_bare_file_flag_open_reparse_point }
		handle := C.CreateFileW(wide, 0, v_bare_file_share_read | v_bare_file_share_write |
			v_bare_file_share_delete, unsafe { nil }, v_bare_open_existing, open_flags, unsafe { nil })
		if handle == v_bare_invalid_handle_value || handle == unsafe { nil } {
			return FSysStat{}, bf_win_error()
		}
		defer {
			C.CloseHandle(handle)
		}
		mut info := VWinFileInformation{}
		if C.GetFileInformationByHandle(handle, &info) == 0 {
			return FSysStat{}, bf_win_error()
		}
		mode := if info.file_attributes & v_bare_file_attribute_directory != 0 {
			u32(0o40000) // S_IFDIR
		} else {
			u32(0o100000) // S_IFREG
		}
		return FSysStat{
			dev:   info.volume_serial
			ino:   (u64(info.file_index_high) << 32) | info.file_index_low
			nlink: info.number_of_links
			mode:  mode | 0o644
			size:  (u64(info.file_size_high) << 32) | info.file_size_low
			atime: bf_filetime_to_unix(info.access_time_low, info.access_time_high)
			mtime: bf_filetime_to_unix(info.write_time_low, info.write_time_high)
			ctime: bf_filetime_to_unix(info.creation_time_low, info.creation_time_high)
		}, 0
	}

	pub fn bf_readdir(fd int) ([]string, int) {
		// Directory enumeration is not part of the M1 runtime.
		return []string{}, 1
	}

	pub fn bf_ioctl(fd int, request u64, arg voidptr) int {
		return 0
	}

	pub fn bf_environ() map[string]string {
		mut res := map[string]string{}
		block := v_bare_windows_environment_block()
		if block == unsafe { nil } {
			return res
		}
		mut i := 0
		for unsafe { block[i] } != u16(0) {
			start := i
			mut eq := -1
			for unsafe { block[i] } != u16(0) {
				if eq < 0 && unsafe { block[i] } == u16(61) { // '='
					eq = i
				}
				i++
			}
			if eq > start {
				key := string_from_wide2(unsafe { block + start }, eq - start)
				val := string_from_wide2(unsafe { block + eq + 1 }, i - eq - 1)
				res[key] = val
			}
			i++
		}
		return res
	}

	pub fn bf_getenv(key string) (string, bool) {
		block := v_bare_windows_environment_block()
		if block == unsafe { nil } {
			return '', false
		}
		wide_key := key.to_wide()
		defer {
			unsafe { free(wide_key) }
		}
		mut i := 0
		for unsafe { block[i] } != u16(0) {
			mut k := 0
			for unsafe { wide_key[k] } != u16(0) && unsafe { block[i + k] } == unsafe { wide_key[k] } {
				k++
			}
			if unsafe { wide_key[k] } == u16(0) && unsafe { block[i + k] } == u16(61) {
				mut end := i + k + 1
				for unsafe { block[end] } != u16(0) {
					end++
				}
				return string_from_wide2(unsafe { block + i + k + 1 }, end - (i + k + 1)), true
			}
			for unsafe { block[i] } != u16(0) {
				i++
			}
			i++
		}
		return '', false
	}

	pub fn bf_executable() string {
		mut buf := [4096]u16{}
		n := C.GetModuleFileNameW(unsafe { nil }, &buf[0], u32(buf.len))
		if n == 0 {
			return ''
		}
		return string_from_wide2(&buf[0], int(n))
	}
}

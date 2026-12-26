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
			18 { 2 } // ERROR_NO_MORE_FILES
			32 { 16 } // ERROR_SHARING_VIOLATION
			80, 183 { 17 } // ERROR_FILE_EXISTS, ERROR_ALREADY_EXISTS
			87 { 22 } // ERROR_INVALID_PARAMETER
			123 { 2 } // ERROR_INVALID_NAME
			145 { 39 } // ERROR_DIR_NOT_EMPTY
			206 { 36 } // ERROR_FILENAME_EXCED_RANGE
			267 { 20 } // ERROR_DIRECTORY
			4390 { 22 } // ERROR_NOT_A_REPARSE_POINT
			else { 5 } // EIO for anything unmapped
		}
	}

	// bf_win_error_code normalizes a Win32 error code and records it as the
	// last bf error.
	fn bf_win_error_code(code u32) int {
		e := bf_norm_win32(code)
		bf_last_errno_cell = e
		return e
	}

	// bf_win_error records GetLastError() normalized for the bf surface.
	fn bf_win_error() int {
		return bf_win_error_code(C.GetLastError())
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
			if flags & u64(2) != 0 {
				access |= v_bare_generic_read // a+ also allows reads after seek
			}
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
		share := v_bare_file_share_read | v_bare_file_share_write | v_bare_file_share_delete
		readonly := flags & u64(0x0100) != 0 && mode & u64(0o200) == 0
		// A creation mode only applies to a new file. Try CREATE_NEW first
		// so reopening an existing file cannot change its attributes.
		initial := if readonly { v_bare_create_new } else { disposition }
		attributes := if readonly {
			v_bare_file_attribute_readonly
		} else {
			v_bare_file_attribute_normal
		}
		mut handle := C.CreateFileW(wide, access, share, unsafe { nil }, initial, attributes,
			unsafe { nil })
		if readonly && handle == v_bare_invalid_handle_value && disposition != v_bare_create_new {
			code := C.GetLastError()
			if code != 80 && code != 183 {
				return -1, bf_win_error_code(code)
			}
			existing := if disposition == v_bare_create_always {
				v_bare_truncate_existing
			} else {
				v_bare_open_existing
			}
			handle = C.CreateFileW(wide, access, share, unsafe { nil }, existing,
				v_bare_file_attribute_normal, unsafe { nil })
		}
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
			code := C.GetLastError()
			if code == 109 { // ERROR_BROKEN_PIPE means the writer has closed.
				return 0, 0
			}
			return -1, bf_win_error_code(code)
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

	// bf_pipe creates an anonymous pipe. Win32 handles are pointer sized, so
	// they are returned through V int slots instead of the i32 slots of the
	// POSIX bf surface. CreatePipe handles are not inheritable.
	pub fn bf_pipe(fds &int) int {
		mut read_handle := voidptr(0)
		mut write_handle := voidptr(0)
		if !C.CreatePipe(&read_handle, &write_handle, unsafe { nil }, 0) {
			return bf_win_error()
		}
		unsafe {
			fds[0] = int(read_handle)
			fds[1] = int(write_handle)
		}
		return 0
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
		mut new_pos := C.LARGE_INTEGER{}
		if C.SetFilePointerEx(bf_handle_of_fd(fd), C.LARGE_INTEGER{ QuadPart: offset },
			&new_pos, method) == 0 {
			return i64(-1), bf_win_error()
		}
		return new_pos.QuadPart, 0
	}

	pub fn bf_getcwd(buf &u8, size int) (int, int) {
		if size <= 0 {
			return -1, 22
		}
		wide_size := u32(if size > 32768 { 32768 } else { size })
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
		// When the UTF-16 buffer is too small, n is the required capacity,
		// including the terminator. There is no path to convert in that case.
		if n >= wide_size {
			bf_set_last_errno(34)
			return -1, 34 // ERANGE
		}
		text := string_from_wide2(wide, int(n))
		defer {
			text.free()
		}
		// The UTF-8 result can require more bytes than UTF-16 code units.
		if text.len >= size {
			bf_set_last_errno(34)
			return -1, 34
		}
		unsafe {
			vmemcpy(buf, text.str, text.len)
			buf[text.len] = 0
		}
		return text.len, 0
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

	// bf_readlink copies the target of the reparse point at `path` into `buf`,
	// truncated to `size` bytes like readlink(2), and returns its length. Windows
	// stores links as reparse points, so the link itself is opened (never
	// followed) and FSCTL_GET_REPARSE_POINT returns the stored target: the
	// printed name when present (what the link was created with), else the NT
	// substitute name with its \??\ or \\?\ prefix stripped.
	pub fn bf_readlink(path string, buf &u8, size int) (int, int) {
		if size <= 0 {
			return -1, 22 // EINVAL
		}
		wide := path.to_wide()
		defer {
			unsafe { free(wide) }
		}
		handle := C.CreateFileW(wide, v_bare_generic_read, v_bare_file_share_read |
			v_bare_file_share_write | v_bare_file_share_delete, unsafe { nil },
			v_bare_open_existing, v_bare_file_flag_backup_semantics |
				v_bare_file_flag_open_reparse_point, unsafe { nil })
		if handle == v_bare_invalid_handle_value || handle == unsafe { nil } {
			return -1, bf_win_error()
		}
		defer {
			C.CloseHandle(handle)
		}
		mut data := [v_bare_max_reparse_data]u8{}
		mut returned := C.DWORD(0)
		if !C.DeviceIoControl(handle, v_bare_fsctl_get_reparse_point, unsafe { nil },
			u32(0), &data[0], u32(data.len), &returned, unsafe { nil }) {
			return -1, bf_win_error()
		}
		if int(returned) < int(sizeof(VWinReparseHeader)) {
			return -1, 22
		}
		header := unsafe { &VWinReparseHeader(&data[0]) }
		mut path_buffer_offset := 0
		if header.tag == v_bare_io_reparse_tag_symlink {
			path_buffer_offset = int(sizeof(VWinReparseHeader))
		} else if header.tag == v_bare_io_reparse_tag_mount_point {
			// A mount point union has no Flags field.
			path_buffer_offset = int(sizeof(VWinReparseHeader)) - 4
		} else {
			// Not a link, or a reparse point readlink cannot describe.
			return -1, 22
		}
		mut name_offset := int(header.print_offset)
		mut name_length := int(header.print_length)
		if name_length == 0 {
			name_offset = int(header.substitute_offset)
			name_length = int(header.substitute_length)
		}
		if name_length <= 0 || name_offset % 2 != 0 || name_length % 2 != 0
			|| path_buffer_offset + name_offset + name_length > int(returned) {
			return -1, 22
		}
		raw := string_from_wide2(unsafe { &u16(&data[path_buffer_offset + name_offset]) },
			name_length / 2)
		mut target := raw
		if raw.starts_with('\\??\\') || raw.starts_with('\\\\?\\') {
			target = raw[4..]
			unsafe { raw.free() }
		}
		n := if target.len < size { target.len } else { size }
		unsafe {
			vmemcpy(buf, target.str, n)
			target.free()
		}
		return n, 0
	}

	// bf_fchmodat maps the POSIX mode onto the one permission bit Windows files
	// carry: owner-write clears FILE_ATTRIBUTE_READONLY, anything else sets it,
	// as the CRT's _chmod does.
	pub fn bf_fchmodat(path string, mode u64) int {
		wide := path.to_wide()
		defer {
			unsafe { free(wide) }
		}
		attributes := C.GetFileAttributesW(wide)
		if attributes == v_bare_invalid_file_attributes {
			return bf_win_error()
		}
		mut new_attributes := attributes
		if mode & u64(0o200) != 0 {
			new_attributes &= ~v_bare_file_attribute_readonly
		} else {
			new_attributes |= v_bare_file_attribute_readonly
		}
		if new_attributes == attributes {
			return 0
		}
		if C.SetFileAttributesW(wide, new_attributes) == 0 {
			return bf_win_error()
		}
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
		mut new_pos := C.LARGE_INTEGER{}
		if C.SetFilePointerEx(voidptr(fd), C.LARGE_INTEGER{ QuadPart: i64(len) }, &new_pos,
			v_bare_file_begin) == 0 {
			return bf_win_error()
		}
		if C.SetEndOfFile(voidptr(fd)) == 0 {
			return bf_win_error()
		}
		return 0
	}

	pub fn bf_nanosleep(ms i64) int {
		// Sleep(INFINITE) never returns. Split long finite waits into chunks.
		mut remaining := ms
		for remaining > 0 {
			chunk := if remaining > 0xfffffffe { i64(0xfffffffe) } else { remaining }
			C.Sleep(u32(chunk))
			remaining -= chunk
		}
		return 0
	}

	// bf_realtime_now reads the UTC wall clock: GetSystemTime fills a UTC
	// SYSTEMTIME, and SystemTimeToFileTime turns it into 100ns ticks since 1601.
	pub fn bf_realtime_now() (i64, i64, int) {
		mut st := VWinSystemTime{}
		C.GetSystemTime(&st)
		mut ft := VWinFileTime{}
		if C.SystemTimeToFileTime(&st, &ft) == 0 {
			return 0, 0, bf_win_error()
		}
		ticks := (i64(ft.high) << 32) | i64(ft.low)
		return ticks / 10_000_000 - v_bare_windows_to_unix_epoch, (ticks % 10_000_000) * 100, 0
	}

	// bf_monotonic_now returns nanoseconds from the performance counter, whose
	// frequency is fixed for the process lifetime; the origin is unspecified.
	pub fn bf_monotonic_now() (u64, int) {
		mut counter := u64(0)
		mut frequency := u64(0)
		if C.QueryPerformanceCounter(&counter) == 0 {
			return 0, bf_win_error()
		}
		if C.QueryPerformanceFrequency(&frequency) == 0 || frequency == 0 {
			return 0, bf_win_error()
		}
		// Split before scaling so a long uptime cannot overflow the product.
		return (counter / frequency) * 1_000_000_000 +
			(counter % frequency) * 1_000_000_000 / frequency, 0
	}

	// bf_sleep_ns sleeps for a nonnegative relative duration, rounding up to
	// the millisecond resolution of Sleep.
	pub fn bf_sleep_ns(duration i64) int {
		if duration < 0 {
			return 22 // EINVAL
		}
		if duration == 0 {
			return 0
		}
		return bf_nanosleep((duration - 1) / 1_000_000 + 1)
	}

	pub fn bf_getpid() int {
		return int(C.GetCurrentProcessId())
	}

	// bf_getppid returns the parent process id from a Toolhelp32 process
	// snapshot, or 0 when the snapshot or the entry cannot be read.
	pub fn bf_getppid() int {
		pid := C.GetCurrentProcessId()
		snapshot := C.CreateToolhelp32Snapshot(v_bare_th32cs_snap_process, pid)
		if snapshot == v_bare_invalid_handle_value || snapshot == unsafe { nil } {
			return 0
		}
		defer {
			C.CloseHandle(snapshot)
		}
		mut entry := VWinProcessEntry32{
			entry_size: u32(sizeof(VWinProcessEntry32))
		}
		if C.Process32FirstW(snapshot, &entry) == 0 {
			return 0
		}
		for {
			if entry.process_id == pid {
				return int(entry.parent_process_id)
			}
			entry.entry_size = u32(sizeof(VWinProcessEntry32))
			if C.Process32NextW(snapshot, &entry) == 0 {
				return 0
			}
		}
	}

	pub fn bf_gettid() u64 {
		return u64(C.GetCurrentThreadId())
	}

	// CreateProcessW cannot provide these POSIX calls: fork duplicates the
	// running image (Windows has no equivalent), execve replaces that image in
	// place (a new process would lose the inherited pipes and the exec-error
	// channel os.Process relies on), and wait4 reaps POSIX pids and wait status.
	// They keep the ENOSYS contract.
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

	// VWinSystemTime matches SYSTEMTIME (UTC in GetSystemTime), and
	// VWinFileTime matches FILETIME's two 32-bit halves.
	struct VWinSystemTime {
		year         u16
		month        u16
		day_of_week  u16
		day          u16
		hour         u16
		minute       u16
		second       u16
		milliseconds u16
	}

	struct VWinFileTime {
		low  u32
		high u32
	}

	const v_bare_file_attribute_directory = u32(0x10)
	const v_bare_file_attribute_readonly = u32(0x01)
	const v_bare_file_flag_backup_semantics = u32(0x02000000)
	const v_bare_file_flag_open_reparse_point = u32(0x00200000)
	const v_bare_invalid_file_attributes = u32(0xFFFFFFFF)
	const v_bare_error_file_not_found = u32(2)
	const v_bare_error_no_more_files = u32(18)
	// FSCTL_GET_REPARSE_POINT = CTL_CODE(FILE_DEVICE_FILE_SYSTEM, 42,
	// METHOD_BUFFERED, FILE_ANY_ACCESS).
	const v_bare_fsctl_get_reparse_point = u32(0x000900A8)
	const v_bare_io_reparse_tag_mount_point = u32(0xA0000003)
	const v_bare_io_reparse_tag_symlink = u32(0xA000000C)
	// MAXIMUM_REPARSE_DATA_BUFFER_SIZE is the documented output bound.
	const v_bare_max_reparse_data = int(16384)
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
		permissions := if info.file_attributes & v_bare_file_attribute_readonly != 0 {
			u32(0o444)
		} else {
			u32(0o644)
		}
		return FSysStat{
			dev:   info.volume_serial
			ino:   (u64(info.file_index_high) << 32) | info.file_index_low
			nlink: info.number_of_links
			mode:  mode | permissions
			size:  (u64(info.file_size_high) << 32) | info.file_size_low
			atime: bf_filetime_to_unix(info.access_time_low, info.access_time_high)
			mtime: bf_filetime_to_unix(info.write_time_low, info.write_time_high)
			ctime: bf_filetime_to_unix(info.creation_time_low, info.creation_time_high)
		}, 0
	}

	// VWinFindData matches WIN32_FIND_DATAW; file_name is the MAX_PATH wide
	// name at offset 44.
	struct VWinFindData {
		file_attributes     u32
		creation_time_low   u32
		creation_time_high  u32
		access_time_low     u32
		access_time_high    u32
		write_time_low      u32
		write_time_high     u32
		file_size_high      u32
		file_size_low       u32
		reserved0           u32
		reserved1           u32
		file_name           [260]u16
		alternate_file_name [14]u16
	}

	// VWinReparseHeader matches the fixed head of REPARSE_DATA_BUFFER: the tag,
	// the data length, then the union's namelist fields (the symlink union adds
	// flags before its path buffer, the mount point union does not).
	struct VWinReparseHeader {
		tag               u32
		data_length       u16
		reserved          u16
		substitute_offset u16
		substitute_length u16
		print_offset      u16
		print_length      u16
		flags             u32
	}

	// bf_readdir lists the directory behind `fd` with FindFirstFileW on the
	// handle's final path, returning names without `.` and `..`, in the order
	// the filesystem reports them. An empty directory is an empty list, not an
	// error.
	pub fn bf_readdir(fd int) ([]string, int) {
		entries := []string{cap: 50}
		mut wide_path := []u16{len: 260}
		mut n := C.GetFinalPathNameByHandleW(bf_handle_of_fd(fd), &wide_path[0],
			u32(wide_path.len), 0)
		if n == 0 {
			return entries, bf_win_error()
		}
		if n >= wide_path.len {
			wide_path = []u16{len: int(n) + 1}
			n = C.GetFinalPathNameByHandleW(bf_handle_of_fd(fd), &wide_path[0],
				u32(wide_path.len), 0)
			if n == 0 || n >= wide_path.len {
				return entries, bf_win_error()
			}
		}
		mut pattern_len := int(n)
		mut pattern := []u16{len: pattern_len + 3}
		unsafe { vmemcpy(&pattern[0], &wide_path[0], pattern_len * int(sizeof(u16))) }
		if pattern[pattern_len - 1] != u16(0x5c) { // '\\'
			pattern[pattern_len] = u16(0x5c)
			pattern_len++
		}
		pattern[pattern_len] = u16(0x2a) // '*'
		pattern[pattern_len + 1] = u16(0)
		mut data := VWinFindData{}
		find := C.FindFirstFileW(&pattern[0], &data)
		if find == v_bare_invalid_handle_value {
			code := C.GetLastError()
			if code == v_bare_error_file_not_found || code == v_bare_error_no_more_files {
				return entries, 0
			}
			return entries, bf_win_error_code(code)
		}
		defer {
			C.FindClose(find)
		}
		for {
			mut name_len := 0
			for data.file_name[name_len] != u16(0) {
				name_len++
			}
			name := string_from_wide2(&data.file_name[0], name_len)
			if name != '.' && name != '..' {
				entries << name
			}
			if C.FindNextFileW(find, &data) == 0 {
				code := C.GetLastError()
				if code != v_bare_error_no_more_files {
					return entries, bf_win_error_code(code)
				}
				break
			}
		}
		return entries, 0
	}

	// bf_ioctl answers FIONREAD (the only request os has a freestanding caller
	// for, in os.fd_is_pending): bytes available on a pipe through
	// PeekNamedPipe, or the distance to end of file on a disk file. Other
	// requests report ENOTTY, as an unsupported ioctl does on POSIX.
	pub fn bf_ioctl(fd int, request u64, arg voidptr) int {
		if request != u64(0x541B) && request != u64(0x4004667f) { // Linux, BSD FIONREAD
			return 25 // ENOTTY
		}
		if arg == unsafe { nil } {
			return 14 // EFAULT
		}
		handle := bf_handle_of_fd(fd)
		mut avail := u32(0)
		if C.PeekNamedPipe(handle, unsafe { nil }, u32(0), unsafe { nil }, &avail, unsafe { nil }) {
			unsafe {
				*&int(arg) = int(avail)
			}
			return 0
		}
		mut file_size := i64(0)
		if C.GetFileSizeEx(handle, &file_size) {
			mut pos := C.LARGE_INTEGER{}
			if C.SetFilePointerEx(handle, C.LARGE_INTEGER{ QuadPart: i64(0) }, &pos,
				v_bare_file_current) {
				remaining := file_size - pos.QuadPart
				unsafe {
					*&int(arg) = if remaining < 0 { 0 } else { int(remaining) }
				}
				return 0
			}
		}
		return bf_win_error()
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

	// GetEnvironmentVariableW applies the platform's case-insensitive lookup.
	pub fn bf_getenv(key string) (string, bool) {
		wide_key := key.to_wide()
		defer {
			unsafe { free(wide_key) }
		}
		mut capacity := u32(128)
		for {
			wide := &u16(__malloc(uint(capacity) * sizeof(u16)))
			if wide == unsafe { nil } {
				return '', false
			}
			// An empty value also returns zero. Clear any stale error first.
			C.SetLastError(0)
			n := C.GetEnvironmentVariableW(wide_key, wide, capacity)
			if n == 0 {
				found := C.GetLastError() == 0
				__free(wide)
				return '', found
			}
			if n < capacity {
				value := string_from_wide2(wide, int(n))
				__free(wide)
				return value, true
			}
			__free(wide)
			// The returned size includes the terminator when the buffer is
			// too small. Retry even if the value grew between reads.
			if n <= capacity || n > 32768 {
				return '', false
			}
			capacity = n
		}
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

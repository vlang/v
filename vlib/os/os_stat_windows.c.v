module os

#include <sys/stat.h>

const windows_file_attribute_reparse_point = u32(0x00000400)
const windows_io_reparse_tag_symlink = u32(0xa000000c)
const windows_filetime_ticks_per_second = u64(10_000_000)
const windows_filetime_unix_epoch_seconds = i64(11_644_473_600)

// Windows BY_HANDLE_FILE_INFORMATION layout: thirteen 32-bit words.
struct WindowsFileInformation {
mut:
	file_attributes u32
	creation_time   Filetime
	access_time     Filetime
	write_time      Filetime
	volume_serial   u32
	file_size_high  u32
	file_size_low   u32
	number_of_links u32
	file_index_high u32
	file_index_low  u32
}

fn C.GetFileInformationByHandle(handle voidptr, information voidptr) i32

fn C._fstat64(fd int, buffer voidptr) int

// stat returns metadata for the given file/folder.
// It will return a POSIX error message, if it can not do so.
// Pre-1970 timestamps are read from the target's Win32 file information.
// Trailing directory separators are supported with both legacy and current CRTs.
// C._wstat64() can be used on 32- and 64-bit Windows per
// https://learn.microsoft.com/en-us/cpp/c-runtime-library/reference/stat-functions?view=msvc-170
pub fn stat(path string) !Stat {
	$if freestanding {
		stx, e := bf_stat(path, true)
		if e != 0 {
			return error_with_code(posix_get_error_msg(e), e)
		}
		return fsys_stat_from_norm(stx)
	} $else {
		mut s := C.__stat64{}
		w_path := path.to_wide()
		defer {
			unsafe { free(w_path) }
		}
		unsafe {
			res := C._wstat64(w_path, &s)
			if res != 0 {
				original_error := error_posix()
				path_end := windows_stat_path_end(path)
				if original_error.code() != int(C.ENOENT) || path_end == path.len {
					return original_error
				}
				// Legacy msvcrt rejects a trailing separator even on a directory.
				// Retry without it, but keep the original error for files and missing paths.
				trimmed_path := path[..path_end].to_wide()
				retry_res := C._wstat64(trimmed_path, &s)
				free(trimmed_path)
				if retry_res != 0 || u32(s.st_mode) & u32(s_ifdir) == 0 {
					return original_error
				}
			}
			mut st := stat_from_c_stat64(&s)
			// The CRT clamps timestamps before its local epoch to -1. Legacy CRTs
			// also report a reparse point's own timestamps, which can be positive.
			// Legacy CRT directory timestamps can remain stale after removing a child.
			// Read the target's current timestamps from a handle, as for reparse points.
			mut needs_file_information := st.atime < 0 || st.mtime < 0 || st.ctime < 0
				|| st.mode & u32(s_ifmt) == u32(s_ifdir)
			if !needs_file_information {
				attributes := C.GetFileAttributesW(w_path)
				needs_file_information = attributes != u32(C.INVALID_FILE_ATTRIBUTES)
					&& attributes & windows_file_attribute_reparse_point != 0
			}
			// Query a handle to the target; directory entries describe the link itself.
			if needs_file_information {
				if information := windows_stat_file_information(path) {
					st.atime = windows_filetime_to_unix_seconds(information.access_time)
					st.mtime = windows_filetime_to_unix_seconds(information.write_time)
					st.ctime = windows_filetime_to_unix_seconds(information.creation_time)
				}
			}
			return st
		}
	}
}

// stat_from_c_stat64 converts a C __stat64 result into the platform agnostic Stat.
fn stat_from_c_stat64(s &C.__stat64) Stat {
	return Stat{
		dev:   s.st_dev
		inode: s.st_ino
		nlink: s.st_nlink
		mode:  s.st_mode
		uid:   s.st_uid
		gid:   s.st_gid
		rdev:  s.st_rdev
		size:  s.st_size
		atime: s.st_atime
		mtime: s.st_mtime
		ctime: s.st_ctime
	}
}

// file_stat_fd returns the Stat of the open descriptor `fd` (fstat).
fn file_stat_fd(fd int) !Stat {
	mut s := C.__stat64{}
	if C._fstat64(fd, &s) != 0 {
		return error_posix()
	}
	st := stat_from_c_stat64(&s)
	// The CRT clamps pre-1970 timestamps, so read them, and the link count,
	// from the descriptor's handle when it has one (a pipe has not).
	handle := voidptr(C._get_osfhandle(fd))
	if handle != invalid_handle_value {
		mut information := WindowsFileInformation{}
		if C.GetFileInformationByHandle(handle, voidptr(&information)) != 0 {
			return Stat{
				...st
				atime: windows_filetime_to_unix_seconds(information.access_time)
				mtime: windows_filetime_to_unix_seconds(information.write_time)
				ctime: windows_filetime_to_unix_seconds(information.creation_time)
				nlink: information.number_of_links
			}
		}
	}
	return st
}

fn windows_stat_file_information(path string) ?WindowsFileInformation {
	normalized_path := path.replace('/', '\\')
	path_end := windows_stat_path_end(normalized_path)
	w_path := normalized_path[..path_end].to_wide()
	defer {
		// to_wide allocates the UTF-16 buffer passed to CreateFileW.
		unsafe { free(w_path) }
	}
	share_mode := C.FILE_SHARE_READ | C.FILE_SHARE_WRITE | C.FILE_SHARE_DELETE
	// Zero access requests metadata only; omitting OPEN_REPARSE_POINT follows links.
	handle := C.CreateFileW(w_path, 0, share_mode, 0, C.OPEN_EXISTING,
		C.FILE_FLAG_BACKUP_SEMANTICS, 0)
	if handle == invalid_handle_value {
		return none
	}
	defer {
		C.CloseHandle(handle)
	}
	mut information := WindowsFileInformation{}
	if C.GetFileInformationByHandle(handle, voidptr(&information)) == 0 {
		return none
	}
	return information
}

fn windows_stat_path_end(path string) int {
	root_len := win_root_len(path)
	mut path_end := path.len
	for path_end > root_len + 1 && is_slash(path[path_end - 1]) {
		path_end--
	}
	return path_end
}

// lstat reports the hard link count for regular files and can also report a dangling symlink.
// Like stat(), it follows symbolic links when the target exists.
@[inline]
pub fn lstat(path string) !Stat {
	st := stat(path) or {
		if !windows_should_try_dangling_symlink_stat(err.code()) {
			return err
		}
		if link_stat := windows_dangling_symlink_stat(path) {
			return link_stat
		}
		return err
	}
	// The Windows CRT reports one link even when a file has multiple names.
	if st.get_filetype() == .regular {
		if info := windows_stat_file_information(path) {
			return Stat{
				...st
				nlink: info.number_of_links
			}
		}
	}
	return st
}

fn windows_should_try_dangling_symlink_stat(error_code int) bool {
	return error_code == C.ENOENT
}

fn windows_dangling_symlink_stat(path string) ?Stat {
	normalized_path := path.replace('/', '\\')
	wildcard_start := if normalized_path.starts_with('\\\\?\\') { 4 } else { 0 }
	if normalized_path[wildcard_start..].contains_any('*?') {
		return none
	}
	w_path := normalized_path.to_wide()
	defer {
		// `to_wide` allocates this buffer outside V's managed memory.
		unsafe { free(voidptr(w_path)) }
	}

	mut find_data := Win32finddata{}
	find_handle := C.FindFirstFileW(w_path, voidptr(&find_data))
	if find_handle == invalid_handle_value {
		return none
	}
	defer {
		C.FindClose(find_handle)
	}
	if find_data.dw_file_attributes & windows_file_attribute_reparse_point == 0
		|| find_data.dw_file_attributes & u32(C.FILE_ATTRIBUTE_DIRECTORY) != 0
		|| find_data.dw_reserved0 != windows_io_reparse_tag_symlink {
		return none
	}
	return windows_stat_from_find_data(normalized_path, find_data)
}

fn windows_stat_from_find_data(path string, find_data Win32finddata) Stat {
	mut mode := u32(s_ifreg) | u32(s_irusr)
	if find_data.dw_file_attributes & u32(C.FILE_ATTRIBUTE_READONLY) == 0 {
		mode |= u32(s_iwusr)
	}
	match file_ext(path).to_lower() {
		'.exe', '.com', '.bat', '.cmd' { mode |= u32(s_ixusr) }
		else {}
	}
	return Stat{
		nlink: 1
		mode:  mode
		size:  (u64(find_data.n_file_size_high) << 32) | u64(find_data.n_file_size_low)
		atime: windows_filetime_to_unix_seconds(find_data.ft_last_access_time)
		mtime: windows_filetime_to_unix_seconds(find_data.ft_last_write_time)
		ctime: windows_filetime_to_unix_seconds(find_data.ft_creation_time)
	}
}

fn windows_filetime_to_unix_seconds(filetime Filetime) i64 {
	ticks := (u64(filetime.dw_high_date_time) << 32) | u64(filetime.dw_low_date_time)
	if ticks == 0 {
		return 0
	}
	return i64(ticks / windows_filetime_ticks_per_second) - windows_filetime_unix_epoch_seconds
}

// get_filetype returns the FileType from the Stat struct.
pub fn (st Stat) get_filetype() FileType {
	match st.mode & u32(s_ifmt) {
		u32(s_ifdir) {
			return .directory
		}
		else {
			return .regular
		}
	}
}

// get_mode returns the file type and permissions (readable, writable, executable) in owner/group/others format.
// Note: they will all be the same for Windows.
pub fn (st Stat) get_mode() FileMode {
	return FileMode{
		typ:    st.get_filetype()
		owner:  FilePermission{
			read:    (st.mode & u32(s_irusr)) != 0
			write:   (st.mode & u32(s_iwusr)) != 0
			execute: (st.mode & u32(s_ixusr)) != 0
		}
		group:  FilePermission{
			read:    (st.mode & u32(s_irusr)) != 0
			write:   (st.mode & u32(s_iwusr)) != 0
			execute: (st.mode & u32(s_ixusr)) != 0
		}
		others: FilePermission{
			read:    (st.mode & u32(s_irusr)) != 0
			write:   (st.mode & u32(s_iwusr)) != 0
			execute: (st.mode & u32(s_ixusr)) != 0
		}
	}
}

// is_dir returns a `bool` indicating whether the given `path` is a directory.
pub fn is_dir(path string) bool {
	w_path := path.replace('/', '\\').to_wide()
	defer {
		// to_wide allocates the UTF-16 buffer passed to GetFileAttributesW.
		unsafe { free(w_path) }
	}
	mut attr := C.GetFileAttributesW(w_path)
	if attr == u32(C.INVALID_FILE_ATTRIBUTES) && windows_needs_extended_path(path) {
		// Retry through the extended-length form, which plain Win32 calls
		// cannot resolve past MAX_PATH when long paths are disabled in the OS.
		wext := windows_extended_path(path).to_wide()
		defer {
			unsafe { free(wext) }
		}
		attr = C.GetFileAttributesW(wext)
	}
	if attr == u32(C.INVALID_FILE_ATTRIBUTES) {
		return false
	}
	if int(attr) & C.FILE_ATTRIBUTE_DIRECTORY != 0 {
		return true
	}
	return false
}

// is_link returns a boolean indicating whether `path` is a link.
// Warning: `is_link()` is known to cause a TOCTOU vulnerability when used incorrectly
// (for more information: https://github.com/vlang/v/blob/master/vlib/os/README.md).
pub fn is_link(path string) bool {
	w_path := path.replace('/', '\\').to_wide()
	defer {
		// to_wide allocates the UTF-16 buffer passed to GetFileAttributesW.
		unsafe { free(w_path) }
	}
	mut attr := C.GetFileAttributesW(w_path)
	if attr == u32(C.INVALID_FILE_ATTRIBUTES) && windows_needs_extended_path(path) {
		// Retry through the extended-length form, see `is_dir` above.
		wext := windows_extended_path(path).to_wide()
		defer {
			unsafe { free(wext) }
		}
		attr = C.GetFileAttributesW(wext)
	}
	return int(attr) != int(C.INVALID_FILE_ATTRIBUTES) && (attr & 0x400) != 0
}

// kind_of_existing_path identifies whether path is a file, directory, or link.
fn kind_of_existing_path(path string) PathKind {
	mut res := PathKind{}
	w_path := path.to_wide()
	defer {
		// to_wide allocates the UTF-16 buffer passed to GetFileAttributesW.
		unsafe { free(w_path) }
	}
	attr := C.GetFileAttributesW(w_path)
	if attr != u32(C.INVALID_FILE_ATTRIBUTES) {
		if (int(attr) & C.FILE_ATTRIBUTE_NORMAL) != 0 {
			res.is_file = true
		}
		if (int(attr) & C.FILE_ATTRIBUTE_DIRECTORY) != 0 {
			res.is_dir = true
		}
		if (int(attr) & 0x400) != 0 {
			res.is_link = true
		}
	}
	return res
}

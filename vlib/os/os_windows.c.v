module os

import strings
import encoding.utf8.validate

#flag windows -l advapi32
#include <process.h>
#include <winerror.h>

// path_separator is the platform specific separator string, used between the folders and filenames in a path. It is '/' on POSIX, and '\\' on Windows.
pub const path_separator = '\\'

// path_delimiter is the platform specific delimiter string, used between the paths in environment variables like PATH. It is ':' on POSIX, and ';' on Windows.
pub const path_delimiter = ';'

// path_devnull is a platform-specific file path of the null device.
// It is '/dev/null' on POSIX, and r'\\.\nul' on Windows.
pub const path_devnull = r'\\.\nul'

// See https://docs.microsoft.com/en-us/windows/win32/api/winbase/nf-winbase-createsymboliclinkw
fn C.CreateSymbolicLinkW(&u16, &u16, u32) i32

// See https://docs.microsoft.com/en-us/windows/win32/api/winbase/nf-winbase-createhardlinkw
fn C.CreateHardLinkW(&u16, &u16, &C.SECURITY_ATTRIBUTES) i32

// See https://learn.microsoft.com/en-us/windows/win32/api/winbase/nf-winbase-movefileexw
// The V name is private, so a program may declare `C.MoveFileExW` with its own signature.
@[c: 'MoveFileExW']
fn C.v_os_move_file_ex_w(&u16, &u16, u32) i32

// MOVEFILE_REPLACE_EXISTING lets `MoveFileExW` replace a file that already has the new name.
const movefile_replace_existing = u32(1)

// See https://learn.microsoft.com/en-us/windows/win32/api/winbase/nf-winbase-getshortpathnamew
fn C.GetShortPathNameW(&u16, &u16, u32) u32

fn C.AddVectoredExceptionHandler(u32, voidptr) voidptr

fn C._getpid() i32

// The pinned TCC import library does not export SetFileInformationByHandle.
// Use the real SDK calling convention when invoking the resolved address.
#define v_os_set_file_info(address, handle, info_class, buffer, size) (((BOOL (WINAPI *)(HANDLE, int, LPVOID, DWORD))(address))((handle), (info_class), (buffer), (size)))

fn C.v_os_set_file_info(address voidptr, handle voidptr, info_class int, buffer voidptr, size u32) i32

// os.rmdir opens a directory the way RemoveDirectoryW does, through ntdll, whose functions are
// looked up at run time too, so that no compiler needs an import library for them.
#define v_os_nt_to_relative_name(address, dos_name, nt_name, relative) (((LONG (NTAPI *)(PCWSTR, PVOID, PVOID, PVOID))(address))((dos_name), (nt_name), NULL, (relative)))
#define v_os_nt_release_relative_name(address, relative) (((VOID (NTAPI *)(PVOID))(address))((relative)))
#define v_os_nt_free_name(address, nt_name) (((VOID (NTAPI *)(PVOID))(address))((nt_name)))
#define v_os_nt_create_file(address, handle, access, attributes, io, share, disposition, options) (((LONG (NTAPI *)(PHANDLE, ACCESS_MASK, PVOID, PVOID, PVOID, ULONG, ULONG, ULONG, ULONG, PVOID, ULONG))(address))((handle), (access), (attributes), (io), NULL, 0, (share), (disposition), (options), NULL, 0))

fn C.v_os_nt_to_relative_name(address voidptr, dos_name &u16, nt_name voidptr, relative voidptr) i32
fn C.v_os_nt_release_relative_name(address voidptr, relative voidptr)
fn C.v_os_nt_free_name(address voidptr, nt_name voidptr)
fn C.v_os_nt_create_file(address voidptr, handle voidptr, access u32, attributes voidptr, io voidptr, share u32, disposition u32, options u32) i32

// RemoveNtCalls holds the ntdll functions os.rmdir opens a directory with.
struct RemoveNtCalls {
	to_relative_name voidptr // RtlDosPathNameToRelativeNtPathName_U_WithStatus
	release_relative voidptr // RtlReleaseRelativeName
	free_name        voidptr // RtlFreeUnicodeString
	create_file      voidptr // NtCreateFile
}

fn remove_nt_calls() RemoveNtCalls {
	ntdll := C.GetModuleHandleA(c'ntdll.dll')
	if ntdll == 0 {
		return RemoveNtCalls{}
	}
	return RemoveNtCalls{
		to_relative_name: C.GetProcAddress(ntdll, c'RtlDosPathNameToRelativeNtPathName_U_WithStatus')
		release_relative: C.GetProcAddress(ntdll, c'RtlReleaseRelativeName')
		free_name:        C.GetProcAddress(ntdll, c'RtlFreeUnicodeString')
		create_file:      C.GetProcAddress(ntdll, c'NtCreateFile')
	}
}

fn (n RemoveNtCalls) found() bool {
	return n.to_relative_name != unsafe { nil } && n.release_relative != unsafe { nil }
		&& n.free_name != unsafe { nil } && n.create_file != unsafe { nil }
}

// RemoveNtName is UNICODE_STRING, RemoveRelativeName RTL_RELATIVE_NAME_U, RemoveObjectAttributes
// OBJECT_ATTRIBUTES and RemoveIoStatus IO_STATUS_BLOCK.
struct RemoveNtName {
	length         u16
	maximum_length u16
	buffer         voidptr
}

struct RemoveRelativeName {
	name                 RemoveNtName
	containing_directory voidptr
	cur_dir_ref          voidptr
}

struct RemoveObjectAttributes {
mut:
	length                      u32
	root_directory              voidptr
	object_name                 voidptr
	attributes                  u32
	security_descriptor         voidptr
	security_quality_of_service voidptr
}

struct RemoveIoStatus {
	status      voidptr
	information uint
}

// SYNCHRONIZE, OBJ_CASE_INSENSITIVE and FILE_OPEN; the open options are FILE_DIRECTORY_FILE,
// FILE_SYNCHRONOUS_IO_NONALERT, FILE_OPEN_FOR_BACKUP_INTENT and FILE_OPEN_REPARSE_POINT.
const remove_access_synchronize = u32(0x00100000)
const remove_name_case_insensitive = u32(0x40)
const remove_disposition_open = u32(1)
const remove_open_options = u32(0x1 | 0x20 | 0x4000 | 0x200000)

// remove_open_directory opens the directory, or the directory link, at `wpath` itself, asking
// `access`, as RemoveDirectoryW opens it: the same conversion of the path, a relative path
// opened through the handle of the current directory, and the same open options, so that
// anything that is not a directory (a file, a pipe, a device) is refused by the open itself and
// never opened. It returns the handle, or nil when the conversion or the open is refused.
fn remove_open_directory(nt RemoveNtCalls, wpath &u16, access u32) voidptr {
	mut name := RemoveNtName{}
	mut relative := RemoveRelativeName{}
	if C.v_os_nt_to_relative_name(nt.to_relative_name, wpath, voidptr(&name), voidptr(&relative)) < 0 {
		return unsafe { nil }
	}
	defer {
		C.v_os_nt_release_relative_name(nt.release_relative, voidptr(&relative))
		C.v_os_nt_free_name(nt.free_name, voidptr(&name))
	}
	mut attributes := RemoveObjectAttributes{
		length:      u32(sizeof(RemoveObjectAttributes))
		object_name: voidptr(&name)
		attributes:  remove_name_case_insensitive
	}
	// The conversion gives a name relative to the current directory's handle when the path is
	// relative to it; RemoveDirectoryW then opens that name from that handle.
	if relative.name.length != 0 {
		attributes.root_directory = relative.containing_directory
		attributes.object_name = voidptr(&relative.name)
	}
	mut io := RemoveIoStatus{}
	mut handle := unsafe { nil }
	status := C.v_os_nt_create_file(nt.create_file, voidptr(&handle), access | remove_access_synchronize,
		voidptr(&attributes), voidptr(&io), walk_share_all, remove_disposition_open, remove_open_options)
	if status < 0 {
		return unsafe { nil }
	}
	return handle
}

// remove_directory_by_name removes the directory at `path` with RemoveDirectoryW, as os.rmdir did
// before it opened the directory itself, and returns its error.
fn remove_directory_by_name(path string, wpath &u16) ! {
	if !C.RemoveDirectoryW(wpath) {
		code := int(C.GetLastError())
		return error_win32(msg: 'Failed to remove "${path}"', code: code)
	}
}

fn set_file_info_address() voidptr {
	kernel32 := C.GetModuleHandleA(c'kernel32.dll')
	if kernel32 == 0 {
		return unsafe { nil }
	}
	return C.GetProcAddress(kernel32, c'SetFileInformationByHandle')
}

// RemoveBasicInfo is FILE_BASIC_INFO. A time of 0 leaves that time as it is.
struct RemoveBasicInfo {
mut:
	creation_time    i64
	last_access_time i64
	last_write_time  i64
	change_time      i64
	attributes       u32
}

// DELETE, FILE_READ_ATTRIBUTES and FILE_WRITE_ATTRIBUTES: the rights a removal asks for.
const remove_access_delete = u32(0x00010000)
const remove_access_read_attributes = u32(0x80)
const remove_access_write_attributes = u32(0x100)
// FileBasicInfo sets the attributes, FileDispositionInfo marks the object for deletion.
const remove_info_basic = 0
const remove_info_disposition = 4
// FileDispositionInfoEx, and its flags DELETE, POSIX_SEMANTICS and IGNORE_READONLY_ATTRIBUTE.
const remove_info_disposition_ex = 21
const remove_flag_delete = u32(0x1)
const remove_flag_posix_semantics = u32(0x2)
const remove_flag_ignore_read_only = u32(0x10)
// ERROR_INVALID_PARAMETER, ERROR_NOT_SUPPORTED and ERROR_INVALID_FUNCTION: FileDispositionInfoEx
// is not available. The same three make Rust's std fall back to FileDispositionInfo.
const remove_errors_unsupported = [u32(87), 50, 1]
// ERROR_DIRECTORY ("The directory name is invalid").
const remove_error_not_directory = 267

// remove_directory_windows removes the directory, or the directory link, at `path`.
// It opens the object as RemoveDirectoryW does, the link itself when `path` is a link, so that
// anything that is not a directory (a file, a pipe, a device) is refused by the open and never
// opened, and it changes the directory only through that handle. It marks the directory for a
// POSIX-style deletion that ignores the read-only flag, so no attribute changes. Where that kind
// of deletion is not available, a read-only directory has that flag alone cleared before it is
// marked for deletion, and the attributes are put back if marking fails.
// When the path cannot be converted or the open is refused, for any reason, the path is handed to
// RemoveDirectoryW, so the error, and the directory removed if any, are what it gives.
// The removal completes when the handle is closed, on return.
fn remove_directory_windows(path string, wpath &u16) ! {
	set_info := set_file_info_address()
	nt := remove_nt_calls()
	if set_info == unsafe { nil } || !nt.found() {
		// Windows before Vista: remove by name, without touching the attributes.
		return remove_directory_by_name(path, wpath)
	}
	handle := remove_open_directory(nt, wpath, remove_access_delete | remove_access_read_attributes | remove_access_write_attributes)
	if handle == unsafe { nil } {
		// RemoveDirectoryW refuses the same paths for the same reasons and gives its own code; it
		// asks fewer rights, so a directory whose attributes may not be written, and that is not
		// read-only, is removed by it, as os.rmdir always did.
		return remove_directory_by_name(path, wpath)
	}
	defer {
		C.CloseHandle(handle)
	}
	// BY_HANDLE_FILE_INFORMATION starts with the attributes.
	info := [13]u32{}
	if C.GetFileInformationByHandle(handle, voidptr(&info[0])) == 0 {
		code := int(C.GetLastError())
		return error_win32(msg: 'Failed to remove "${path}"', code: code)
	}
	attrs := info[0]
	// The open already refuses anything else; this keeps a file from being marked for deletion
	// should that ever change.
	if attrs & u32(C.FILE_ATTRIBUTE_DIRECTORY) == 0 {
		return error_win32(msg: 'Failed to remove "${path}"', code: remove_error_not_directory)
	}
	// FILE_DISPOSITION_INFO_EX is one ULONG of flags. A POSIX-style delete takes the name out of
	// its parent at once, even while another handle holds the directory open, as RemoveDirectoryW
	// does; ignoring the read-only flag leaves the attributes as they are.
	mut flags := remove_flag_delete | remove_flag_posix_semantics | remove_flag_ignore_read_only
	// `-d v_os_force_disposition_fallback` asks for a class Windows does not have, which it refuses
	// with ERROR_INVALID_PARAMETER: the tests use it to run the fallback below on NTFS.
	ex_class := $if v_os_force_disposition_fallback ? { 9999 } $else { remove_info_disposition_ex }
	// `-d v_os_force_disposition_code=N` skips that call and takes N as its error, so that the
	// tests can give it the codes no local file system returns.
	forced_code := u32($d('v_os_force_disposition_code', 0))
	mut ex_code := forced_code
	if forced_code == 0 {
		if C.v_os_set_file_info(set_info, handle, ex_class, voidptr(&flags), 4) != 0 {
			return
		}
		ex_code = C.GetLastError()
	}
	if ex_code !in remove_errors_unsupported {
		return error_win32(msg: 'Failed to remove "${path}"', code: int(ex_code))
	}
	// FileDispositionInfoEx is refused as unsupported here: mark it the older way.
	mut basic := RemoveBasicInfo{
		attributes: attrs
	}
	mut changed := false
	if attrs & u32(C.FILE_ATTRIBUTE_READONLY) != 0 {
		basic.attributes = attrs & ~u32(C.FILE_ATTRIBUTE_READONLY)
		if C.v_os_set_file_info(set_info, handle, remove_info_basic, voidptr(&basic), u32(sizeof(basic))) == 0 {
			code := int(C.GetLastError())
			return error_win32(msg: 'Failed to remove "${path}"', code: code)
		}
		changed = true
	}
	// FILE_DISPOSITION_INFO is one BOOLEAN: true marks the object for deletion.
	mark := u8(1)
	if C.v_os_set_file_info(set_info, handle, remove_info_disposition, voidptr(&mark), 1) == 0 {
		// Read the error before any other API call can overwrite it.
		code := int(C.GetLastError())
		if changed {
			basic.attributes = attrs
			C.v_os_set_file_info(set_info, handle, remove_info_basic, voidptr(&basic), u32(sizeof(basic)))
		}
		return error_win32(msg: 'Failed to remove "${path}"', code: code)
	}
}

// See https://learn.microsoft.com/en-us/windows/win32/api/fileapi/nf-fileapi-deletefilew
fn C.DeleteFileW(&u16) bool

// windows_max_path is the legacy Windows path limit, in UTF-16 code units. The
// CRT file APIs (`_wremove`, `_wopen`, ...) refuse longer paths, and so do the
// Win32 file APIs, unless the path uses the extended-length (`\\?\`) form or
// long paths are enabled in the OS.
const windows_max_path = 260

// win32_reserved_device_component reports whether a path component is a
// reserved Win32 device name, with or without an extension (`NUL`, `nul`,
// `NUL.txt`, `COM1`). Ordinary Win32 paths resolve these names to devices in
// every directory, while the extended prefix disables that parsing and can
// address a literal file created under that name through extended APIs.
fn win32_reserved_device_component(part string) bool {
	if part.len == 0 {
		return false
	}
	dot := part.index('.') or { -1 }
	mut name := if dot >= 0 { part[..dot] } else { part }
	// ISO/IEC 8859-1 superscript digits count as COM/LPT device digits.
	name = name.to_upper().replace('¹', '1').replace('²', '2').replace('³', '3')
	if name == 'CON' || name == 'PRN' || name == 'AUX' || name == 'NUL' {
		return true
	}
	if name.len != 4 || !(name.starts_with('COM') || name.starts_with('LPT')) {
		return false
	}
	digit := name[3..4]
	return digit >= '1' && digit <= '9'
}

// win32_path_normalization_changes_target reports whether ordinary Win32 path
// resolution would name a different target than the extended-length (`\\?\`)
// form. The prefix disables Win32 parsing, so using it for such a path can
// address a different file: a component ending in a dot or space (`report.`)
// denotes `report` after normalization, `.` and `..` are resolved, repeated
// separators collapse, and reserved device names (`NUL`, `NUL.txt`, `COM1`)
// denote devices. The prefixed form keeps those spellings literal. Callers
// decline the retry when this is true, preserving the original error instead
// of risking a wrong-target deletion.
fn win32_path_normalization_changes_target(path string) bool {
	parts := path.replace('/', '\\').split('\\')
	mut start := 0
	if path.starts_with('\\\\') {
		// Skip the empty components produced by the UNC lead-in `\\`.
		start = 2
	}
	for i in start .. parts.len {
		part := parts[i]
		if part == '.' || part == '..' {
			return true
		}
		if part.ends_with('.') || part.ends_with(' ') {
			return true
		}
		if win32_reserved_device_component(part) {
			return true
		}
		if part == '' && i + 1 < parts.len {
			// Win32 collapses repeated separators.
			return true
		}
	}
	return false
}

// windows_extended_path returns `path` in the Win32 extended-length (`\\?\`) form, which
// is not held to MAX_PATH. Through it the items below are reached whose names end in a
// dot or a space and, on a local drive, those with the name of a device, such as `NUL`;
// a share may refuse these. Not every path is given that form, and one that is not comes
// back as it was, so check for the prefix before relying on it. It is only available on
// Windows.
pub fn windows_extended_path(path string) string {
	if win32_path_normalization_changes_target(path) {
		return path
	}
	normalized := path.replace('/', '\\')
	if normalized.starts_with('\\\\?\\') || normalized.starts_with('\\\\.\\') {
		return normalized
	}
	if normalized.starts_with('\\\\') {
		return '\\\\?\\UNC\\' + normalized[2..]
	}
	if is_drive_rooted(normalized) {
		return '\\\\?\\' + normalized
	}
	return path
}

// windows_needs_extended_path reports whether `path` is long enough that the
// plain Windows file APIs may refuse it for reaching past MAX_PATH, while the
// extended-length form may still resolve it with the same target. Callers use
// it to retry an already failed operation with `windows_extended_path`, so
// paths that work keep their exact behavior, errors and messages. Paths whose
// meaning depends on Win32 normalization are excluded: the prefixed form would
// address a different file.
fn windows_needs_extended_path(path string) bool {
	if win32_path_normalization_changes_target(path) {
		return false
	}
	if path.starts_with('\\\\?\\') || path.starts_with('\\\\.\\') {
		return false
	}
	if !(is_drive_rooted(path) || is_unc_path(path)) {
		return false
	}
	return windows_utf16_len(path) >= windows_max_path
}

// rm_windows_extended retries the deletion of the file or directory link at
// `path` through its Win32 extended-length form, which the CRT `_wremove`
// used by `os.rm` cannot resolve past MAX_PATH when long paths are disabled
// in the OS. Like `os.rm` it clears the read-only attribute first, and
// restores it when the deletion fails. It returns whether the retry removed
// the file or link.
fn rm_windows_extended(path string) bool {
	ext := windows_extended_path(path)
	if ext == path {
		return false
	}
	wext := ext.to_wide()
	defer {
		unsafe { free(wext) }
	}
	attrs := C.GetFileAttributesW(wext)
	is_dir_link := attrs != u32(C.INVALID_FILE_ATTRIBUTES)
		&& attrs & u32(C.FILE_ATTRIBUTE_DIRECTORY) != 0
		&& attrs & u32(C.FILE_ATTRIBUTE_REPARSE_POINT) != 0
	mut changed := false
	// The attributes of a link are its own, so clearing them never touches
	// the target; mirror the read-only handling in `os.rm`.
	if attrs != u32(C.INVALID_FILE_ATTRIBUTES)
		&& (attrs & u32(C.FILE_ATTRIBUTE_DIRECTORY) == 0 || is_dir_link)
		&& attrs & u32(C.FILE_ATTRIBUTE_READONLY) != 0 {
		without_read_only := attrs & ~u32(C.FILE_ATTRIBUTE_READONLY)
		new_attrs := if without_read_only == 0 {
			u32(C.FILE_ATTRIBUTE_NORMAL)
		} else {
			without_read_only
		}
		changed = C.SetFileAttributesW(wext, new_attrs)
	}
	if is_dir_link {
		// DeleteFileW refuses directory reparse points, even dangling ones;
		// RemoveDirectoryW deletes only the link itself.
		if !C.RemoveDirectoryW(wext) {
			if changed {
				C.SetFileAttributesW(wext, attrs)
			}
			return false
		}
		return true
	}
	if !C.DeleteFileW(wext) {
		if changed {
			C.SetFileAttributesW(wext, attrs)
		}
		return false
	}
	return true
}

// executable_suffixes are the extensions tried for a command name without one,
// in the order of the default `PATHEXT` (`.COM;.EXE;.BAT;.CMD`), which is what
// cmd.exe uses when two programs differ only by extension.
const executable_suffixes = ['.com', '.exe', '.bat', '.cmd', '']

// Windows CRT file type and permission bits, also exposed for parity with Unix.
const s_ifmt = 0xF000 // type of file
const s_ifsock = 0xC000 // socket
const s_ifdir = 0x4000 // directory
const s_ifreg = 0x8000 // regular file
const s_ifblk = 0x6000 // block device
const s_ifchr = 0x2000 // character device
const s_ififo = 0x1000 // FIFO
const s_iflnk = 0xa000 // link
const s_isuid = 0o4000 // SUID
const s_isgid = 0o2000 // SGID
const s_isvtx = 0o1000 // Sticky
const s_irusr = 0o0400 // Read by owner
const s_iwusr = 0o0200 // Write by owner
const s_ixusr = 0o0100 // Execute by owner
const s_irgrp = 0o0040 // Read by group
const s_iwgrp = 0o0020 // Write by group
const s_ixgrp = 0o0010 // Execute by group
const s_iroth = 0o0004 // Read by others
const s_iwoth = 0o0002 // Write by others
const s_ixoth = 0o0001

// Ref - https://docs.microsoft.com/en-us/windows/desktop/winprog/windows-data-types
// A handle to an object.
pub type HANDLE = voidptr
pub type HMODULE = voidptr

// win: FILETIME
// https://docs.microsoft.com/en-us/windows/win32/api/minwinbase/ns-minwinbase-filetime
struct Filetime {
	dw_low_date_time  u32
	dw_high_date_time u32
}

// win: WIN32_FIND_DATA
// https://docs.microsoft.com/en-us/windows/win32/api/minwinbase/ns-minwinbase-win32_find_dataw
struct Win32finddata {
mut:
	dw_file_attributes    u32
	ft_creation_time      Filetime
	ft_last_access_time   Filetime
	ft_last_write_time    Filetime
	n_file_size_high      u32
	n_file_size_low       u32
	dw_reserved0          u32
	dw_reserved1          u32
	c_file_name           [260]u16 // max_path_len = 260
	c_alternate_file_name [14]u16  // 14
	dw_file_type          u32
	dw_creator_type       u32
	w_finder_flags        u16
}

struct ProcessInformation {
mut:
	h_process     voidptr
	h_thread      voidptr
	dw_process_id u32
	dw_thread_id  u32
}

struct StartupInfo {
mut:
	cb                 u32
	lp_reserved        &u16 = unsafe { nil }
	lp_desktop         &u16 = unsafe { nil }
	lp_title           &u16 = unsafe { nil }
	dw_x               u32
	dw_y               u32
	dw_x_size          u32
	dw_y_size          u32
	dw_x_count_chars   u32
	dw_y_count_chars   u32
	dw_fill_attributes u32
	dw_flags           u32
	w_show_window      u16
	cb_reserved2       u16
	lp_reserved2       &u8 = unsafe { nil }
	h_std_input        voidptr
	h_std_output       voidptr
	h_std_error        voidptr
}

struct SecurityAttributes {
mut:
	n_length               u32
	lp_security_descriptor voidptr
	b_inherit_handle       bool
}

@[inline]
fn wide_ptr_to_string(wstr &u16) string {
	return unsafe { string_from_wide(wstr) }
}

fn looks_like_utf16le_captured_output(raw string) bool {
	if raw.len < 2 || raw.len % 2 != 0 {
		return false
	}
	if raw[0] == 0xff && raw[1] == 0xfe {
		return true
	}
	sample_len := if raw.len > 128 { 128 } else { raw.len }
	mut checked_pairs := 0
	mut zero_high_bytes := 0
	for i := 1; i < sample_len; i += 2 {
		checked_pairs++
		if raw[i] == 0 {
			zero_high_bytes++
		}
	}
	return checked_pairs > 0 && zero_high_bytes * 4 >= checked_pairs * 3
}

fn looks_like_utf16be_captured_output(raw string) bool {
	if raw.len < 2 || raw.len % 2 != 0 {
		return false
	}
	if raw[0] == 0xfe && raw[1] == 0xff {
		return true
	}
	sample_len := if raw.len > 128 { 128 } else { raw.len }
	mut checked_pairs := 0
	mut zero_low_bytes := 0
	for i := 0; i < sample_len; i += 2 {
		checked_pairs++
		if raw[i] == 0 {
			zero_low_bytes++
		}
	}
	return checked_pairs > 0 && zero_low_bytes * 4 >= checked_pairs * 3
}

@[manualfree]
fn utf16_captured_output_to_string(raw string, little_endian bool) string {
	mut start := 0
	if little_endian && raw[0] == 0xff && raw[1] == 0xfe {
		start = 2
	} else if !little_endian && raw[0] == 0xfe && raw[1] == 0xff {
		start = 2
	}
	pairs := (raw.len - start) / 2
	mut wide := []u16{len: pairs + 1, init: u16(0)}
	for idx := 0; idx < pairs; idx++ {
		offset := start + idx * 2
		b0 := u16(raw[offset])
		b1 := u16(raw[offset + 1])
		wide[idx] = if little_endian { b0 | (b1 << 8) } else { (b0 << 8) | b1 }
	}
	res := unsafe { string_from_wide2(wide.data, pairs) }
	unsafe { wide.free() }
	return res
}

// Text-mode output can insert a CR before each LF byte in UTF-16LE.
// Recover only when the entire stream then consists of non-NUL ASCII pairs.
fn translated_utf16le_output(raw string) bool {
	mut i := if raw.starts_with('\xff\xfe') { 2 } else { 0 }
	mut translated := false
	for i < raw.len {
		if raw[i] == `\r` && i + 1 < raw.len && raw[i + 1] == `\n` {
			translated = true
			i++
		}
		if i + 1 >= raw.len || raw[i] == 0 || raw[i] >= 128 || raw[i + 1] != 0 {
			return false
		}
		i += 2
	}
	return translated
}

// win_read_handle_to_end reads everything that remains to be read from `handle`, the read end of
// a pipe, and returns the bytes as they came. It asks for `process_output_read_size` bytes at a
// time, and stops when a read fails or returns nothing, which is what a pipe does once every
// write end is closed.
fn win_read_handle_to_end(handle &u32) string {
	buf := process_output_block()
	mut all := strings.new_builder(1024)
	for {
		mut bytes_read := u32(0)
		// ReadFile fills at most process_output_read_size bytes of the buffer and reports how
		// many it wrote.
		ok := unsafe { C.ReadFile(handle, buf, u32(process_output_read_size), voidptr(&bytes_read), 0) }
		if !ok || bytes_read == 0 {
			break
		}
		// Only the first bytes_read bytes of the buffer hold data of this read.
		unsafe { all.write_ptr(buf, int(bytes_read)) }
	}
	text := all.str()
	// `text` is a copy; the builder and the buffer are not used after this.
	unsafe {
		all.free()
		C.free(buf)
	}
	return text
}

@[manualfree]
fn decode_windows_captured_output(raw string) string {
	if raw.len == 0 {
		return ''
	}
	if raw.contains('\r\n\x00') && translated_utf16le_output(raw) {
		clean := raw.replace('\r\n', '\n')
		result := utf16_captured_output_to_string(clean, true)
		unsafe { clean.free() }
		return result
	}
	if looks_like_utf16le_captured_output(raw) {
		return utf16_captured_output_to_string(raw, true)
	}
	if looks_like_utf16be_captured_output(raw) {
		return utf16_captured_output_to_string(raw, false)
	}
	if validate.utf8_string(raw) {
		// NUL delimiters are valid in UTF-8, including output containing CRLF.
		return raw
	}
	mut wide := raw.to_wide(from_ansi: true)
	if isnil(wide) {
		return raw
	}
	res := unsafe { string_from_wide(wide) }
	unsafe { free(wide) }
	return res
}

fn C.SetFileTime(voidptr, voidptr, voidptr, voidptr) i32

fn native_glob_pattern(pattern string, mut matches []string) ! {
	$if debug {
		// FindFirstFile() and FindNextFile() both have a globbing function.
		// Unfortunately this is not as pronounced as under Unix, but should provide some functionality
		eprintln('os.glob() does not have all the features on Windows as it has on Unix operating systems')
	}
	normalized_pattern := pattern.replace('\\', '/')
	mut match_base := dir(normalized_pattern).replace('\\', '/')
	if match_base == '.' {
		match_base = ''
	} else if match_base != '/' && !match_base.ends_with('/') {
		match_base += '/'
	}
	mut find_file_data := Win32finddata{}
	wpattern := pattern.replace('/', '\\').to_wide()
	// to_wide allocates a buffer that nothing else holds, so it is freed here.
	defer { unsafe { free(wpattern) } }
	h_find_files := C.FindFirstFile(wpattern, voidptr(&find_file_data))

	defer {
		C.FindClose(h_find_files)
	}

	if h_find_files == invalid_handle_value {
		// GetLastError has to be read before anything else, including building
		// this message. Concatenating allocates, and an allocation is enough to
		// reset the thread's last-error value, so the code reported could be 0 --
		// "The operation completed successfully" for a call that just failed.
		// windows_execute_command_line below already reads it into error_num first.
		error_num := int(C.GetLastError())
		return error('os.glob(): Could not get a file handle: ' + get_error_msg(error_num))
	}

	// save first finding
	fname := wide_ptr_to_string(&find_file_data.c_file_name[0])
	if fname !in ['.', '..'] {
		mut fp := fname.replace('\\', '/')
		if match_base != '' {
			fp = '${match_base}${fp}'
		}
		if find_file_data.dw_file_attributes & u32(C.FILE_ATTRIBUTE_DIRECTORY) > 0 {
			fp += '/'
		}
		matches << fp
	}

	// check and save next findings
	for i := 0; C.FindNextFile(h_find_files, voidptr(&find_file_data)) > 0; i++ {
		filename := wide_ptr_to_string(&find_file_data.c_file_name[0])
		if filename in ['.', '..'] {
			continue
		}
		mut fpath := filename.replace('\\', '/')
		if match_base != '' {
			fpath = '${match_base}${fpath}'
		}
		if find_file_data.dw_file_attributes & u32(C.FILE_ATTRIBUTE_DIRECTORY) > 0 {
			fpath += '/'
		}
		matches << fpath
	}
}

// short_path returns the Windows DOS 8.3 short path when it is available.
// If the path does not exist, or if short names are unavailable, it returns the original path.
pub fn short_path(path string) string {
	if path == '' {
		return ''
	}
	normalized := path.replace('/', '\\')
	mut short_buf := [max_path_buffer_size]u16{}
	mut wpath := normalized.to_wide()
	defer {
		unsafe { free(voidptr(wpath)) }
	}
	short_len := C.GetShortPathNameW(wpath, &short_buf[0], max_path_buffer_size)
	if short_len > 0 && short_len < u32(max_path_buffer_size) {
		return unsafe { string_from_wide2(&short_buf[0], int(short_len)) }
	}
	parent := dir(normalized)
	if parent == '' || parent == '.' || parent == normalized || !is_dir(parent) {
		return path
	}
	short_parent := short_path(parent)
	if short_parent == parent {
		return path
	}
	return join_path_single(short_parent, file_name(normalized))
}

// utime changes the access and modification times of the file or directory at path.
// Times are Unix timestamps in seconds. Failures preserve the Win32 error code.
pub fn utime(path string, actime i64, modtime i64) ! {
	access_time := windows_filetime_from_unix_seconds(actime)!
	write_time := windows_filetime_from_unix_seconds(modtime)!
	wide_path := path.to_wide()
	defer {
		// to_wide allocates the UTF-16 buffer used by CreateFileW.
		unsafe { free(wide_path) }
	}
	share_mode := C.FILE_SHARE_READ | C.FILE_SHARE_WRITE | C.FILE_SHARE_DELETE
	handle := C.CreateFileW(wide_path, C.FILE_WRITE_ATTRIBUTES, share_mode, 0,
		C.OPEN_EXISTING, C.FILE_FLAG_BACKUP_SEMANTICS, 0)
	if handle == voidptr(-1) {
		code := int(C.GetLastError())
		return error_with_code(get_error_msg(code), code)
	}
	defer {
		C.CloseHandle(handle)
	}
	if C.SetFileTime(handle, 0, voidptr(&access_time), voidptr(&write_time)) == 0 {
		code := int(C.GetLastError())
		return error_with_code(get_error_msg(code), code)
	}
}

fn windows_filetime_from_unix_seconds(seconds i64) !Filetime {
	// Windows absolute system times use positive signed 64-bit tick counts.
	max_seconds := i64(u64(0x7fff_ffff_ffff_ffff) / windows_filetime_ticks_per_second) -
		windows_filetime_unix_epoch_seconds
	// A zero FILETIME means "leave unchanged" to SetFileTime, not the 1601 epoch.
	if seconds <= -windows_filetime_unix_epoch_seconds || seconds > max_seconds {
		code := int(C.ERROR_INVALID_PARAMETER)
		return error_with_code(get_error_msg(code), code)
	}
	ticks := u64(seconds + windows_filetime_unix_epoch_seconds) * windows_filetime_ticks_per_second
	return Filetime{
		dw_low_date_time:  u32(ticks)
		dw_high_date_time: u32(ticks >> 32)
	}
}

// ls returns the names of the files and directories in path.
// The entries come in the order the operating system reports them, which os.ls does not sort.
// That order differs between platforms and filesystems, so call `.sort()` on the result when
// a stable order is needed.
pub fn ls(path string) ![]string {
	if path == '' {
		return error('ls() expects a folder, not an empty string')
	}
	$if freestanding {
		// The bare runtime owns directory enumeration: kernel32 only, with
		// POSIX-normalized errors.
		return fsys_ls(path)
	}
	mut find_file_data := Win32finddata{}
	mut dir_files := []string{}
	// We can also check if the handle is valid. but using is_dir instead
	// h_find_dir := C.FindFirstFile(path.str, &find_file_data)
	// if (invalid_handle_value == h_find_dir) {
	// return dir_files
	// }
	// C.FindClose(h_find_dir)
	if !is_dir(path) {
		// match POSIX, where opendir() on an existing file fails with ENOTDIR
		code := if exists(path) { error_code_notdir } else { error_code_noent }
		return error_with_code('ls() couldnt open dir "${path}": directory does not exist',
			code)
	}
	// we need to add files to path eg. c:\windows\*.dll or :\windows\*
	mut path_files := '${path}\\*'
	// NOTE:TODO: once we have a way to convert utf16 wide character to utf8
	// we should use FindFirstFileW and FindNextFileW
	w_path_files := path_files.to_wide()
	mut extended_pattern := unsafe { &u16(nil) }
	defer {
		// FindFirstFile borrows both buffers. Preserve GetLastError until the failure check.
		unsafe { free(w_path_files) }
		if !isnil(extended_pattern) {
			unsafe { free(extended_pattern) }
		}
	}
	mut h_find_files := C.FindFirstFile(w_path_files, voidptr(&find_file_data))
	// Measure the actual search pattern: `path` plus `\*` can reach past
	// MAX_PATH while `path` alone stays below it (258/259-unit dirs).
	if h_find_files == invalid_handle_value && windows_needs_extended_path(path_files) {
		// Retry through the extended-length form, which plain Win32 calls
		// cannot resolve past MAX_PATH when long paths are disabled in the OS.
		path_files = windows_extended_path(path) + '\\*'
		extended_pattern = path_files.to_wide()
		h_find_files = C.FindFirstFile(extended_pattern, voidptr(&find_file_data))
	}
	// Handle cases where files cannot be opened. for example:"System Volume Information"
	if h_find_files == invalid_handle_value {
		error_num := int(C.GetLastError())
		return error_with_code('ls(): Could not get a file handle: ' + get_error_msg(error_num),
			error_num)
	}
	first_filename := wide_ptr_to_string(&find_file_data.c_file_name[0])
	if first_filename != '.' && first_filename != '..' {
		dir_files << first_filename
	}
	for C.FindNextFile(h_find_files, voidptr(&find_file_data)) > 0 {
		filename := wide_ptr_to_string(&find_file_data.c_file_name[0])
		if filename != '.' && filename != '..' {
			dir_files << filename.clone()
		}
	}
	C.FindClose(h_find_files)
	return dir_files
}

// The pinned TCC import library does not export GetFileInformationByHandleEx.
// Use the real SDK calling convention when invoking the resolved address.
#define v_os_walk_file_info(address, handle, info_class, buffer, size) (((BOOL (WINAPI *)(HANDLE, int, LPVOID, DWORD))(address))((handle), (info_class), (buffer), (size)))

fn C.v_os_walk_file_info(address voidptr, handle voidptr, info_class int, buffer voidptr, size u32) i32

fn walk_file_info_address() voidptr {
	kernel32 := C.GetModuleHandleA(c'kernel32.dll')
	if kernel32 == 0 {
		return unsafe { nil }
	}
	return C.GetProcAddress(kernel32, c'GetFileInformationByHandleEx')
}

// FILE_LIST_DIRECTORY: the right to list a directory.
const walk_access_list = u32(1)
// FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE: nobody is kept from using, renaming
// or removing the directory while it is open here.
const walk_share_all = u32(7)
// FILE_FLAG_BACKUP_SEMANTICS is what opens a directory. FILE_FLAG_OPEN_REPARSE_POINT opens a
// link itself, where it would otherwise open what the link leads to.
const walk_open_flags = u32(0x02000000 | 0x00200000)
// FileIdBothDirectoryRestartInfo starts a listing, FileIdBothDirectoryInfo continues it.
const walk_info_first = 11
const walk_info_next = 10
// FileAttributeTagInfo asks an open handle for its attributes alone.
const walk_info_attribute_tag = 9
// INVALID_FILE_ATTRIBUTES: what a look that failed gives in place of attributes.
const walk_attributes_unknown = u32(0xFFFFFFFF)
// ERROR_PATH_NOT_FOUND: what a look gives for a path a directory above which is gone.
const walk_error_path_not_found = 3
// Where FILE_ID_BOTH_DIR_INFO, one entry of such a listing, keeps what a walk reads.
const walk_entry_attributes = 56
const walk_entry_name_bytes = 60
const walk_entry_name = 104

// WalkPending is a path that walk or walk_with_context still has to visit.
struct WalkPending {
	path string
	// listed_as_dir is what the listing of its folder said: a directory that is not a link.
	// It can be out of date by the time the path is visited, see walk_list.
	listed_as_dir bool
	// listed_as_link is what the listing said as well: a link, to a directory or to a file.
	listed_as_link bool
}

// WalkKind is what walk_list found a pending path to be.
enum WalkKind {
	// other is anything that a walk does not enter and that was not found to be a link: a
	// file, a path that is gone, one that could not be looked at, and one that was not listed
	// as a directory, which is not looked at again and may be a link.
	other
	// link is a link that the system reports as a directory: a junction or a link to a
	// directory. A walk reports it and never enters it.
	link
	// entered is a directory that is not a link. Its entries were added, unless it may not
	// be listed.
	entered
}

// walk_root returns the starting entry for a walk of `path`: the path with `/` written as `\`
// and without the separators at its end. Nothing is left of the empty path and of one that is
// only separators, and walk_list does not open what is left then.
// It does not look at what the path names: walk_list finds that out, as it does for an entry.
fn walk_root(path string) WalkPending {
	return WalkPending{
		path:          path.replace('/', '\\').trim_right(path_separator)
		listed_as_dir: true
	}
}

// walk_list appends the entries of the directory `pending` to `remaining`, in reverse listing
// order, so that popping them visits them in the order that `ls` reports. It returns what
// `pending` is: `.entered` for a directory that is not a link, also when it may not be listed
// and nothing was added for it, `.link` for a link to a directory, and `.other` for the rest.
// The directory is opened once, without following a link. What was opened is then asked what
// it is, and it is listed through that same handle. So what is listed is always what was
// looked at, also when the callback or another process replaces the directory by a link in
// between, and whatever way Windows reads the name.
// The path is opened with a separator at its end, which is how Windows reads it in the paths
// of the entries that the walk reports: `C:` is then the root of the drive and not its current
// directory, and a space at the end of the name stays a part of it.
// The listing says what kind each entry is, so a file needs no lookup of its own, which is
// where a walk used to spend most of its time. That is also why an entry that was not listed
// as a directory is not opened here.
fn walk_list(pending WalkPending, mut remaining []WalkPending) WalkKind {
	kind, _ := walk_list_with(pending, mut remaining, 0, walk_info_first)
	return kind
}

// walk_attributes returns the file attributes of what `handle` has open, which was opened under
// the path `wpath`, or walk_attributes_unknown. A file system or a server may not answer every
// way of asking, so up to three are tried, and a way that fails is never read as an answer:
// way 0 asks through the handle, way 1 asks through it for the attributes alone, and way 2
// looks the path up by name, as walk_list_with does for a path that it could not open.
// The ways before `first_way` are left out. A walk passes 0; the tests pass more, to get what
// a file system gives that does not answer the earlier ways.
fn walk_attributes(handle voidptr, wpath &u16, first_way int) u32 {
	if first_way <= 0 {
		mut info := WindowsFileInformation{}
		if C.GetFileInformationByHandle(handle, voidptr(&info)) != 0 {
			return info.file_attributes
		}
	}
	if first_way <= 1 {
		// FILE_ATTRIBUTE_TAG_INFO: the attributes, then the tag of a link.
		tag_info := [2]u32{}
		address := walk_file_info_address()
		if address != unsafe { nil } && C.v_os_walk_file_info(address, handle, walk_info_attribute_tag, voidptr(&tag_info[0]),
			u32(sizeof(tag_info))) != 0 {
			return tag_info[0]
		}
	}
	if first_way <= 2 {
		return C.GetFileAttributesW(wpath)
	}
	return walk_attributes_unknown
}

// walk_list_handle appends the entries of the directory that `handle` has open, whose path is
// `path`, to `remaining`, in listing order and without `.` and `..`. It returns false when the
// first call of the listing fails, whatever the reason: nothing was added then, and the caller
// lists the directory another way. A call that fails after the first one ends the listing with
// what was added: that is how the end of a directory is reported, and the listing by name ends
// on any failure as well.
// A walk passes walk_info_first as `first_class`; the tests pass a class that does not exist,
// to get what a file system gives that does not offer this listing.
fn walk_list_handle(handle voidptr, path string, first_class int, mut remaining []WalkPending) bool {
	// 32 KiB of entries per call into the kernel, aligned as the entries need it.
	address := walk_file_info_address()
	if address == unsafe { nil } {
		return false
	}
	buffer := [4096]u64{}
	mut info_class := first_class
	for {
		if C.v_os_walk_file_info(address, handle, info_class, voidptr(&buffer[0]), u32(sizeof(buffer))) == 0 {
			return info_class == walk_info_next
		}
		info_class = walk_info_next
		mut entry := unsafe { &u8(&buffer[0]) }
		for {
			// Each entry starts with the distance to the next one, which is 0 for the last.
			next := unsafe { *(&u32(entry)) }
			attr := unsafe { *(&u32(entry + walk_entry_attributes)) }
			name_bytes := unsafe { *(&u32(entry + walk_entry_name_bytes)) }
			name := unsafe { string_from_wide2(&u16(entry + walk_entry_name), int(name_bytes / 2)) }
			if name != '.' && name != '..' {
				remaining << WalkPending{
					path:           path + path_separator + name
					listed_as_dir:  (attr & u32(C.FILE_ATTRIBUTE_DIRECTORY)) != 0
						&& (attr & windows_file_attribute_reparse_point) == 0
					listed_as_link: (attr & windows_file_attribute_reparse_point) != 0
				}
			}
			if next == 0 {
				break
			}
			entry = unsafe { entry + next }
		}
	}
	return true
}

// walk_list_by_name appends the entries of the directory `path` to `remaining` as
// walk_list_handle does, each as `prefix` and its name. It returns 0 when the directory was
// listed, and otherwise the code that the search for its entries failed with; nothing was added
// then. `prefix` is the path with a separator after it; walk_ext passes the root as its
// caller wrote it, which may end in a separator already. It finds the
// directory by its name, as `ls` does and as a walk did before, so it lists what a link leads
// to. walk_list_with uses it only for a directory that walk_list_handle could not list.
// walk_ext and walk_dir use it for their root, which they read by its name as they did before.
fn walk_list_by_name(path string, prefix string, mut remaining []WalkPending) int {
	if path == '' {
		// The pattern would be `\*`, the root of the current drive, as in walk_list_with.
		// No caller passes it: each one leaves the empty path out before.
		return walk_error_path_not_found
	}
	mut found := Win32finddata{}
	wpattern := (path + path_separator + '*').to_wide()
	search := C.FindFirstFile(wpattern, voidptr(&found))
	// Read before the release, which is free to change it.
	failed := if search == invalid_handle_value { int(C.GetLastError()) } else { 0 }
	unsafe { free(wpattern) }
	if search == invalid_handle_value {
		return failed
	}
	for {
		name := unsafe { string_from_wide(&found.c_file_name[0]) }
		if name != '.' && name != '..' {
			remaining << WalkPending{
				path:           prefix + name
				listed_as_dir:  (found.dw_file_attributes & u32(C.FILE_ATTRIBUTE_DIRECTORY)) != 0
					&& (found.dw_file_attributes & windows_file_attribute_reparse_point) == 0
				listed_as_link: (found.dw_file_attributes & windows_file_attribute_reparse_point) != 0
			}
		}
		if C.FindNextFile(search, voidptr(&found)) == 0 {
			break
		}
	}
	C.FindClose(search)
	return 0
}

// walk_list_with is walk_list, with the first way of asking what the directory is and the
// first class of its listing given by the caller: see walk_attributes and walk_list_handle.
fn walk_list_with(pending WalkPending, mut remaining []WalkPending, first_way int, first_class int) (WalkKind, int) {
	return walk_list_with_name(pending, mut remaining, first_way, first_class, pending.path)
}

// walk_list_with_name is walk_list_with, with the path that it lists by name when the listing
// through the handle fails given by the caller: walk_list_with passes `pending.path`, and a test
// passes another path, to make that listing fail as well.
// It returns, with what `pending` is, 0 when it listed `pending`, when it opened a link, and
// when `pending` was not listed as a directory. Otherwise it returns the code of what failed,
// read when it failed: the open, ERROR_DIRECTORY when what it opened or looked at is no
// directory, or the listing that failed last. A path that could not be opened is looked up once
// more, to tell a directory from a link and from what is no directory, but that look gives no
// code of its own except ERROR_DIRECTORY. walk_dir reports the code, so the reason is never
// that of a later look at what the path names by then.
// What opened and does not say what it is, in any of the three ways, is listed through its
// handle like a directory, and is one when that works: the handle was opened without following
// a link, so this lists a link itself, which has no entries, and never what it leads to.
// A directory that said it is no link and can not be listed through its handle is listed by
// name while the handle is still open. That is the one place where a walk on Windows finds a
// directory by its name again, as a walk does on other systems.
fn walk_list_with_name(pending WalkPending, mut remaining []WalkPending, first_way int, first_class int, by_name string) (WalkKind, int) {
	mut failed := 0
	if !pending.listed_as_dir || pending.path == '' {
		// The empty path with a separator after it would be the root of the current drive.
		// It is what is left of a root that was empty or only separators, which is not walked.
		return .other, failed
	}
	wpath := (pending.path + path_separator).to_wide()
	handle := C.CreateFileW(wpath, walk_access_list, walk_share_all, unsafe { nil }, u32(C.OPEN_EXISTING),
		walk_open_flags, unsafe { nil })
	if handle == invalid_handle_value {
		failed = int(C.GetLastError())
		// Nothing is listed, so nothing depends on this second look by name: it only tells a
		// directory that may not be listed, which is passed over, from a link that may not be,
		// and from a path that is gone or is no directory. The code stays that of the open, but
		// for what is no directory, which gets the code `ls` gives.
		unsafe { free(wpath) }
		// A trailing separator prevents Windows from finding a regular file by name.
		lookup_path := pending.path.to_wide()
		attr := C.GetFileAttributesW(lookup_path)
		unsafe { free(lookup_path) }
		if attr == walk_attributes_unknown {
			return .other, failed
		}
		if (attr & u32(C.FILE_ATTRIBUTE_DIRECTORY)) == 0 {
			failed = error_code_notdir
			return .other, failed
		}
		if (attr & windows_file_attribute_reparse_point) != 0 {
			// The code stays that of the open: what failed to open may have become a link only
			// after the open, and walk_dir reports that it could not list it.
			return .link, failed
		}
		return .entered, failed
	}
	attr := walk_attributes(handle, wpath, first_way)
	unsafe { free(wpath) }
	if attr != walk_attributes_unknown {
		// What is no directory is no link to one either: through a share, a link to a file and
		// a FIFO open under a path that ends in a separator, and are neither entered nor a root.
		if (attr & u32(C.FILE_ATTRIBUTE_DIRECTORY)) == 0 {
			C.CloseHandle(handle)
			failed = error_code_notdir
			return .other, failed
		}
		if (attr & windows_file_attribute_reparse_point) != 0 {
			C.CloseHandle(handle)
			return .link, failed
		}
	}
	first := remaining.len
	listed := walk_list_handle(handle, pending.path, first_class, mut remaining)
	if !listed {
		failed = int(C.GetLastError())
		if attr != walk_attributes_unknown {
			// A listing by name follows a link, so it is only for what said that it is none.
			// It is entered whether this works or not; failed says which.
			failed = walk_list_by_name(by_name, by_name + path_separator, mut remaining)
		}
	}
	C.CloseHandle(handle)
	if attr == walk_attributes_unknown && !listed {
		// It did not say what it is and could not be listed either, so nothing shows that it
		// is a directory.
		return .other, failed
	}
	mut lo := first
	mut hi := remaining.len - 1
	for lo < hi {
		remaining[lo], remaining[hi] = remaining[hi], remaining[lo]
		lo++
		hi--
	}
	return .entered, failed
}

// walk_windows is the implementation of `walk` on Windows.
fn walk_windows(path string, f fn (string)) {
	root := walk_root(path)
	mut remaining := []WalkPending{cap: 1000}
	// A root that is a link is the one entry of its walk. A root that is anything else than a
	// directory is not walked, and is no entry either.
	if walk_list(root, mut remaining) == .link {
		f(root.path)
	}
	for remaining.len > 0 {
		cur := remaining.pop()
		if walk_list(cur, mut remaining) != .entered {
			f(cur.path)
		}
	}
}

// walk_with_context_windows is the implementation of `walk_with_context` on Windows.
fn walk_with_context_windows(path string, context voidptr, fcb FnWalkContextCB) {
	root := walk_root(path)
	mut remaining := []WalkPending{cap: 1000}
	// `fcb` is called for everything but the root.
	walk_list(root, mut remaining)
	for remaining.len > 0 {
		cur := remaining.pop()
		fcb(context, cur.path)
		walk_list(cur, mut remaining)
	}
}

// walk_ext_windows is the implementation of `walk_ext` on Windows. It adds to `out` what
// impl_walk_ext adds, in the same order and with the same paths, except for a name that ends in
// a space below the root: it is what the listing says it is, where impl_walk_ext looked it up
// under the name without the space. So a directory `x ` is listed as itself, and a file `x `
// beside a directory `x` is added, where impl_walk_ext took it for that directory.
// The root is found by its name, as impl_walk_ext finds it: every spelling of it is read the
// way it was, a root that is a link to a directory is listed, and the paths start with the
// root as the caller wrote it. Below the root an entry is what the listing of its directory
// said it is, and a directory is opened and listed as walk_list does it, so no entry is looked
// up by name.
fn walk_ext_windows(path string, ext string, mut out []string, opts WalkParams) {
	if !is_dir(path) {
		return
	}
	// One separator comes between the root and a name, also where the root ends in one.
	prefix := if path.ends_with(path_separator) { path } else { path + path_separator }
	mut remaining := []WalkPending{cap: 1000}
	if walk_list_by_name(path, prefix, mut remaining) != 0 {
		return
	}
	// Popping visits the entries in the order of the listing.
	remaining.reverse_in_place()
	for remaining.len > 0 {
		cur := remaining.pop()
		name := cur.path.all_after_last(path_separator)
		if !opts.hidden && name.starts_with('.') {
			continue
		}
		if walk_list(cur, mut remaining) == .entered {
			continue
		}
		if name.ends_with(ext) {
			out << cur.path
		}
	}
}

// walk_dir_children_windows returns the entries of the directory `cpath` for walk_dir, each
// with what the listing says it is, in no order that walk_dir relies on: it sorts them.
// `listed` says that `cpath` was itself listed as a directory. It is opened then without
// following a link and listed through what was opened, as walk_list does it. A link to a
// directory (it was replaced by one) that opens has no entries and no error, as a link is not
// followed.
// What can not be listed gives the reason walk_list_with found when the open or the listing
// failed, and the path is not looked at again, so the reason is about what was opened:
// - what Windows finds under its name is no directory: error_code_notdir (ERROR_DIRECTORY);
// - ERROR_FILE_NOT_FOUND or ERROR_PATH_NOT_FOUND: error_code_noent (ERROR_FILE_NOT_FOUND);
// - any other code: that code, of the open or the listing that failed.
// The root of a walk was not listed. It is found by its name, as before.
fn walk_dir_children_windows(cpath string, listed bool) ![]WalkDirPending {
	mut found := []WalkPending{}
	if listed {
		// A link that opened has no entries and gives 0, so it is no error.
		_, failed := walk_list_with(WalkPending{ path: cpath, listed_as_dir: true }, mut found,
			0, walk_info_first)
		if failed != 0 {
			mut code := failed
			if code == walk_error_path_not_found {
				// ERROR_PATH_NOT_FOUND: Windows could not find the path. `ls` gives error_code_noent
				// for every path it can not find, and so does walk_dir.
				code = error_code_noent
			}
			return error_with_code('walk_dir could not list "${cpath}": ' + get_error_msg(code),
				code)
		}
	} else if walk_list_by_name(cpath, cpath + path_separator, mut found) != 0 {
		// It can not be listed with what each entry is. The names alone, or the reason.
		names := ls(cpath)!
		return names.map(WalkDirPending{
			path: join_path_single(cpath, it)
			name: it
		})
	}
	mut children := []WalkDirPending{cap: found.len}
	for entry in found {
		name := entry.path.all_after_last(path_separator)
		children << WalkDirPending{
			path:   join_path_single(cpath, name)
			name:   name
			listed: true
			typ:    if entry.listed_as_link {
				FileType.symbolic_link
			} else if entry.listed_as_dir {
				FileType.directory
			} else {
				FileType.regular
			}
		}
	}
	return children
}

// mkdir creates a new directory with the specified path.
// After `\\?\` Windows takes every name as it is: `\\?\C:\a.` makes `a.`, where `C:\a.` makes `a`,
// and `..` or a doubled separator between names is an error. A `/` in such a path still counts
// as `\`. A path after `\\?\` or `\\.\` where Windows reports success and makes no directory, such
// as `\\?\NUL`, is an error with code 123. Where the account may not look at the new directory,
// the success is taken as it is.
pub fn mkdir(path string, params MkdirParams) ! {
	if path == '.' {
		return
	}
	$if freestanding {
		e := bf_mkdir(path, u64(params.mode))
		if e != 0 {
			return error_with_code('mkdir failed for "${path}": ${posix_get_error_msg(e)}', e)
		}
		return
	}
	// real_path drops a device prefix, and the rest can name another directory. `/` is replaced as
	// in exists and is_dir, so that they find the directory that is made here.
	apath := if has_device_prefix(path) { path.replace('/', '\\') } else { real_path(path) }
	if is_unc_tag_without_share(apath) {
		// There is no folder to make, so CreateDirectoryW is not asked: ERROR_BAD_PATHNAME.
		return error_with_code('mkdir failed for "${apath}", because it names no share: ' +
			get_error_msg(161), 161)
	}
	w_apath := apath.to_wide()
	// to_wide allocates a buffer that nothing else holds, so it is freed here.
	defer { unsafe { free(w_apath) } }
	if !C.CreateDirectory(w_apath, 0) {
		// Read the code before the concatenation below allocates, or the message
		// can name an error that never happened. See native_glob_pattern.
		error_num := int(C.GetLastError())
		return error_with_code('mkdir failed for "${apath}", because CreateDirectory returned: ' +
			get_error_msg(error_num), error_num)
	}
	// For a device that holds no directories, such as `\\?\NUL`, CreateDirectory reports success
	// and makes nothing. Which devices do so depends on the computer and the account.
	if has_device_prefix(apath) {
		attributes := C.GetFileAttributesW(w_apath)
		// Read the code before anything else can change it.
		look_code := if attributes == u32(C.INVALID_FILE_ATTRIBUTES) {
			int(C.GetLastError())
		} else {
			0
		}
		is_directory := attributes != u32(C.INVALID_FILE_ATTRIBUTES)
			&& attributes & u32(C.FILE_ATTRIBUTE_DIRECTORY) != 0
		// 5 is ERROR_ACCESS_DENIED: the account may not look at what it made, in a folder that it
		// may add to and not list. That says nothing about the directory, so the success stands.
		if !is_directory && look_code != 5 {
			// 123 is ERROR_INVALID_NAME.
			return error_with_code('mkdir failed for "${apath}", because CreateDirectory made no directory there',
				123)
		}
	}
}

// Ref - https://docs.microsoft.com/en-us/cpp/c-runtime-library/reference/get-osfhandle?view=vs-2019
// get_file_handle retrieves the operating-system file handle that is associated with the specified file descriptor.
pub fn get_file_handle(path string) HANDLE {
	cfile := vfopen(path, 'rb') or { return HANDLE(invalid_handle_value) }
	handle := HANDLE(C._get_osfhandle(fileno(cfile))) // CreateFile? - hah, no -_-
	return handle
}

// Ref - https://docs.microsoft.com/en-us/windows/win32/api/libloaderapi/nf-libloaderapi-getmodulefilenamea
// get_module_filename retrieves the fully qualified path for the file that contains the specified module.
// The module must have been loaded by the current process.
// `handle` is a module handle (HMODULE), not a file handle; for a file handle,
// GetFinalPathNameByHandleW is the right API.
pub fn get_module_filename(handle HANDLE) !string {
	mut sz := 4096 // UTF-16 code units; enough for every usual module path
	mut buf := unsafe { &u16(malloc_noscan(sz * int(sizeof(u16)))) }
	defer {
		// buf may have been replaced below, so this frees its final value.
		unsafe { free(buf) }
	}
	for {
		// Unlike most Win32 calls, GetModuleFileNameW returns the number of
		// UTF-16 code units copied, and 0 only on failure. A result equal to sz
		// means the name did not fit: it was truncated to the buffer size.
		status := int(C.GetModuleFileNameW(handle, voidptr(buf), u32(sz)))
		if status == 0 {
			code := int(C.GetLastError())
			return error_win32(code: code)
		}
		if status < sz {
			return unsafe { string_from_wide2(buf, status) }
		}
		new_sz := sz * 2
		buf = unsafe {
			&u16(realloc_data(&u8(buf), sz * int(sizeof(u16)), new_sz * int(sizeof(u16))))
		}
		sz = new_sz
	}
}

// Ref - https://docs.microsoft.com/en-us/windows/win32/api/winbase/nf-winbase-FormatMessageWa#parameters
const format_message_allocate_buffer = 0x00000100
const format_message_from_system = 0x00001000
const format_message_ignore_inserts = 0x00000200

// Ref - https://docs.microsoft.com/en-us/windows/win32/debug/system-error-codes--12000-15999-
const max_error_code = 15841

// ptr_win_get_error_msg return string (voidptr)
// representation of error, only for windows.
fn ptr_win_get_error_msg(code u32) voidptr {
	mut buf := voidptr(unsafe { nil })
	// Check for code overflow
	if code > u32(max_error_code) {
		return buf
	}
	C.FormatMessageW(format_message_allocate_buffer | format_message_from_system | format_message_ignore_inserts,
		0, code, 0, voidptr(&buf), 0, 0)
	return buf
}

// get_error_msg return error code representation in string.
// The line break that FormatMessageW puts at the end of a system message is not
// part of the result.
pub fn get_error_msg(code int) string {
	if code < 0 { // skip negative
		return ''
	}
	ptr_text := ptr_win_get_error_msg(u32(code))
	if ptr_text == 0 { // compare with null
		return ''
	}
	msg := wide_ptr_to_string(&u16(ptr_text))
	C.LocalFree(ptr_text)
	// Only the terminating "\r\n" is removed; the text keeps its final period.
	return msg.trim_right('\r\n')
}

// execute starts the specified command, waits for it to complete, and returns its output.
// In opposition to `raw_execute` this function rejects `&&`, `||`, and linefeeds when they appear
// outside double-quoted strings before delegating to `cmd.exe`.
@[deprecated: 'use os.exec with an argument array; command strings can allow shell injection']
pub fn execute(cmd string) Result {
	return execute_shell(cmd)
}

fn execute_shell(cmd string) Result {
	if windows_execute_has_forbidden_shell_operator(cmd) {
		return Result{
			exit_code: -1
			output:    '&&, || and \\n are not allowed in shell commands'
		}
	}
	return unsafe { raw_execute_shell(cmd) }
}

// win_exec_application_name returns the executable that `CreateProcessW` must start for the
// absolute path `exe`. With an application name, `CreateProcessW` does not append `.exe` to an
// extension-less path, so `-o build/prog` (which writes `build/prog.exe`) would otherwise fail
// with "The system cannot find the file specified".
fn win_exec_application_name(exe string) string {
	if !is_file(exe) && file_ext(exe) == '' && is_file(exe + '.exe') {
		return exe + '.exe'
	}
	return exe
}

// exec starts the specified command with arguments, waits for it to complete, and returns its output.
pub fn exec(args []string) Result {
	if args.len == 0 {
		return Result{
			exit_code: -1
			output:    'exec requires at least one argument'
		}
	}
	mut command_line := requote_arg(args[0])
	if args.len > 1 {
		command_line += ' ' + requote_args(args[1..])
	}
	mut application_name := ''
	filename_lc := args[0].to_lower_ascii()
	if is_abs_path(args[0]) && !filename_lc.ends_with('.bat') && !filename_lc.ends_with('.cmd') {
		application_name = win_exec_application_name(args[0])
	}
	return windows_execute_command_line(command_line, application_name, args.join(' '), false)
}

// windows_execute_has_forbidden_shell_operator rejects only the command chaining operators that `cmd.exe`
// treats specially outside double-quoted strings.
fn windows_execute_has_forbidden_shell_operator(cmd string) bool {
	mut in_double_quotes := false
	for i := 0; i < cmd.len; i++ {
		ch := cmd[i]
		if ch == `"` {
			in_double_quotes = !in_double_quotes
			continue
		}
		if ch == `\n` {
			return true
		}
		if in_double_quotes {
			continue
		}
		if ch == `&` && i + 1 < cmd.len && cmd[i + 1] == `&` {
			return true
		}
		if ch == `|` && i + 1 < cmd.len && cmd[i + 1] == `|` {
			return true
		}
	}
	return false
}

// raw_execute starts the specified command, waits for it to complete, and returns its output.
// It's marked as `unsafe` to help emphasize the problems that may arise by allowing, for example,
// user provided escape sequences.
@[deprecated: 'use os.exec with an argument array; command strings can allow shell injection']
@[unsafe]
pub fn raw_execute(cmd string) Result {
	return unsafe { raw_execute_shell(cmd) }
}

@[unsafe]
fn raw_execute_shell(cmd string) Result {
	mut pcmd := cmd
	if cmd.contains('./') {
		pcmd = pcmd.replace('./', '.\\')
	}
	// Both standard handles already point to the capture pipe. Appending a
	// redirection changes echo output and overrides the caller's stdout redirection.
	// /s removes only this wrapper's outer quotes, preserving the command inside.
	return windows_execute_command_line('cmd /s /c "${pcmd}"', '', cmd, true)
}

fn windows_execute_command_line(command_line_text string, application_name string, display_cmd string, expand_environment bool) Result {
	mut child_stdin := &u32(unsafe { nil })
	mut child_stdout_read := &u32(unsafe { nil })
	mut child_stdout_write := &u32(unsafe { nil })
	mut sa := SecurityAttributes{}
	sa.n_length = sizeof(C.SECURITY_ATTRIBUTES)
	sa.b_inherit_handle = true
	// From here until this process has closed its copy of the pipe's write end, no
	// other thread may create a child: it would inherit that end and hold it open.
	v_os_execute_lock()
	create_pipe_ok := C.CreatePipe(voidptr(&child_stdout_read), voidptr(&child_stdout_write),
		voidptr(&sa), 0)
	if !create_pipe_ok {
		error_num := int(C.GetLastError())
		error_msg := get_error_msg(error_num)
		v_os_execute_unlock()
		return Result{
			exit_code: error_num
			output:    'exec failed (CreatePipe): ${error_msg}'
		}
	}
	defer {
		// Setup failures still leave both pipe handles owned by this process.
		close_valid_handle(&child_stdout_read)
		close_valid_handle(&child_stdout_write)
	}
	set_handle_info_ok := C.SetHandleInformation(child_stdout_read, C.HANDLE_FLAG_INHERIT, 0)
	if !set_handle_info_ok {
		error_num := int(C.GetLastError())
		error_msg := get_error_msg(error_num)
		close_valid_handle(&child_stdout_read)
		close_valid_handle(&child_stdout_write)
		v_os_execute_unlock()
		return Result{
			exit_code: error_num
			output:    'exec failed (SetHandleInformation): ${error_msg}'
		}
	}
	proc_info := ProcessInformation{}
	start_info := StartupInfo{
		lp_reserved2: unsafe { nil }
		lp_reserved:  unsafe { nil }
		lp_desktop:   unsafe { nil }
		lp_title:     unsafe { nil }
		cb:           sizeof(StartupInfo)
		h_std_input:  child_stdin
		h_std_output: child_stdout_write
		h_std_error:  child_stdout_write
		dw_flags:     u32(C.STARTF_USESTDHANDLES)
	}

	mut command_line_ptr := command_line_text.to_wide()
	// to_wide allocates a buffer that nothing else holds, so it is freed here. The pointer above
	// may move to the expanded copy, so the free uses this copy of it.
	command_line_wide := command_line_ptr
	defer { unsafe { free(command_line_wide) } }
	mut expanded_command_line := [32768]u16{}
	if expand_environment {
		C.ExpandEnvironmentStringsW(command_line_ptr, voidptr(&expanded_command_line), 32768)
		command_line_ptr = unsafe { &expanded_command_line[0] }
	}
	mut application_name_ptr := &u16(unsafe { nil })
	if application_name != '' {
		application_name_ptr = application_name.to_wide()
	}
	// to_wide allocates a buffer that nothing else holds, so it is freed here. Without an
	// application name the pointer stays nil, and `free` returns at once for nil.
	defer { unsafe { free(application_name_ptr) } }
	windows_avoid_long_temp_env()
	create_process_ok := C.CreateProcessW(application_name_ptr, command_line_ptr, 0, 0, C.TRUE,
		C.CREATE_NO_WINDOW, 0, 0, voidptr(&start_info), voidptr(&proc_info))
	if !create_process_ok {
		error_num := int(C.GetLastError())
		error_msg := get_error_msg(error_num)
		close_valid_handle(&child_stdout_read)
		close_valid_handle(&child_stdout_write)
		v_os_execute_unlock()
		return Result{
			exit_code: error_num
			output:    'exec failed (CreateProcess) with code ${error_num}: ${error_msg} cmd: ${display_cmd}'
		}
	}
	close_valid_handle(&child_stdout_write)
	v_os_execute_unlock()
	soutput := decode_windows_captured_output(win_read_handle_to_end(child_stdout_read))
	mut exit_code := u32(0)
	C.WaitForSingleObject(proc_info.h_process, C.INFINITE)
	// The SDK DWORD output is a 32-bit value; use its exact pointer type.
	unsafe {
		C.GetExitCodeProcess(proc_info.h_process, &C.DWORD(&exit_code))
	}
	C.CloseHandle(proc_info.h_process)
	C.CloseHandle(proc_info.h_thread)
	return Result{
		output:    soutput
		exit_code: int(i32(exit_code))
	}
}

// symlink creates a symbolic link and preserves the Win32 error code on failure.
pub fn symlink(origin string, target string) ! {
	// this is a temporary fix for TCC32 due to runtime error
	// TODO: find the cause why TCC32 for Windows does not work without the compiletime option
	$if x64 || x32 {
		mut flags := 0
		if is_dir(origin) {
			flags ^= 1
		}

		flags ^= 2 // SYMBOLIC_LINK_FLAG_ALLOW_UNPRIVILEGED_CREATE
		w_target := target.to_wide()
		// to_wide allocates a buffer that nothing else holds, so it is freed here.
		defer { unsafe { free(w_target) } }
		w_origin := origin.to_wide()
		// to_wide allocates a buffer that nothing else holds, so it is freed here.
		defer { unsafe { free(w_origin) } }
		res := C.CreateSymbolicLinkW(w_target, w_origin, flags)

		// 1 = success, != 1 failure => https://stackoverflow.com/questions/33010440/createsymboliclink-on-windows-10
		if res != 1 {
			code := int(C.GetLastError())
			return error_win32(code: code)
		}
		if !exists(target) {
			return error('C.CreateSymbolicLinkW reported success, but symlink still does not exist')
		}
		return
	}
	return error('could not symlink')
}

const readlink_fsctl_get_reparse_point = u32(0x000900A8)
const readlink_io_reparse_tag_symlink = u32(0xA000000C)
const readlink_io_reparse_tag_mount_point = u32(0xA0000003)
const readlink_reparse_buffer_size = 16384

fn C.DeviceIoControl(handle voidptr, code u32, in_buf voidptr, in_len u32, out_buf voidptr, out_len u32, returned &C.DWORD, overlapped voidptr) bool

fn readlink_u16(buf []u8, offset int) u16 {
	return u16(buf[offset]) | u16(buf[offset + 1]) << 8
}

// readlink reads the target of a symbolic link or a directory junction.
// Absolute targets are returned in the Win32 extended-length form `\\?\C:\...`,
// matching Python's os.readlink(); relative targets are returned unchanged.
@[manualfree]
pub fn readlink(path string) !string {
	$if freestanding {
		mut d := [4096]u8{}
		nr, e := bf_readlink(path, &d[0], d.len)
		if e != 0 {
			return error_with_code(fsys_errno_message(e), e)
		}
		return unsafe { (&d[0]).vstring_with_len(nr).clone() }
	} $else {
		w_path := path.to_wide()
		// to_wide allocates a buffer that nothing else holds, so it is freed here.
		defer { unsafe { free(w_path) } }
		// FILE_FLAG_OPEN_REPARSE_POINT opens the link itself, and
		// FILE_FLAG_BACKUP_SEMANTICS allows opening a directory junction.
		handle := C.CreateFileW(w_path, 0, 0, unsafe { nil }, u32(C.OPEN_EXISTING),
			u32(C.FILE_FLAG_OPEN_REPARSE_POINT) | u32(C.FILE_FLAG_BACKUP_SEMANTICS),
			unsafe { nil })
		if handle == invalid_handle_value {
			return error_win32(code: int(C.GetLastError()))
		}
		defer { C.CloseHandle(handle) }
		mut buf := []u8{len: readlink_reparse_buffer_size}
		defer {
			unsafe { buf.free() }
		}
		mut returned := C.DWORD(0)
		ok := C.DeviceIoControl(handle, readlink_fsctl_get_reparse_point, unsafe { nil }, 0,
			voidptr(buf.data), u32(buf.len), &returned, unsafe { nil })
		if !ok {
			return error_win32(code: int(C.GetLastError()))
		}
		// REPARSE_DATA_BUFFER starts with ReparseTag (4), ReparseDataLength (2),
		// Reserved (2), then SubstituteNameOffset/Length and PrintNameOffset/Length.
		// Symbolic links add a 4-byte Flags field before PathBuffer; mount points
		// (junctions) do not.
		if returned < 16 {
			return error('os.readlink: reparse data too short for "${path}"')
		}
		tag := u32(buf[0]) | u32(buf[1]) << 8 | u32(buf[2]) << 16 | u32(buf[3]) << 24
		path_base := if tag == readlink_io_reparse_tag_symlink {
			20
		} else if tag == readlink_io_reparse_tag_mount_point {
			16
		} else {
			return error_with_code('os.readlink: "${path}" is not a symbolic link or junction', 22)
		}
		if returned < path_base {
			return error('os.readlink: reparse data too short for "${path}"')
		}
		sub_offset := path_base + int(readlink_u16(buf, 8))
		sub_len := int(readlink_u16(buf, 10))
		if sub_offset % 2 != 0 || sub_len % 2 != 0 || sub_offset + sub_len > int(returned) {
			return error('os.readlink: invalid reparse data for "${path}"')
		}
		wide := unsafe { &u16(&u8(buf.data) + sub_offset) }
		// An absolute target starts with the NT `\??\` prefix; turn it into the
		// Win32 extended-length prefix `\\?\` so the result is a usable path.
		if sub_len >= 8 && unsafe { wide[0] } == 92 && unsafe { wide[1] } == 63
			&& unsafe { wide[2] } == 63 && unsafe { wide[3] } == 92 {
			unsafe { wide[1] = 92 }
		}
		return unsafe { string_from_wide2(wide, sub_len / 2) }
	}
}

// link creates a hard link and preserves the Win32 error code on failure.
pub fn link(origin string, target string) ! {
	w_target := target.to_wide()
	// to_wide allocates a buffer that nothing else holds, so it is freed here.
	defer { unsafe { free(w_target) } }
	w_origin := origin.to_wide()
	// to_wide allocates a buffer that nothing else holds, so it is freed here.
	defer { unsafe { free(w_origin) } }
	res := C.CreateHardLinkW(w_target, w_origin, unsafe { nil })
	// 1 = success, != 1 failure => https://stackoverflow.com/questions/33010440/createsymboliclink-on-windows-10
	if res != 1 {
		code := int(C.GetLastError())
		return error_win32(code: code)
	}
	if !exists(target) {
		return error('C.CreateHardLinkW reported success, but link still does not exist')
	}
}

// The CRT declares the handle as intptr_t; V `int` has the pointer width.
fn C._open_osfhandle(osfhandle int, flags int) int

// windows_errno_eloop is ELOOP as the MSVC and MinGW CRTs define it. TinyCC's
// errno.h has no ELOOP, so it cannot be read from C.
const windows_errno_eloop = 114

fn C.SetEndOfFile(handle voidptr) int

// windows_open_no_follow opens `path` with `flags`, an _wopen style flag set,
// without following a reparse point as the final component, and returns the CRT
// descriptor of the opened file. Components before the last one still resolve.
fn windows_open_no_follow(path string, flags int) !int {
	w_path := path.to_wide()
	// to_wide allocates a buffer that nothing else holds, so it is freed here.
	defer { unsafe { free(w_path) } }
	mut access := u32(C.GENERIC_READ)
	if flags & o_rdwr != 0 {
		access = u32(C.GENERIC_READ | C.GENERIC_WRITE)
	} else if flags & o_wronly != 0 {
		access = u32(C.GENERIC_WRITE)
	}
	share_mode := u32(C.FILE_SHARE_READ | C.FILE_SHARE_WRITE | C.FILE_SHARE_DELETE)
	// FILE_FLAG_OPEN_REPARSE_POINT opens a link itself instead of its target, so the
	// final component is never followed. FILE_FLAG_BACKUP_SEMANTICS is what opens a
	// directory, and a junction is one. Nothing is created or truncated yet: a link
	// has to be rejected first.
	mut handle := C.CreateFileW(w_path, access, share_mode, unsafe { nil }, u32(C.OPEN_EXISTING),
		u32(C.FILE_ATTRIBUTE_NORMAL) | u32(C.FILE_FLAG_OPEN_REPARSE_POINT) | u32(C.FILE_FLAG_BACKUP_SEMANTICS),
		unsafe { nil })
	if handle == invalid_handle_value {
		open_error := int(C.GetLastError())
		if open_error != int(C.ERROR_FILE_NOT_FOUND) && open_error != int(C.ERROR_PATH_NOT_FOUND) {
			return error_win32(code: open_error)
		}
		if flags & o_create == 0 {
			return error_win32(code: open_error)
		}
		// Nothing was at the path. CREATE_NEW is atomic, and with OPEN_REPARSE_POINT it
		// fails instead of following a link that appeared in the meantime.
		handle = C.CreateFileW(w_path, access, share_mode, unsafe { nil }, u32(C.CREATE_NEW),
			u32(C.FILE_ATTRIBUTE_NORMAL) | u32(C.FILE_FLAG_OPEN_REPARSE_POINT), unsafe { nil })
		if handle == invalid_handle_value {
			return error_win32(code: int(C.GetLastError()))
		}
	} else {
		if flags & o_excl != 0 {
			C.CloseHandle(handle)
			C.errno = int(C.EEXIST)
			return error_posix()
		}
		mut information := WindowsFileInformation{}
		// When the information cannot be read, the handle is kept, as with _wopen.
		has_information := C.GetFileInformationByHandle(handle, voidptr(&information)) != 0
		if has_information && information.file_attributes & windows_file_attribute_reparse_point != 0 {
			C.CloseHandle(handle)
			return error_with_code('os.open_file_opts: "${path}" is a symbolic link',
				windows_errno_eloop)
		}
		// FILE_FLAG_BACKUP_SEMANTICS also opens a plain directory, which _wopen
		// refuses with EACCES. Refuse it the same way, so no_follow does not change
		// what can be opened.
		if has_information && information.file_attributes & u32(C.FILE_ATTRIBUTE_DIRECTORY) != 0 {
			C.CloseHandle(handle)
			C.errno = int(C.EACCES)
			return error_posix()
		}
		if flags & o_trunc != 0 {
			if C.SetEndOfFile(handle) == 0 {
				code := int(C.GetLastError())
				C.CloseHandle(handle)
				return error_win32(code: code)
			}
		}
	}
	fd := C._open_osfhandle(int(handle), flags & (o_append | o_binary | o_wronly | o_rdwr))
	if fd == -1 {
		C.CloseHandle(handle)
		return error('Failed to open or create file "${path}"')
	}
	return fd
}

pub fn (mut f File) close() {
	if !f.is_opened {
		return
	}
	f.is_opened = false
	$if freestanding {
		bf_close(f.fd)
	} $else {
		cfile := f.cfile
		f.cfile = unsafe { nil }
		C.fflush(cfile)
		C.fclose(cfile)
	}
}

pub struct ExceptionRecord {
pub:
	// status_ constants
	code        u32
	flags       u32
	record      &ExceptionRecord = unsafe { nil }
	address     voidptr
	param_count u32
	// params []voidptr
}

pub struct ContextRecord {
	// TODO
}

pub struct ExceptionPointers {
pub:
	exception_record &ExceptionRecord = unsafe { nil }
	context_record   &ContextRecord   = unsafe { nil }
}

pub type VectoredExceptionHandler = fn (&ExceptionPointers) u32

// This is defined in builtin because we use vectored exception handling
// for our unhandled exception handler on windows
// As a result this definition is commented out to prevent
// duplicate definitions from displeasing the compiler
// fn C.AddVectoredExceptionHandler(u32, VectoredExceptionHandler)
pub fn add_vectored_exception_handler(first bool, handler VectoredExceptionHandler) {
	// Pass the handler as `void*`: the V signature returns u32 where the header's
	// PVECTORED_EXCEPTION_HANDLER returns LONG, and strict C rejects that pointer.
	c_handler := voidptr(handler)
	C.AddVectoredExceptionHandler(u32(first), c_handler)
}

// uname returns information about the platform on which the program is running.
// Currently `uname` on windows is not standardized, so it just mimics current practices from other popular software/language implementations:
// - busybox-v1.35.0 * `busybox uname -a` => `Windows_NT HOSTNAME 10.0 19044 x86_64 MS/Windows`
// - rust/coreutils-v0.0.17 * `coreutils uname -a` => `Windows_NT HOSTNAME 10.0 19044 x86_64 MS/Windows (Windows 10)`
// - Python3 => `uname_result(system='Windows', node='HOSTNAME', release='10', version='10.0.19044', machine='AMD64')`
//
// See: [NT Version Info](https://en.wikipedia.org/wiki/Windows_NT) @@ <https://archive.is/GnnvF>
// and: [NT Version Info (detailed)](https://en.wikipedia.org/wiki/Comparison_of_Microsoft_Windows_versions#NT_Kernel-based_2)
pub fn uname() Uname {
	nodename := hostname() or { '' }
	// ToDO: environment variables have low reliability; check for another quick way
	machine :=
		getenv('PROCESSOR_ARCHITECTURE') // * note: 'AMD64' == 'x86_64' (not standardized, but 'x86_64' use is more common; but, python == 'AMD64')
	version_info := exec(['cmd', '/d', '/c', 'ver'])
	release, version := if version_info.exit_code == 0 {
		windows_version_parts(version_info.output)
	} else {
		'', ''
	}
	return Uname{
		sysname:  'Windows_NT' // as of 2022-12, WinOS has only two possible kernels ~ 'Windows_NT' or 'Windows_9x'
		nodename: nodename
		machine:  machine.trim_space()
		release:  release // Major.minor-only == "primary"/release version
		version:  version
	}
}

// hostname returns the computer name and preserves the Win32 error code on failure.
pub fn hostname() !string {
	buf := [255]u16{}
	size := u32(255)
	res := C.GetComputerNameW(&buf[0], voidptr(&size))
	if !res {
		code := int(C.GetLastError())
		return error_win32(code: code)
	}
	return unsafe { string_from_wide(&buf[0]) }
}

// loginname returns the user name and preserves the Win32 error code on failure.
pub fn loginname() !string {
	buf := [255]u16{}
	size := u32(255)
	res := C.GetUserNameW(&buf[0], voidptr(&size))
	if !res {
		code := int(C.GetLastError())
		return error_win32(code: code)
	}
	return unsafe { string_from_wide(&buf[0]) }
}

// ensure_folder_is_writable checks that `folder` exists, and is writable to the process, by creating an empty file in it, then deleting it.
pub fn ensure_folder_is_writable(folder string) ! {
	if !exists(folder) {
		return error_with_code('`${folder}` does not exist', 1)
	}
	if !is_dir(folder) {
		return error_with_code('`folder` is not a folder', 2)
	}
	tmp_folder_name := 'tmp_perm_check_pid_' + getpid().str()
	tmp_perm_check := join_path_single(folder, tmp_folder_name)
	write_file(tmp_perm_check, 'test') or {
		return error_with_code('cannot write to folder "${folder}": ${err}', 3)
	}
	rm(tmp_perm_check)!
}

@[inline]
pub fn getpid() int {
	$if freestanding {
		return bf_getpid()
	} $else {
		return C._getpid()
	}
}

// getppid returns the parent process id on the freestanding runtime. The
// hosted Windows build has no parent id to report and keeps returning 0.
@[inline]
pub fn getppid() int {
	$if freestanding {
		return bf_getppid()
	} $else {
		return 0
	}
}

@[inline]
pub fn getuid() int {
	return 0
}

@[inline]
pub fn geteuid() int {
	return 0
}

@[inline]
pub fn getgid() int {
	return 0
}

@[inline]
pub fn getegid() int {
	return 0
}

pub fn posix_set_permission_bit(path_s string, mode u32, enable bool) {
	// windows has no concept of a permission mask, so do nothing
}

fn C.GetLongPathName(short_path &u16, long_path &u16, long_path_bufsize u32) u32

// get_long_path expands the 8.3 short form of a path into its long form, so that
// `c:\folder\some~1` becomes e.g. `c:\folder\some spa ces`. A path without `~` is
// returned as a copy of the input.
fn get_long_path(path string) !string {
	if !path.contains('~') {
		return path.clone()
	}
	input_short_path := path.to_wide()
	defer {
		unsafe { free(input_short_path) }
	}
	long_path_buf := [4096]u16{}
	// nNumberOfCharacters counts WCHARs, not bytes: sizeof would claim room
	// for 8192 characters in a 4096 element buffer.
	res := C.GetLongPathName(input_short_path, &long_path_buf[0], u32(long_path_buf.len))
	if res == 0 {
		code := int(C.GetLastError())
		return error_win32(code: code)
	}
	if res >= u32(long_path_buf.len) {
		return error_win32(code: C.ERROR_INSUFFICIENT_BUFFER)
	}
	long_path := wide_ptr_to_string(&long_path_buf[0])
	return long_path
}

// page_size returns the page size in bytes.
pub fn page_size() int {
	sinfo := C.SYSTEM_INFO{}
	C.GetSystemInfo(&sinfo)
	return int(sinfo.dwPageSize)
}

// disk_usage returns disk usage of `path`.
pub fn disk_usage(path string) !DiskUsage {
	mut free_bytes_available_to_caller := C.ULARGE_INTEGER{}
	mut total := C.ULARGE_INTEGER{}
	mut available := C.ULARGE_INTEGER{}
	mut ret := false
	if path == '.' || path == '' {
		ret = C.GetDiskFreeSpaceExA(&char(unsafe { nil }), &free_bytes_available_to_caller, &total,
			&available)
	} else {
		ret = C.GetDiskFreeSpaceExA(&char(path.str), &free_bytes_available_to_caller, &total,
			&available)
	}
	if ret == false {
		return error('cannot get disk usage of path')
	}
	return DiskUsage{
		total:     total.QuadPart
		available: available.QuadPart
		used:      total.QuadPart - available.QuadPart
	}
}

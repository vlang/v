import os

fn C.CreateDirectoryW(&u16, voidptr) bool
fn C.CreateFileW(&u16, u32, u32, voidptr, u32, u32, voidptr) voidptr
fn C.CloseHandle(voidptr) bool
fn C.DeviceIoControl(voidptr, u32, voidptr, u32, voidptr, u32, &C.DWORD, voidptr) bool
fn C.GetLastError() u32

const rl_generic_write = u32(0x40000000)
const rl_open_existing = u32(3)
const rl_backup_and_reparse = u32(0x02000000 | 0x00200000)
const rl_fsctl_set_reparse_point = u32(0x000900A4)

fn rl_wide_units(s string) []u8 {
	w := s.to_wide()
	defer {
		unsafe { free(w) }
	}
	mut units := 0
	unsafe {
		for w[units] != 0 {
			units++
		}
	}
	mut out := []u8{len: units * 2}
	if units > 0 {
		unsafe { vmemcpy(voidptr(out.data), voidptr(w), units * 2) }
	}
	return out
}

// make_junction_for_readlink creates a directory junction without requiring
// the SeCreateSymbolicLinkPrivilege that os.symlink needs on Windows.
fn make_junction_for_readlink(link string, target string) {
	w_link := link.to_wide()
	defer {
		unsafe { free(w_link) }
	}
	assert C.CreateDirectoryW(w_link, unsafe { nil }), 'could not create ${link}: ${int(C.GetLastError())}'
	substitute := '\??\\' + target.replace('/', '\\')
	sub_bytes := rl_wide_units(substitute)
	print_bytes := rl_wide_units(target.replace('/', '\\'))
	mut buf := []u8{len: 16 + sub_bytes.len + 2 + print_bytes.len + 2}
	// IO_REPARSE_TAG_MOUNT_POINT, little-endian.
	buf[0] = 0x03
	buf[3] = 0xA0
	data_len := u16(8 + sub_bytes.len + 2 + print_bytes.len + 2)
	buf[4] = u8(data_len)
	buf[5] = u8(data_len >> 8)
	sub_len := u16(sub_bytes.len)
	buf[10] = u8(sub_len)
	buf[11] = u8(sub_len >> 8)
	print_off := u16(sub_bytes.len + 2)
	buf[12] = u8(print_off)
	buf[13] = u8(print_off >> 8)
	print_len := u16(print_bytes.len)
	buf[14] = u8(print_len)
	buf[15] = u8(print_len >> 8)
	mut at := 16
	for b in sub_bytes {
		buf[at] = b
		at++
	}
	at += 2
	for b in print_bytes {
		buf[at] = b
		at++
	}
	handle := C.CreateFileW(w_link, rl_generic_write, 0, unsafe { nil }, rl_open_existing,
		rl_backup_and_reparse, unsafe { nil })
	assert handle != voidptr(-1), 'could not open ${link}: ${int(C.GetLastError())}'
	defer {
		C.CloseHandle(handle)
	}
	mut returned := C.DWORD(0)
	assert C.DeviceIoControl(handle, rl_fsctl_set_reparse_point, unsafe { voidptr(&buf[0]) },
		u32(buf.len), nil, 0, &returned, nil), 'could not set junction ${link}: ${int(C.GetLastError())}'
}

fn try_symlink_for_readlink(origin string, target string) bool {
	os.symlink(origin, target) or { return false }
	return true
}

fn test_readlink_on_junction_and_symlink() {
	base := os.join_path(os.vtmp_dir(), 'os_readlink_test_${os.getpid()}')
	os.rmdir_all(base) or {}
	os.mkdir_all(base)!
	defer {
		os.rmdir_all(base) or {}
	}
	target_dir := os.join_path(base, 'target_dir')
	os.mkdir(target_dir)!
	junction := os.join_path(base, 'junction')
	make_junction_for_readlink(junction, target_dir)
	assert os.is_link(junction)
	// The NT `\??\` prefix becomes the Win32 extended-length `\\?\` prefix.
	assert os.readlink(junction)! == '\\\\?\\' + target_dir.replace('/', '\\')
	// A plain directory or file is not a reparse point.
	if _ := os.readlink(target_dir) {
		assert false, 'readlink should fail on a non-link'
	}

	// Where the privilege is available, also verify a real symbolic link,
	// including a link to a target that does not exist yet.
	missing := os.join_path(base, 'missing.txt')
	file_link := os.join_path(base, 'file_link')
	if try_symlink_for_readlink(missing, file_link) {
		assert os.is_link(file_link)
		assert os.readlink(file_link)! == '\\\\?\\' + missing.replace('/', '\\')
	}
}

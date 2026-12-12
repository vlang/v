// vtest vflags: -gc none -d track_heap -nocache
// The registry helpers of vsymlink convert key paths, value names and values to UTF-16 buffers for
// the registry calls. Without a collector a buffer that is not freed stays allocated, so each test
// counts the live blocks of the size that buffer has, `(len + 1) * 2` bytes, around many calls. The
// keys are scratch keys under HKCU that the tests make and delete; the Environment key is not used.
module main

import os

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_live_count() int
fn C.RegCreateKeyExW(hkey voidptr, sub_key &u16, reserved u32, class_name &u16, options u32, access u32, security_attributes voidptr, result voidptr, disposition voidptr) i32
fn C.RegDeleteKeyW(hkey voidptr, sub_key &u16) i32

const calls = 100
const key_query_value = u32(1)
const key_set_value = u32(2)
const error_access_denied = 5

// wide_size is the size of the UTF-16 buffer that `to_wide` allocates for the ASCII text `s`.
fn wide_size(s string) u64 {
	return u64((s.len + 1) * 2)
}

// ScratchKey is a volatile key under HKCU that a test makes, and deletes when it is done.
struct ScratchKey {
	path   string
	handle voidptr
}

fn make_scratch_key(name string) !ScratchKey {
	path := 'Software\\${name}_${os.getpid()}'
	wpath := path.to_wide()
	defer { unsafe { free(wpath) } }
	mut handle := os.hkey_current_user
	code := C.RegCreateKeyExW(os.hkey_current_user, wpath, 0, 0, C.REG_OPTION_VOLATILE,
		key_query_value | key_set_value, 0, voidptr(&handle), 0)
	if code != 0 {
		return error('cannot make ${path} (error ${code})')
	}
	return ScratchKey{
		path:   path
		handle: handle
	}
}

fn (key ScratchKey) delete() {
	C.RegCloseKey(key.handle)
	wpath := key.path.to_wide()
	C.RegDeleteKeyW(os.hkey_current_user, wpath)
	unsafe { free(wpath) }
}

// open_with opens the scratch key again with only the access `access`.
fn (key ScratchKey) open_with(access u32) !voidptr {
	wpath := key.path.to_wide()
	defer { unsafe { free(wpath) } }
	mut handle := os.hkey_current_user
	code := C.RegOpenKeyExW(os.hkey_current_user, wpath, 0, access, voidptr(&handle))
	if code != 0 {
		return error('cannot open ${key.path} (error ${code})')
	}
	return handle
}

fn test_open_hkcu_key_frees_the_buffer_of_its_path() ! {
	key := make_scratch_key('VlangToWideLeakOpen')!
	defer { key.delete() }
	missing := key.path + '_missing'
	assert wide_size(key.path) != wide_size(missing)
	// The count sees a buffer: one `to_wide` of a path that long is one live block until freed.
	C.rename_heap_watch(wide_size(key.path))
	probe := key.path.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	// The scratch key reaches the success exit, a missing key the error exit.
	C.rename_heap_watch(wide_size(key.path))
	for _ in 0 .. calls {
		handle := open_hkcu_key(key.path)!
		C.RegCloseKey(handle)
	}
	opened := C.rename_heap_live_count()
	C.rename_heap_watch(wide_size(missing))
	for _ in 0 .. calls {
		open_hkcu_key(missing) or { continue }
		assert false, 'a missing key was opened'
	}
	failed := C.rename_heap_live_count()
	assert [opened, failed] == [0, 0], 'live buffers after: an existing key, a missing key'
}

fn test_get_reg_value_frees_the_buffer_of_the_value_name() ! {
	key := make_scratch_key('VlangToWideLeakGet')!
	defer { key.delete() }
	name := 'VlangValueName'
	empty_name := 'VlangEmptyValueName'
	missing_name := 'VlangMissingValueName_x'
	value := 'a value that is longer than every name here'
	set_reg_value(key.handle, name, value)!
	wempty := empty_name.to_wide()
	assert C.RegSetValueExW(key.handle, wempty, 0, u32(C.REG_EXPAND_SZ), unsafe { nil }, 0) == 0
	unsafe { free(wempty) }
	no_query := key.open_with(key_set_value)!
	defer { C.RegCloseKey(no_query) }
	assert get_reg_value(key.handle, name)! == value
	// Each exit: a value, a missing value, an empty value, and a key that refuses the query.
	C.rename_heap_watch(wide_size(name))
	for _ in 0 .. calls {
		assert get_reg_value(key.handle, name)! == value
	}
	found := C.rename_heap_live_count()
	C.rename_heap_watch(wide_size(missing_name))
	for _ in 0 .. calls {
		assert get_reg_value(key.handle, missing_name)! == ''
	}
	missing := C.rename_heap_live_count()
	C.rename_heap_watch(wide_size(empty_name))
	for _ in 0 .. calls {
		assert get_reg_value(key.handle, empty_name)! == ''
	}
	empty := C.rename_heap_live_count()
	C.rename_heap_watch(wide_size(name))
	for _ in 0 .. calls {
		get_reg_value(no_query, name) or {
			assert err.msg().contains('(error ${error_access_denied})'), err.msg()
			continue
		}
		assert false, 'a key without query access was read'
	}
	refused := C.rename_heap_live_count()
	assert [found, missing, empty, refused] == [0, 0, 0, 0], 'live buffers after: a value, a missing value, an empty value, a refused query'
}

fn test_set_reg_value_frees_the_buffers_of_the_name_and_the_value() ! {
	key := make_scratch_key('VlangToWideLeakSet')!
	defer { key.delete() }
	name := 'VlangValueName'
	value := 'a value that is longer than the name'
	assert wide_size(name) != wide_size(value)
	no_set := key.open_with(key_query_value)!
	defer { C.RegCloseKey(no_set) }
	mut counts := []int{}
	// Each buffer at each exit: the value is set, and a key that refuses the write.
	for size in [wide_size(name), wide_size(value)] {
		C.rename_heap_watch(size)
		for _ in 0 .. calls {
			set_reg_value(key.handle, name, value)!
		}
		counts << C.rename_heap_live_count()
		C.rename_heap_watch(size)
		for _ in 0 .. calls {
			set_reg_value(no_set, name, value) or { continue }
			assert false, 'a key without set access was written'
		}
		counts << C.rename_heap_live_count()
	}
	assert get_reg_value(key.handle, name)! == value
	assert counts == [0, 0, 0, 0], 'live buffers of the name (set, refused), then of the value (set, refused)'
}

fn test_send_setting_change_msg_frees_the_buffer_of_its_message() ! {
	// A section that no program knows, so the windows that get the broadcast do nothing with it.
	section := 'VlangToWideLeakTest'
	C.rename_heap_watch(wide_size(section))
	for _ in 0 .. calls {
		send_setting_change_msg(section)!
	}
	assert C.rename_heap_live_count() == 0, 'live buffers after the broadcasts'
}

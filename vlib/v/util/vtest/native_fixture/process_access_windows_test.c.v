module native_fixture

import os

// A running process that this account may not open must not read as ended. The helper gives a
// child an access list with no entries, after turning off this process's debug privilege (an
// elevated SSH session has it enabled, and it skips access checks); OpenProcess then answers
// access denied.

#include "@DIR/process_access_windows_test.h"

fn C.nf_deny_open_to_this_account(pid u32) u32
fn C.nf_handle_count() u32

const error_access_denied = u32(5)

fn test_process_has_ended_keeps_a_running_process_it_may_not_open() {
	mut child := os.new_process(r'C:\Windows\System32\PING.EXE')
	child.set_args(['-n', '60', '127.0.0.1'])
	child.set_redirect_stdio()
	child.run()
	defer {
		child.signal_kill()
		child.wait()
		child.close()
	}
	err := C.nf_deny_open_to_this_account(u32(child.pid))
	assert err == 0, 'nf_deny_open_to_this_account: Win32 error ${err}'
	// The branch under test: the open is refused as access denied, not as an invalid id.
	handle := C.OpenProcess(process_query_limited_information, false, u32(child.pid))
	assert isnil(handle), 'the child could still be opened'
	assert C.GetLastError() == error_access_denied
	assert !process_has_ended(child.pid)
}

// hold_open opens a file with a handle that does not share deletion, so nothing can remove the
// file until the handle is closed. V's own open files may be deleted.
fn hold_open(path string) voidptr {
	wide_path := path.to_wide()
	held := C.CreateFileW(wide_path, u32(C.GENERIC_READ), u32(C.FILE_SHARE_READ | C.FILE_SHARE_WRITE),
		unsafe { nil }, u32(C.OPEN_EXISTING), u32(C.FILE_ATTRIBUTE_NORMAL), unsafe { nil })
	open_error := C.GetLastError()
	// This function owns the wide path used by the Windows API.
	unsafe { free(wide_path) }
	assert held != C.INVALID_HANDLE_VALUE, 'CreateFileW: Win32 error ${open_error}'
	return held
}

fn test_remove_stale_folders_keeps_a_folder_with_a_file_that_is_held_open() {
	root := os.join_path(os.vtmp_dir(), 'native_fixture_held_folder_${os.getpid()}')
	// far above any pid in use, so no process has it
	folder := os.join_path(root, 'tool_dir_2147483644')
	os.mkdir_all(folder)!
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(folder, 'file')
	os.write_file(path, 'from an ended run')!
	held := hold_open(path)
	remove_stale_folders(root, 'tool_dir_')
	kept := os.exists(path)
	C.CloseHandle(held)
	assert kept
	// Once it is closed the same call removes it.
	remove_stale_folders(root, 'tool_dir_')
	assert !os.exists(folder)
}

fn test_remove_stale_outputs_keeps_a_file_that_is_held_open() {
	root := os.join_path(os.vtmp_dir(), 'native_fixture_held_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	// far above any pid in use, so no process has it
	path := os.join_path(root, 'tool_v_2147483644.exe')
	os.write_file(path, 'from an ended run')!
	held := hold_open(path)
	remove_stale_outputs(root, 'tool_v_')
	kept := os.exists(path)
	C.CloseHandle(held)
	assert kept
	// Once it is closed the same call removes it.
	remove_stale_outputs(root, 'tool_v_')
	assert !os.exists(path)
}

// check_exited_child runs a child that exits with `code` and holds a handle to it, so that its pid
// stays taken and can still be opened after it has ended.
fn check_exited_child(code int, reads_as_ended bool) {
	mut child := os.new_process(r'C:\Windows\System32\cmd.exe')
	child.set_args(['/c', 'exit', '${code}'])
	child.set_redirect_stdio()
	child.run()
	held := C.OpenProcess(process_query_limited_information, false, u32(child.pid))
	child.wait()
	child.close()
	ended := process_has_ended(child.pid)
	before := int(C.nf_handle_count())
	for _ in 0 .. 200 {
		process_has_ended(child.pid)
	}
	after := int(C.nf_handle_count())
	C.CloseHandle(held)
	assert !isnil(held)
	assert before > 0 && after > 0
	assert child.code == code
	assert ended == reads_as_ended, 'exit code ${code}'
	// Other threads of this process may open a few handles meanwhile, but not one per call.
	assert after - before < 100, '${after - before} handles were left open'
}

fn test_process_has_ended_reads_the_exit_code_of_a_process_it_can_open() {
	check_exited_child(0, true)
	check_exited_child(1, true)
	// 259 is STILL_ACTIVE, so such a process cannot be told from a running one.
	check_exited_child(259, false)
}

fn test_has_exit_code_is_false_for_a_handle_that_may_not_read_it() {
	synchronize := u32(0x00100000) // lets the handle be waited on, nothing else
	mut child := os.new_process(r'C:\Windows\System32\cmd.exe')
	child.set_args(['/c', 'exit', '0'])
	child.set_redirect_stdio()
	child.run()
	wait_only := C.OpenProcess(synchronize, false, u32(child.pid))
	readable := C.OpenProcess(process_query_limited_information, false, u32(child.pid))
	child.wait()
	child.close()
	from_wait_only := has_exit_code(wait_only)
	from_readable := has_exit_code(readable)
	C.CloseHandle(wait_only)
	C.CloseHandle(readable)
	assert !isnil(wait_only) && !isnil(readable)
	assert from_readable
	assert !from_wait_only
}

module filelock

import os

// Preserve the SDK calling convention and pointer types at the indirect call.
#define v_filelock_test_handle_count(address, process, count) (((BOOL (WINAPI *)(HANDLE, PDWORD))(address))((process), (PDWORD)(count)))

fn C.v_filelock_test_handle_count(address voidptr, process voidptr, count &u32) i32

fn lock_test_handle_count() u32 {
	// The bundled TCC import library omits GetProcessHandleCount.
	kernel32 := C.GetModuleHandleA(c'kernel32.dll')
	assert kernel32 != 0
	address := C.GetProcAddress(kernel32, c'GetProcessHandleCount')
	assert address != unsafe { nil }
	mut count := u32(0)
	assert C.v_filelock_test_handle_count(address, C.GetCurrentProcess(), &count) != 0
	return count
}

fn lock_test_folder(name string) string {
	root := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { assert false, 'mkdir_all(${root}): ${err}' }
	return root
}

fn test_a_file_lock_releases_its_handle() {
	root := lock_test_folder('filelock_handles')
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'locked.txt')
	os.write_file(path, 'locked') or {
		assert false, 'write_file: ${err}'
		return
	}
	mut first := new_file(path)
	assert first.try_acquire()
	assert first.release()
	before := lock_test_handle_count()
	for _ in 0 .. 24 {
		mut l := new_file(path)
		assert l.try_acquire()
		assert l.release()
	}
	after := lock_test_handle_count()
	assert after == before, 'filelock leaked handles: before=${before}, after=${after}'
}

fn test_closing_a_lock_that_holds_nothing_leaves_its_lock_file_alone() {
	root := lock_test_folder('filelock_close_unheld')
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'held_elsewhere.lock')
	os.write_file(path, 'another holder') or {
		assert false, 'write_file: ${err}'
		return
	}
	// `release` checks the handle itself; `close_lock` must also do nothing for a lock that
	// never acquired, or it deletes a lock file it does not own.
	mut l := new(path)
	l.close_lock()
	assert os.read_file(path) or { '' } == 'another holder'
}

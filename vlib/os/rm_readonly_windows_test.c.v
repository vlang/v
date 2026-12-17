import os

// force_fallback is the define that makes os.rmdir skip FileDispositionInfoEx, as on a file system
// without POSIX deletion; test_the_fallback_passes_this_file runs this file again with it.
const force_fallback = 'v_os_force_disposition_fallback'

// current_account returns the account this test runs as, in the form icacls takes.
fn current_account() string {
	who := os.exec(['whoami'])
	assert who.exit_code == 0, who.output
	return who.output.trim_space()
}

// unlock_fixture takes away this account's denials and the attributes of `path` and, when it is
// a directory and not a link, of everything under it. It never enters a link: `attrib /S` and
// `icacls /T` do, and would change what a link points to.
fn unlock_fixture(path string, who string) {
	os.exec(['icacls', path, '/L', '/remove:d', who, '/C', '/Q'])
	wpath := path.to_wide()
	C.SetFileAttributesW(wpath, u32(C.FILE_ATTRIBUTE_NORMAL))
	// This helper owns the wide path used by the Windows API.
	unsafe { free(wpath) }
	if os.is_dir(path) && !os.is_link(path) {
		for name in os.ls(path) or { []string{} } {
			unlock_fixture(os.join_path(path, name), who)
		}
	}
}

// clear_fixture removes `path` and everything under it without the os functions under test: it
// unlocks it, then deletes with cmd's rd and del, which do not follow junctions or symbolic links.
fn clear_fixture(path string) {
	if !os.exists(path) && !os.is_link(path) {
		return
	}
	unlock_fixture(path, current_account())
	os.exec(['cmd', '/c', 'rd', '/s', '/q', path])
	os.exec(['cmd', '/c', 'del', '/f', '/q', '/a', path])
	assert !os.exists(path) && !os.is_link(path), 'clear_fixture left ${path}'
}

// fresh returns a path in the test session folder named after `name` and this process, and
// removes whatever an earlier run left there.
fn fresh(name string) string {
	path := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	clear_fixture(path)
	return path
}

// testsuite_end removes every fixture of this process, also those of a test whose failed assert
// ended it before its defer ran.
fn testsuite_end() {
	suffix := '_${os.getpid()}'
	for name in os.ls(os.vtmp_dir()) or { []string{} } {
		if name.starts_with('os_rm') && (name.ends_with(suffix) || name.ends_with(suffix + '.txt')) {
			clear_fixture(os.join_path(os.vtmp_dir(), name))
		}
	}
}

// make_junction makes a junction at `link` that points to `target`; it needs no extra right.
fn make_junction(link string, target string) {
	made := os.exec(['cmd', '/c', 'mklink', '/J', link, target])
	assert made.exit_code == 0, made.output
}

// directory_links makes, under `base`, a junction to `target` and, where this account may
// create one, a directory symbolic link to it, and returns the links made.
fn directory_links(base string, target string, test_name string) []string {
	mut links := []string{}
	junction := os.join_path(base, 'junction')
	make_junction(junction, target)
	links << junction
	symlink := os.join_path(base, 'symlink')
	if _ := os.symlink(target, symlink) {
		links << symlink
	} else {
		eprintln('${test_name}: the symlink cell is left out, cannot create a directory symlink: ${err}')
	}
	return links
}

// attributes_of returns the Windows attributes of `path`, as GetFileAttributesW reports them.
fn attributes_of(path string) u32 {
	wpath := path.to_wide()
	defer {
		// This helper owns the wide path used by the Windows API.
		unsafe { free(wpath) }
	}
	return C.GetFileAttributesW(wpath)
}

// set_attributes_of sets the Windows attributes of `path` and asserts that it worked.
fn set_attributes_of(path string, attrs u32) {
	wpath := path.to_wide()
	defer {
		// This helper owns the wide path used by the Windows API.
		unsafe { free(wpath) }
	}
	assert C.SetFileAttributesW(wpath, attrs), path
}

// hold_without_delete_sharing opens `path` itself (not a link's target) for reading, sharing
// read and write but not delete, so that an open asking DELETE is refused with 32.
fn hold_without_delete_sharing(path string) voidptr {
	wpath := path.to_wide()
	defer {
		// This helper owns the wide path used by the Windows API.
		unsafe { free(wpath) }
	}
	// An attributes-only handle is exempt from share checks, so request GENERIC_READ.
	handle := C.CreateFileW(wpath, u32(C.GENERIC_READ), u32(C.FILE_SHARE_READ | C.FILE_SHARE_WRITE),
		unsafe { nil }, u32(C.OPEN_EXISTING), u32(C.FILE_FLAG_BACKUP_SEMANTICS | C.FILE_FLAG_OPEN_REPARSE_POINT),
		unsafe { nil })
	assert handle != C.INVALID_HANDLE_VALUE, path
	return handle
}

// deny_rights adds an ACL entry to `path` that denies `rights` (icacls letters) to this account.
fn deny_rights(path string, rights string) {
	made := os.exec(['icacls', path, '/deny', '${current_account()}:(${rights})'])
	assert made.exit_code == 0, made.output
}

// Run the single test file directly. Sending each define through `v test`
// also rebuilds the test runner for each of the six variants.
fn run_disposition_tests(define string, filter string) {
	binary := os.join_path(os.vtmp_dir(), 'disposition_${os.getpid()}.exe')
	defer { os.rm(binary) or {} }
	res := os.exec([@VEXE, '-cc', @CCOMPILER, '-d', define, '-run-only', filter, '-o', binary,
		'run', @FILE])
	assert res.exit_code == 0, '${define}: ${res.output}'
}

fn test_the_fallback_passes_this_file() {
	$if v_os_force_disposition_fallback ? {
		return
	}
	// The fallback (clear the read-only flag, FileDispositionInfo, put the attributes back) runs
	// only where FileDispositionInfoEx is refused, which NTFS never does: run every test here
	// again with the define that makes os.rmdir take it.
	run_disposition_tests(force_fallback, 'test_*')
}

fn test_rm_restores_read_only_file_attributes_after_a_sharing_failure() {
	target := fresh('os_rm_locked_attributes') + '.txt'
	clear_fixture(target)
	os.write_file(target, 'kept')!
	defer {
		clear_fixture(target)
	}
	attrs := u32(C.FILE_ATTRIBUTE_READONLY | C.FILE_ATTRIBUTE_HIDDEN | C.FILE_ATTRIBUTE_ARCHIVE)
	set_attributes_of(target, attrs)
	mut file := os.open(target)!
	defer {
		file.close()
	}
	os.rm(target) or {
		assert os.is_permission_denied(err), err.msg()
		assert attributes_of(target) == attrs
		return
	}
	assert false, 'removing an open file should fail'
}

fn test_rm_does_not_change_directory_attributes() {
	target := fresh('os_rm_directory_attributes')
	os.mkdir_all(target)!
	defer {
		clear_fixture(target)
	}
	set_attributes_of(target, u32(C.FILE_ATTRIBUTE_READONLY | C.FILE_ATTRIBUTE_HIDDEN))
	attrs := attributes_of(target)
	os.rm(target) or {
		assert os.is_permission_denied(err), err.msg()
		assert attributes_of(target) == attrs
		return
	}
	assert false, 'os.rm should refuse a directory'
}

fn test_rm_removes_a_read_only_directory_link_without_touching_its_target() {
	base := fresh('os_rm_read_only_dir_link')
	target := os.join_path(base, 'target')
	os.mkdir_all(target)!
	defer {
		clear_fixture(base)
	}
	target_attrs := attributes_of(target)
	assert target_attrs & u32(C.FILE_ATTRIBUTE_READONLY) == 0
	for link in directory_links(base, target, @FN) {
		// SetFileAttributesW changes the link itself, not the directory it points to.
		set_attributes_of(link, u32(C.FILE_ATTRIBUTE_READONLY | C.FILE_ATTRIBUTE_HIDDEN))
		os.rm(link) or { assert false, '${link}: ${err}' }
		assert !os.is_link(link), link
		assert os.is_dir(target), link
		assert attributes_of(target) == target_attrs, link
	}
}

fn test_rm_keeps_read_only_directory_link_attributes_when_its_open_is_refused() {
	base := fresh('os_rm_locked_dir_link')
	target := os.join_path(base, 'target')
	os.mkdir_all(target)!
	defer {
		clear_fixture(base)
	}
	for link in directory_links(base, target, @FN) {
		set_attributes_of(link, u32(C.FILE_ATTRIBUTE_READONLY | C.FILE_ATTRIBUTE_HIDDEN))
		attrs := attributes_of(link)
		// Holding the link open without FILE_SHARE_DELETE makes the removal's open fail.
		handle := hold_without_delete_sharing(link)
		// Closed when the test returns, before the fixture is cleared, a failed assert included: a
		// handle left open keeps the link from being removed.
		defer {
			C.CloseHandle(handle)
		}
		os.rm(link) or {
			assert err.code() == 32, '${link}: ${err.msg()}' // ERROR_SHARING_VIOLATION
			assert os.is_link(link), link
			assert attributes_of(link) == attrs, link
			continue
		}
		assert false, 'removing an open directory link should fail: ${link}'
	}
}

fn test_rmdir_and_rm_remove_a_dangling_directory_link() {
	base := fresh('os_rmdir_dangling_link')
	target := os.join_path(base, 'target')
	os.mkdir_all(target)!
	defer {
		clear_fixture(base)
	}
	by_rmdir := os.join_path(base, 'by_rmdir')
	by_rm := os.join_path(base, 'by_rm')
	make_junction(by_rmdir, target)
	make_junction(by_rm, target)
	gone := os.exec(['cmd', '/c', 'rd', target])
	assert gone.exit_code == 0, gone.output
	os.rmdir(by_rmdir) or { assert false, err.msg() }
	assert !os.is_link(by_rmdir)
	os.rm(by_rm) or { assert false, err.msg() }
	assert !os.is_link(by_rm)
}

fn test_rmdir_removes_an_empty_directory_whatever_its_attributes() {
	base := fresh('os_rmdir_attributes')
	os.mkdir_all(base)!
	defer {
		clear_fixture(base)
	}
	read_only := u32(C.FILE_ATTRIBUTE_READONLY)
	hidden := u32(C.FILE_ATTRIBUTE_HIDDEN)
	system := u32(C.FILE_ATTRIBUTE_SYSTEM)
	for i, attrs in [u32(0), read_only, read_only | hidden, hidden, system, read_only | system,
		read_only | hidden | system] {
		dir := os.join_path(base, 'dir_${i}')
		os.mkdir(dir)!
		if attrs != 0 {
			set_attributes_of(dir, attrs)
		}
		os.rmdir(dir) or { assert false, 'attributes 0x${attrs:x}: ${err}' }
		assert !os.exists(dir), 'attributes 0x${attrs:x}'
	}
}

fn test_rmdir_accepts_a_trailing_separator() {
	dir := fresh('os_rmdir_trailing_separator')
	os.mkdir_all(dir)!
	defer {
		clear_fixture(dir)
	}
	set_attributes_of(dir, u32(C.FILE_ATTRIBUTE_READONLY))
	os.rmdir(dir + '\\') or { assert false, err.msg() }
	assert !os.exists(dir)
}

fn test_rmdir_matches_the_name_without_regard_to_case() {
	dir := fresh('os_rmdir_case')
	os.mkdir_all(dir)!
	defer {
		clear_fixture(dir)
	}
	set_attributes_of(dir, u32(C.FILE_ATTRIBUTE_READONLY))
	// RemoveDirectoryW finds `OS_RMDIR_CASE_<pid>` for `os_rmdir_case_<pid>` on a volume that
	// ignores case, as NTFS does by default.
	os.rmdir(os.join_path(os.dir(dir), os.file_name(dir).to_upper())) or { assert false, err.msg() }
	assert !os.exists(dir)
}

fn test_rmdir_reports_a_missing_path() {
	dir := fresh('os_rmdir_missing')
	os.rmdir(dir) or {
		assert err.code() == 2, err.msg() // ERROR_FILE_NOT_FOUND
		return
	}
	assert false, 'removing a missing directory should fail'
}

fn test_rmdir_keeps_the_attributes_of_a_read_only_directory_it_cannot_remove() {
	dir := fresh('os_rmdir_not_empty')
	os.mkdir_all(dir)!
	defer {
		clear_fixture(dir)
	}
	os.write_file(os.join_path(dir, 'kept.txt'), 'kept')!
	attrs := u32(C.FILE_ATTRIBUTE_READONLY | C.FILE_ATTRIBUTE_HIDDEN)
	set_attributes_of(dir, attrs)
	os.rmdir(dir) or {
		assert err.code() == 145, err.msg() // ERROR_DIR_NOT_EMPTY
		assert attributes_of(dir) & ~u32(C.FILE_ATTRIBUTE_DIRECTORY) == attrs
		return
	}
	assert false, 'removing a directory that is not empty should fail'
}

fn test_rmdir_keeps_read_only_directory_attributes_when_its_open_is_refused() {
	dir := fresh('os_rmdir_locked')
	os.mkdir_all(dir)!
	defer {
		clear_fixture(dir)
	}
	attrs := u32(C.FILE_ATTRIBUTE_READONLY | C.FILE_ATTRIBUTE_HIDDEN)
	set_attributes_of(dir, attrs)
	// Holding the directory open without FILE_SHARE_DELETE makes the removal's open fail.
	handle := hold_without_delete_sharing(dir)
	defer {
		C.CloseHandle(handle)
	}
	os.rmdir(dir) or {
		assert err.code() == 32, err.msg() // ERROR_SHARING_VIOLATION
		assert os.is_dir(dir)
		assert attributes_of(dir) & ~u32(C.FILE_ATTRIBUTE_DIRECTORY) == attrs
		return
	}
	assert false, 'removing an open directory should fail'
}

fn test_rmdir_removes_a_read_only_directory_link_without_touching_its_target() {
	base := fresh('os_rmdir_read_only_links')
	target := os.join_path(base, 'target')
	os.mkdir_all(target)!
	defer {
		clear_fixture(base)
	}
	// The target is read-only too, so a change to it would show.
	set_attributes_of(target, u32(C.FILE_ATTRIBUTE_READONLY))
	target_attrs := attributes_of(target)
	for link in directory_links(base, target, @FN) {
		set_attributes_of(link, u32(C.FILE_ATTRIBUTE_READONLY | C.FILE_ATTRIBUTE_HIDDEN))
		os.rmdir(link) or { assert false, '${link}: ${err}' }
		assert !os.is_link(link), link
		assert !os.exists(link), link
		assert os.is_dir(target), link
		assert attributes_of(target) == target_attrs, link
	}
}

fn test_rmdir_all_removes_a_tree_of_read_only_directories() {
	root := fresh('os_rmdir_all_read_only')
	inner := os.join_path(root, 'inner')
	os.mkdir_all(inner)!
	defer {
		clear_fixture(root)
	}
	os.write_file(os.join_path(inner, 'file.txt'), 'x')!
	read_only := u32(C.FILE_ATTRIBUTE_READONLY)
	set_attributes_of(os.join_path(inner, 'file.txt'), read_only)
	set_attributes_of(inner, read_only | u32(C.FILE_ATTRIBUTE_HIDDEN))
	set_attributes_of(root, read_only)
	os.rmdir_all(root) or { assert false, err.msg() }
	assert !os.exists(root)
}

fn test_rmdir_removes_a_directory_whose_attributes_may_not_be_written() {
	dir := fresh('os_rmdir_no_write_attributes')
	os.mkdir_all(dir)!
	defer {
		clear_fixture(dir)
	}
	deny_rights(dir, 'WA')
	os.rmdir(dir) or { assert false, err.msg() }
	assert !os.exists(dir)
}

fn test_rmdir_keeps_a_read_only_directory_whose_attributes_may_not_be_written() {
	dir := fresh('os_rmdir_read_only_no_write_attributes')
	os.mkdir_all(dir)!
	defer {
		clear_fixture(dir)
	}
	attrs := u32(C.FILE_ATTRIBUTE_READONLY | C.FILE_ATTRIBUTE_HIDDEN)
	set_attributes_of(dir, attrs)
	deny_rights(dir, 'WA')
	os.rmdir(dir) or {
		assert err.code() == 5, err.msg() // ERROR_ACCESS_DENIED
		assert os.is_dir(dir)
		assert attributes_of(dir) & ~u32(C.FILE_ATTRIBUTE_DIRECTORY) == attrs
		return
	}
	assert false, 'a read-only directory whose attributes may not be written should stay'
}

fn test_rmdir_keeps_a_directory_that_may_not_be_deleted() {
	base := fresh('os_rmdir_no_delete')
	dir := os.join_path(base, 'dir')
	probe := os.join_path(base, 'probe')
	os.mkdir_all(dir)!
	os.mkdir_all(probe)!
	defer {
		clear_fixture(base)
	}
	attrs := u32(C.FILE_ATTRIBUTE_READONLY)
	set_attributes_of(dir, attrs)
	// NTFS grants DELETE also when the parent grants FILE_DELETE_CHILD, whatever the object's own
	// ACL says ([MS-FSA] 2.1.5.1.2.1), and the temporary folder usually gives this account full
	// control, which includes it: deny FILE_DELETE_CHILD on `base`, so that only the denial counts.
	deny_rights(base, 'DC')
	deny_rights(dir, 'DE')
	deny_rights(probe, 'DE')
	// RemoveDirectoryW refuses `probe`, which is not read-only, only when the fixture denies its
	// deletion and no enabled privilege (SeRestorePrivilege) of this process overrides that.
	wprobe := probe.to_wide()
	probe_removed := C.RemoveDirectoryW(wprobe)
	probe_code := C.GetLastError()
	// The test owns the wide path used by the Windows API.
	unsafe { free(wprobe) }
	assert !probe_removed && probe_code == 5, 'the fixture does not deny deletion: ${probe_code}'
	os.rmdir(dir) or {
		assert err.code() == 5, err.msg() // ERROR_ACCESS_DENIED
		assert os.is_dir(dir)
		assert attributes_of(dir) & ~u32(C.FILE_ATTRIBUTE_DIRECTORY) == attrs
		return
	}
	assert false, 'a directory whose ACL denies DELETE should stay'
}

fn test_rmdir_removes_a_link_whose_attributes_may_not_be_written_without_touching_its_target() {
	base := fresh('os_rmdir_link_no_write_attributes')
	target := os.join_path(base, 'target')
	junction := os.join_path(base, 'junction')
	os.mkdir_all(target)!
	defer {
		clear_fixture(base)
	}
	make_junction(junction, target)
	// /L puts the entry on the junction itself, so the removal's own open is refused and
	// RemoveDirectoryW, which asks fewer rights, removes it; an open that followed the junction
	// would reach the empty target and delete it.
	denied := os.exec(['icacls', junction, '/L', '/deny', '${current_account()}:(WA)'])
	assert denied.exit_code == 0, denied.output
	os.rmdir(junction) or { assert false, err.msg() }
	assert !os.is_link(junction)
	assert !os.exists(junction)
	assert os.is_dir(target)
}

fn test_rmdir_takes_a_held_directory_out_of_its_parent_at_once() {
	parent := fresh('os_rmdir_held')
	child := os.join_path(parent, 'child')
	os.mkdir_all(child)!
	defer {
		clear_fixture(parent)
	}
	wpath := child.to_wide()
	defer {
		// The test owns the wide path used by the Windows APIs.
		unsafe { free(wpath) }
	}
	// Another party holds the child open, sharing everything, with access to delete it and to add
	// files: the removal's open must share both, and the name must leave the parent at once.
	handle := C.CreateFileW(wpath, u32(0x00010002), u32(C.FILE_SHARE_READ | C.FILE_SHARE_WRITE | C.FILE_SHARE_DELETE),
		unsafe { nil }, u32(C.OPEN_EXISTING), u32(C.FILE_FLAG_BACKUP_SEMANTICS), unsafe { nil })
	assert handle != C.INVALID_HANDLE_VALUE
	defer {
		C.CloseHandle(handle)
	}
	os.rmdir(child) or { assert false, err.msg() }
	$if v_os_force_disposition_fallback ? {
		// Without POSIX deletion the held child stays in its parent until it is closed, as with
		// RemoveDirectoryW on such file systems. This also shows that the define took effect.
		os.rmdir(parent) or {
			assert err.code() == 145, err.msg() // ERROR_DIR_NOT_EMPTY
			return
		}
		assert false, 'under -d ${force_fallback} the held child should still be in its parent'
	} $else {
		os.rmdir(parent) or { assert false, 'the held child still blocks its parent: ${err}' }
		assert !os.exists(parent)
	}
}

fn test_rmdir_refuses_a_read_only_file_and_keeps_its_attributes() {
	file := fresh('os_rmdir_read_only_file') + '.txt'
	clear_fixture(file)
	os.write_file(file, 'kept')!
	defer {
		clear_fixture(file)
	}
	attrs := u32(C.FILE_ATTRIBUTE_READONLY | C.FILE_ATTRIBUTE_HIDDEN)
	set_attributes_of(file, attrs)
	os.rmdir(file) or {
		assert err.code() == 267, err.msg() // ERROR_DIRECTORY
		assert os.read_file(file)! == 'kept'
		assert attributes_of(file) == attrs
		return
	}
	assert false, 'os.rmdir should refuse a file'
}

fn test_rmdir_reports_a_file_it_may_not_open_as_not_a_directory() {
	base := fresh('os_rmdir_refused_file')
	os.mkdir_all(base)!
	defer {
		clear_fixture(base)
	}
	held := os.join_path(base, 'held.txt')
	os.write_file(held, 'held')!
	handle := hold_without_delete_sharing(held)
	defer {
		C.CloseHandle(handle)
	}
	no_delete := os.join_path(base, 'no_delete.txt')
	os.write_file(no_delete, 'no delete')!
	deny_rights(no_delete, 'DE')
	for file, content in {
		held:      'held'
		no_delete: 'no delete'
	} {
		// RemoveDirectoryW reports any file as not a directory, whatever refuses the open.
		os.rmdir(file) or {
			assert err.code() == 267, '${file}: ${err.msg()}' // ERROR_DIRECTORY
			assert os.read_file(file)! == content
			continue
		}
		assert false, 'os.rmdir should refuse a file: ${file}'
	}
}

fn test_rmdir_does_not_open_a_named_pipe() {
	name := '\\\\.\\pipe\\v_os_rmdir_${os.getpid()}'
	wname := name.to_wide()
	defer {
		// The test owns the wide path used by the Windows APIs.
		unsafe { free(wname) }
	}
	// PIPE_ACCESS_DUPLEX; PIPE_NOWAIT, so that ConnectNamedPipe says at once whether a client came.
	server := C.CreateNamedPipeW(wname, 3, 1, 1, 512, 512, 0, unsafe { nil })
	assert server != C.INVALID_HANDLE_VALUE
	defer {
		C.CloseHandle(server)
	}
	C.ConnectNamedPipe(server, unsafe { nil })
	assert C.GetLastError() == 536 // ERROR_PIPE_LISTENING: no client yet
	os.rmdir(name) or { assert err.code() == 2, err.msg() } // ERROR_FILE_NOT_FOUND, as on base
	C.ConnectNamedPipe(server, unsafe { nil })
	assert C.GetLastError() == 536, 'os.rmdir connected to the pipe as a client'
}

fn test_rmdir_refuses_a_file_symlink_and_keeps_its_target() {
	base := fresh('os_rmdir_file_symlink')
	os.mkdir_all(base)!
	defer {
		clear_fixture(base)
	}
	target := os.join_path(base, 'target.txt')
	os.write_file(target, 'kept')!
	link := os.join_path(base, 'link.txt')
	os.symlink(target, link) or {
		eprintln('${@FN}: left out, cannot create a file symlink: ${err}')
		return
	}
	os.rmdir(link) or {
		assert err.code() == 267, err.msg() // ERROR_DIRECTORY
		assert os.is_link(link)
		assert os.read_file(target)! == 'kept'
		return
	}
	assert false, 'os.rmdir should refuse a file symlink'
}

// The pinned TCC import library has no K32GetProcessMemoryInfo: it is called through its address,
// looked up at run time.
#define v_test_memory_info(address, process, counters, size) (((BOOL (WINAPI *)(HANDLE, PVOID, DWORD))(address))((process), (counters), (size)))

fn C.v_test_memory_info(address voidptr, process voidptr, counters voidptr, size u32) i32
fn C.FindFirstChangeNotificationW(path &u16, watch_subtree bool, filter u32) voidptr
fn C.FindCloseChangeNotification(handle voidptr) bool

// kernel32_address returns the address of the kernel32 function `name`.
fn kernel32_address(name string) voidptr {
	address := C.GetProcAddress(C.GetModuleHandleA(c'kernel32.dll'), name.str)
	assert address != unsafe { nil }, name
	return address
}

// MemoryCounters is PROCESS_MEMORY_COUNTERS_EX: two DWORDs, then nine SIZE_T counters.
struct MemoryCounters {
	cb                              u32
	page_fault_count                u32
	peak_working_set_size           uint
	working_set_size                uint
	quota_peak_paged_pool_usage     uint
	quota_paged_pool_usage          uint
	quota_peak_non_paged_pool_usage uint
	quota_non_paged_pool_usage      uint
	pagefile_usage                  uint
	peak_pagefile_usage             uint
	private_usage                   uint
}

// private_bytes returns the memory this process has committed for itself.
fn private_bytes() u64 {
	counters := MemoryCounters{}
	assert C.v_test_memory_info(kernel32_address('K32GetProcessMemoryInfo'), C.GetCurrentProcess(),
		voidptr(&counters), u32(sizeof(counters))) != 0
	return u64(counters.private_usage)
}

fn test_rmdir_opens_a_relative_path_from_the_current_directory_itself() {
	base := fresh('os_rmdir_moved_cwd')
	first := os.join_path(base, 'first')
	second := os.join_path(base, 'second')
	link := os.join_path(base, 'link')
	os.mkdir_all(os.join_path(first, 'child'))!
	os.mkdir_all(os.join_path(second, 'child'))!
	old_cwd := os.getwd()
	defer {
		os.chdir(old_cwd) or { panic(err) }
		clear_fixture(base)
	}
	make_junction(link, first)
	os.chdir(link)!
	// The current directory is `first` itself, reached through the junction. Point the junction at
	// `second`: RemoveDirectoryW opens `child` from the handle of the current directory, so it
	// removes first\child; a path rebuilt from the text `link\child` would reach second\child.
	unlinked := os.exec(['cmd', '/c', 'rd', link])
	assert unlinked.exit_code == 0, unlinked.output
	make_junction(link, second)
	os.rmdir('child') or { assert false, err.msg() }
	assert !os.exists(os.join_path(first, 'child'))
	assert os.is_dir(os.join_path(second, 'child'))
}

fn test_rmdir_removes_a_read_only_directory_given_by_a_relative_path() {
	base := fresh('os_rmdir_relative_read_only')
	os.mkdir_all(os.join_path(base, 'parent', 'nested'))!
	os.mkdir_all(os.join_path(base, 'plain'))!
	old_cwd := os.getwd()
	defer {
		os.chdir(old_cwd) or { panic(err) }
		clear_fixture(base)
	}
	os.chdir(base)!
	// Each spelling reaches the directory through the handle of the current directory; a read-only
	// directory is removed only by that open, as RemoveDirectoryW refuses it.
	for rel in ['plain', 'parent\\nested', '.\\parent'] {
		set_attributes_of(rel, u32(C.FILE_ATTRIBUTE_READONLY))
		os.rmdir(rel) or { assert false, '${rel}: ${err.msg()}' }
		assert !os.exists(os.join_path(base, rel)), rel
	}
	assert os.ls(base)! == []
}

fn test_rmdir_removes_a_read_only_directory_another_program_reads() {
	dir := fresh('os_rmdir_read_held')
	os.mkdir_all(dir)!
	defer {
		clear_fixture(dir)
	}
	set_attributes_of(dir, u32(C.FILE_ATTRIBUTE_READONLY))
	wpath := dir.to_wide()
	// A reader that shares the directory with everyone, as RemoveDirectoryW's own open does. Read
	// access counts for the share check, where an attributes-only handle would not.
	holder := C.CreateFileW(wpath, u32(C.GENERIC_READ), u32(C.FILE_SHARE_READ | C.FILE_SHARE_WRITE | C.FILE_SHARE_DELETE),
		unsafe { nil }, u32(C.OPEN_EXISTING), u32(C.FILE_FLAG_BACKUP_SEMANTICS), unsafe { nil })
	// The test owns the wide path used by the Windows API.
	unsafe { free(wpath) }
	assert holder != C.INVALID_HANDLE_VALUE
	mut failure := ''
	os.rmdir(dir) or { failure = err.msg() }
	C.CloseHandle(holder)
	assert failure == ''
	assert !os.exists(dir)
}

fn test_rmdir_reports_what_remove_directory_reports_for_a_path_it_cannot_convert() {
	base := fresh('os_rmdir_unconvertible')
	os.mkdir_all(base)!
	defer {
		clear_fixture(base)
	}
	long := os.join_path(base, 'x'.repeat(40000))
	for path in ['', ' ', '   ', os.join_path(base, 'missing', 'nul'), long, '\\\\?\\' + long] {
		wpath := path.to_wide()
		expected := if C.RemoveDirectoryW(wpath) { 0 } else { int(C.GetLastError()) }
		// The test owns the wide path used by the Windows API.
		unsafe { free(wpath) }
		assert expected != 0, 'RemoveDirectoryW removed ${path#[..80]}'
		os.rmdir(path) or {
			assert err.code() == expected, '${path#[..80]}: ${err.msg()}'
			continue
		}
		assert false, 'os.rmdir removed ${path#[..80]}'
	}
}

fn test_rmdir_does_not_touch_a_read_only_directory_it_cannot_remove() {
	$if v_os_force_disposition_fallback ? {
		// The fallback clears the read-only flag and puts it back.
		return
	}
	base := fresh('os_rmdir_untouched')
	dir := os.join_path(base, 'dir')
	os.mkdir_all(dir)!
	defer {
		clear_fixture(base)
	}
	os.write_file(os.join_path(dir, 'entry.txt'), 'kept')!
	set_attributes_of(dir, u32(C.FILE_ATTRIBUTE_READONLY))
	// Any attribute change to an entry of `base` signals this handle, even one put back after.
	wbase := base.to_wide()
	watch := C.FindFirstChangeNotificationW(wbase, false, 0x4) // FILE_NOTIFY_CHANGE_ATTRIBUTES
	// The test owns the wide path used by the Windows API.
	unsafe { free(wbase) }
	assert watch != C.INVALID_HANDLE_VALUE
	defer {
		C.FindCloseChangeNotification(watch)
	}
	os.rmdir(dir) or {
		assert err.code() == 145, err.msg() // ERROR_DIR_NOT_EMPTY
		// Only the fallback's triggers may lead to an attribute change.
		assert C.WaitForSingleObject(watch, 500) == 258, // WAIT_TIMEOUT
		'the attributes of ${dir} changed'
		return
	}
	assert false, 'os.rmdir removed a directory that is not empty'
}

fn test_rmdir_takes_the_fallback_only_for_its_triggers() {
	forced := $d('v_os_force_disposition_code', 0)
	if forced == 0 {
		$if v_os_force_disposition_fallback ? {
			return
		}
		// No local file system refuses FileDispositionInfoEx with 50 or 1: run this test again with
		// os.rmdir taking each code as that call's error, a trigger or not.
		for code in [87, 50, 1, 5, 32] {
			run_disposition_tests('v_os_force_disposition_code=${code}', @FN)
		}
		return
	}
	dir := fresh('os_rmdir_forced_${forced}')
	os.mkdir_all(dir)!
	defer {
		clear_fixture(dir)
	}
	set_attributes_of(dir, u32(C.FILE_ATTRIBUTE_READONLY))
	if forced in [87, 50, 1] {
		// The fallback clears the read-only flag and marks the directory the older way.
		os.rmdir(dir) or { assert false, '${forced}: ${err.msg()}' }
		assert !os.exists(dir)
		return
	}
	os.rmdir(dir) or {
		assert err.code() == forced, err.msg()
		assert attributes_of(dir) & ~u32(C.FILE_ATTRIBUTE_DIRECTORY) == u32(C.FILE_ATTRIBUTE_READONLY)
		return
	}
	assert false, '${forced} is not a trigger, yet os.rmdir removed the directory'
}

fn test_rmdir_frees_the_names_it_converts() {
	$if !gcboehm ? {
		// Without the collector, the strings of every call stay allocated too, and they hide what
		// this test measures.
		eprintln('${@FN}: left out, it needs the garbage collector')
		return
	}
	base := fresh('os_rmdir_no_leak')
	os.mkdir_all(base)!
	defer {
		clear_fixture(base)
	}
	// A missing path near MAX_PATH: each call converts it to a name of about 500 bytes, which a
	// missing free would leave behind 20000 times, about 10 MB.
	missing := os.join_path(base, 'm'.repeat(240 - base.len))
	for _ in 0 .. 1000 {
		os.rmdir(missing) or {}
	}
	before := private_bytes()
	for _ in 0 .. 20000 {
		os.rmdir(missing) or {}
	}
	grown := i64(private_bytes()) - i64(before)
	assert grown < 4 * 1024 * 1024, 'private memory grew by ${grown} bytes'
}

module native_fixture

import os

#include <unistd.h>

fn C.setuid(uid u32) i32
fn C._exit(status i32)

// far above any pid limit, so no process has it
const absent_pid = 2147483644
const unprivileged_uid = u32(65534)
const setuid_refused = i32(2)

// missing_rights_error checks what an account without rights must see: pid 1 (init, another
// account's process) has not ended, and the leftovers of an ended run (a file and a folder) stay
// in a working folder that this account may not change. It returns what went wrong, or an empty
// string.
fn missing_rights_error(leftover string, prefix string, leftover_folder string, folder_prefix string) string {
	if process_has_ended(1) {
		return 'pid 1 reads as ended'
	}
	if !process_has_ended(absent_pid) {
		return 'pid ${absent_pid} reads as running'
	}
	names := os.ls('.') or { return 'the folder cannot be listed: ${err}' }
	if leftover !in names {
		return '${leftover} is not listed'
	}
	remove_stale_outputs('.', prefix)
	if !os.exists(leftover) {
		return '${leftover} was removed, so this account has the right to'
	}
	if leftover_folder !in names {
		return '${leftover_folder} is not listed'
	}
	remove_stale_folders('.', folder_prefix)
	if !os.is_dir(leftover_folder) {
		return '${leftover_folder} was removed, so this account has the right to'
	}
	return ''
}

fn test_an_account_without_rights_keeps_what_it_may_not_signal_or_remove() {
	prefix := 'tool_v_'
	leftover := '${prefix}${absent_pid}${exe_suffix}'
	folder_prefix := 'tool_dir_'
	leftover_folder := '${folder_prefix}${absent_pid}'
	root := os.join_path(os.vtmp_dir(), 'native_fixture_rights_${os.getpid()}')
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, leftover), 'from an ended run')!
	os.mkdir(os.join_path(root, leftover_folder))!
	os.chmod(root, 0o555)!
	// A child runs the checks, so that the folder is unlocked and removed also after a panic.
	pid := os.fork()
	if pid == 0 {
		// The folder is used as '.', because the other account may have no way into its parents.
		os.chdir(root) or { C._exit(3) }
		// root may signal and remove everything, so it gives up its account first.
		if os.geteuid() == 0 && C.setuid(unprivileged_uid) != 0 {
			eprintln('setuid(${unprivileged_uid}) failed: ${os.last_error()}')
			C._exit(setuid_refused)
		}
		problem := missing_rights_error(leftover, prefix, leftover_folder, folder_prefix)
		if problem != '' {
			eprintln(problem)
			C._exit(1)
		}
		C._exit(0)
	}
	// C's status is an int of 32 bits.
	mut status := i32(-1)
	waited := if pid > 0 { int(C.waitpid(pid, &status, 0)) } else { -1 }
	os.chmod(root, 0o755)!
	os.rmdir_all(root)!
	assert pid > 0 && waited == pid
	if status == setuid_refused << 8 {
		eprintln('skipping: root may not change its account here')
		return
	}
	assert status == 0, 'wait status ${status}'
}

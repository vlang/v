module testsession

import os
import time

const test_root = os.join_path(os.vtmp_dir(), 'testsession_test_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir_all(test_root)!
}

fn testsuite_end() {
	os.rmdir_all(test_root) or {}
}

fn session_with_lock(name string, lock_name string, age int) !string {
	dir := create(test_root, name, test_root, false)!
	os.cp(os.executable(), os.join_path(dir, 'program'))!
	os.write_file(os.join_path(dir, 'notes.txt'), 'MZ is also how some notes begin')!
	if lock_name != '' {
		path := os.join_path(dir, lock_name)
		os.write_file(path, '')!
		modified := int(time.now().unix()) - age
		os.utime(path, modified, modified)!
	}
	return dir
}

fn test_only_sessions_of_dead_owners_are_removed() {
	shared_object := os.join_path(test_root, shared_object_cache, 'shared.o')
	os.mkdir_all(os.dir(shared_object))!
	os.write_file(shared_object, 'object')!
	dead := session_with_lock('dead', '.v_session_0.lock', 60)!
	kept := session_with_lock('kept', '.v_session_0.keep.lock', 60)!
	fresh := session_with_lock('fresh', '.v_session_0.lock', 0)!
	finished := session_with_lock('finished', '', 0)!
	own := session_with_lock('own', '.v_session_${os.getpid()}.lock', 60)!
	remove_stale(test_root)
	assert !os.exists(dead)
	assert os.is_file(os.join_path(kept, 'notes.txt'))
	assert !os.exists(os.join_path(kept, 'program'))
	for dir in [fresh, finished, own] {
		assert os.is_file(os.join_path(dir, 'program')), dir
	}
	// The linked cache is shared with other sessions.
	assert os.is_file(shared_object)
}

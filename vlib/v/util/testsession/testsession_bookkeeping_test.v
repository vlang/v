module testsession

import os

fn restore_env(name string, value string) {
	if value == '' {
		os.unsetenv(name)
	} else {
		os.setenv(name, value, true)
	}
}

fn test_lock_naming_and_release() {
	dir := os.join_path(os.vtmp_dir(), 'testsession_lock_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	mut plain := acquire(dir, false)
	assert plain.path.ends_with('.v_session_${os.getpid()}.lock')
	assert os.is_file(plain.path)
	plain.release()
	assert !os.exists(plain.path)
	mut kept := acquire(dir, true)
	assert kept.path.ends_with('.v_session_${os.getpid()}.keep.lock')
	assert os.is_file(kept.path)
	kept.release()
	assert !os.exists(kept.path)
	// Releasing a lock that was never acquired is a no-op.
	mut unset := Lock{}
	unset.release()
}

fn test_remove_empty_folders_keeps_trees_with_files() {
	root := os.join_path(os.vtmp_dir(), 'testsession_empty_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'empty', 'nested'))!
	os.mkdir_all(os.join_path(root, 'kept', 'nested'))!
	os.write_file(os.join_path(root, 'kept', 'nested', 'file.txt'), 'x')!
	defer {
		os.rmdir_all(root) or {}
	}
	remove_empty_folders(root)
	assert !os.exists(os.join_path(root, 'empty'))
	assert os.is_file(os.join_path(root, 'kept', 'nested', 'file.txt'))
	assert os.is_dir(root)
}

fn test_begin_run_creates_and_ends_a_session() {
	old_vtmp := os.getenv_opt('VTMP') or { '' }
	old_cache := os.getenv_opt('V3CACHE') or { '' }
	old_isolate := os.getenv_opt('V3_TEST_ISOLATE_CACHE') or { '' }
	old_keep := os.getenv_opt('VTEST_KEEP_SESSION') or { '' }
	defer {
		restore_env('VTMP', old_vtmp)
		restore_env('V3CACHE', old_cache)
		restore_env('V3_TEST_ISOLATE_CACHE', old_isolate)
		restore_env('VTEST_KEEP_SESSION', old_keep)
	}
	parent := os.join_path(os.vtmp_dir(), 'testsession_parent_${os.getpid()}')
	os.rmdir_all(parent) or {}
	os.mkdir_all(parent)!
	defer {
		os.rmdir_all(parent) or {}
	}
	os.setenv('VTMP', parent, true)
	os.unsetenv('V3CACHE')
	os.unsetenv('V3_TEST_ISOLATE_CACHE')
	os.unsetenv('VTEST_KEEP_SESSION')
	mut environment := map[string]string{}
	mut run := begin_run(mut environment)
	assert run.dir.starts_with(os.join_path(parent, folder_prefix))
	assert environment['VTMP'] == run.dir
	assert environment['V3CACHE'] == parent
	assert os.is_file(os.join_path(run.dir, '.v.mod.stop'))
	assert os.is_file(run.lock.path)
	run.end()
	assert !os.exists(run.dir)
}

fn test_begin_run_keep_session_keeps_the_folder() {
	old_vtmp := os.getenv_opt('VTMP') or { '' }
	old_keep := os.getenv_opt('VTEST_KEEP_SESSION') or { '' }
	defer {
		restore_env('VTMP', old_vtmp)
		restore_env('VTEST_KEEP_SESSION', old_keep)
	}
	parent := os.join_path(os.vtmp_dir(), 'testsession_keep_${os.getpid()}')
	os.rmdir_all(parent) or {}
	os.mkdir_all(parent)!
	defer {
		os.rmdir_all(parent) or {}
	}
	os.setenv('VTMP', parent, true)
	os.setenv('VTEST_KEEP_SESSION', '1', true)
	mut environment := map[string]string{}
	mut run := begin_run(mut environment)
	assert run.keep
	program := os.join_path(run.dir, 'program.exe')
	os.write_file(program, 'MZ')!
	notes := os.join_path(run.dir, 'notes.txt')
	os.write_file(notes, 'keep me')!
	run.end()
	assert os.is_dir(run.dir)
	assert !os.exists(program)
	assert os.is_file(notes)
}

fn test_begin_run_reuses_an_enclosing_session() {
	old_vtmp := os.getenv_opt('VTMP') or { '' }
	defer {
		restore_env('VTMP', old_vtmp)
	}
	enclosing := os.join_path(os.vtmp_dir(), folder_prefix + 'enclosing_${os.getpid()}')
	os.mkdir_all(enclosing)!
	defer {
		os.rmdir_all(enclosing) or {}
	}
	os.setenv('VTMP', enclosing, true)
	mut environment := map[string]string{}
	run := begin_run(mut environment)
	assert run.dir == ''
	assert environment.len == 0
}

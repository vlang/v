module testing

import os

fn test_filter_changed_files_with_empty_changed_keeps_all() {
	files := ['a_test.v', 'b_test.v']
	cone := fn (file string) ![]string {
		return [file]
	}
	assert filter_changed_files_with(files, [], cone) == files
}

fn test_filter_changed_files_with_selects_by_cone() {
	files := ['a_test.v', 'b_test.v']
	cone := fn (file string) ![]string {
		if file == 'a_test.v' {
			return ['vlib/quick/quick.v']
		}
		return ['vlib/math/math.v']
	}
	assert filter_changed_files_with(files, ['vlib/quick/quick.v'], cone) == ['a_test.v']
}

fn test_filter_changed_files_with_selects_the_test_file_itself() {
	files := ['a_test.v']
	cone := fn (_ string) ![]string {
		return error('the cone must not be computed for a changed test file')
	}
	assert filter_changed_files_with(files, ['a_test.v'], cone) == ['a_test.v']
}

fn test_filter_changed_files_with_keeps_a_file_on_cone_error() {
	files := ['a_test.v']
	cone := fn (_ string) ![]string {
		return error('no cone')
	}
	assert filter_changed_files_with(files, ['x.v'], cone) == ['a_test.v']
}

fn test_changed_files_in_a_temporary_git_repo() {
	original := os.getwd()
	temp_root := os.join_path(os.temp_dir(), 'vtest_changed_${os.getpid()}')
	os.rmdir_all(temp_root) or {}
	os.mkdir_all(temp_root)!
	// Git reports the resolved root, e.g. /private/tmp instead of /tmp on macOS.
	root := os.real_path(temp_root)
	defer {
		os.chdir(original) or {}
		os.rmdir_all(root) or {}
	}
	os.chdir(root)!
	os.exec_opt(['git', 'init', '-q'])!
	os.exec_opt(['git', 'config', 'core.autocrlf', 'true'])!
	tracked := os.join_path(root, 'één.v')
	os.write_file(tracked, 'const a = 1\n')!
	os.exec_opt(['git', 'add', 'één.v'])!
	os.exec_opt(['git', '-c', 'user.email=test@example.com', '-c', 'user.name=test', '-c',
		'commit.gpgsign=false', 'commit', '-q', '-m', 'init'])!
	os.write_file(tracked, 'const a = 2\n')!
	sub := os.join_path(root, 'sub')
	os.mkdir_all(sub)!
	os.chdir(sub)!
	untracked := os.join_path(sub, ' 新.v')
	os.write_file(untracked, 'const b = 1\n')!
	changed := changed_files('HEAD')!
	assert changed.any(path_key(it) == path_key(tracked)), changed.str()
	assert changed.any(path_key(it) == path_key(untracked)), changed.str()
	assert changed.all(!it.contains('warning:')), changed.str()
	renamed := os.join_path(sub, 'renamed.v')
	os.exec_opt(['git', 'mv', tracked, renamed])!
	after := changed_files('HEAD')!
	assert after.any(path_key(it) == path_key(tracked)), after.str()
	assert after.any(path_key(it) == path_key(renamed)), after.str()
	assert after.all(!it.contains('warning:')), after.str()
}

// On Windows, system core.autocrlf=true makes Git warn when an LF file is read
// by `git diff`. V merges stderr into stdout, so the warning must not end up
// inside the NUL-separated changed-file list.
fn test_changed_files_ignores_git_crlf_warnings() {
	original := os.getwd()
	temp_root := os.join_path(os.temp_dir(), 'vtest_crlf_${os.getpid()}')
	os.rmdir_all(temp_root) or {}
	os.mkdir_all(temp_root)!
	// Git reports the resolved root, e.g. /private/tmp instead of /tmp on macOS.
	root := os.real_path(temp_root)
	defer {
		os.chdir(original) or {}
		os.rmdir_all(root) or {}
	}
	os.chdir(root)!
	os.exec_opt(['git', 'init', '-q'])!
	os.exec_opt(['git', 'config', 'core.autocrlf', 'true'])!
	os.exec_opt(['git', 'config', 'core.safecrlf', 'warn'])!
	tracked := os.join_path(root, 'één.v')
	os.write_file(tracked, 'const a = 1\n')!
	os.exec_opt(['git', 'add', 'één.v'])!
	os.exec_opt(['git', '-c', 'user.email=test@example.com', '-c', 'user.name=test', '-c',
		'commit.gpgsign=false', 'commit', '-q', '-m', 'init'])!
	os.write_file(tracked, 'const a = 2\n')!
	changed := changed_files('HEAD')!
	assert changed.len == 1 && path_key(changed[0]) == path_key(tracked), changed.str()
}

fn test_deleted_file_keeps_tests_in_and_importing_its_directory() {
	files := ['lib/local_test.v', 'consumer_test.v', 'other_test.v']
	cone := fn (file string) ![]string {
		if file == 'consumer_test.v' {
			return ['lib/still_here.v']
		}
		return [file]
	}
	selected := filter_changed_files_with(files, ['lib/removed.v'], cone)
	assert selected == ['lib/local_test.v', 'consumer_test.v']
}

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

fn test_cone_cache_computes_each_cone_once() {
	root := os.join_path(os.vtmp_dir(), 'vtest_cone_cache_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'lib'))!
	defer {
		os.rmdir_all(root) or {}
	}
	a_dep := os.join_path(root, 'lib', 'a.v')
	b_dep := os.join_path(root, 'lib', 'b.v')
	os.write_file(a_dep, 'module lib\n')!
	os.write_file(b_dep, 'module lib\n')!
	mut calls := map[string]int{}
	cone := fn [mut calls, a_dep, b_dep] (file string) ![]string {
		calls[file]++
		return if file == 'a_test.v' { [a_dep] } else { [b_dep] }
	}
	mut cache := ConeCache{ cone_fn: cone }
	selected := cache.filter_changed(['a_test.v', 'b_test.v'], [a_dep])
	assert selected == ['a_test.v']
	assert cache.cone_for('b_test.v')! == [b_dep]
	assert cache.cone_for('a_test.v')! == [a_dep]
	assert calls['a_test.v'] == 1 && calls['b_test.v'] == 1, calls.str()
}

fn test_cone_cache_remembers_a_failed_cone() {
	// A compiler that is killed before it prints anything fails with an empty message.
	for message in ['no cone', ''] {
		mut calls := map[string]int{}
		cone := fn [mut calls, message] (file string) ![]string {
			calls[file]++
			return error(message)
		}
		mut cache := ConeCache{ cone_fn: cone }
		assert cache.filter_changed(['a_test.v'], ['lib/a.v']) == ['a_test.v']
		// The second selection uses the remembered failure, and must keep the test too.
		assert cache.filter_changed(['a_test.v'], ['lib/a.v']) == ['a_test.v']
		mut failed := false
		cache.cone_for('a_test.v') or {
			assert err.msg() == message
			failed = true
		}
		assert failed, 'a cached failed cone must not become a pass: `${message}`'
		assert calls['a_test.v'] == 1, calls.str()
	}
}

// `--changed` and `--cache` together must select affected tests and then reuse
// their passing verdicts on the next run.
fn test_changed_and_cache_select_and_reuse_verdicts() {
	original := os.getwd()
	root := os.join_path(os.vtmp_dir(), 'vtest_changed_cache_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'lib'))!
	defer {
		os.chdir(original) or {}
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'v.mod'), "name: 'probe'\nversion: '0.1.0'\n")!
	os.write_file(os.join_path(root, 'lib', 'lib.v'),
		'module lib\n\npub fn value() int { return 1 }\n')!
	os.write_file(os.join_path(root, 'a_test.v'),
		'import lib\n\nfn test_a() { assert lib.value() == 1 }\n')!
	os.write_file(os.join_path(root, 'b_test.v'),
		'import lib\n\nfn test_b() { assert lib.value() == 1 }\n')!
	os.chdir(root)!
	os.exec_opt(['git', 'init', '-q'])!
	os.exec_opt(['git', 'config', 'core.autocrlf', 'false'])!
	os.exec_opt(['git', 'add', '.'])!
	os.exec_opt(['git', '-c', 'user.email=test@example.com', '-c', 'user.name=test', 'commit',
		'-q', '-m', 'init'])!
	os.write_file(os.join_path(root, 'lib', 'lib.v'),
		'module lib\n\npub fn value() int { return 2 }\n')!
	os.write_file(os.join_path(root, 'a_test.v'),
		'import lib\n\nfn test_a() { assert lib.value() == 2 }\n')!
	os.write_file(os.join_path(root, 'b_test.v'),
		'import lib\n\nfn test_b() { assert lib.value() == 2 }\n')!
	cache := os.join_path(root, 'verdicts')
	// Isolate the child runner from the outer test session's filters and cache.
	for name in ['VTEST_ONLY', 'VTEST_ONLY_FN', 'VTEST_RUNNER', 'VTEST_RESUME_DIR', 'VTEST_LIST_UNITS',
		'V3CACHE', 'VFLAGS'] {
		os.unsetenv(name)
	}
	first := os.exec([@VEXE, '-silent', 'test', '--changed', '--cache=${cache}', '.'])
	assert first.exit_code == 0 && first.output.contains('2 passed, 2 total'), first.output
	second := os.exec([@VEXE, '-silent', 'test', '--changed', '--cache=${cache}', '.'])
	assert second.exit_code == 0, second.output
	assert second.output.contains('passed from cache'), second.output
}

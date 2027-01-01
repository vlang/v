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
	root := os.join_path(os.temp_dir(), 'vtest_changed_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.chdir(original) or {}
		os.rmdir_all(root) or {}
	}
	os.chdir(root)!
	os.exec_opt(['git', 'init', '-q'])!
	tracked := os.join_path(root, 'één.v')
	os.write_file(tracked, 'const a = 1\n')!
	os.exec_opt(['git', 'add', 'één.v'])!
	os.exec_opt(['git', '-c', 'user.email=test@example.com', '-c', 'user.name=test', 'commit',
		'-q', '-m', 'init'])!
	os.write_file(tracked, 'const a = 2\n')!
	sub := os.join_path(root, 'sub')
	os.mkdir_all(sub)!
	os.chdir(sub)!
	untracked := os.join_path(sub, ' 新.v')
	os.write_file(untracked, 'const b = 1\n')!
	changed := changed_files('HEAD')!
	assert changed.any(path_key(it) == path_key(tracked)), changed.str()
	assert changed.any(path_key(it) == path_key(untracked)), changed.str()
	renamed := os.join_path(sub, 'renamed.v')
	os.exec_opt(['git', 'mv', tracked, renamed])!
	after := changed_files('HEAD')!
	assert after.any(path_key(it) == path_key(tracked)), after.str()
	assert after.any(path_key(it) == path_key(renamed)), after.str()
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
	mut calls := map[string]int{}
	cone := fn [mut calls] (file string) ![]string {
		calls[file]++
		return error('no cone')
	}
	mut cache := ConeCache{ cone_fn: cone }
	assert cache.filter_changed(['a_test.v'], ['lib/a.v']) == ['a_test.v']
	assert calls['a_test.v'] == 1, calls.str()
	cache.cone_for('a_test.v') or {
		assert err.msg() == 'no cone'
		return
	}
	assert false, 'a cached failed cone must not become a pass'
}

fn test_cone_worker_count_is_bounded() {
	assert cone_worker_count(0, 4) == 0
	assert cone_worker_count(1, 4) == 1
	assert cone_worker_count(6, 2) == 2
	assert cone_worker_count(6, 0) == 4
	assert cone_worker_count(3, 8) == 3
}

fn test_cone_cache_prefetch_populates_all_files() {
	root := os.join_path(os.vtmp_dir(), 'vtest_prefetch_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	dep := os.join_path(root, 'dep.v')
	os.write_file(dep, 'module dep\n')!
	a := os.join_path(root, 'a_test.v')
	b := os.join_path(root, 'b_test.v')
	os.write_file(a, 'import dep\n')!
	os.write_file(b, 'import dep\n')!
	// The real compiler path exercises the parallel channel/worker path.
	mut cache := new_cone_cache(@VEXE, [])
	cache.prefetch([a, b], 2)
	assert cache.cone_for(a)!.any(path_key(it) == path_key(dep))
	assert cache.cone_for(b)!.any(path_key(it) == path_key(dep))
	// Second call must reuse cached cones, not recompute them.
	cone := fn [root, a, b] (file string) ![]string {
		name := if file == a { 'called_a' } else { 'called_b' }
		os.write_file(os.join_path(root, name), '1')!
		return [file]
	}
	mut counted := ConeCache{ cone_fn: cone }
	counted.prefetch([a, b], 1)
	assert os.is_file(os.join_path(root, 'called_a'))
	assert os.is_file(os.join_path(root, 'called_b'))
	os.rm(os.join_path(root, 'called_a'))!
	os.rm(os.join_path(root, 'called_b'))!
	counted.prefetch([a, b], 1)
	assert !os.exists(os.join_path(root, 'called_a'))
	assert !os.exists(os.join_path(root, 'called_b'))
}

// `--changed` and `--cache` together must select affected tests and then reuse
// their passing verdicts on the next run.
fn test_cone_worker_drains_channel() {
	root := os.join_path(os.vtmp_dir(), 'vtest_cone_worker_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	dep := os.join_path(root, 'dep.v')
	a := os.join_path(root, 'a_test.v')
	b := os.join_path(root, 'b_test.v')
	os.write_file(dep, 'module dep\n')!
	os.write_file(a, 'import dep\n')!
	os.write_file(b, 'import dep\n')!
	jobs := chan string{cap: 2}
	jobs <- a
	jobs <- b
	jobs.close()
	results := cone_worker(jobs, @VEXE, [])
	assert results.len == 2, results.str()
	for item in results {
		assert item.result.err == '', item.result.err
		assert item.result.files.any(path_key(it) == path_key(dep))
	}
}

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

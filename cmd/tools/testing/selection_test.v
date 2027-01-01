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

fn test_batch_dependency_files_covers_each_input() {
	root := os.join_path(os.vtmp_dir(), 'vtest batch ${os.getpid()}')
	os.rmdir_all(root) or {}
	for dir in ['lib', 'deep', 'own'] {
		os.mkdir_all(os.join_path(root, dir))!
	}
	defer {
		os.rmdir_all(root) or {}
	}
	lib := os.join_path(root, 'lib', 'lib.v')
	deep := os.join_path(root, 'deep', 'deep.v')
	own := os.join_path(root, 'own', 'own.v')
	a := os.join_path(root, 'a_test.v')
	b := os.join_path(root, 'b_test.v')
	inside := os.join_path(root, 'own', 'own_test.v')
	broken := os.join_path(root, 'broken_test.v')
	os.write_file(lib, 'module lib\n\nimport deep\n\npub fn f() int {\n\treturn deep.f()\n}\n')!
	os.write_file(deep, 'module deep\n\npub fn f() int {\n\treturn 1\n}\n')!
	os.write_file(own, 'module own\n\nfn f() {}\n')!
	os.write_file(a, 'import lib\n\nfn test_a() { assert lib.f() == 1 }\n')!
	os.write_file(b, 'fn test_b() {}\n')!
	os.write_file(inside, 'module own\n\nfn test_f() { f() }\n')!
	os.write_file(broken, 'import no_such_module\n\nfn test_c() {}\n')!
	leftovers := cone_manifests()
	files := [a, broken, b, inside, a, 'a line break\n_test.v']
	cones := batch_dependency_files(@VEXE, [], files)!
	assert cone_manifests() == leftovers
	// Only the files without an answer are left to the exact form.
	assert cones.len == 3
	assert path_key(broken) !in cones
	for file in [a, b, inside] {
		keys := cones[path_key(file)].map(path_key(it))
		for dep in dependency_files(@VEXE, [], file)! {
			assert path_key(dep) in keys, '${file} misses ${dep}'
		}
		assert path_key(os.real_path(file)) in keys
	}
	assert cones[path_key(a)].any(os.real_path(it) == os.real_path(deep))
	assert !cones[path_key(b)].any(os.real_path(it) == os.real_path(deep))
	assert cones[path_key(inside)].any(os.real_path(it) == os.real_path(own))
}

fn cone_manifests() []string {
	return os.ls(os.vtmp_dir()) or { []string{} }.filter(it.starts_with('vtest_cones_${os.getpid()}'))
}

fn test_batch_dependency_files_reports_a_refused_batch() {
	if _ := batch_dependency_files(@VEXE, ['-no-such-option'], ['a_test.v']) {
		assert false, 'a compiler that fails has no cones'
	} else {
		assert err.msg().contains('no-such-option'), err.msg()
	}
}

fn test_parse_cone_batch_reads_only_complete_answers() {
	inputs := ['a_test.v', 'b_test.v']
	good := 'warning: file a.v\n/p/a.v\t/p/b.v\nfile\t/p/a.v\nfile\t/p/with\ttab.v\ncone\t1\t2 1\nnone\t2\tno\tanswer\nend\t2\n'
	cones := parse_cone_batch(good, inputs)!
	assert cones.len == 1
	assert cones[path_key('a_test.v')] == ['/p/with\ttab.v', '/p/a.v']
	for bad in ['', good.all_before('end'), good.replace('end\t2', 'end\t1'),
		good.replace('none\t2\tno\tanswer\n', ''), good.replace('cone\t1\t2 1', 'cone\t1\t2 3'),
		good.replace('cone\t1\t2 1', 'cone\t3\t2 1')] {
		if result := parse_cone_batch(bad, inputs) {
			assert false, 'accepted ${bad}: ${result}'
		}
	}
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
	renamed := os.join_path(sub, 'renamed.v')
	os.exec_opt(['git', 'mv', tracked, renamed])!
	after := changed_files('HEAD')!
	assert after.any(path_key(it) == path_key(tracked)), after.str()
	assert after.any(path_key(it) == path_key(renamed)), after.str()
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

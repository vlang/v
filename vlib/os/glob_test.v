import os

const original_dir = os.getwd()
const glob_root = os.join_path(os.real_path(os.vtmp_dir()), 'v_glob_test_${os.getpid()}')

fn testsuite_begin() {
	os.chdir(@VMODROOT)!
	os.rmdir_all(glob_root) or {}
	os.mkdir(glob_root)!
	for name in ['ab', 'axxb', 'axbyc', 'azbzc', 'axc', 'acbc', 'a', 'aa', 'aaa'] {
		mut file := os.create(os.join_path(glob_root, name))!
		file.close()
	}
	$if !windows {
		os.mkdir(os.join_path(glob_root, 'sub'))!
		os.mkdir(os.join_path(glob_root, 'working'))!
		os.write_file(os.join_path(glob_root, 'sub', 'a.v'), '')!
		os.write_file(os.join_path(glob_root, 'root.v'), '')!
	}
}

fn testsuite_end() {
	os.chdir(original_dir)!
	os.rmdir_all(glob_root) or {}
}

fn deep_glob() ! {
	matches := os.glob('vlib/v/*/*.v') or { panic(err) }
	assert matches.len > 10
	assert 'vlib/v/parser/parser.v' in matches
	assert 'vlib/v/pref/pref.v' in matches
	assert 'vlib/v/token/token.v' in matches
	for f in matches {
		if !f.starts_with('vlib/v/') {
			assert false
		}
		assert f.ends_with('.v')
	}
}

fn redeep_glob() ! {
	matches := os.glob('vlib/v/**/*.v') or { panic(err) }
	assert matches.len > 10
	assert 'vlib/v/parser/parser.v' in matches
	assert 'vlib/v/pref/pref.v' in matches
	assert 'vlib/v/token/token.v' in matches
	for f in matches {
		if !f.starts_with('vlib/v/') {
			assert false
		}
		assert f.ends_with('.v')
	}
}

fn test_glob_can_find_v_files_3_levels_deep() {
	$if !windows {
		deep_glob()!
		redeep_glob()!
	}
	assert true
}

fn test_glob_can_find_files_in_current_folder() {
	matches := os.glob('*')!
	assert '.gitignore' in matches
	assert 'makev.bat' in matches
	assert 'Makefile' in matches
	assert 'Dockerfile' in matches
	assert 'README.md' in matches
	assert 'v.mod' in matches
	assert 'cmd/' in matches
	assert 'vlib/' in matches
	assert 'thirdparty/' in matches
}

fn test_glob_can_be_used_with_multiple_patterns() {
	matches := os.glob('*', 'cmd/tools/*')!
	assert 'README.md' in matches
	assert 'Makefile' in matches
	assert 'cmd/tools/test_if_v_test_system_works.v' in matches
}

fn test_glob_star() {
	matches := os.glob('*ake*')!
	assert 'Makefile' in matches
	assert 'makev.bat' in matches
}

fn test_glob_not_found() {
	os.glob('an_unknown_folder/*.v') or {
		assert true
		return
	}
}

fn test_glob_multi_segment_wildcard_matches_first_and_last_segment() {
	// a pattern with more than one interior `*` must match the first and the
	// *last* segment: `a*b*c` matches names starting with `a` and ending with
	// `c`, not names ending with the middle segment `b`.
	// See https://github.com/vlang/v/issues/30152
	os.chdir(glob_root)!
	defer { os.chdir(@VMODROOT) or { panic(err) } }
	matches := os.glob('a*b*c')!
	assert 'axbyc' in matches
	assert 'azbzc' in matches
	assert 'ab' !in matches
	assert 'axxb' !in matches
	assert 'axc' !in matches
	assert 'acbc' in matches
	// the two-segment case is unchanged
	two := os.glob('a*b')!
	assert 'ab' in two
	assert 'axxb' in two
	assert 'axbyc' !in two
	assert os.glob('a*a')! == ['aa', 'aaa']
	assert os.glob('*b*c')! == ['acbc', 'axbyc', 'azbzc']
	assert os.glob('a*b*')! == ['ab', 'acbc', 'axbyc', 'axxb', 'azbzc']
	assert os.glob('*b*c*')! == ['acbc', 'axbyc', 'azbzc']
	assert os.glob('a**b**c')! == ['acbc', 'axbyc', 'azbzc']
}

// `./x` and `../x` say where the search starts. They used to match nothing at
// all, so they are checked on their own, away from the patterns that name a
// folder directly. `glob(3)` keeps such a prefix verbatim in what it reports,
// and so does `os.glob`.

fn test_glob_keeps_a_dot_prefix() {
	$if windows {
		return
	}
	bare := os.glob('vlib/os/*.v')!
	dotted := os.glob('./vlib/os/*.v')!
	assert bare.len > 10
	assert dotted == bare.map('./${it}')
}

fn test_glob_keeps_a_parent_prefix() {
	$if windows {
		return
	}
	os.chdir('cmd')!
	defer { os.chdir(@VMODROOT) or { panic(err) } }
	matches := os.glob('../vlib/os/*.v')!
	assert matches.len > 10
	assert '../vlib/os/os.v' in matches
	for match_ in matches {
		assert match_.starts_with('../vlib/os/')
		assert match_.ends_with('.v')
	}
}

fn test_glob_keeps_a_repeated_prefix_verbatim() {
	$if windows {
		return
	}
	assert os.glob('././vlib/os/*.v')! == os.glob('vlib/os/*.v')!.map('././${it}')
	os.chdir('cmd')!
	defer { os.chdir(@VMODROOT) or { panic(err) } }
	assert '.././vlib/os/os.v' in os.glob('.././vlib/os/*.v')!
}

fn test_glob_keeps_a_dot_prefix_before_a_wildcard_folder() {
	$if windows {
		return
	}
	os.chdir(glob_root)!
	defer { os.chdir(@VMODROOT) or { panic(err) } }
	assert os.glob('./*/a.v')! == ['./sub/a.v']
	assert os.glob('././*/a.v')! == ['././sub/a.v']
	assert os.glob('./**/*.v')! == ['./root.v', './sub/a.v']
	// Files matched right in the start folder carry no walked root.
	assert os.glob('./*.v')! == ['./root.v']
}

fn test_glob_keeps_a_parent_prefix_before_a_wildcard_folder() {
	$if windows {
		return
	}
	os.chdir(os.join_path(glob_root, 'working'))!
	defer { os.chdir(@VMODROOT) or { panic(err) } }
	for prefix in ['../', '.././', './../'] {
		assert os.glob('${prefix}*/a.v')! == ['${prefix}sub/a.v']
		assert os.glob('${prefix}**/*.v')! == ['${prefix}root.v', '${prefix}sub/a.v']
		assert os.glob('${prefix}*.v')! == ['${prefix}root.v']
	}
}

fn test_glob_repeated_path_components() {
	$if windows {
		return
	}
	root := os.join_path(glob_root, 'repeated')
	os.mkdir_all(os.join_path(root, 'a', 'b'))!
	os.mkdir_all(os.join_path(root, 'same', 'same'))!
	for name in ['top.txt', 'a/x.txt', 'a/b/y.txt', 'same/same/z.txt'] {
		os.write_file(os.join_path(root, name), '')!
	}
	os.chdir(root)!
	defer { os.chdir(@VMODROOT) or { panic(err) } }
	assert os.glob('a/*')! == ['a/b/', 'a/x.txt']
	assert os.glob('*/*')! == ['./a/b/', './a/x.txt', './same/same/']
	assert os.glob('same/same/*')! == ['same/same/z.txt']
	assert os.glob('${root}/same/same/*')! == ['${root}/same/same/z.txt']
	assert os.glob('*/*/*')! == ['./a/b/y.txt', './same/same/z.txt']
}

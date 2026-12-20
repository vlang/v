module main

import os
import term
import v.util.vtest
import v.util.diff

const vet_exe = os.executable()

fn testsuite_begin() {
	// Run the linked vet CLI in each child, preserving its output and exit status.
	if os.args.len > 1 && os.args[1] == 'vet' {
		main()
		exit(0)
	}
}

struct FileOptions {
mut:
	vflags string
}

fn get_file_options(file string) FileOptions {
	mut res := FileOptions{}
	lines := os.read_lines(file) or { [] }
	for line in lines {
		if line.starts_with('// vtest vflags:') {
			res.vflags = line.all_after(':').trim_space()
		}
	}
	return res
}

fn test_vet() {
	os.chdir(@VEXEROOT)!
	test_dir := 'cmd/tools/vvet/tests'
	tests := get_tests_in_dir(test_dir)
	fails := check_path(test_dir, tests)
	assert fails == 0
}

fn test_vet_accepts_files_and_directories_and_reports_missing_paths() {
	root := os.join_path(os.temp_dir(), 'vvet mixed paths ${os.getpid()}')
	dir := os.join_path(root, 'nested')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(root) or {}
	}
	file := os.join_path(root, 'direct.vsh')
	nested := os.join_path(dir, 'nested.v')
	missing := os.join_path(root, 'missing.v')
	os.write_file(file, 'module main\n')!
	os.write_file(nested, 'module main\n')!

	res := os.exec([vet_exe, 'vet', '-nocolor', '-v', file, missing, dir])
	assert res.exit_code == 0, res.output
	lines := res.output.split_into_lines()
	assert lines.len == 4
	assert 'File/folder ${missing} does not exist' in lines
	assert lines.filter(it.starts_with('vetting ')) == ["vetting file '${file}'...",
		"vetting folder: '${dir}' ...", "vetting file '${nested}'..."]
}

// test_builtin_inline_calls_from_other_modules verifies that unqualified calls
// to a builtin function made from another module still contribute to its inline
// threshold. Builtin declarations have a bare `fkey()` (e.g. `my_helper`), while
// the parser records such calls with the caller's module (e.g. `main.my_helper`),
// so they must be resolved back to the bare builtin key when counting.
fn test_builtin_inline_calls_from_other_modules() {
	// Note: `os.temp_dir()` (not `os.vtmp_dir()`) is used on purpose, since `v vet`
	// filters out paths located inside `VTMP`.
	tmp := os.join_path(os.temp_dir(), 'vvet_builtin_inline_${os.getpid()}')
	os.rmdir_all(tmp) or {}
	os.mkdir_all(os.join_path(tmp, 'builtin'))!
	defer {
		os.rmdir_all(tmp) or {}
	}
	// A `v.mod` at the root makes the `builtin` sub folder resolve to `module builtin`.
	os.write_file(os.join_path(tmp, 'v.mod'), "Module {\n\tname: 'vvet_builtin_inline'\n}\n")!
	os.write_file(os.join_path(tmp, 'builtin', 'helper.v'), 'module builtin\n\nfn my_helper(a int, b int) int {\n\treturn a + b\n}\n')!
	mut calls := []string{}
	for _ in 0 .. 10 {
		calls << '\tprintln(my_helper(1, 1))'
	}
	os.write_file(os.join_path(tmp, 'caller.v'), 'module main\n\nfn main() {\n${calls.join('\n')}\n}\n')!
	res := os.exec([vet_exe, 'vet', '-nocolor', '-I', '${tmp}'])
	assert res.exit_code >= 0, res.output
	assert res.output.contains('my_helper fn might be inlined'), res.output
}

fn test_vet_excludes_only_directory_segments_below_walk_root() {
	root := os.join_path(os.temp_dir(), 'vvet_dirs_${os.getpid()}')
	cwd := os.getwd()
	os.mkdir_all(root)!
	defer {
		os.chdir(cwd) or { panic(err) }
		os.rmdir_all(root) or {}
	}
	os.chdir(root)!
	included := ['latest.v', 'foo_test.v', 'sub/latest.v', 'contest/shortest.vv']
	excluded := ['testdata/bad.v', 'testdata/test/deeper.v', 'sub/test/bad.v', 'slow_test/bad.v']
	mut dot_files := []string{cap: 2 * included.len}
	for pkg in ['pkg', 'my_test_ws/pkg'] {
		for files in [included, excluded] {
			for file in files {
				path := '${pkg}/${file}'.replace('/', os.path_separator)
				os.mkdir_all(os.dir(path))!
				os.write_file(path, 'module main\n')!
			}
		}
		dot_files << included.map('${pkg}/${it}')
	}

	for target in ['pkg', 'pkg/', './pkg', './pkg//', os.join_path(root, 'my_test_ws', 'pkg')] {
		assert_vetted_files(target, included)
	}
	assert_vetted_files('.', dot_files)
	assert_vetted_files('pkg/testdata', ['bad.v'])
	assert_vetted_files('pkg/testdata/', ['bad.v'])
}

fn assert_vetted_files(target string, files []string) {
	res := os.exec([vet_exe, 'vet', '-nocolor', '-v', target])
	assert res.exit_code == 0, res.output
	found := res.output.split_into_lines().filter(it.starts_with('vetting file ')).sorted()
	prefix := target.replace('/', os.path_separator).trim_right(os.path_separator) + os.path_separator
	expected := files.map("vetting file '${prefix}${it.replace('/', os.path_separator)}'...").sorted()
	assert found == expected, res.output
}

// test_local_function_shadows_builtin_inline_calls verifies that unqualified calls
// are not credited to a same-named builtin function when the caller module declares
// its own function.
fn test_local_function_shadows_builtin_inline_calls() {
	tmp := os.join_path(os.temp_dir(), 'vvet_builtin_shadow_${os.getpid()}')
	os.rmdir_all(tmp) or {}
	os.mkdir_all(os.join_path(tmp, 'builtin'))!
	defer {
		os.rmdir_all(tmp) or {}
	}
	os.write_file(os.join_path(tmp, 'v.mod'), "Module {\n\tname: 'vvet_builtin_shadow'\n}\n")!
	os.write_file(os.join_path(tmp, 'builtin', 'helper.v'), 'module builtin\n\nfn my_helper(a int, b int) int {\n\treturn a + b\n}\n')!
	mut calls := []string{}
	for _ in 0 .. 10 {
		calls << '\tprintln(my_helper(1, 1))'
	}
	os.write_file(os.join_path(tmp, 'caller.v'), 'module main\n\n@[inline]\nfn my_helper(a int, b int) int {\n\treturn a + b\n}\n\nfn main() {\n${calls.join('\n')}\n}\n')!
	res := os.exec([vet_exe, 'vet', '-nocolor', '-I', '${tmp}'])
	assert res.exit_code >= 0, res.output
	assert !res.output.contains('my_helper fn might be inlined'), res.output
}

// test_for_c_body_is_analyzed_before_increment verifies that stateful vet checks
// observe a C-style loop body before an assignment in its increment clause.
fn test_for_c_body_is_analyzed_before_increment() {
	path := os.join_path(os.temp_dir(), 'vvet_for_c_order_${os.getpid()}.v')
	os.rm(path) or {}
	defer {
		os.rm(path) or {}
	}
	os.write_file(path, "import regex\n\nfn main() {\n\tmut re := regex.new()\n\tfor ; false; re = 0 {\n\t\tre.compile_opt(r'foo|bar') or { panic(err) }\n\t}\n}\n")!
	res := os.exec([vet_exe, 'vet', '-nocolor', path])
	assert res.exit_code >= 0, res.output
	assert res.output.contains('Confusing regex `|` in `foo|bar`'), res.output
}

fn get_tests_in_dir(dir string) []string {
	files := os.ls(dir) or { panic(err) }
	mut tests := files.filter(it.ends_with('.vv'))
	tests.sort()
	return tests
}

fn check_path(dir string, tests []string) int {
	mut nb_fail := 0
	paths := vtest.filter_vtest_only(tests, basepath: dir)
	for path in paths {
		program := path
		print(path + ' ')
		file_options := get_file_options(path)
		res :=
			os.exec([vet_exe, 'vet', '-nocolor',
				...(os.split_args(file_options.vflags) or { panic(err) }), '${program}'])
		if res.exit_code < 0 {
			panic(res.output)
		}
		mut expected := os.read_file(program.replace('.vv', '') + '.out') or { panic(err) }
		expected = clean_line_endings(expected)
		found := clean_line_endings(res.output)
		if expected != found {
			println(term.red('FAIL'))
			println('============')
			if diff_ := diff.compare_text(expected, found) {
				println('diff:')
				println(diff_)
			} else {
				println('expected:')
				println(expected)
				println('============')
				println('found:')
				println(found)
			}
			println('============\n')
			nb_fail++
		} else {
			println(term.green('OK'))
		}
	}
	return nb_fail
}

fn clean_line_endings(s string) string {
	mut res := s.trim_space()
	res = res.replace(' \n', '\n')
	res = res.replace(' \r\n', '\n')
	res = res.replace('\r\n', '\n')
	res = res.trim('\n')
	return res
}

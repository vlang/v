module testing

import os
import rand
import v.build_constraint

fn batch_test_root(name string) !string {
	root := os.join_path(os.temp_dir(), 'vtest-batch-${name}-${rand.ulid()}')
	os.mkdir_all(root)!
	return root
}

fn test_top_level_names_cover_declarations_methods_and_blocks() {
	source := 'module util

import os

pub fn helper[T](value T) T {
	return value
}

fn (mut s &State) reset() {}
fn C.puts(&char) int
const limit = 3
const (
	first  = 1
	second = 2
)
pub struct State {}
enum Kind {
	a
}
type Alias = int
__global counter int
fn test_one() {}
'
	names := test_file_top_level_names(source.split_into_lines())
	for name in ['helper', 'State.reset', 'C.puts', 'limit', 'first', 'second', 'State', 'Kind',
		'Alias', 'counter', 'test_one'] {
		assert name in names, name
	}
	assert 'a' !in names
	assert test_file_module(['// comment', '', 'module util']) == 'util'
	assert test_file_module(['module main // local app']) == 'main'
	assert test_file_module(['fn main() {}']) == ''
	constants := 'const a = 1\npub const (\n\tb = 2\n)\n\$if x {\n\tconst c = 3\n}\n'
	assert test_file_const_names(constants.split_into_lines()) == [
		'a',
		'b',
		'c',
	]
	assert source_mentions_word('x := it + 1', 'it')
	assert !source_mentions_word('item := 1', 'it')
}

fn test_units_keep_environment_changing_files_apart() ! {
	root := batch_test_root('environment')!
	defer {
		os.rmdir_all(root) or {}
	}
	restored := "module util\nfn test_NAME() {\n\told := os.getenv_opt('X')\n\tos.setenv('X', '1', true)\n\tdefer {\n\t\tif v := old { os.setenv('X', v, true) } else { os.unsetenv('X') }\n\t}\n}\n"
	files := {
		'a_test.v': 'module util\nfn test_a() {}\n'
		'b_test.v': restored.replace('NAME', 'b')
		'c_test.v': restored.replace('NAME', 'c').replace("os.setenv('X', '1', true)", "os.setenv ('Y', '1', true)")
		'd_test.v': "module util\nfn test_d() {\n\tos.setenv('X', '1', true)\n}\n"
	}
	mut paths := []string{}
	for name, source in files {
		path := os.join_path(root, name)
		os.write_file(path, source)!
		paths << path
	}
	mut ts := TestSession{
		vexe:              os.executable()
		will_compile:      true
		exec_mode:         .compile_and_run
		build_environment: build_constraint.new_environment(['macos'], [])
	}
	assert ts.test_units(paths) == paths
}

fn test_units_keep_working_directory_changes_apart() ! {
	root := batch_test_root('cwd')!
	defer {
		os.rmdir_all(root) or {}
	}
	restored := 'module util\nfn test_NAME() {\n\told := os.getwd()\n\tos.chdir(os.temp_dir()) or {}\n\tdefer {\n\t\tos.chdir(old) or {}\n\t}\n}\n'
	files := {
		'a_test.v': 'module util\nfn test_a() {}\n'
		'b_test.v': restored.replace('NAME', 'b')
		'c_test.v': restored.replace('NAME', 'c')
		'd_test.v': 'module util\nfn test_d() {\n\tos.chdir(os.temp_dir()) or {}\n}\n'
	}
	mut paths := []string{}
	for name, source in files {
		path := os.join_path(root, name)
		os.write_file(path, source)!
		paths << path
	}
	mut ts := TestSession{
		vexe:              os.executable()
		will_compile:      true
		exec_mode:         .compile_and_run
		build_environment: build_constraint.new_environment(['macos'], [])
	}
	assert ts.test_units(paths) == paths
}

fn test_units_batch_files_that_name_process_calls_only_in_comments() ! {
	root := batch_test_root('comments')!
	defer {
		os.rmdir_all(root) or {}
	}
	files := {
		'a_test.v': 'module util\nfn test_a() {}\n'
		// Comments run nothing, declare nothing and pick no cache.
		'b_test.v': 'module util\n// checks the exit code; never calls chdir or setenv\nfn test_b() {}\n'
		'c_test.v': 'module util\n/* no #flag here,\n   no @[console] and no os.args */\nfn test_c() {} // after_each\n'
		'd_test.v': 'module util\n// a testsuite_begin would run first\n// built with -nocache or V3CACHE elsewhere\nfn test_d() {}\n'
		// The calls themselves keep a file apart.
		'e_test.v': 'module util\nfn test_e() {\n\texit(0) // the exit code\n}\n'
		'f_test.v': "module util\nfn test_f() {\n\targs := ['-nocache'] // the cache\n\tassert args.len == 1\n}\n"
		// `//*/` ends a block comment, so the exit() after it is real code.
		'g_test.v': 'module util\n/*\nfn old() {}\n//*/\n\nfn test_g() {\n\texit(0)\n}\n'
	}
	mut paths := []string{}
	for name, source in files {
		path := os.join_path(root, name)
		os.write_file(path, source)!
		paths << path
	}
	mut ts := TestSession{
		vexe:              os.executable()
		will_compile:      true
		exec_mode:         .compile_and_run
		build_environment: build_constraint.new_environment(['macos'], [])
	}
	assert ts.test_units(paths) == [paths[..4].join('\n'), paths[4], paths[5], paths[6]]
}

fn test_units_group_files_by_vflags_and_accept_ownership_markers() ! {
	root := batch_test_root('vflags')!
	defer {
		os.rmdir_all(root) or {}
	}
	files := {
		'a_test.v': 'module util\nfn test_a() {}\n'
		'b_test.v': 'module util\n// vtest ownership\nfn test_b() {}\n'
		'c_test.v': 'module util\n// vtest vflags: -w\nfn test_c() {}\n'
		'd_test.v': 'module util\n// vtest vflags: -w\nfn test_d() {}\n'
		'e_test.v': 'module util\n// vtest vflags: -d x\nfn test_e() {}\n'
	}
	mut paths := []string{}
	for name, source in files {
		path := os.join_path(root, name)
		os.write_file(path, source)!
		paths << path
	}
	mut ts := TestSession{
		vexe:              os.executable()
		will_compile:      true
		exec_mode:         .compile_and_run
		build_environment: build_constraint.new_environment(['macos'], [])
	}
	assert ts.test_units(paths) == ['${paths[0]}\n${paths[1]}', '${paths[2]}\n${paths[3]}', paths[4]]
}

fn test_worker_args_keep_quoted_values_and_refresh_between_runs() {
	mut ts := TestSession{
		vargs: '-silent -cc tcc -cflags "-DNAME=two words" -gc none'
	}
	ts.init()
	assert ts.worker_args == ['-silent', '-cc', 'tcc', '-cflags', '-DNAME=two words', '-gc', 'none']
	assert ts.batch_args == ['-cc', 'tcc', '-cflags', '-DNAME=two words', '-gc', 'none']
	ts.vargs = '-w'
	ts.init()
	assert ts.worker_args == ['-w']
	assert ts.batch_args == ['-w']
}

fn test_vflags_are_part_of_the_batch_key() {
	assert test_file_vflags('fn test_a() {}\n') == ''
	assert test_file_vflags('// vtest vflags: -w\nfn test_a() {}\n') == '-w'
	assert test_file_vflags('// vtest vflags: -d a\n// vtest vflags:  -d b \nfn test_a() {}\n') == '-d b'
}

fn test_batch_rejects_backend_overrides_in_compiler_flags() {
	for flags in [['-b', 'wasm'], ['-backend=wasm'], ['-b=c'], ['-native']] {
		assert !test_batch_accepts_args(flags)
	}
	assert test_batch_accepts_args(['-path', '-native', '-no-parallel'])
}

fn test_env_cleanup_hook_accepts_only_environment_lines() {
	cleanup := "import os\n\nfn testsuite_begin() {\n\tos.unsetenv('VFLAGS')\n\tos.unsetenv('VOSARGS')\n\tos.setenv('VCOLORS', 'never', true)\n}\n\nfn test_a() {}\n"
	hook := test_env_cleanup_hook(test_code_text(cleanup), cleanup) or { panic('no hook') }
	assert hook.text == "os.unsetenv('VFLAGS')\nos.unsetenv('VOSARGS')\nos.setenv('VCOLORS', 'never', true)"
	assert cleanup[hook.start..hook.end].starts_with('fn testsuite_begin() {')
	assert cleanup[hook.start..hook.end].ends_with('\n}')
	for body in ["\tos.setenv('VFLAGS', value, true)", "\tos.setenv(name, 'x', true)",
		"\tos.setenv('VFLAGS', 'x', false)", '\tos.unsetenv(name)', '\tos.mkdir_all(root) or {}',
		''] {
		other := 'import os\n\nfn testsuite_begin() {\n${body}\n}\n'
		assert test_env_cleanup_hook(test_code_text(other), other) == none, body
	}
	// An empty hook has its closing brace immediately after the opening newline.
	empty_hook := 'import os\n\nfn testsuite_begin() {\n}\n'
	assert test_env_cleanup_hook(test_code_text(empty_hook), empty_hook) == none
	// Comments do not count, and the unsets can depend on the variable they reset.
	commented := "import os\n\nfn testsuite_begin() {\n\t// The CI jobs set it.\n\tos.unsetenv('VFLAGS')\n}\n"
	commented_hook := test_env_cleanup_hook(test_code_text(commented), commented) or {
		panic('no commented hook')
	}
	assert commented_hook.text == "os.unsetenv('VFLAGS')"
	conditional := "import os\n\nfn testsuite_begin() {\n\t// MSVC cannot target Linux.\n\tif os.getenv('VFLAGS').contains('msvc') {\n\t\tos.unsetenv('VFLAGS')\n\t}\n}\n\nfn test_a() {}\n"
	conditional_hook := test_env_cleanup_hook(test_code_text(conditional), conditional) or {
		panic('no conditional hook')
	}
	assert conditional_hook.text == "if os.getenv('VFLAGS').contains('msvc') {\nos.unsetenv('VFLAGS')\n}"
	assert conditional[conditional_hook.start..conditional_hook.end].ends_with('\t}\n}')
	for body in ["\tif os.getenv('VFLAGS').contains('msvc') {\n\t\tos.rm(path) or {}\n\t}",
		"\tif os.getenv('VFLAGS').contains('msvc') {\n\t}",
		"\tif os.exists(path) {\n\t\tos.unsetenv('VFLAGS')\n\t}",
		"\tos.rm(path) or {}\n\tif os.getenv('VFLAGS').contains('msvc') {\n\t\tos.unsetenv('VFLAGS')\n\t}"] {
		other := 'import os\n\nfn testsuite_begin() {\n${body}\n}\n'
		assert test_env_cleanup_hook(test_code_text(other), other) == none, body
	}
}

fn test_excluded_markers_are_calls_not_name_endings() {
	assert source_contains_marker('fn f() {\n\texit(1)\n}', 'exit(')
	assert source_contains_marker('fn f() {\n\tos.exit(1)\n}', 'exit(')
	assert source_contains_marker('println(arguments())', 'arguments()')
	assert !source_contains_marker('fn test_defer_early_exit() {}', 'exit(')
	assert !source_contains_marker('fn test_literal_arguments() {}', 'arguments()')
	assert !source_contains_marker('fn test_x() {\n\tmy_os.args_len()\n}', 'os.args')
}

fn test_code_text_blanks_string_literals_but_keeps_code() {
	code_only := 'fn a() {\n\tx := `x` // leave the rune and comment\n}\n'
	assert test_code_text(code_only) == code_only
	assert test_code_text("'single'") == "'      '"
	assert test_code_text('"double"') == '"      "'
	original := 'fn a() {\n\tprogram := \'\nfn main() {\n\texit(1)\n}\n\'\n\tb := "x\${it.name}y"\n\tr := r\'\\\'\n\tq := `\'`\n\t// it\'s a comment\n}\nfn c() {}\n'
	source := original.clone()
	code := test_code_text(source)
	assert source == original
	assert code.len == source.len
	assert code.count('\n') == source.count('\n')
	assert !code.contains('main') && !code.contains('exit(')
	// Interpolations, comments and rune literals stay; the code after them too.
	assert code.contains('\${it.name}')
	assert code.contains("// it's a comment")
	assert code.contains("`'`")
	assert test_file_top_level_names(code.split_into_lines()) == ['a', 'c']
}

fn test_text_blanks_comments_and_keeps_what_it_is_asked_to() {
	source := "a := 'x' // exit(1)\nb /* chdir /* nested */ setenv */ c\nd := '// in a string'\n"
	assert test_text(source) == "a := ' '           \nb                                 c\nd := '              '\n"
	assert test_text(source, keep_strings: true) == "a := 'x'           \nb                                 c\nd := '// in a string'\n"
	assert test_text(source, keep_comments: true) == test_code_text(source)
	assert test_text(source, keep_strings: true, keep_comments: true) == source
	assert test_text('x / y') == 'x / y'
	// `//*/` closes a block comment, as in the scanner; the code after it stays.
	assert test_text('/*\nfn old() {}\n//*/\nexit(0)\n') == '  \n           \n    \nexit(0)\n'
	assert test_text('/* a /*/ exit(0)') == '         exit(0)'
}

fn test_only_code_and_strings_and_vflags_choose_the_own_cache() {
	assert test_chooses_own_cache("args := ['-nocache']")
	assert test_chooses_own_cache("x := os.getenv('V3CACHE')")
	assert test_chooses_own_cache('// vtest vflags: -nocache')
	assert !test_chooses_own_cache('// a build with -nocache')
	assert !test_chooses_own_cache('/* V3CACHE */ fn f() {}')
	assert !test_chooses_own_cache('fn f() {}')
}

fn test_units_batch_internal_tests_of_one_module_without_name_clashes() ! {
	root := batch_test_root('units')!
	defer {
		os.rmdir_all(root) or {}
	}
	files := {
		'a_test.v':      'module util\nfn (m Mod) helper() {}\nfn test_a() {}\n'
		'b_test.v':      'module util\nfn test_b() {}\n'
		'c_test.v':      'module util\nfn (m Mod) helper() {}\nfn test_c() {}\n'
		'd_test.v':      'module util\nfn testsuite_begin() {}\nfn test_d() {}\n'
		'e_test.v':      'fn test_e() {}\n'
		'f_test.v':      'module util\n// vtest build: present_python?\nfn test_f() {}\n'
		'g_test.c.v':    'module util\nfn test_g() {}\n'
		'h_test.v':      'module util\nfn test_h() { os.setenv("X", "1", true) }\n'
		'global_test.v': 'module util\n__global g_x int\nfn test_global() {}\n'
		'i_test.v':      'module main\nfn test_i() {}\n'
		'j_test.v':      '#flag -lm\nfn test_j() {}\n'
		'k_test.v':      'module util\n\$if linux {\n\tconst it = 1\n}\nfn test_k() {}\n'
		'l_test.v':      'module util\nfn test_l() {\n\tit := 2\n\tassert it == 2\n}\n'
		// Programs in string literals declare and call what they like.
		'm_test.v':      "fn test_m() {\n\tp := '\nfn main() {\n\texit(1)\n}\n'\n\tassert p != ''\n}\n"
		'n_test.v':      "fn test_n() {\n\tp := '\nfn main() {\n\texit(2)\n}\n'\n\tassert p != ''\n}\n"
		// A build constraint that holds lets a file share a binary; `retry:` does not.
		'o_test.v':      'module util\n// vtest build: macos || linux\nfn test_o() {}\n'
		'p_test.v':      'module util\n// vtest retry: 2\nfn test_p() {}\n'
		// Test functions of one name share a batch, unless a file calls its own.
		'q_test.v':      'module util\nfn test_shared() {}\n'
		'r_test.v':      'module util\nfn test_shared() {}\n'
		's_test.v':      'module util\nfn test_shared() {}\nfn run() {\n\ttest_shared()\n}\n'
		// Every file's suite hooks run around its tests, under names of their own, which a
		// call of the hook does not know.
		't_test.v':      'module util\nfn testsuite_begin() {}\nfn test_t() {\n\ttestsuite_begin()\n}\n'
		// The name of a batch's executable is not that of its files.
		'u_test.v':      'module util\nfn test_u() {\n\tassert g_main_argv != 0\n}\n'
	}
	mut paths := []string{}
	for name, source in files {
		path := os.join_path(root, name)
		os.write_file(path, source)!
		paths << path
	}
	mut ts := TestSession{
		vexe:              os.executable()
		will_compile:      true
		exec_mode:         .compile_and_run
		build_environment: build_constraint.new_environment(['macos'], [])
	}
	units := ts.test_units(paths)
	// `k_test.v` declares a constant `it`, which `l_test.v` uses as a local.
	// `g_test.c.v` is a C backend test, which a batch is too.
	batch := '${paths[0]}\n${paths[1]}\n${paths[3]}\n${paths[6]}\n${paths[11]}\n${paths[15]}\n${paths[17]}\n${paths[18]}'
	// `main` tests share batches of their own; one with a `module main` clause is
	// compiled with its directory's other `main` sources, so it does not join those
	// without a clause. A file with C flags builds alone.
	main_batch := '${paths[4]}\n${paths[13]}\n${paths[14]}'
	// `c_test.v` clashes with `a_test.v` and starts a second batch of its own.
	assert units == [batch, '${paths[2]}\n${paths[12]}\n${paths[19]}', main_batch, paths[5], paths[7],
		paths[8], paths[9], paths[10], paths[16], paths[20], paths[21]]
	ts.exec_mode = .compile
	assert ts.test_units(paths) == paths
	ts.exec_mode = .compile_and_run
	ts.vargs = '-b js'
	assert ts.test_units(paths) == paths
}

// Tests of a program that is slow to compile can say that they restore what they change.
fn test_units_batch_main_tests_that_allow_it() ! {
	root := batch_test_root('allowed')!
	defer {
		os.rmdir_all(root) or {}
	}
	allowed := '// vtest batch: allowed\nmodule main\n'
	files := {
		'a_test.v':       'module main\nfn test_a() {}\n'
		'b_test.v':       allowed + 'fn test_b() { os.setenv("X", "1", true) }\n'
		'c_test.v':       allowed + 'import v.driver\nfn test_c() { assert os.args.len > 0 }\n'
		'cache_d_test.v': allowed + "fn test_d() { assert args() == ['-nocache'] }\n"
		// Without the line each of those runs on its own.
		'e_test.v':       'module main\nfn test_e() { os.setenv("X", "1", true) }\n'
		'f_test.v':       'module main\n// vtest batch: allowed or so\nfn test_f() { os.chdir("x") or {} }\n'
		// The line does not cover a program that ends or starts itself, or hooks around tests.
		'g_test.v':       allowed + 'fn test_g() { exit(0) }\n'
		'h_test.v':       allowed + 'fn test_h() { os.system(os.executable()) }\n'
		'i_test.v':       allowed + 'fn before_each() {}\nfn test_i() {}\n'
		// A hook that clears variables does not keep it apart from files without that hook.
		'j_test.v':       allowed + "fn testsuite_begin() {\n\tos.unsetenv('X')\n}\n\nfn test_j() {}\n"
		'k_test.v':       "module main\nfn testsuite_begin() {\n\tos.unsetenv('X')\n}\n\nfn test_k() {}\n"
	}
	mut paths := []string{}
	for name, source in files {
		path := os.join_path(root, name)
		os.write_file(path, source)!
		paths << path
	}
	mut ts := TestSession{
		vexe:         os.executable()
		will_compile: true
		exec_mode:    .compile_and_run
	}
	assert ts.test_units(paths) == [
		'${paths[0]}\n${paths[1]}\n${paths[2]}\n${paths[3]}\n${paths[9]}',
		paths[4],
		paths[5],
		paths[6],
		paths[7],
		paths[8],
		paths[10],
	]
	assert test_file_import_group(files['c_test.v'], 'main') == ''
	assert test_file_import_group('module main\nimport v.driver\n', 'main') == 'compiler'
	assert test_file_import_group('// vtest batch: allowed\nimport v.driver\n', '') == 'compiler'
}

fn test_units_keep_native_compiler_directives_apart() ! {
	root := batch_test_root('includes')!
	defer {
		os.rmdir_all(root) or {}
	}
	files := {
		'a_test.v': 'module util\n\$if !windows {\n\t#flag -I @VEXEROOT/mocks/a\n}\nfn test_a() {}\n'
		'b_test.v': 'module util\nfn test_b() {}\n'
		'c_test.v': 'module util\n#flag -I @VEXEROOT/mocks/c\nfn test_c() {}\n'
		'd_test.v': 'module util\n#flag -I @VEXEROOT/mocks/a\n#flag -lm\nfn test_d() {}\n'
		'e_test.v': 'module util\n#flag -DVTEST_FEATURE\nfn test_e() {}\n'
		'f_test.v': 'module util\nfn test_f() {}\n'
		'g_test.v': 'module util\n@[console]\nfn test_g() {}\n'
		'h_test.v': 'module util\n@[noinit]\nstruct Example {}\nfn test_h() {}\n'
	}
	mut paths := []string{}
	for name, source in files {
		path := os.join_path(root, name)
		os.write_file(path, source)!
		paths << path
	}
	mut ts := TestSession{
		vexe:         os.executable()
		will_compile: true
		exec_mode:    .compile_and_run
	}
	assert ts.test_units(paths) == [
		paths[0],
		'${paths[1]}\n${paths[5]}',
		paths[2],
		paths[3],
		paths[4],
		paths[6],
		paths[7],
	]
}

// Globals of `main` tests are names like the others, which the compiler renames when an
// earlier file of a batch declares them too; `before_each` and `after_each` would run
// around the tests of every file of a batch.
fn test_units_batch_main_tests_with_globals_but_not_each_hooks() ! {
	root := batch_test_root('globals')!
	defer {
		os.rmdir_all(root) or {}
	}
	files := {
		'a_test.v': '__global a_count = 0\nfn test_a() {\n\ta_count++\n}\n'
		'b_test.v': '__global (\n\tb_count int\n)\nfn test_b() {}\n'
		'c_test.v': 'fn test_c() {}\n'
		'd_test.v': '__global a_count = 1\nfn test_d() {}\n'
		'e_test.v': 'fn\tafter_each() {}\nfn test_e() {}\n'
		'f_test.v': 'fn\tbefore_each() {}\nfn test_f() {}\n'
		// Whether the program starts threads depends on all of its files.
		'g_test.v': 'fn test_g() {\n\t\$if threads {\n\t\tassert false\n\t}\n}\n'
		'h_test.v': 'fn test_h() { exit (0) }\n'
	}
	mut paths := []string{}
	for name, source in files {
		path := os.join_path(root, name)
		os.write_file(path, source)!
		paths << path
	}
	mut ts := TestSession{
		vexe:              os.executable()
		will_compile:      true
		exec_mode:         .compile_and_run
		build_environment: build_constraint.new_environment(['macos'], [])
	}
	assert ts.test_units(paths) == [
		'${paths[0]}\n${paths[1]}\n${paths[2]}\n${paths[3]}',
		paths[4],
		paths[5],
		paths[6],
		paths[7],
	]
}

// The compiler renames a type or a function that an earlier file of a batch declares too,
// with the methods of the type; methods of a type of the module clash.
fn test_units_batch_files_that_declare_types_of_one_name() ! {
	root := batch_test_root('types')!
	defer {
		os.rmdir_all(root) or {}
	}
	files := {
		'a_test.v': 'struct Foo {}\nfn (f Foo) run() {}\nfn test_a() {}\n'
		'b_test.v': 'enum Foo {\n\tx\n}\nfn (f Foo) run() {}\nfn test_b() {}\n'
		'c_test.v': 'fn helper() {}\nfn test_c() {}\n'
		'd_test.v': 'fn helper() {}\nfn test_d() {}\n'
		'e_test.v': 'module util\nfn (m Mod) helper() {}\nfn test_e() {}\n'
		'f_test.v': 'module util\nfn (m Mod) helper() {}\nfn test_f() {}\n'
	}
	mut paths := []string{}
	for name, source in files {
		path := os.join_path(root, name)
		os.write_file(path, source)!
		paths << path
	}
	mut ts := TestSession{
		vexe:              os.executable()
		will_compile:      true
		exec_mode:         .compile_and_run
		build_environment: build_constraint.new_environment(['macos'], [])
	}
	assert ts.test_units(paths) == [
		'${paths[0]}\n${paths[1]}\n${paths[2]}\n${paths[3]}',
		paths[4],
		paths[5],
	]
}

// `v vet` gets the same options for every file of a command (see tool_units).
fn test_tool_units_group_files_that_get_the_same_vet_options() ! {
	root := batch_test_root('tool-units')!
	defer {
		os.rmdir_all(root) or {}
	}
	mut paths := []string{}
	for name, source in {
		'a.v':        'module main\n'
		'global_b.v': 'module main\r\n// vtest vflags:  -W \r\n'
		'c.v':        'module main\n// vtest vflags: -d cleared\n// vtest vflags:'
		'global_d.v': 'module main\r// vtest vflags: -d replaced\r// vtest vflags: -W'
		'e.v':        'module main\n// vtest vflags: -W\n'
		'f.v':        'module main\n // vtest vflags: -W\n'
	} {
		path := os.join_path(root, name)
		os.write_file(path, source)!
		planned := read_vet_batch_file(path)
		assert planned.vflags == get_test_details(path).vflags
		size := planned.source_size or { panic('expected a source size for ${path}') }
		assert size == u64(source.len)
		paths << path
	}
	assert read_vet_batch_file(root).source_size == none
	assert read_vet_batch_file(os.join_path(root, 'missing.v')).source_size == none
	mut vet := TestSession{
		vexe:  @VEXE
		vargs: '-silent vet'
	}
	vet.init()
	assert vet.can_batch_tool_runs()
	assert vet.tool_units(paths) == ['${paths[0]}\n${paths[2]}\n${paths[5]}',
		'${paths[1]}\n${paths[3]}', paths[4]]
	batch_paths := [os.real_path(paths[1]), os.real_path(paths[3])]
	os.write_file(paths[1], 'module main\n// vtest vflags: -d replacement\n')!
	assert vet.tool_batch_argv(paths[1], batch_paths) == [@VEXE, '-skip-running', 'vet',
		'-enable-globals', '-W', ...batch_paths]
	assert vet.tool_units([paths[1], paths[3]]) == [paths[1], paths[3]]
	assert vet.tool_batch_argv(paths[1], [batch_paths[0]]) == [@VEXE, '-skip-running', 'vet',
		'-enable-globals', '-d', 'replacement', batch_paths[0]]
	assert paths[0] !in vet.vet_batch_files

	mut fmt := TestSession{
		vargs: '-silent fmt -inprocess -verify'
	}
	assert fmt.can_batch_tool_runs()
	assert fmt.tool_units(paths) == [paths.join('\n')]
	many := []string{len: 2 * tool_batch_size + 1, init: 'file ${index}.v'}
	assert fmt.tool_units(many) == [many[..tool_batch_size].join('\n'),
		many[tool_batch_size..2 * tool_batch_size].join('\n'), many.last()]
	assert fmt.tool_units([]string{}).len == 0
	assert TestSession{
		vargs: 'fmt -inprocess -l'
	}.can_batch_tool_runs()
	assert !TestSession{
		vargs: 'fmt -w'
	}.can_batch_tool_runs()
}

fn test_vet_batch_uses_the_resolved_target_that_supplied_its_flags() ! {
	$if !windows {
		root := batch_test_root('vet-path')!
		defer {
			os.rmdir_all(root) or {}
		}
		first := os.join_path(root, 'global_first.v')
		other := os.join_path(root, 'other.v')
		link := os.join_path(root, 'entry.v')
		os.write_file(first, 'module main\n// vtest vflags: -W\n')!
		os.write_file(other, 'module main\n')!
		os.symlink(first, link)!
		mut vet := TestSession{
			vexe:  @VEXE
			vargs: '-silent vet'
		}
		vet.init()
		assert vet.tool_units([link, first]) == ['${link}\n${first}']
		os.rm(link)!
		os.symlink(other, link)!
		assert os.real_path(link) == os.real_path(other)
		paths := vet.tool_batch_paths([link, first])
		resolved_first := os.real_path(first)
		assert paths == [resolved_first, resolved_first]
		assert vet.tool_batch_argv(link, paths) == [@VEXE, '-skip-running', 'vet', '-enable-globals',
			'-W', ...paths]
		assert vet.tool_units([link]) == [link]
		assert vet.tool_batch_paths([link]) == [os.real_path(other)]
	}
}

fn test_vet_batch_failure_keeps_individual_flags() ! {
	root := batch_test_root('vet-fallback')!
	defer {
		os.rmdir_all(root) or {}
	}
	first := os.join_path(root, 'first.v')
	foreign_os := if os.user_os() == 'windows' { 'linux' } else { 'windows' }
	second := os.join_path(root, 'second_${foreign_os}_test.v')
	os.write_file(first, '// vtest vflags: -W\nmodule main\n')!
	os.write_file(second, 'module main\n\npub fn missing_doc() {}\n\n// vtest vflags: -W\n')!
	mut ts := new_test_session('-silent -no-prod-options vet', false)
	ts.fail_fast = false
	ts.vexe = @VEXE
	ts.files << [first, second]
	ts.test()
	assert os.real_path(second) !in ts.skip_files
	assert ts.benchmark.nok == 1
	assert ts.benchmark.nfail == 1
	rlock ts.failed_files {
		assert ts.failed_files == [os.real_path(second)]
	}
}

// A command over several files that rejects one of them names that file, and only that one.
fn test_tool_batch_that_fails_names_only_the_rejected_file() ! {
	root := batch_test_root('tool-batch')!
	defer {
		os.rmdir_all(root) or {}
	}
	mut paths := []string{}
	for name, source in {
		'a.v': 'module main\n\nfn main() {\n\tprintln(1)\n}\n'
		'b.v': '// vtest build: false\nmodule main\nfn main() {\n  x:=1\n println(x)\n}\n'
		'c.v': 'module main\n\nfn main() {\n\tprintln(3)\n}\n'
	} {
		path := os.join_path(root, name)
		os.write_file(path, source)!
		paths << path
	}
	// Exercise both policies explicitly, independent of the outer CI session.
	for stop_early in [false, true] {
		mut ts := new_test_session('-silent -no-prod-options fmt -inprocess -verify', false)
		ts.fail_fast = stop_early
		ts.vexe = @VEXE
		ts.custom_defines << 'fmt_build_probe'
		ts.files << paths
		assert ts.tool_units(paths) == [paths.join('\n')]
		ts.test()
		assert 'fmt_build_probe' !in ts.build_environment.defines
		expected_ok := if stop_early { 1 } else { 2 }
		assert ts.benchmark.nok == expected_ok
		assert ts.benchmark.nfail == 1
		rlock ts.failed_files {
			assert ts.failed_files == [os.real_path(paths[1])]
		}
	}
}

// `v test-fmt` fails only the files that cannot be formatted; one that formats differently passes.
fn test_fmt_list_batch_fails_only_the_file_that_cannot_be_formatted() ! {
	root := batch_test_root('fmt-list-batch')!
	defer {
		os.rmdir_all(root) or {}
	}
	mut paths := []string{}
	for name, source in {
		'a.v': 'module main\n\nfn main() {\n\tprintln(1)\n}\n'
		'b.v': 'module main\nfn main( {\n'
		'c.v': 'module main\nfn main() {\n  x:=1\n println(x)\n}\n'
	} {
		path := os.join_path(root, name)
		os.write_file(path, source)!
		paths << path
	}
	outer_vtmp := os.vtmp_dir()
	// Exercise both policies explicitly, independent of the outer CI session.
	for stop_early in [false, true] {
		mut ts := new_test_session('-silent -no-prod-options fmt -inprocess -l', false)
		ts.fail_fast = stop_early
		ts.vexe = @VEXE
		ts.files << paths
		assert ts.tool_units(paths) == [paths.join('\n')]
		assert os.dir(ts.vtmp_dir) == outer_vtmp
		ts.test()
		// Consecutive sessions are siblings; nesting them overflowed Windows' path limit.
		assert os.getenv('VTMP') == outer_vtmp
		expected_ok := if stop_early { 1 } else { 2 }
		assert ts.benchmark.nok == expected_ok
		assert ts.benchmark.nfail == 1
		rlock ts.failed_files {
			assert ts.failed_files == [os.real_path(paths[1])]
		}
	}
}

fn test_tool_units_largest_first_uses_total_input_size() ! {
	root := batch_test_root('tool-unit-sizes')!
	defer {
		os.rmdir_all(root) or {}
	}
	small := os.join_path(root, 'small.v')
	first := os.join_path(root, 'first.v')
	second := os.join_path(root, 'second.v')
	large := os.join_path(root, 'large.v')
	missing := os.join_path(root, 'missing.v')
	os.write_file(small, 'a')!
	os.write_file(first, 'bc')!
	os.write_file(second, 'de')!
	os.write_file(large, 'fghijk')!
	batch := '${first}\n${second}'
	units := [small, batch, missing, large, second, first]
	expected := [
		large,
		batch,
		second,
		first,
		small,
		missing,
	]
	mut ts := TestSession{
		vargs: 'vet'
	}
	assert ts.tool_units_largest_first(units) == expected
	ts.tool_units([small, first, second, large, missing])
	os.write_file(small, 'this file has grown since planning')!
	assert ts.tool_units_largest_first(units) == expected
	os.write_file(missing, 'this file could not be read during planning')!
	assert ts.tool_units_largest_first(units)[0] == missing
}

// A file that is built with `-prod` goes first, then units with files that start other
// programs, a batch of several of them before a single one; the others keep their order.
fn test_units_longest_first_puts_units_that_start_programs_first() ! {
	root := batch_test_root('longest')!
	defer {
		os.rmdir_all(root) or {}
	}
	files := {
		'a_test.v': 'fn test_a() {}\n'
		'b_test.v': 'fn test_b() {\n\t_ = os.execute(@VEXE)\n}\n'
		'c_test.v': 'fn test_c() {}\n'
		'd_test.v': "fn test_d() {\n\t_ = os.execute('v')\n}\n"
		'e_test.v': "fn test_e() {\n\tprogram := 'os.execute(@VEXE)'\n\tassert program != ''\n}\n"
		'f_test.v': '// vtest vflags: -prod\nfn test_f() {}\n'
		'g_test.v': '// vtest vflags: -d not-prod\nfn test_g() {}\n'
		'h_test.v': "fn test_h() {\n\t_ = os.exec([@VEXE, '-autofree', 'probe.v'])\n}\n"
		'i_test.v': 'fn test_i() { _ = os.exec([@VEXE, "-autofree", "probe.v"]) }\nfn test_i_extra() {}\n'
	}
	mut paths := []string{}
	for name, source in files {
		path := os.join_path(root, name)
		os.write_file(path, source)!
		paths << path
	}
	batch := '${paths[2]}\n${paths[3]}'
	// Many tests that start programs take longer than a batch of two such files.
	many := os.join_path(root, 'many_test.v')
	os.write_file(many, 'fn test_b() {\n\t_ = os.execute(@VEXE)\n}\n'.repeat(9))!
	assert test_units_longest_first([batch, paths[1], many], true) == [many, batch, paths[1]]
	assert test_units_longest_first([paths[8], many, paths[7]], true) == [paths[7], many, paths[8]]
	assert test_units_longest_first([paths[0], paths[1], batch, paths[4], paths[5], paths[6], paths[7]],
		true) == [
		paths[5],
		paths[7],
		batch,
		paths[1],
		paths[0],
		paths[4],
		paths[6],
	]
}

fn test_batching_and_ordering_use_scanned_sources() ! {
	root := batch_test_root('planning_sources')!
	defer { os.rmdir_all(root) or {} }
	ordinary := os.join_path(root, 'ordinary_test.v')
	production := os.join_path(root, 'production_test.v')
	os.write_file(ordinary, 'fn test_ordinary() {}\n')!
	os.write_file(production, 'fn test_production() {}\n')!
	sources := {
		production: '// vtest vflags: -prod\nfn test_production() {}\n'
	}
	mut ts := TestSession{
		vexe:         os.executable()
		will_compile: true
		exec_mode:    .compile_and_run
	}
	files := [ordinary, production]
	assert ts.test_units(files) == [files.join('\n')]
	assert ts.test_units(files, sources: sources) == files
	assert test_units_longest_first(files, false, sources: sources) == [production, ordinary]
}

fn test_batching_reuses_resolved_paths_for_skipping_aliases() ! {
	$if !windows {
		root := os.real_path(batch_test_root('resolved_paths')!)
		defer { os.rmdir_all(root) or {} }
		skipped := os.join_path(root, 'skipped_test.v')
		ordinary := os.join_path(root, 'ordinary_test.v')
		alias := os.join_path(root, 'alias_test.v')
		os.write_file(skipped, 'fn test_skipped() {}\n')!
		os.write_file(ordinary, 'fn test_ordinary() {}\n')!
		os.symlink(skipped, alias)!
		resolved := os.real_path(alias)
		mut ts := TestSession{
			vexe:         os.executable()
			will_compile: true
			exec_mode:    .compile_and_run
			skip_files:   [resolved]
		}
		files := [alias, ordinary]
		assert ts.test_units(files) == files

		// Retarget the alias after saving its path and source during preflight.
		sources := {
			alias: os.read_file(skipped)!
		}
		resolved_paths := {
			alias: resolved
		}
		os.rm(alias)!
		os.symlink(ordinary, alias)!
		assert ts.test_units(files, sources: sources) == [files.join('\n')]
		ts.resolved_paths = resolved_paths.clone()
		assert ts.test_units(files, sources: sources, resolved_paths: ts.resolved_paths) == files
		assert ts.resolved_test_path(alias) == skipped
		assert ts.resolved_test_path(ordinary) == ordinary
		ts.resolved_paths.clear()
		assert ts.resolved_test_path(alias) == ordinary
	}
}

fn test_units_longest_first_counts_large_imports_once_per_unit() ! {
	root := batch_test_root('import_weight')!
	defer {
		os.rmdir_all(root) or {}
	}
	small := os.join_path(root, 'small_test.v')
	network := os.join_path(root, 'network_test.v')
	web := os.join_path(root, 'web_test.v')
	compiler := os.join_path(root, 'compiler_test.v')
	nested := os.join_path(root, 'nested_test.v')
	os.write_file(small, 'fn test_small() {}\n')!
	os.write_file(network, 'import net.http\n\nfn test_network() {}\n')!
	os.write_file(web, 'import veb\n\nfn test_web() {}\n')!
	os.write_file(compiler, 'import v.parser\n\nfn test_compiler() {}\n')!
	os.write_file(nested, 'fn test_nested() {\n\t_ = os.execute(@VEXE)\n}\n')!
	network_batch := '${network}\n${web}'
	units := [small, network_batch, nested, compiler, web]
	assert test_units_longest_first(units, true) == [
		compiler,
		nested,
		network_batch,
		web,
		small,
	]
	assert test_units_longest_first(units, false) == [nested, network_batch, small, compiler, web]
}

// Test files that spend much of their time starting programs get separate binaries.
fn test_units_batch_one_long_file_at_most() ! {
	root := batch_test_root('long')!
	defer {
		os.rmdir_all(root) or {}
	}
	many := []string{len: test_batch_long_tests, init: 'fn test_NAME_${index}() {\n\t_ = os.execute(@VEXE)\n}\n'}.join('')
	files := {
		'a_test.v': many.replace('NAME', 'a')
		'b_test.v': many.replace('NAME', 'b')
		'c_test.v': 'fn test_c() {\n\t_ = os.execute(@VEXE)\n}\n'
		'd_test.v': many.replace('NAME', 'd').replace('os.execute(@VEXE)', '1')
		'e_test.v': "fn test_e() {\n\t_ = os.execute(@VEXE + os.join_path('v', 'v.v'))\n}\n"
		'm_test.v': 'module m\n' + many.replace('NAME', 'm')
		'n_test.v': 'module m\n' + many.replace('NAME', 'n')
	}
	mut paths := []string{}
	for name, source in files {
		path := os.join_path(root, name)
		os.write_file(path, source)!
		paths << path
	}
	mut ts := TestSession{
		vexe:              os.executable()
		will_compile:      true
		exec_mode:         .compile_and_run
		build_environment: build_constraint.new_environment(['macos'], [])
	}
	assert ts.test_units(paths) == [[paths[0], paths[2], paths[3]].join('\n'), paths[1], paths[4],
		paths[5], paths[6]]
	// A file that builds the compiler starts before one with a few more tests.
	assert test_units_longest_first([paths[2], paths[0], paths[4]], true) == [
		paths[4],
		paths[0],
		paths[2],
	]
}

fn test_optimized_freestanding_builds_start_early_in_separate_units() ! {
	root := batch_test_root('freestanding')!
	defer {
		os.rmdir_all(root) or {}
	}
	first_source := "fn test_first() { _ = os.exec([@VEXE, '-prod', '-freestanding', 'first.v']) }\n"
	second_source := 'fn test_second() { _ = os.exec([@VEXE, "-freestanding", "-prod", "second.v"]) }\n'
	debug_source := first_source.replace('test_first', 'test_debug').replace("'-prod', ", '')
	first := os.join_path(root, 'first_test.v')
	second := os.join_path(root, 'second_test.v')
	debug := os.join_path(root, 'debug_test.v')
	os.write_file(first, first_source)!
	os.write_file(second, second_source)!
	os.write_file(debug, debug_source)!
	assert test_units_longest_first([debug, first, second], true) == [first, second, debug]
	assert test_file_weight('fn test_text() { println("@VEXE \'-prod\' \'-freestanding\'") }') == 1

	mut ts := TestSession{
		vexe:              os.executable()
		will_compile:      true
		exec_mode:         .compile_and_run
		build_environment: build_constraint.new_environment(['linux'], [])
	}
	assert ts.test_units([first, second, debug]) == [first + '\n' + debug, second]
}

fn test_native_compiler_fixtures_start_early_in_separate_units() ! {
	root := batch_test_root('native_compiler_fixtures')!
	defer { os.rmdir_all(root) or {} }
	native := os.join_path(root, 'native_test.v')
	optimized := os.join_path(root, 'optimized_test.v')
	ordinary := os.join_path(root, 'ordinary_test.v')
	os.write_file(native, 'fn test_native() { _ = native_fixture.run(backend, compiler, path, args) }\n')!
	os.write_file(optimized, "fn test_optimized() { _ = os.exec([@VEXE, '-prod', '-freestanding', 'probe.v']) }\n")!
	os.write_file(ordinary, 'fn test_ordinary() { _ = os.exec(["native_fixture.build(backend, compiler, path)"]) }\n')!
	assert test_units_longest_first([ordinary, optimized, native], true) == [
		native,
		optimized,
		ordinary,
	]
	assert test_file_weight('fn test_build() { native_fixture.build(backend, compiler, path) }') ==
		test_file_weight(os.read_file(native)!)

	mut ts := TestSession{
		vexe:         os.executable()
		will_compile: true
		exec_mode:    .compile_and_run
	}
	assert ts.test_units([optimized, native, ordinary]) == [
		optimized + '\n' + ordinary,
		native,
	]
}

fn test_comptime_fixtures_do_not_build_a_helper_compiler() ! {
	root := batch_test_root('comptime_fixtures')!
	defer { os.rmdir_all(root) or {} }
	meta := os.join_path(root, 'meta_test.v')
	freestanding := os.join_path(root, 'freestanding_test.v')
	ordinary := os.join_path(root, 'ordinary_test.v')
	meta_source := "fn test_meta() { _ = cmdexec.run_with_timeout(@VEXE, ['-meta-limit', '1000', 'probe.v'], 1000) }\n"
	ordinary_source := "fn test_ordinary() { _ = os.exec([@VEXE, 'probe.v']) }\n"
	os.write_file(meta, meta_source)!
	os.write_file(freestanding, "fn test_freestanding() { _ = os.exec([@VEXE, '-prod', '-freestanding', 'probe.v']) }\n")!
	os.write_file(ordinary, ordinary_source)!
	assert test_file_weight(meta_source) == test_file_weight(ordinary_source)
	assert test_units_longest_first([ordinary, freestanding, meta], true) == [
		freestanding,
		ordinary,
		meta,
	]

	mut ts := TestSession{
		vexe:         os.executable()
		will_compile: true
		exec_mode:    .compile_and_run
	}
	assert ts.test_units([freestanding, meta, ordinary]) == [
		freestanding + '\n' + meta + '\n' + ordinary,
	]
}

fn test_compiler_cache_suites_start_early_in_separate_units() ! {
	root := batch_test_root('cache_suites')!
	defer {
		os.rmdir_all(root) or {}
	}
	template := "fn test_NAME_cold() { _ = os.exec([@VEXE, '-show-timings', 'probe.v']) }
fn test_NAME_warm() { _ = os.getenv('V3_CACHE_TRACE') }
fn test_NAME_edited() {}
"
	first := os.join_path(root, 'first_test.v')
	second := os.join_path(root, 'second_test.v')
	ordinary := os.join_path(root, 'ordinary_test.v')
	os.write_file(first, template.replace('NAME', 'first'))!
	os.write_file(second, template.replace('NAME', 'second'))!
	os.write_file(ordinary, template.replace('NAME', 'ordinary').replace('V3_CACHE_TRACE', 'OTHER_ENV'))!
	assert test_units_longest_first([ordinary, first, second], true) == [first, second, ordinary]
	assert test_file_weight("fn test_short() { _ = os.exec([@VEXE, '-show-timings', 'V3_CACHE_TRACE']) }") == test_file_weight("fn test_short() { _ = os.exec([@VEXE, '-show-timings', 'probe.v']) }")

	mut ts := TestSession{
		vexe:              os.executable()
		will_compile:      true
		exec_mode:         .compile_and_run
		build_environment: build_constraint.new_environment(['linux'], [])
	}
	assert ts.test_units([first, second, ordinary]) == [first + '\n' + ordinary, second]
}

// A file with `global` in its path is compiled with `-enable-globals`, apart from the others
// unless the session passes that for all files, or only its name says `global`.
fn test_units_keep_global_files_apart_only_without_enable_globals() ! {
	root := batch_test_root('paths')!
	defer {
		os.rmdir_all(root) or {}
	}
	folder := os.join_path(root, 'globals')
	os.mkdir_all(folder)!
	mut paths := []string{}
	for name, source in {
		'a_test.v':         'fn test_a() {}\n'
		'b_global_test.v':  '__global b_count = 0\nfn test_b() {}\n'
		'c_test.v':         'fn test_c() {}\n'
		'd_global_test.v':  "// Not a __global.\nfn test_d() {\n\tassert '__global d = 0' != ''\n}\n"
		'globals/e_test.v': '__global e_count = 0\nfn test_e() {}\n'
		'globals/f_test.v': 'fn test_f() {}\n'
	} {
		path := os.join_path(root, name)
		os.write_file(path, source)!
		paths << path
	}
	mut ts := TestSession{
		vexe:              os.executable()
		will_compile:      true
		exec_mode:         .compile_and_run
		build_environment: build_constraint.new_environment(['macos'], [])
	}
	folder_batch := paths[4..].join('\n')
	assert ts.test_units(paths) == ['${paths[0]}\n${paths[2]}\n${paths[3]}', paths[1], folder_batch]
	ts.vargs = '-gc none -enable-globals'
	assert ts.test_units(paths) == [paths[..4].join('\n'), folder_batch]
}

// Tests that import the compiler's modules, or the network ones, share their binaries with
// each other: a batch compiles the modules of all its files.
fn test_units_batch_tests_by_the_large_modules_they_import() ! {
	root := batch_test_root('imports')!
	defer {
		os.rmdir_all(root) or {}
	}
	files := {
		'a_test.v': 'import os\n\nfn test_a() {\n\tassert os.getpid() > 0\n}\n'
		'b_test.v': 'import v.types\n\nfn test_b() {\n\t_ := types.Type(types.void_)\n}\n'
		'c_test.v': 'import net.http\n\nfn test_c() {\n\t_ := http.Request{}\n}\n'
		'd_test.v': 'fn test_d() {}\n'
		'e_test.v': 'import v.parser\n\nfn test_e() {\n\t_ := parser.Parser{}\n}\n'
		'f_test.v': 'import veb\n\nfn test_f() {\n\t_ := veb.RawHtml("")\n}\n'
	}
	mut paths := []string{}
	for name, source in files {
		path := os.join_path(root, name)
		os.write_file(path, source)!
		paths << path
	}
	mut ts := TestSession{
		vexe:              os.executable()
		will_compile:      true
		exec_mode:         .compile_and_run
		build_environment: build_constraint.new_environment(['macos'], [])
	}
	assert ts.test_units(paths) == ['${paths[0]}\n${paths[3]}', '${paths[1]}\n${paths[4]}',
		'${paths[2]}\n${paths[5]}']
	// VTEST_LIST_UNITS: a line for each file, and an empty one after each unit but the last.
	list := os.join_path(root, 'units.txt')
	ts.write_units(list, [paths[0], paths[1], paths[3]])!
	assert os.read_file(list)! == '${paths[0]}\n${paths[3]}\n\n${paths[1]}\n'
}

// The compiler renames a constant at the top level of two files of a batch; a constant
// still clashes with a local of another file, and one of a `$if` branch is not renamed.
fn test_units_batch_files_that_declare_constants_of_one_name() ! {
	root := batch_test_root('consts')!
	defer {
		os.rmdir_all(root) or {}
	}
	files := {
		'a_test.v': "const text = 'a'\nfn test_a() {\n\tassert text == 'a'\n}\n"
		'b_test.v': "const text = 'b'\nfn test_b() {\n\tassert text == 'b'\n}\n"
		'c_test.v': "fn test_c() {\n\ttext := 'c'\n\tassert text == 'c'\n}\n"
		'd_test.v': "\$if linux {\n\tconst text = 'd'\n}\nfn test_d() {}\n"
	}
	mut paths := []string{}
	for name, source in files {
		path := os.join_path(root, name)
		os.write_file(path, source)!
		paths << path
	}
	mut ts := TestSession{
		vexe:              os.executable()
		will_compile:      true
		exec_mode:         .compile_and_run
		build_environment: build_constraint.new_environment(['macos'], [])
	}
	assert ts.test_units(paths) == ['${paths[0]}\n${paths[1]}', paths[2], paths[3]]
}

fn test_batch_timeout_grows_with_the_files_that_start_programs() {
	plain := 'fn test_a() {}\n'
	mention := "// os.exec( in a comment\nfn test_a() { assert 'x' == 'x' }\n"
	starts := 'import os\nfn test_a() { os.exec([@VEXE]) }\n'
	assert test_batch_timeout_s(300, []string{len: 16, init: plain}) == 300
	assert test_batch_timeout_s(300, []string{len: 16, init: mention}) == 300
	assert test_batch_timeout_s(300, [starts, plain, plain]) == 300
	assert test_batch_timeout_s(300, [starts, plain, starts]) == 600
	assert test_batch_timeout_s(300, []string{len: 16, init: starts}) == 900
	assert test_batch_timeout_s(600, []string{len: 16, init: starts}) == 900
	// A limit that is already long, or turned off, stays.
	assert test_batch_timeout_s(3600, []string{len: 16, init: starts}) == 3600
	assert test_batch_timeout_s(0, []string{len: 16, init: starts}) == 0
}

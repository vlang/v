import os
import v.cmdexec

const project_probe_env = {
	'VCOLORS': 'never'
}

fn testsuite_begin() {
	// TODO: remove this, when after vc/v.c *also* uses `_cache`, instead of `cache`:
	old_cache_path := os.join_path(os.vmodules_dir(), 'cache')
	dump(old_cache_path)
	if os.exists(old_cache_path) {
		os.rmdir_all(old_cache_path)!
	}
}

fn vroot_path(relpath string) string {
	return os.real_path(os.join_path(@VMODROOT, relpath))
}

fn write_file(path string, content string) {
	os.write_file(path, content) or { panic(err) }
}

fn setup_module_resolution_workdir_fixture() string {
	workspace := os.join_path(os.vtmp_dir(),
		'v_module_resolution_independent_of_workdir_${os.getpid()}')
	interp := r'${'
	os.rmdir_all(workspace) or {}
	os.mkdir_all(os.join_path(workspace, 'app')) or { panic(err) }
	os.mkdir_all(os.join_path(workspace, 'lib')) or { panic(err) }
	write_file(os.join_path(workspace, '.v.mod.stop'), '')
	write_file(os.join_path(workspace, 'app', 'v.mod'),
		"Module {\n\tname: 'app'\n\tdescription: ''\n\tversion: ''\n\tlicense: ''\n\tdependencies: []\n}\n")
	write_file(os.join_path(workspace, 'app', 'main.v'),
		"module main\n\nimport lib\n\nfn main() {\n\tprintln('Hello ${interp}lib.square(4)}!')\n}\n")
	write_file(os.join_path(workspace, 'lib', 'v.mod'),
		"Module {\n\tname: 'lib'\n\tdescription: ''\n\tversion: ''\n\tlicense: ''\n\tdependencies: []\n}\n")
	write_file(os.join_path(workspace, 'lib', 'lib.v'),
		'module lib\n\npub fn square(x int) int {\n\treturn x * x\n}\n')
	return workspace
}

fn vrun_ok(options string, path string) string {
	return vrun_ok_in_dir('', options, path)
}

fn project_compiler_args(args []string) []string {
	job := os.getenv('GITHUB_JOB')
	if job !in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] {
		return args
	}
	runs_project := 'run' in args || 'crun' in args
	mut flags := []string{}
	if runs_project && '-gc' !in args {
		flags << ['-gc', 'none']
	}
	$if linux {
		checks_host := '-os' !in args && ('-check' in args || '-check-syntax' in args)
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if runs_project || (checks_host && (job == 'sanitize-memory-clang' || asan_glibc)) {
			// Reuse the shard's libc choice for host checks and cached runtime builds.
			flags << '-glibc'
		}
	}
	return if flags.len > 0 { [...flags, ...args] } else { args }
}

fn vrun_ok_in_dir(workdir string, options string, path string) string {
	args := project_compiler_args(os.split_args(options) or { panic(err) })
	res := cmdexec.run_in_merged_with_env(@VEXE, [...args, path], workdir, project_probe_env)
	if res.exit_code != 0 {
		cmd := [@VEXE, ...args, path].map(os.quoted_path(it)).join(' ')
		eprintln('> failing vrun cmd: ${cmd}')
		eprintln('> output:\n${res.output}')
		assert res.exit_code == 0
	}
	return res.output
}

fn test_projects_should_run() {
	$if windows {
		return
	}
	res := vrun_ok('run', vroot_path('vlib/v/tests/testdata/enum_in_builtin') + os.path_separator)
	assert res.trim_space() == 'v0'
}

fn test_running_subdir_project_with_parent_vmod_works() {
	root := os.join_path(os.vtmp_dir(), 'v_subdir_project_with_parent_vmod_${os.getpid()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	os.mkdir_all(os.join_path(root, 'hexagonal', 'application'))!
	os.write_file(os.join_path(root, 'v.mod'), 'Module {\nname: "vanilla3"\n}')!
	os.write_file(os.join_path(root, 'hexagonal', 'application', 'auth_usecase.v'),
		'module application\n\npub struct AuthUseCase {}\n')!
	os.write_file(os.join_path(root, 'hexagonal', 'main.v'),
		"module main\n\nimport application\n\nfn main() {\n\t_ := application.AuthUseCase{}\n\tprintln('built')\n}\n")!
	res := cmdexec.run_in_merged_with_env(@VEXE, project_compiler_args(['run', 'hexagonal']), root,
		project_probe_env)
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == 'built'
}

fn test_project_with_same_module_subdirs_can_find_templates_next_to_vmod() {
	root := os.join_path(os.vtmp_dir(), 'v_same_module_subdirs_veb_templates_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	os.mkdir_all(os.join_path(root, 'user'))!
	os.mkdir_all(os.join_path(root, 'ci'))!
	os.mkdir_all(os.join_path(root, 'templates'))!
	// Template paths are resolved by the parser. Use local veb declarations so
	// the syntax check can skip the server and its dependencies.
	veb_dir := os.join_path(root, 'veb')
	os.mkdir(veb_dir)!
	os.write_file(os.join_path(veb_dir, 'veb.v'), 'module veb

pub struct Context {}

@[noinit]
pub struct Result {}
')!
	os.write_file(os.join_path(root, 'v.mod'),
		"Module {\n\tname: 'vebsubdirs'\n\tsubdirs: ['user', 'ci']\n}\n")!
	os.write_file(os.join_path(root, 'main.v'), 'import veb

pub struct App {}

pub struct Context {
	veb.Context
}

fn main() {}
')!
	os.write_file(os.join_path(root, 'user', 'register.v'), 'module main

import veb

@["/register"]
pub fn (mut app App) register(mut ctx Context) veb.Result {
	return $veb.html()
}

@["/settings"]
pub fn (mut app App) settings(mut ctx Context) veb.Result {
	return $veb.html("templates/settings.html")
}
')!
	os.write_file(os.join_path(root, 'ci', 'ci_routes.v'), 'module main

import veb

@["/ci"]
pub fn (mut app App) ci_runs(mut ctx Context) veb.Result {
	return $veb.html()
}
')!
	os.write_file(os.join_path(root, 'templates', 'register.html'),
		'<html><body><p>Register</p></body></html>\n')!
	os.write_file(os.join_path(root, 'templates', 'ci_runs.html'),
		'<html><body><p>CI Runs</p></body></html>\n')!
	os.write_file(os.join_path(root, 'templates', 'settings.html'),
		'<html><body><p>Settings</p></body></html>\n')!
	// Parsing expands the templates and reports missing files.
	module_path := [root, '@vlib', '@vmodules'].join(os.path_delimiter)
	args := project_compiler_args(['-no-builtin', '-path', module_path, '-check-syntax', '.'])
	res := cmdexec.run_in_merged_with_env(@VEXE, args, root, project_probe_env)
	assert res.exit_code == 0, res.output
}

fn test_module_resolution_is_independent_of_working_directory() {
	workspace := setup_module_resolution_workdir_fixture()
	defer {
		os.rmdir_all(workspace) or {}
	}
	res_root := vrun_ok_in_dir(workspace, 'run', 'app')
	assert res_root.trim_space() == 'Hello 16!'

	app_dir := os.join_path(workspace, 'app')
	listed := vrun_ok_in_dir(app_dir, '-no-builtin -print-v-files run', '.')
	selected := listed.split_into_lines().map(os.real_path(it))
	for source in [os.join_path(app_dir, 'main.v'), os.join_path(workspace, 'lib', 'lib.v')] {
		assert os.real_path(source) in selected, listed
	}
}

fn test_importing_submodule_through_nested_vmod_works_issue_27138() {
	root := os.join_path(os.vtmp_dir(), 'v_issue_27138_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	os.mkdir_all(os.join_path(root, 'dep', 'mymod'))!
	os.mkdir_all(os.join_path(root, 'foo', 'internal', 'nested'))!
	os.write_file(os.join_path(root, 'v.mod'), "Module {\n\tname: 'bug_project'\n}\n")!
	os.write_file(os.join_path(root, 'dep', 'v.mod'), "Module {\n\tname: 'dep'\n}\n")!
	os.write_file(os.join_path(root, 'dep', 'mymod', 'types.v'),
		"module mymod\n\npub enum Color {\n\tred\n\tgreen\n}\n\npub fn color_name(c Color) string {\n\treturn match c {\n\t\t.red { 'red' }\n\t\t.green { 'green' }\n\t}\n}\n")!
	// The imported module's subdirs belong to that module even below another project root.
	os.write_file(os.join_path(root, 'foo', 'v.mod'),
		"Module {\n\tname: 'foo'\n\tsubdirs: ['internal']\n}\n")!
	os.write_file(os.join_path(root, 'foo', 'foo.v'),
		'module foo\n\npub fn answer() int {\n\treturn secret()\n}\n')!
	os.write_file(os.join_path(root, 'foo', 'internal', 'nested', 'secret.v'),
		'module foo\n\nfn secret() int {\n\treturn 42\n}\n')!
	// Enum helpers use the declared module name of a file at the project root (#28074).
	os.write_file(os.join_path(root, 'calculator.v'), 'module calculator

pub enum Op {
	add
	sub
}

pub fn evaluate(op Op) int {
	return if op == .add { 1 } else { -1 }
}
')!
	os.write_file(os.join_path(root, 'main.v'), 'module main

import dep.mymod
import foo
import calculator

fn main() {
	println(mymod.color_name(mymod.Color.red))
	println(foo.answer())
	println(calculator.evaluate(calculator.Op.add))
}
')!
	res := vrun_ok_in_dir(root, 'run', '.')
	assert res.split_into_lines() == ['red', '42', '1'], res
}

fn test_running_project_from_its_own_vmod_with_parent_vmod_works_issue_26828() {
	root := os.join_path(os.vtmp_dir(), 'v_issue_26828_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	project_root := os.join_path(root, 'outer')
	module_root := os.join_path(project_root, 'cli004')
	os.mkdir_all(os.join_path(module_root, 'sub'))!
	os.write_file(os.join_path(project_root, 'v.mod'), "Module {\n\tname: 'outer'\n}\n")!
	os.write_file(os.join_path(module_root, 'v.mod'), "Module {\n\tname: 'cli004'\n}\n")!
	os.write_file(os.join_path(module_root, 'cli004.v'),
		'module main\n\nimport sub\n\nfn main() {\n\tsub.greetings()\n}\n')!
	os.write_file(os.join_path(module_root, 'sub', 'hey.v'),
		"module sub\n\npub fn greetings() {\n\tprintln('greetings from sub')\n}\n")!

	res := vrun_ok_in_dir(module_root, 'crun', '.')
	assert res.trim_space() == 'greetings from sub'
}

// Without builtin there is no `IError`, so option/result wrappers have no `err`
// field. `or {}` blocks, if-guard `else` branches, `?`/`!` propagation and `none`
// must neither bind nor copy one (issue #28887).
fn test_option_or_blocks_should_compile_and_run_with_no_builtin() {
	$if windows {
		return
	}
	source_path := os.join_path(os.vtmp_dir(), 'option_or_no_builtin_${os.getpid()}.v')
	source := "module main

fn C.printf(fmt &char, ...) int

struct Holder {
mut:
	v ?int
}

fn opt(ok bool) ?int {
	if ok {
		return 7
	}
	return none
}

fn res(ok bool) !int {
	return if ok { 8 } else { 80 }
}

fn pair(ok bool) ?(int, int) {
	if ok {
		return 1, 2
	}
	return none
}

fn prop(ok bool) ?int {
	x := opt(ok)?
	return x + 1
}

fn prop_res(ok bool) !int {
	x := res(ok)!
	return x + 1
}

fn stmt_or(ok bool) int {
	opt(ok) or { return -1 }
	return 1
}

fn guard_value(ok bool) int {
	return if v := opt(ok) { v } else { -1 }
}

fn main() {
	a := opt(true) or { 0 }
	b := opt(false) or { 0 }
	c := res(false) or { 5 }
	d := opt(false) or {
		y := 3
		y + 1
	}
	p, q := pair(false) or { 9, 10 }
	r := prop(true) or { -1 }
	s := prop(false) or { -1 }
	u := prop_res(false) or { -2 }
	mut g := 0
	if v := opt(false) {
		g = v
	} else {
		g = -1
	}
	mut h := Holder{}
	h.v = none
	hv := h.v or { 11 }
	C.printf(c'%d %d %d %d %d %d %d %d %d %d %d %d %d %d\\n', a, b, c, d, p, q, r, s, u, g,
		stmt_or(false), guard_value(true), guard_value(false), hv)
}
"
	os.write_file(source_path, source)!
	defer {
		os.rm(source_path) or {}
	}
	res := vrun_ok('-gc none -no-builtin run', source_path)
	assert res.trim_space() == '7 0 80 4 9 10 8 -1 81 -1 -1 7 -1 11'
}

// With no `IError` there is no implicit `err` either, so using it is a checker
// error instead of generated C that reads an absent field (issue #28887).
fn test_implicit_err_is_undefined_with_no_builtin() {
	source_path := os.join_path(os.vtmp_dir(), 'implicit_err_no_builtin_${os.getpid()}.v')
	output_path := os.join_path(os.vtmp_dir(), 'implicit_err_no_builtin_${os.getpid()}.c')
	source := [
		'fn foo() ?int {',
		'\treturn 1',
		'}',
		'',
		'fn main() {',
		'\tfoo() or {',
		'\t\t_ = err',
		'\t\treturn',
		'\t}',
		'}',
	].join_lines()
	os.write_file(source_path, source)!
	defer {
		os.rm(source_path) or {}
		os.rm(output_path) or {}
	}
	res :=
		cmdexec.run_in_merged_with_env(@VEXE, ['-gc', 'none', '-no-builtin', '-o', output_path,
			source_path], '', project_probe_env)
	assert res.exit_code != 0, res.output
	assert res.output.contains('undefined ident: `err`'), res.output
}

// Include both a user-defined variadic print and enum shorthand in match branches (#28886).
fn test_custom_print_and_enum_match_compile_with_no_builtin() {
	source_path := os.join_path(os.vtmp_dir(), 'print_and_enum_no_builtin_${os.getpid()}.v')
	output_path := os.join_path(os.vtmp_dir(), 'print_and_enum_no_builtin_${os.getpid()}.c')
	source := [
		'@[markused]',
		'pub fn error() {',
		"\tprint(c'\\n')",
		'}',
		'',
		'pub fn print(fmt voidptr, ...) {}',
		'',
		'enum Foo {',
		'\tfoo',
		'\tbar',
		'}',
		'',
		'fn foo(value int) Foo {',
		'\treturn match value {',
		'\t\t0 { .foo }',
		'\t\telse { .bar }',
		'\t}',
		'}',
		'',
		'fn take(f Foo) int {',
		'\treturn int(f)',
		'}',
		'',
		'fn main() {',
		'\tmut f := foo(1)',
		'\tf = match int(f) {',
		'\t\t0 { .bar }',
		'\t\telse { .foo }',
		'\t}',
		'\t_ = take(match int(f) {',
		'\t\t0 { .foo }',
		'\t\telse { .bar }',
		'\t})',
		'}',
	].join_lines()
	os.write_file(source_path, source)!
	defer {
		os.rm(source_path) or {}
		os.rm(output_path) or {}
	}
	// Keep standalone checker coverage in the other jobs. Generating C also checks the source.
	if os.getenv('GITHUB_JOB') != 'sanitize-memory-clang' {
		_ = vrun_ok('-check -no-builtin', source_path)
	}
	_ = vrun_ok('-o ${os.quoted_path(output_path)} -no-builtin', source_path)
	assert os.exists(output_path)
}

fn test_sync_waitgroup_and_readline_should_check_for_windows() {
	source_path := os.join_path(os.vtmp_dir(), 'windows_waitgroup_readline_${os.getpid()}.v')
	source := [
		'module main',
		'',
		'import readline',
		'import sync',
		'',
		'fn main() {',
		'\tmut wg := sync.new_waitgroup()',
		'\twg.add(1)',
		'\twg.done()',
		'\twg.wait()',
		'',
		'\tmut r := readline.Readline{}',
		'\tr.enable_raw_mode()',
		'\tr.disable_raw_mode()',
		'\tr.enable_raw_mode_nosig()',
		'\tprintln(r.read_char()!)',
		'\tr.disable_raw_mode()',
		'}',
	].join_lines()
	write_file(source_path, source)
	defer {
		os.rm(source_path) or {}
	}
	_ = vrun_ok('-os windows -check', source_path)
}

fn test_cached_module_returns_a_sumtype_from_another_module() {
	root := os.join_path(os.vtmp_dir(), 'cached_sumtype_cross_module_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'payload'))!
	os.mkdir_all(os.join_path(root, 'maker'))!
	defer {
		os.rmdir_all(root) or {}
	}
	write_file(os.join_path(root, 'v.mod'), "Module { name: 'ucsmt' }")
	write_file(os.join_path(root, 'payload', 'payload.v'),
		'module payload

pub struct Foo {
pub:
	n int
}

pub struct Bar {
pub:
	s string
}

pub type Value = Foo | Bar
')
	write_file(os.join_path(root, 'maker', 'maker.v'), 'module maker

import payload

pub fn make() payload.Value {
	return payload.Foo{n: 42}
}
')
	source := os.join_path(root, 'main.v')
	write_file(source, 'import maker
import payload

fn main() {
	value := maker.make()
	assert value is payload.Foo
	assert (value as payload.Foo).n == 42
}
')
	environment := {
		'VCOLORS': 'never'
		'V3CACHE': os.join_path(root, '.cache')
	}
	mut flags := []string{}
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] {
			flags << ['-d', 'no_segfault_handler']
		}
	}
	args := project_compiler_args([...flags, 'run', source])
	for _ in 0 .. 2 {
		result := cmdexec.run_in_merged_with_env(@VEXE, args, root, environment)
		assert result.exit_code == 0, result.output
	}
}

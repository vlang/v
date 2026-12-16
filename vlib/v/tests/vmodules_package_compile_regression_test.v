import os
import v.cmdexec

const issue_20147_vexe = @VEXE

const vmodules_fixture_root = os.join_path(os.vtmp_dir(), 'vmodules_regression_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir(vmodules_fixture_root) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(vmodules_fixture_root) or {}
}

fn issue_20147_run(args []string, workdir string, modules_dir string) os.Result {
	return issue_20147_run_with_env(args, workdir, modules_dir, map[string]string{})
}

fn issue_20147_run_with_env(args []string, workdir string, modules_dir string, overrides map[string]string) os.Result {
	mut environment := overrides.clone()
	environment['VCOLORS'] = 'never'
	if args[0] == 'test' {
		// The outer filters select this test file and its functions.
		environment['VTEST_ONLY'] = ''
		environment['VTEST_ONLY_FN'] = ''
	}
	if modules_dir != '' {
		environment['VMODULES'] = modules_dir
	}
	job := os.getenv('GITHUB_JOB')
	builds_executable := args[0] in ['run', 'test']
	mut command_args := []string{}
	if builds_executable && job in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] {
		command_args << ['-gc', 'none']
	}
	$if linux {
		checks_host := '-check' in args && '-os' !in args
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang'
			|| (builds_executable && job == 'sanitize-address-clang-without-gc')
			|| (checks_host && asan_glibc) {
			// Reuse the host libc choice for the compiler probes.
			command_args << '-glibc'
		}
	}
	command_args << args
	return cmdexec.run_in_merged_with_env(issue_20147_vexe, command_args, workdir, environment)
}

fn issue_20147_assert_sources(target string, workdir string, modules_dir string, sources []string) {
	mut args := ['-no-builtin', '-print-v-files', 'run', target]
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' {
			args.prepend('-glibc')
		}
	}
	listed := issue_20147_run(args, workdir, modules_dir)
	assert listed.exit_code == 0, '${target}: ${listed.output}'
	selected := listed.output.split_into_lines().map(os.real_path(it))
	for source in sources {
		assert os.real_path(source) in selected, '${target}: ${listed.output}'
	}
}

fn issue_20147_assert_test_selected(target string, workdir string, test_file string) {
	listing := os.join_path(os.dir(test_file), 'test_units.txt')
	defer { os.rm(listing) or {} }
	result := issue_20147_run_with_env(['test', target], workdir, '', {
		'VTEST_LIST_UNITS': listing
	})
	assert result.exit_code == 0, result.output
	units := os.read_lines(listing) or { panic(err) }
	directory := if workdir == '' { os.getwd() } else { workdir }
	mut selected := []string{cap: units.len}
	for unit in units.filter(it.len > 0) {
		path := if os.is_abs_path(unit) { unit } else { os.join_path(directory, unit) }
		selected << os.real_path(path)
	}
	assert selected == [os.real_path(test_file)], units.join_lines()
}

fn issue_20147_workspace() string {
	return os.join_path(vmodules_fixture_root, 'issue_20147_vmodules_package_compile')
}

fn issue_20147_module_root() string {
	return os.join_path(issue_20147_workspace(), '.vmodules', 'msgpack')
}

fn issue_20147_write_file(path string, contents string) {
	os.write_file(path, contents) or { panic(err) }
}

fn issue_20147_write_project() {
	basepath := issue_20147_module_root()
	vmod_contents := ['Module {', "\tname: 'msgpack'", '}'].join_lines() + '\n'
	config_contents :=
		['module config', '', 'pub struct Config {}', '', 'pub fn default_config() Config {',
			'\treturn Config{}', '}'].join_lines() +
			'\n'
	decoder_contents := ['module decoder', '', 'pub struct Decoder {}'].join_lines() + '\n'
	to_contents := ['module msgpack.to', '', 'pub fn new_decoder(src []u8) {}'].join_lines() + '\n'
	msgpack_contents :=
		['module msgpack', '',
			"pub const description = 'an empty module, used as a placeholder, for other modules'"].join_lines() +
			'\n'
	test_contents := ['fn test_a() {', '\tassert true', '}'].join_lines()
	import_config_test_contents := ['import msgpack.config', '', test_contents].join_lines() + '\n'
	import_decoder_test_contents := ['import decoder', '', test_contents].join_lines() + '\n'
	os.rmdir_all(issue_20147_workspace()) or {}
	os.mkdir_all(os.join_path(basepath, 'config')) or { panic(err) }
	os.mkdir_all(os.join_path(basepath, 'decoder')) or { panic(err) }
	os.mkdir_all(os.join_path(basepath, 'to')) or { panic(err) }
	issue_20147_write_file(os.join_path(basepath, 'v.mod'), vmod_contents)
	issue_20147_write_file(os.join_path(basepath, 'config', 'config.v'), config_contents)
	issue_20147_write_file(os.join_path(basepath, 'decoder', 'decoder.v'), decoder_contents)
	issue_20147_write_file(os.join_path(basepath, 'to', 'to.v'), to_contents)
	issue_20147_write_file(os.join_path(basepath, 'msgpack.v'), msgpack_contents)
	issue_20147_write_file(os.join_path(basepath, 'import_config_test.v'),
		import_config_test_contents)
	issue_20147_write_file(os.join_path(basepath, 'import_decoder_test.v'),
		import_decoder_test_contents)
}

fn test_issue_20147_vmodules_package_tests_compile() {
	issue_20147_write_project()
	defer { os.rmdir_all(issue_20147_workspace()) or {} }
	modules_dir := os.join_path(issue_20147_workspace(), '.vmodules')
	res := issue_20147_run(['test', '.'], issue_20147_module_root(), modules_dir)
	assert res.exit_code == 0, res.output
}

// Regression test for https://github.com/vlang/v/issues/27391 :
// modules installed as symlinks inside a `.vmodules` namespace folder
// (e.g. `.vmodules/einar_hjortdal/luuid -> /real/luuid`) were resolved to
// their real path via os.real_path and then rejected as belonging to a
// different v.mod project, so `import einar_hjortdal.luuid` could not be found.
fn issue_27391_workspace() string {
	return os.join_path(vmodules_fixture_root, 'issue_27391_symlinked_vmodules')
}

fn issue_27391_write_project() ! {
	workspace := issue_27391_workspace()
	vmodules_ns := os.join_path(workspace, '.vmodules', 'einar_hjortdal')
	real_luuid := os.join_path(workspace, 'real', 'luuid')
	real_firebird := os.join_path(workspace, 'real', 'firebird')
	app_root := os.join_path(workspace, 'app')
	luuid_vmod := ['Module {', "\tname: 'luuid'", '}'].join_lines() + '\n'
	luuid_contents :=
		['module luuid', '', "pub fn hello() string { return 'luuid-ok' }"].join_lines() + '\n'
	firebird_vmod := ['Module {', "\tname: 'firebird'", '}'].join_lines() + '\n'
	firebird_contents :=
		['module firebird', '', 'import einar_hjortdal.luuid', '',
			'pub fn run() string { return luuid.hello() }'].join_lines() +
			'\n'
	app_vmod := ['Module {', "\tname: 'app'", '}'].join_lines() + '\n'
	app_contents :=
		['module main', '', 'import einar_hjortdal.luuid', 'import einar_hjortdal.firebird', '',
			'fn main() {', '\tprintln(luuid.hello())', '\tprintln(firebird.run())', '}'].join_lines() +
			'\n'
	os.rmdir_all(workspace) or {}
	os.mkdir_all(vmodules_ns)!
	os.mkdir_all(real_luuid)!
	os.mkdir_all(real_firebird)!
	os.mkdir_all(app_root)!
	issue_20147_write_file(os.join_path(real_luuid, 'v.mod'), luuid_vmod)
	issue_20147_write_file(os.join_path(real_luuid, 'luuid.v'), luuid_contents)
	issue_20147_write_file(os.join_path(real_firebird, 'v.mod'), firebird_vmod)
	issue_20147_write_file(os.join_path(real_firebird, 'firebird.v'), firebird_contents)
	// install both real modules as symlinks inside the `einar_hjortdal` namespace
	os.symlink(real_luuid, os.join_path(vmodules_ns, 'luuid'))!
	os.symlink(real_firebird, os.join_path(vmodules_ns, 'firebird'))!
	issue_20147_write_file(os.join_path(app_root, 'v.mod'), app_vmod)
	issue_20147_write_file(os.join_path(app_root, 'main.v'), app_contents)
}

fn test_issue_27391_symlinked_namespaced_vmodules_import_compiles() {
	issue_27391_write_project() or {
		$if windows {
			eprintln('skipping symlinked vmodules import regression test: ${err}')
			return
		} $else {
			panic(err)
		}
	}
	modules_dir := os.join_path(issue_27391_workspace(), '.vmodules')
	defer { os.rmdir_all(issue_27391_workspace()) or {} }
	main_file := os.join_path(issue_27391_workspace(), 'app', 'main.v')
	res := issue_20147_run(['run', main_file], '', modules_dir)
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == 'luuid-ok\nluuid-ok', res.output
	app_dir := os.dir(main_file)
	sources := [main_file, os.join_path(modules_dir, 'einar_hjortdal', 'luuid', 'luuid.v'),
		os.join_path(modules_dir, 'einar_hjortdal', 'firebird', 'firebird.v')]
	issue_20147_assert_sources(app_dir, '', modules_dir, sources)
	issue_20147_assert_sources('.', app_dir, modules_dir, sources)
}

// Regression test for https://github.com/vlang/v/issues/28810 :
// a module installed under a namespace (`.vmodules/smilecat/mod`) is imported
// as `mod.types` from inside itself and as `smilecat.mod.types` from outside.
// A sibling `mod/api/types` directory made the short name ambiguous from
// `mod/api` only, so the same directory was parsed twice, as two modules with
// incompatible types.
fn issue_28810_workspace() string {
	return os.join_path(vmodules_fixture_root, 'issue_28810_namespaced_submodule_collision')
}

fn issue_28810_write_project(api_contents string, app_files map[string]string) {
	workspace := issue_28810_workspace()
	module_root := os.join_path(workspace, '.vmodules', 'smilecat', 'mod')
	vmod_contents := ['Module {', "\tname: 'mod'", "\tversion: '0.0.1'", '}'].join_lines() + '\n'
	types_contents :=
		['module types', '', 'pub struct Thing {', 'pub mut:', '\tvalue int', '}'].join_lines() +
			'\n'
	api_types_contents :=
		['module types', '', 'pub struct Thing {', 'pub mut:', '\ttag int', '}'].join_lines() +
			'\n'
	os.rmdir_all(workspace) or {}
	os.mkdir_all(os.join_path(module_root, 'types')) or { panic(err) }
	os.mkdir_all(os.join_path(module_root, 'api', 'types')) or { panic(err) }
	issue_20147_write_file(os.join_path(module_root, 'v.mod'), vmod_contents)
	issue_20147_write_file(os.join_path(module_root, 'types', 'types.v'), types_contents)
	issue_20147_write_file(os.join_path(module_root, 'api', 'types', 'types.v'),
		api_types_contents)
	issue_20147_write_file(os.join_path(module_root, 'api', 'api.v'), api_contents)
	for rel_path, contents in app_files {
		path := os.join_path(workspace, 'app', rel_path)
		os.mkdir_all(os.dir(path)) or { panic(err) }
		issue_20147_write_file(path, contents)
	}
}

fn issue_28810_run(api_contents string, app_files map[string]string) os.Result {
	issue_28810_write_project(api_contents, app_files)
	modules_dir := os.join_path(issue_28810_workspace(), '.vmodules')
	defer { os.rmdir_all(issue_28810_workspace()) or {} }
	main_file := os.join_path(issue_28810_workspace(), 'app', 'main.v')
	return issue_20147_run(['run', main_file], '', modules_dir)
}

fn test_issue_28810_namespaced_submodules_with_same_short_name_stay_distinct() {
	// Check both the public spelling of mod.types and the type from its colliding
	// sibling after the public path was parsed first.
	api_contents :=
		['module api', '', 'import mod.types', 'import mod.api.types as itypes', '',
			'pub fn take(t types.Thing) int {', '\treturn t.value', '}', '',
			'pub fn inner(t itypes.Thing) int {', '\treturn t.tag', '}'].join_lines() +
			'\n'
	main_contents :=
		['module main', '', 'import smilecat.mod.types', 'import smilecat.mod.api',
			'import smilecat.mod.api.types as itypes', '', 'fn main() {',
			'\tprintln(api.take(types.Thing{ value: 42 }))',
			'\tprintln(api.inner(itypes.Thing{ tag: 7 }))', '}'].join_lines() +
			'\n'
	res := issue_28810_run(api_contents, {
		'main.v': main_contents
	})
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '42\n7', res.output
}

fn test_issue_28810_namespaced_module_keeps_one_identity_when_inner_path_is_parsed_first() {
	// `mod/api` (and its `import mod.types`) is parsed before `helper`, the only
	// importer of the `smilecat.mod.types` spelling.
	api_contents :=
		['module api', '', 'import mod.types', '', 'pub fn take(t types.Thing) int {', '\treturn t.value',
			'}'].join_lines() +
			'\n'
	helper_contents :=
		['module helper', '', 'import smilecat.mod.types', '', 'pub fn make(value int) types.Thing {',
			'\treturn types.Thing{', '\t\tvalue: value', '\t}', '}'].join_lines() +
			'\n'
	main_contents :=
		['module main', '', 'import smilecat.mod.api', 'import helper', '', 'fn main() {',
			'\tprintln(api.take(helper.make(42)))', '}'].join_lines() +
			'\n'
	res := issue_28810_run(api_contents, {
		'main.v':                           main_contents
		os.join_path('helper', 'helper.v'): helper_contents
	})
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '42', res.output
}

fn test_issue_28810_symlinked_module_dir_still_checks_module_declarations() {
	workspace := os.join_path(vmodules_fixture_root, 'issue_28810_symlinked_module_alias')
	vmodules := os.join_path(workspace, '.vmodules')
	os.rmdir_all(workspace) or {}
	os.mkdir_all(os.join_path(vmodules, 'foo')) or { panic(err) }
	os.mkdir_all(os.join_path(workspace, 'app')) or { panic(err) }
	defer {
		os.rmdir_all(workspace) or {}
	}
	issue_20147_write_file(os.join_path(vmodules, 'foo', 'foo.v'),
		'module foo\n\npub const answer = 42\n')
	os.symlink(os.join_path(vmodules, 'foo'), os.join_path(vmodules, 'bar')) or {
		$if windows {
			eprintln('skipping symlinked module declaration regression test: ${err}')
			return
		} $else {
			panic(err)
		}
	}
	main_file := os.join_path(workspace, 'app', 'main.v')
	issue_20147_write_file(main_file,
		['module main', '', 'import foo', 'import bar', '', 'fn main() {',
			'\t_ = foo.answer + bar.answer', '}'].join_lines() + '\n')
	// `bar` is the parsed `foo` directory under another name, but its files
	// declare `module foo`, so importing it as `bar` must still be rejected.
	res := issue_20147_run(['-no-builtin', '-check', main_file], '', vmodules)
	assert res.exit_code != 0, res.output
	assert res.output.contains('bad module definition'), res.output
	assert res.output.contains('imports module "bar"'), res.output
}

fn issue_27281_boundary_workspace(case_name string) string {
	return os.join_path(vmodules_fixture_root, 'issue_27281_boundary_${case_name}')
}

fn issue_27281_write_boundary_project(case_name string, marker string, marker_is_dir bool) string {
	workspace := issue_27281_boundary_workspace(case_name)
	parent := os.join_path(workspace, 'parent')
	repo := os.join_path(parent, 'repo')
	foo_dir := os.join_path(repo, 'foo')
	os.rmdir_all(workspace) or {}
	os.mkdir_all(foo_dir) or { panic(err) }
	parent_vmod := ['Module {', "\tname: 'parent'", '}'].join_lines() + '\n'
	issue_20147_write_file(os.join_path(parent, 'v.mod'), parent_vmod)
	if marker_is_dir {
		os.mkdir_all(os.join_path(repo, marker)) or { panic(err) }
	} else {
		issue_20147_write_file(os.join_path(repo, marker), '')
	}
	issue_20147_write_file(os.join_path(repo, 'main.v'),
		['module main', '', 'import foo', '', 'fn main() {', '\tprintln(foo.value())', '}'].join_lines() +
			'\n')
	issue_20147_write_file(os.join_path(repo, 'main_test.v'),
		['module main', '', 'import foo', '', 'fn test_foo_value() {',
			"\tassert foo.value() == 'boundary-ok'", '}'].join_lines() +
			'\n')
	issue_20147_write_file(os.join_path(foo_dir, 'foo.v'),
		['module foo', '', 'pub fn value() string {', "\treturn 'boundary-ok'", '}'].join_lines() +
			'\n')
	return workspace
}

fn issue_27281_assert_boundary_project_commands(repo_dir string, run_file bool) {
	main_file := os.join_path(repo_dir, 'main.v')
	sources := [main_file, os.join_path(repo_dir, 'foo', 'foo.v')]
	if run_file {
		res := issue_20147_run(['run', main_file], '', '')
		assert res.exit_code == 0, res.output
		assert res.output.trim_space() == 'boundary-ok', res.output
	} else {
		issue_20147_assert_sources(main_file, '', '', sources)
	}
	// Verify the entry point and module selected by both directory forms.
	for target in [repo_dir, '.'] {
		workdir := if target == '.' { repo_dir } else { '' }
		listed := issue_20147_run(['-no-builtin', '-print-v-files', 'run', target], workdir, '')
		assert listed.exit_code == 0, '${target}: ${listed.output}'
		selected := listed.output.replace('\\', '/').split_into_lines()
		for source in sources {
			assert source.replace('\\', '/') in selected, '${target}: ${listed.output}'
		}
	}
}

struct Issue27281BoundaryMarker {
	case_name string
	filename  string
	is_dir    bool
}

fn test_issue_27281_boundary_markers_stop_fallback_parent_vmod_scan() {
	markers := [
		Issue27281BoundaryMarker{'git_file', '.git', false},
		Issue27281BoundaryMarker{'git_dir', '.git', true},
		Issue27281BoundaryMarker{'hg_dir', '.hg', true},
		Issue27281BoundaryMarker{'svn_dir', '.svn', true},
		Issue27281BoundaryMarker{'vmod_stop', '.v.mod.stop', false},
	]
	defer {
		for marker in markers {
			os.rmdir_all(issue_27281_boundary_workspace(marker.case_name)) or {}
		}
	}
	mut test_args := ['test']
	mut batch_dir := ''
	msan := os.getenv('GITHUB_JOB') == 'sanitize-memory-clang'
	for marker in markers {
		workspace := issue_27281_write_boundary_project(marker.case_name, marker.filename,
			marker.is_dir)
		repo_dir := os.real_path(os.join_path(workspace, 'parent', 'repo'))
		first := marker.case_name == 'git_file'
		// Use the batch for runtime coverage of the other markers in MemorySanitizer.
		issue_27281_assert_boundary_project_commands(repo_dir, !msan || first)
		test_file := os.join_path(repo_dir, 'main_test.v')
		if first && msan {
			// Run the relative entry in the batch and check absolute test discovery here.
			issue_20147_assert_test_selected(repo_dir, '', test_file)
			batch_dir = repo_dir
			test_args << '.'
			continue
		}
		if first {
			// Also run the relative test entry point end to end for the first marker.
			dot_test := issue_20147_run(['test', '.'], repo_dir, '')
			assert dot_test.exit_code == 0, dot_test.output
		} else {
			issue_20147_assert_test_selected('.', repo_dir, test_file)
		}
		test_args << repo_dir
	}
	res := issue_20147_run(test_args, batch_dir, '')
	assert res.exit_code == 0, res.output
}

fn test_issue_27281_boundary_rejects_unrelated_parent_module() {
	workspace := issue_27281_boundary_workspace('unrelated_parent_module')
	defer {
		os.rmdir_all(workspace) or {}
	}
	parent := os.join_path(workspace, 'parent')
	repo := os.join_path(parent, 'repo')
	parent_foo := os.join_path(parent, 'foo')
	os.rmdir_all(workspace) or {}
	os.mkdir_all(repo) or { panic(err) }
	os.mkdir_all(parent_foo) or { panic(err) }
	issue_20147_write_file(os.join_path(parent, 'v.mod'),

		['Module {', "\tname: 'parent'", '}'].join_lines() + '\n')
	issue_20147_write_file(os.join_path(repo, '.v.mod.stop'), '')
	issue_20147_write_file(os.join_path(repo, 'main.v'),
		['module main', '', 'import foo', '', 'fn main() {', '\t_ = foo.value()', '}'].join_lines() +
			'\n')
	issue_20147_write_file(os.join_path(parent_foo, 'foo.v'),
		['module foo', '', "pub fn value() string { return 'unrelated-parent' }"].join_lines() +
			'\n')
	main_file := os.join_path(repo, 'main.v')
	res := issue_20147_run(['-no-builtin', '-check', main_file], '', '')
	assert res.exit_code != 0, res.output
	assert res.output.contains('cannot import module "foo" (not found)'), res.output
}

fn test_issue_27281_test_lookup_rejects_sibling_above_boundary() {
	workspace := issue_27281_boundary_workspace('test_lookup_sibling')
	defer {
		os.rmdir_all(workspace) or {}
	}
	project := os.join_path(workspace, 'project')
	foo_dir := os.join_path(project, 'foo')
	bar_dir := os.join_path(project, 'bar')
	os.rmdir_all(workspace) or {}
	os.mkdir_all(foo_dir) or { panic(err) }
	os.mkdir_all(bar_dir) or { panic(err) }
	issue_20147_write_file(os.join_path(foo_dir, '.v.mod.stop'), '')
	issue_20147_write_file(os.join_path(foo_dir, 'foo.v'), 'module foo\n')
	issue_20147_write_file(os.join_path(foo_dir, 'foo_test.v'),
		['module foo_test', '', 'import bar', '', 'fn test_bar_is_not_visible() {',
			'\tassert bar.present', '}'].join_lines() +
			'\n')
	issue_20147_write_file(os.join_path(bar_dir, 'bar.v'),

		['module bar', '', 'pub const present = true'].join_lines() + '\n')
	res := issue_20147_run(['test', foo_dir], '', '')
	assert res.exit_code != 0, res.output
	assert res.output.contains('cannot import module "bar" (not found)'), res.output
	explicit_lookup := '@vlib|${project}'
	explicit_test_file := os.join_path(foo_dir, 'foo_test.v')
	explicit_res :=
		issue_20147_run(['-no-builtin', '-path', '${explicit_lookup}', '-check', explicit_test_file], '', '')
	assert explicit_res.exit_code == 0, explicit_res.output
}

fn issue_27281_base_url_workspace() string {
	return os.join_path(vmodules_fixture_root, 'issue_27281_uppercase_base_url')
}

fn issue_27281_write_uppercase_base_url_project() {
	workspace := issue_27281_base_url_workspace()
	source_dir := os.join_path(workspace, 'Source')
	foo_dir := os.join_path(source_dir, 'foo')
	os.rmdir_all(workspace) or {}
	os.mkdir_all(foo_dir) or { panic(err) }
	app_vmod := ['Module {', "\tname: 'app'", "\tbase_url: 'Source'", '}'].join_lines() + '\n'
	issue_20147_write_file(os.join_path(workspace, 'v.mod'), app_vmod)
	issue_20147_write_file(os.join_path(source_dir, 'main.v'),
		['module main', '', 'import foo', '', 'fn main() {', '\tprintln(foo.value())', '}'].join_lines() +
			'\n')
	issue_20147_write_file(os.join_path(source_dir, 'main_test.v'),
		['module main', '', 'import foo', '', 'fn test_foo_value() {',
			"\tassert foo.value() == 'base-url-ok'", '}'].join_lines() +
			'\n')
	issue_20147_write_file(os.join_path(foo_dir, 'foo.v'),
		['module foo', '', 'pub fn value() string {', "\treturn 'base-url-ok'", '}'].join_lines() +
			'\n')
}

fn test_issue_27281_temp_project_allows_uppercase_base_url() {
	issue_27281_write_uppercase_base_url_project()
	defer {
		os.rmdir_all(issue_27281_base_url_workspace()) or {}
	}
	main_file := os.real_path(os.join_path(issue_27281_base_url_workspace(), 'Source', 'main.v'))
	res := issue_20147_run(['run', main_file], '', '')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == 'base-url-ok', res.output
	source_dir := os.real_path(os.join_path(issue_27281_base_url_workspace(), 'Source'))
	sources := [main_file, os.join_path(source_dir, 'foo', 'foo.v')]
	issue_20147_assert_sources(source_dir, '', '', sources)
	issue_20147_assert_sources('.', source_dir, '', sources)
	issue_20147_assert_test_selected(source_dir, '', os.join_path(source_dir, 'main_test.v'))
	dot_test_res := issue_20147_run(['test', '.'], source_dir, '')
	assert dot_test_res.exit_code == 0, dot_test_res.output
}

fn test_issue_27281_temp_project_allows_session_shaped_entry_folder() {
	workspace := os.join_path(vmodules_fixture_root, 'issue_27281_session_entry')
	defer {
		os.rmdir_all(workspace) or {}
	}
	cmd_dir := os.join_path(workspace, 'tsession_01ABCDEF23456789', 'Cmd')
	module_dir := os.join_path(workspace, 'dep', 'mymod')
	os.rmdir_all(workspace) or {}
	os.mkdir_all(cmd_dir) or { panic(err) }
	os.mkdir_all(module_dir) or { panic(err) }
	root_vmod := ['Module {', "\tname: 'app'", '}'].join_lines() + '\n'
	dep_vmod := ['Module {', "\tname: 'dep'", '}'].join_lines() + '\n'
	main_source :=
		['module main', '', 'import dep.mymod', '', 'fn main() {', '\tprintln(mymod.value())',
			'}'].join_lines() +
			'\n'
	module_source :=
		['module mymod', '', 'pub fn value() string {', "\treturn 'uppercase-entry-ok'", '}'].join_lines() +
			'\n'
	issue_20147_write_file(os.join_path(workspace, 'v.mod'), root_vmod)
	issue_20147_write_file(os.join_path(workspace, 'dep', 'v.mod'), dep_vmod)
	issue_20147_write_file(os.join_path(cmd_dir, 'main.v'), main_source)
	issue_20147_write_file(os.join_path(module_dir, 'mymod.v'), module_source)
	res := issue_20147_run(['run', cmd_dir], '', '')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == 'uppercase-entry-ok', res.output
}

fn test_issue_27281_marker_bounded_module_directory_keeps_prefix() {
	workspace := os.join_path(vmodules_fixture_root, 'issue_27281_module_directory')
	defer {
		os.rmdir_all(workspace) or {}
	}
	project_dir := os.join_path(workspace, 'parent', 'project')
	foo_dir := os.join_path(project_dir, 'foo')
	bar_dir := os.join_path(foo_dir, 'bar')
	ancestor_bar_dir := os.join_path(workspace, 'parent', 'bar')
	os.rmdir_all(workspace) or {}
	os.mkdir_all(bar_dir) or { panic(err) }
	os.mkdir_all(ancestor_bar_dir) or { panic(err) }
	parent_vmod := ['Module {', "\tname: 'parent'", '}'].join_lines() + '\n'
	foo_test_source :=
		['/* outer /* nested */ outer */', 'module foo', '', 'import foo.bar', '',
			'fn test_module_names() {', "\tassert @MOD == 'foo'",
			"\tassert bar.module_name() in ['bar', 'foo.bar']", '}'].join_lines() +
			'\n'
	bar_source :=
		['module bar', '', 'pub fn module_name() string {', '\treturn @MOD', '}'].join_lines() +
			'\n'
	issue_20147_write_file(os.join_path(workspace, 'parent', 'v.mod'), parent_vmod)
	issue_20147_write_file(os.join_path(project_dir, '.v.mod.stop'), '')
	test_file := os.join_path(foo_dir, 'foo_test.v')
	issue_20147_write_file(test_file, foo_test_source)
	issue_20147_write_file(os.join_path(bar_dir, 'bar.v'), bar_source)
	issue_20147_write_file(os.join_path(ancestor_bar_dir, 'bar.v'), bar_source)
	res := issue_20147_run(['test', foo_dir], '', '')
	assert res.exit_code == 0, res.output
	project_link := os.join_path(workspace, 'project_link')
	os.symlink(project_dir, project_link) or {
		$if windows {
			return
		} $else {
			panic(err)
		}
	}
	linked_foo_dir := os.join_path(project_link, 'foo')
	if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
		// The runner compiles the real test path for either directory entry.
		issue_20147_assert_test_selected(linked_foo_dir, '', test_file)
		return
	}
	link_res :=
		issue_20147_run(['test', linked_foo_dir], '', '')
	assert link_res.exit_code == 0, link_res.output
}

fn issue_27281_write_external_test_project(workspace string, test_filename string) string {
	project := os.join_path(workspace, 'project')
	foo_dir := os.join_path(project, 'foo')
	bar_dir := os.join_path(foo_dir, 'bar')
	os.rmdir_all(workspace) or {}
	os.mkdir_all(bar_dir) or { panic(err) }
	issue_20147_write_file(os.join_path(project, '.v.mod.stop'), '')
	issue_20147_write_file(os.join_path(foo_dir, test_filename),
		['module foo_test', '', 'import foo.bar', '', 'fn test_nested_module_name() {',
			"\tassert bar.module_name() in ['bar', 'foo.bar']", '}'].join_lines() +
			'\n')
	issue_20147_write_file(os.join_path(bar_dir, 'bar.v'),
		['module bar', '', 'pub fn module_name() string {', '\treturn @MOD', '}'].join_lines() +
			'\n')
	return foo_dir
}

fn test_issue_27281_marker_bounded_external_test_file_keeps_prefix() {
	external_only := issue_27281_boundary_workspace('external_only_test')
	workspace := os.join_path(vmodules_fixture_root, 'issue_27281_external_test_file')
	defer {
		os.rmdir_all(external_only) or {}
		os.rmdir_all(workspace) or {}
	}
	external_only_dir := issue_27281_write_external_test_project(external_only, 'foo_test.v')
	foo_dir := issue_27281_write_external_test_project(workspace, 'foo_test.c.v')
	foo_source :=
		['#!/usr/bin/env -S v run', 'module/* before name */ foo/* adjacent comment */', '',
			'pub const present = true'].join_lines() +
			'\n'
	issue_20147_write_file(os.join_path(foo_dir, 'foo.v'), foo_source)
	foo_test_file := os.join_path(foo_dir, 'foo_test.c.v')
	msan := os.getenv('GITHUB_JOB') == 'sanitize-memory-clang'
	if msan {
		// Run the explicit file in the batch after checking directory discovery.
		issue_20147_assert_test_selected(foo_dir, '', foo_test_file)
	}
	target := if msan { foo_test_file } else { foo_dir }
	batch_res := issue_20147_run(['test', external_only_dir, target], '', '')
	assert batch_res.exit_code == 0, batch_res.output
	if !msan {
		file_res := issue_20147_run(['test', foo_test_file], '', '')
		assert file_res.exit_code == 0, file_res.output
	}
}

fn test_issue_27281_marker_bounded_directory_ignores_inactive_module_sources() {
	workspace := os.join_path(vmodules_fixture_root, 'issue_27281_inactive_module_source')
	defer {
		os.rmdir_all(workspace) or {}
	}
	project_dir := os.join_path(workspace, 'project')
	foo_dir := os.join_path(project_dir, 'foo')
	bar_dir := os.join_path(foo_dir, 'bar')
	os.rmdir_all(workspace) or {}
	os.mkdir_all(bar_dir) or { panic(err) }
	main_source :=
		['module main', '', 'import bar', '', 'fn main() {', '\tprintln(bar.module_name())', '}'].join_lines() +
			'\n'
	inactive_source := 'module foo\n'
	bar_source :=
		['module bar', '', 'pub fn module_name() string {', '\treturn @MOD', '}'].join_lines() +
			'\n'
	issue_20147_write_file(os.join_path(project_dir, '.v.mod.stop'), '')
	issue_20147_write_file(os.join_path(foo_dir, 'main.c.v'), main_source)
	issue_20147_write_file(os.join_path(foo_dir, 'foo.js.v'), inactive_source)
	issue_20147_write_file(os.join_path(foo_dir, 'foo_test.v'), 'module foo\n')
	issue_20147_write_file(os.join_path(bar_dir, 'bar.v'), bar_source)
	res := issue_20147_run(['run', foo_dir], '', '')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == 'bar', res.output
}

fn test_issue_27281_marker_bounded_symlinked_module_root_keeps_logical_name() {
	workspace := os.join_path(vmodules_fixture_root, 'issue_27281_symlinked_module_root')
	defer {
		os.rmdir_all(workspace) or {}
	}
	project_dir := os.join_path(workspace, 'project')
	physical_foo_dir := os.join_path(project_dir, 'sources', 'package')
	bar_dir := os.join_path(physical_foo_dir, 'bar')
	logical_foo_dir := os.join_path(project_dir, 'foo')
	os.rmdir_all(workspace) or {}
	os.mkdir_all(bar_dir) or { panic(err) }
	foo_source :=
		['module foo', '', 'import foo.bar', '', 'pub fn nested_module_name() string {',
			'\treturn bar.module_name()', '}'].join_lines() +
			'\n'
	bar_source :=
		['module bar', '', 'pub fn module_name() string {', '\treturn @MOD', '}'].join_lines() +
			'\n'
	issue_20147_write_file(os.join_path(project_dir, '.v.mod.stop'), '')
	issue_20147_write_file(os.join_path(physical_foo_dir, 'foo.v'), foo_source)
	issue_20147_write_file(os.join_path(bar_dir, 'bar.v'), bar_source)
	os.symlink(physical_foo_dir, logical_foo_dir) or {
		$if windows {
			return
		} $else {
			panic(err)
		}
	}
	res :=
		issue_20147_run(['-no-builtin', '-shared', '-check', logical_foo_dir], '', '')
	assert res.exit_code == 0, res.output
}

fn test_issue_27281_marker_bounded_bare_keyword_module_keeps_prefix() {
	workspace := os.join_path(vmodules_fixture_root, 'issue_27281_bare_keyword_module_prefix')
	defer {
		os.rmdir_all(workspace) or {}
	}
	project_dir := os.join_path(workspace, 'project')
	type_dir := os.join_path(project_dir, 'type')
	bar_dir := os.join_path(type_dir, 'bar')
	os.rmdir_all(workspace) or {}
	os.mkdir_all(bar_dir) or { panic(err) }
	type_test_source :=
		['module type', '', 'import type.bar', '', 'fn test_nested_module_name() {',
			"\tassert bar.module_name() in ['bar', 'type.bar']", '}'].join_lines() +
			'\n'
	bar_source :=
		['module bar', '', 'pub fn module_name() string {', '\treturn @MOD', '}'].join_lines() +
			'\n'
	issue_20147_write_file(os.join_path(project_dir, '.v.mod.stop'), '')
	issue_20147_write_file(os.join_path(type_dir, 'type_test.v'), type_test_source)
	issue_20147_write_file(os.join_path(bar_dir, 'bar.v'), bar_source)
	res := issue_20147_run(['test', type_dir], '', '')
	assert res.exit_code == 0, res.output
}

fn test_issue_27281_bare_keyword_module_names_resolve() {
	workspace := os.join_path(vmodules_fixture_root, 'issue_27281_bare_keyword_modules')
	defer {
		os.rmdir_all(workspace) or {}
	}
	project_dir := os.join_path(workspace, 'project')
	type_dir := os.join_path(project_dir, 'type')
	bar_dir := os.join_path(type_dir, 'bar')
	os.rmdir_all(workspace) or {}
	os.mkdir_all(bar_dir) or { panic(err) }
	issue_20147_write_file(os.join_path(project_dir, '.v.mod.stop'), '')
	issue_20147_write_file(os.join_path(type_dir, 'type.v'),
		'module type\npub fn value() int { return 1 }\n')
	issue_20147_write_file(os.join_path(bar_dir, 'bar.v'),
		'module bar\npub fn value() int { return 2 }\n')
	main_file := os.join_path(project_dir, 'main.v')
	issue_20147_write_file(main_file,
		'module main\nimport type.bar\nimport type\nfn main() { assert type.value() == 1; assert bar.value() == 2 }\n')
	res := issue_20147_run(['run', main_file], '', '')
	assert res.exit_code == 0, res.output
}

// Regression test for https://github.com/vlang/v/issues/32599 :
// with `base_url: 'src'` the submodule `foo.bar` lives at `src/bar`,
// so `import foo.bar` must resolve there instead of failing.
fn issue_32599_base_url_submodule_workspace() string {
	return os.join_path(os.vtmp_dir(), 'issue_32599_base_url_submodule')
}

fn test_issue_32599_base_url_applies_to_submodule_imports() {
	workspace := issue_32599_base_url_submodule_workspace()
	os.rmdir_all(workspace) or {}
	defer {
		os.rmdir_all(workspace) or {}
	}
	foo_dir := os.join_path(workspace, 'foo')
	bar_dir := os.join_path(foo_dir, 'src', 'bar')
	cmd_dir := os.join_path(foo_dir, 'cmd')
	os.mkdir_all(bar_dir) or { panic(err) }
	os.mkdir_all(cmd_dir) or { panic(err) }
	issue_20147_write_file(os.join_path(foo_dir, 'v.mod'),
		"Module {\n\tname: 'foo'\n\tbase_url: 'src'\n}\n")
	issue_20147_write_file(os.join_path(foo_dir, 'src', 'foo.v'),
		"module foo\n\npub const value = 'foo'\n")
	issue_20147_write_file(os.join_path(bar_dir, 'bar.v'), "module bar\n\npub const value = 'bar'\n")
	use_file := os.join_path(cmd_dir, 'use.v')
	issue_20147_write_file(use_file,
		'module main\n\nimport foo\nimport foo.bar\n\nfn main() {\n\tprintln(foo.value + bar.value)\n}\n')
	res := os.exec([issue_20147_vexe, 'run', use_file])
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == 'foobar', res.output
}

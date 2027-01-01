import os

const tfolder = os.join_path(os.vtmp_dir(), 'vmod_test_${os.getpid()}')
const project_free_folder = make_project_free_folder()
const original_dir = os.getwd()

fn testsuite_begin() {
	// Also skip production optimization for the nested v why --graph invocation.
	flags := os.getenv('VFLAGS')
	if '-no-prod-options' !in flags.fields() {
		os.setenv('VFLAGS', (flags + ' -no-prod-options').trim_space(), true)
	}
}

fn has_project_ancestor(path string) bool {
	mut current := os.real_path(path)
	for current != '' {
		if os.is_file(os.join_path(current, 'v.mod')) {
			return true
		}
		// Keep Windows drive roots absolute and stop before returning to `.`.
		current = os.parent_dir(current)
	}
	return false
}

fn select_project_free_temp_dir(candidates []string) !string {
	for candidate in candidates {
		if os.is_dir(candidate) && !has_project_ancestor(candidate) {
			return os.real_path(candidate)
		}
	}
	return error('no temporary directory without a v.mod ancestor is available')
}

fn make_project_free_folder() string {
	mut candidates := [os.temp_dir()]
	$if windows {
		candidates << os.getenv('TEMP')
		candidates << os.getenv('TMP')
		if system_root := os.getenv_opt('SystemRoot') {
			candidates << os.join_path(system_root, 'Temp')
		}
	} $else {
		// Linux TMPDIR may point inside a checkout; /tmp supplies the OS fallback.
		candidates << '/tmp'
	}
	root := select_project_free_temp_dir(candidates) or { panic(err) }
	return os.join_path(root, 'vmod_no_project_${os.getpid()}')
}

fn prepare_project_free_folder() ! {
	os.mkdir_all(project_free_folder)!
	os.chdir(project_free_folder)!
}

// write_file creates `path` and its parent folders.
fn write_file(path string, content string) ! {
	os.mkdir_all(os.dir(path))!
	os.write_file(path, content)!
}

// write_module lays out a module with a v.mod and one source file, and returns
// its root. The tests use sibling modules, which is how the compiler resolves a
// module checked out next to the project.
fn write_module(name string, source string) !string {
	root := os.join_path_single(tfolder, name)
	write_file(os.join_path_single(root, 'v.mod'), "Module {\n\tname: '${name}'\n}\n")!
	write_file(os.join_path_single(root, name + '.v'), source)!
	return root
}

fn prepare_fixture() ! {
	os.rmdir_all(tfolder) or {}
	os.mkdir_all(tfolder)!
	// `app` imports `lib`, which imports `deeper`, so the chain is three deep.
	// Keep both import forms local so graph walks don't traverse the standard library.
	write_file(os.join_path(tfolder, 'app', 'v.mod'), "Module {\n\tname: 'app'\n}\n")!
	write_file(os.join_path(tfolder, 'app', 'main.v'), 'module main\n\nimport lib\n\nfn main() {\n\tprintln(lib.hello())\n}\n')!
	write_module('lib', 'module lib\n\nimport deeper as d\nimport helper { wrap }\n\npub fn hello() string {\n\treturn wrap(d.value())\n}\n')!
	write_module('helper', 'module helper\n\npub fn wrap(s string) string { return s }\n')!
	write_module('deeper', "module deeper\n\npub fn value() string {\n\treturn 'deep'\n}\n")!
	write_module('orphan', 'module orphan\n\npub fn unused() int {\n\treturn 1\n}\n')!
	os.chdir(os.join_path(tfolder, 'app'))!
}

fn mod_why(name string) os.Result {
	return os.exec([@VEXE, 'mod', 'why', '${name}'])
}

// test_v_mod_why_prints_the_import_chain is the whole point of the command: the
// path of modules from the project root down to the one asked about.
fn test_v_mod_why_prints_the_import_chain() {
	prepare_fixture()!
	res := mod_why('deeper')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space().split_into_lines() == ['app', 'lib', 'deeper'], res.output
	// The chain must contain the module name without its import alias.
	assert res.output.contains('deeper'), res.output
	assert !res.output.contains('as'), res.output
}

// test_v_mod_why_reports_a_direct_dependency without the tail, to show the chain
// is cut at the module that was asked for.
fn test_v_mod_why_reports_a_direct_dependency() {
	prepare_fixture()!
	res := mod_why('lib')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space().split_into_lines() == ['app', 'lib'], res.output
}

// test_v_mod_why_reports_the_project_itself: the root module needs nothing to be
// reachable, so it answers with itself.
fn test_v_mod_why_reports_the_project_itself() {
	prepare_fixture()!
	res := mod_why('app')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == 'app', res.output
}

// test_v_mod_why_separates_unused_from_missing is the distinction that matters:
// an installed module nothing imports is a different problem from one that is
// not installed, and `go mod why` words them differently.
fn test_v_mod_why_separates_unused_from_missing() {
	prepare_fixture()!
	unused := mod_why('orphan')
	assert unused.exit_code == 0, unused.output
	assert unused.output.trim_space() == '(main module does not need module `orphan`)', unused.output
	missing := mod_why('nosuchmodule')
	assert missing.exit_code == 1
	assert missing.output.contains('no module named `nosuchmodule`'), missing.output
}

fn test_v_mod_why_needs_a_project() {
	prepare_project_free_folder()!
	os.rmdir_all(os.join_path(tfolder, 'app')) or {}
	res := mod_why('os')
	assert res.exit_code == 1
	assert res.output.contains('no v.mod found'), res.output
}

fn mod_graph() os.Result {
	return os.exec([@VEXE, 'mod', 'graph', '--imports'])
}

// test_v_mod_graph_prints_the_dependency_graph is the picture `v mod why` answers one
// question about: every module and the modules it imports, indented.
fn test_v_mod_graph_prints_the_dependency_graph() {
	prepare_fixture()!
	res := mod_graph()
	assert res.exit_code == 0, res.output
	lines := res.output.trim_space().split_into_lines()
	assert lines[0] == 'app', res.output
	assert lines.contains('lib'), res.output
	assert lines.contains('  deeper'), res.output
	assert lines.contains('  helper'), res.output
	// Nested dependencies follow their parent and are indented.
	lib_idx := lines.index('lib')
	deeper_idx := lines.index('  deeper')
	assert deeper_idx > lib_idx, res.output
	assert lines[deeper_idx].starts_with('  '), lines[deeper_idx]
}

// test_v_mod_graph_prints_each_module_once: a diamond must not repeat a subtree.
fn test_v_mod_graph_prints_each_module_once() {
	prepare_fixture()!
	write_file(os.join_path(tfolder, 'app', 'main.v'), 'module main\nimport near\nimport far\nfn main() {}\n')!
	write_module('near', 'module near\nimport shared\n')!
	write_module('far', 'module far\nimport shared\n')!
	write_module('shared', 'module shared\n')!
	res := mod_graph()
	assert res.exit_code == 0, res.output
	lines := res.output.trim_space().split_into_lines()
	mut shared_count := 0
	for line in lines {
		if line.trim_space() == 'shared' {
			shared_count++
		}
	}
	assert shared_count == 1, res.output
}

fn test_v_mod_graph_stops_at_import_cycles_and_keeps_other_branches() {
	prepare_fixture()!
	write_file(os.join_path(tfolder, 'app', 'main.v'), 'module main\nimport near\nimport far\nfn main() {}\n')!
	write_module('near', 'module near\nimport cycle\n')!
	write_module('cycle', 'module cycle\nimport near\n')!
	write_module('far', 'module far\nimport shared\n')!
	write_module('shared', 'module shared\n')!
	res := mod_graph()
	assert res.exit_code == 0, res.output
	assert res.output.trim_space().split_into_lines() == ['app', 'near', '  cycle', 'far', '  shared'], res.output
}

// test_v_mod_graph_needs_a_project: like every `v mod` subcommand, it has to run from
// a project folder.
fn test_v_mod_graph_needs_a_project() {
	prepare_project_free_folder()!
	os.rmdir_all(os.join_path(tfolder, 'app')) or {}
	res := os.exec([@VEXE, 'mod', 'graph'])
	assert res.exit_code == 1
	assert res.output.contains('no v.mod found'), res.output
}

fn test_v_mod_rejects_an_unknown_subcommand() {
	prepare_fixture()!
	res := os.exec([@VEXE, 'mod', 'nosuchsubcommand'])
	assert res.exit_code == 1
	assert res.output.contains('unknown subcommand `nosuchsubcommand`.'), res.output
}

fn test_v_mod_help_lists_the_subcommands() {
	res := os.exec([@VEXE, 'mod'])
	assert res.exit_code == 0, res.output
	assert res.output.contains('why MODULE'), res.output
	assert res.output.contains('graph'), res.output
}

fn testsuite_end() {
	os.chdir(original_dir) or {}
	os.rmdir_all(tfolder) or {}
	os.rmdir_all(project_free_folder) or {}
}

fn test_v_mod_why_preserves_standard_library_import_names() {
	prepare_fixture()!
	write_file(os.join_path(tfolder, 'app', 'main.v'), 'module main\nimport os\nfn main() { println(os.getwd()) }\n')!
	res := mod_why('os')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space().split_into_lines() == ['app', 'os'], res.output
}

fn test_v_mod_why_preserves_import_names_when_manifest_names_differ() {
	prepare_fixture()!
	write_file(os.join_path(tfolder, 'lib', 'v.mod'), "Module { name: 'different_manifest_name' }\n")!
	res := mod_why('deeper')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space().split_into_lines() == ['app', 'lib', 'deeper'], res.output
}

fn test_v_mod_why_resolves_dependencies_from_bare_submodules() {
	prepare_fixture()!
	write_file(os.join_path(tfolder, 'app', 'main.v'), 'module main\nimport lib.inner\nfn main() { println(inner.value()) }\n')!
	write_file(os.join_path(tfolder, 'lib', 'inner', 'inner.v'), 'module inner\nimport deeper\npub fn value() string { return deeper.value() }\n')!
	res := mod_why('deeper')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space().split_into_lines() == ['app', 'lib.inner', 'deeper'], res.output
	inner := mod_why('lib.inner')
	assert inner.exit_code == 0, inner.output
	assert inner.output.trim_space().split_into_lines() == ['app', 'lib.inner'], inner.output
}

fn test_v_mod_why_reads_tab_separated_and_keyword_imports() {
	prepare_fixture()!
	write_module('type', 'module type\npub fn value() string { return "keyword" }\n')!
	write_module('pkg', 'module pkg\n')!
	write_file(os.join_path(tfolder, 'pkg', 'type', 'type.v'), 'module type\npub fn value() string { return "keyword" }\n')!
	app := os.join_path(tfolder, 'app')
	write_file(os.join_path(app, 'main.v'), 'module main\nfn main() {\n\tdirect()\n\taliased()\n\tbraced()\n\tkeyword_root()\n\tkeyword_submodule()\n}\n')!
	// Each syntax has its own local dependency so one compiler check covers all five files.
	probes := {
		'orphan':   'import\torphan\nfn direct() { println(orphan.unused()) }\n'
		'deeper':   'import\tdeeper as d\nfn aliased() { println(d.value()) }\n'
		'helper':   "import\thelper { wrap }\nfn braced() { println(wrap('42')) }\n"
		'type':     'import type as tp\nfn keyword_root() { println(tp.value()) }\n'
		'pkg.type': 'import pkg.type as sub\nfn keyword_submodule() { println(sub.value()) }\n'
	}
	for dependency, probe in probes {
		name := dependency.replace('.', '_')
		write_file(os.join_path(app, '${name}_probe.v'), 'module main\n${probe}')!
	}
	checked := os.exec([@VEXE, '-check', '.'])
	assert checked.exit_code == 0, checked.output
	for dependency, _ in probes {
		res := mod_why(dependency)
		assert res.exit_code == 0, res.output
		assert res.output.trim_space().split_into_lines() == ['app', dependency], res.output
	}
}

fn test_v_mod_why_ignores_fields_named_import() {
	prepare_fixture()!
	write_module('string', 'module string\npub fn value() int { return 1 }\n')!
	write_file(os.join_path(tfolder, 'app', 'main.v'), "module main
struct InlineExample { import string }
struct MultilineExample {
	import string
}
fn main() {
	println(InlineExample{ import: 'value' })
	println(MultilineExample{ import: 'value' })
}
")!
	checked := os.exec([@VEXE, '-check', '.'])
	assert checked.exit_code == 0, checked.output
	res := mod_why('string')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '(main module does not need module `string`)', res.output
}

fn test_v_mod_why_preserves_imports_in_comptime_declaration_branches() {
	prepare_fixture()!
	write_module('string', 'module string\npub fn value() int { return 1 }\n')!
	write_file(os.join_path(tfolder, 'app', 'main.v'), 'module main\n\$if true {\n\timport lib\n\tstruct Example { import string }\n} \$else {\n\timport orphan\n}\nfn main() { println(lib.hello()) }\n')!
	checked := os.exec([@VEXE, '-check', '.'])
	assert checked.exit_code == 0, checked.output
	for dependency in ['lib', 'orphan'] {
		res := mod_why(dependency)
		assert res.exit_code == 0, res.output
		assert res.output.trim_space().split_into_lines() == ['app', dependency], res.output
	}
	unused := mod_why('string')
	assert unused.exit_code == 0, unused.output
	assert unused.output.trim_space() == '(main module does not need module `string`)', unused.output
}

fn test_v_mod_why_selects_the_shortest_import_chain() {
	prepare_fixture()!
	write_file(os.join_path(tfolder, 'app', 'main.v'), 'module main\nimport near\nimport far\nfn main() { println(near.value() + far.value()) }\n')!
	write_module('near', 'module near\nimport shared\npub fn value() int { return shared.value() }\n')!
	write_module('far', 'module far\nimport mid\npub fn value() int { return mid.value() }\n')!
	write_module('mid', 'module mid\nimport shared\npub fn value() int { return shared.value() }\n')!
	write_module('shared', 'module shared\npub fn value() int { return 1 }\n')!
	res := mod_why('shared')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space().split_into_lines() == ['app', 'near', 'shared'], res.output
}

fn test_v_mod_why_reads_only_the_files_that_a_dependency_adds_to_the_build() {
	prepare_fixture()!
	unused := '(main module does not need module `orphan`)'
	// A bare submodule and the tests of `lib` are not built with it.
	lib := os.join_path(tfolder, 'lib')
	write_file(os.join_path(lib, 'extra', 'extra.v'), 'module extra\nimport orphan\n')!
	write_file(os.join_path(lib, 'lib_test.v'), 'module lib\nimport orphan\n')!
	write_file(os.join_path(lib, 'ffi_test.c.v'), 'module lib\nimport orphan\n')!
	res := mod_why('orphan')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == unused, res.output
	// The folders in `subdirs` are, and so are the tests of the project.
	write_file(os.join_path(lib, 'v.mod'), "Module { name: 'lib' subdirs: ['extra'] }\n")!
	subdir := mod_why('orphan')
	assert subdir.output.trim_space().split_into_lines() == ['app', 'lib', 'orphan'], subdir.output
	write_file(os.join_path(lib, 'v.mod'), "Module { name: 'lib' }\n")!
	write_file(os.join_path(tfolder, 'app', 'main_test.v'), 'module main\nimport orphan\n')!
	project := mod_why('orphan')
	assert project.output.trim_space().split_into_lines() == ['app', 'orphan'], project.output
}

fn test_v_mod_why_reads_the_source_folder_of_a_dependency() {
	prepare_fixture()!
	lib := os.join_path(tfolder, 'lib')
	os.rm(os.join_path(lib, 'lib.v'))!
	write_file(os.join_path(lib, 'v.mod'), "Module { name: 'lib' base_url: 'src' }\n")!
	write_file(os.join_path(lib, 'src', 'lib.v'), 'module lib\nimport orphan\n')!
	res := mod_why('orphan')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space().split_into_lines() == ['app', 'lib', 'orphan'], res.output
}

fn test_v_mod_why_handles_import_cycles_and_unreachable_modules() {
	prepare_fixture()!
	write_file(os.join_path(tfolder, 'app', 'main.v'), 'module main\nimport near\nimport far\nfn main() {}\n')!
	write_module('near', 'module near\nimport cycle\n')!
	write_module('cycle', 'module cycle\nimport near\n')!
	write_module('far', 'module far\nimport mid\n')!
	write_module('mid', 'module mid\nimport shared\n')!
	write_module('shared', 'module shared\nimport far\n')!
	res := mod_why('shared')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space().split_into_lines() == ['app', 'far', 'mid', 'shared'], res.output
	unreachable := mod_why('orphan')
	assert unreachable.exit_code == 0, unreachable.output
	assert unreachable.output.trim_space() == '(main module does not need module `orphan`)', unreachable.output
}

fn test_v_mod_graph_lists_manifest_requirements_without_imports() {
	prepare_fixture()!
	write_file(os.join_path(tfolder, 'app', 'v.mod'), "Module { name: 'app' dependencies: ['lib@^1.2', 'ghost@^2'] }\n")!
	write_file(os.join_path(tfolder, 'app', 'lib', 'v.mod'), "Module { name: 'lib' version: '1.3.0' }\n")!
	res := os.exec([@VEXE, 'mod', 'graph'])
	assert res.exit_code == 0, res.output
	assert res.output.contains('app -> lib@1.3.0 (requires ^1.2)'), res.output
	assert res.output.contains('ghost (requires ^2) (not installed)'), res.output
	assert res.output.contains('(not installed)'), res.output
}

fn test_project_free_fixture_skips_a_temporary_directory_inside_a_project() {
	blocked := os.join_path(tfolder, 'project_free_selection')
	nested := os.join_path(blocked, 'temporary', 'nested')
	os.mkdir_all(nested)!
	os.write_file(os.join_path(blocked, 'v.mod'), "Module { name: 'temporary_project' }\n")!
	defer { os.rmdir_all(blocked) or {} }
	assert has_project_ancestor(nested)
	fallback := os.dir(project_free_folder)
	selected := select_project_free_temp_dir([nested, fallback])!
	assert selected == os.real_path(fallback)
	assert !has_project_ancestor(selected)
}

fn test_v_mod_reads_imports_from_large_sources_without_parsing_bodies() {
	prepare_fixture()!
	// A full parse reserves an 8 MiB node array for this otherwise uninteresting
	// body. Import discovery needs only the declaration at the start of the file.
	write_file(os.join_path(tfolder, 'lib', 'lib.v'), 'module lib\nimport deeper\npub fn hello() string { return deeper.value() }\nfn padding() {\n' +
		'\t_ = 0\n'.repeat(100_000) + '}\n')!
	why := mod_why('deeper')
	assert why.exit_code == 0, why.output
	assert why.output.trim_space().split_into_lines() == ['app', 'lib', 'deeper'], why.output
	graph := mod_graph()
	assert graph.exit_code == 0, graph.output
	assert graph.output.trim_space().split_into_lines() == ['app', 'lib', '  deeper'], graph.output
}

fn test_v_mod_ignores_import_text_in_comments_strings_and_directives() {
	prepare_fixture()!
	write_module('ghost', 'module ghost\n')!
	write_file(os.join_path(tfolder, 'app', 'main.v'), "module main\nimport lib\n// import ghost\n/* import ghost */\nconst text = 'import ghost'\nconst raw = r'import ghost'\n#flag -Dimport ghost\nfn main() { println(lib.hello()) }\n")!
	res := mod_why('ghost')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '(main module does not need module `ghost`)', res.output
}

fn test_v_mod_preserves_nested_comptime_import_scopes() {
	prepare_fixture()!
	write_file(os.join_path(tfolder, 'app', 'main.v'), 'module main\n\$if false {\n\t\$if true {\n\t\timport lib\n\t}\n} \$else \$if true {\n\timport orphan\n}\nstruct Example { import string }\nfn main() {}\n')!
	for dependency in ['lib', 'orphan'] {
		res := mod_why(dependency)
		assert res.exit_code == 0, res.output
		assert res.output.trim_space().split_into_lines() == ['app', dependency], res.output
	}
	graph := mod_graph()
	assert graph.exit_code == 0, graph.output
	assert graph.output.split_into_lines().contains('orphan'), graph.output
	assert !graph.output.split_into_lines().contains('string'), graph.output
}

fn check_comptime_import_condition(condition string) ! {
	prepare_fixture()!
	write_file(os.join_path(tfolder, 'app', 'main.v'), 'module main\n\$if ${condition} {\n\timport lib\n} \$else {\n\timport orphan\n}\nfn main() {}\n')!
	for dependency in ['lib', 'orphan'] {
		res := mod_why(dependency)
		assert res.exit_code == 0, res.output
		assert res.output.trim_space().split_into_lines() == ['app', dependency], res.output
	}
	transitive := mod_why('deeper')
	assert transitive.exit_code == 0, transitive.output
	assert transitive.output.trim_space().split_into_lines() == ['app', 'lib', 'deeper'], transitive.output
	graph := mod_graph()
	assert graph.exit_code == 0, graph.output
	lines := graph.output.trim_space().split_into_lines()
	assert lines[0] == 'app', graph.output
	assert lines.contains('lib'), graph.output
	assert lines.contains('orphan'), graph.output
	assert lines.contains('  deeper'), graph.output
}

fn test_v_mod_preserves_import_scopes_with_dollar_type_groups() {
	for condition in ['int is \$int', 'f64 is \$float && int is \$int'] {
		check_comptime_import_condition(condition)!
	}
}

fn test_v_mod_preserves_import_scopes_with_pkgconfig_conditions() {
	check_comptime_import_condition("\$pkgconfig('vmod_import_scope_missing')")!
}

fn test_v_mod_preserves_import_scopes_after_quoted_interpolation_braces() {
	prepare_fixture()!
	write_module('ghost', 'module ghost\n')!
	app := os.join_path(tfolder, 'app')
	write_file(os.join_path(app, 'main.v'), 'module main\nfn main() {}\n')!
	literals := ["'\${'{'}'", "'\${'}'}'", '\'\${"{"}\'', '\'\${\'\${"{"}\'}\'',
		"'\${'import ghost { }'}'"]
	mut branches := []string{}
	mut expected_graph_lines := []string{}
	for i, literal in literals {
		// Give each interpolation its own import branches and graph edge.
		active := 'active_${i}'
		inactive := 'inactive_${i}'
		nested := 'nested_${i}'
		write_module(active, 'module ${active}\n')!
		write_module(inactive, 'module ${inactive}\nimport ${nested}\n')!
		write_module(nested, 'module ${nested}\n')!
		branches << [active, inactive]
		expected_graph_lines << [active, inactive, '  ${nested}']
		write_file(os.join_path(app, 'interpolation_${i}.v'), 'module main\n\$if true {\n\timport ${active}\n\tfn marker_${i}() string { return ${literal} }\n} \$else {\n\timport ${inactive}\n}\n')!
	}
	checked := os.exec([@VEXE, '-check', '.'])
	assert checked.exit_code == 0, checked.output
	for dependency in branches {
		res := mod_why(dependency)
		assert res.exit_code == 0, res.output
		assert res.output.trim_space().split_into_lines() == ['app', dependency], res.output
	}
	graph := mod_graph()
	assert graph.exit_code == 0, graph.output
	lines := graph.output.trim_space().split_into_lines()
	for expected in expected_graph_lines {
		assert lines.contains(expected), graph.output
	}
	assert !lines.contains('ghost'), graph.output
}

fn test_v_mod_keeps_first_resolved_directory_for_same_named_local_modules() {
	prepare_fixture()!
	write_file(os.join_path(tfolder, 'app', 'main.v'), 'module main\nimport near\nimport far\nfn main() {}\n')!
	for branch in ['near', 'far'] {
		write_module(branch, 'module ${branch}\nimport shared\n')!
		write_file(os.join_path(tfolder, branch, 'shared', 'v.mod'), "Module { name: 'shared' }\n")!
		write_file(os.join_path(tfolder, branch, 'shared', 'shared.v'), 'module shared\nimport ${branch}_only\n')!
		write_module('${branch}_only', 'module ${branch}_only\n')!
	}
	// The LIFO walk resolves far/shared first. The shortest chain still uses
	// near's edge to the same graph node, whose directory stays pinned to far.
	why := mod_why('far_only')
	assert why.exit_code == 0, why.output
	assert why.output.trim_space().split_into_lines() == ['app', 'near', 'shared', 'far_only'], why.output
	unused := mod_why('near_only')
	assert unused.exit_code == 0, unused.output
	assert unused.output.trim_space() == '(main module does not need module `near_only`)', unused.output
	graph := mod_graph()
	assert graph.exit_code == 0, graph.output
	assert graph.output.trim_space().split_into_lines() == ['app', 'near', '  shared', '    far_only',
		'far'], graph.output
}

fn test_v_mod_why_visits_symlinked_directories_once() ! {
	$if !windows {
		prepare_fixture()!
		src := os.join_path(tfolder, 'app', 'src')
		write_file(os.join_path(src, 'main.txt'), 'module main\nimport orphan\n')!
		os.symlink('main.txt', os.join_path(src, 'main.v'))!
		link := os.join_path(src, 'again')
		os.symlink(src, link)!
		defer { os.rm(link) or {} }
		res := mod_why('orphan')
		assert res.exit_code == 0, res.output
		assert res.output.trim_space().split_into_lines() == ['app', 'orphan']
	}
}

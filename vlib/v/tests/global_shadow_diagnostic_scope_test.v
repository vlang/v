// A local that shadows a global is an error, but only in code the project
// owns. An installed module declares its locals without any knowledge of the
// globals the application happens to define, so blaming it would stop an
// application from building over a name its author cannot see.
//
// Ownership is decided by path, which makes where the module root sits matter:
// it is often a sibling of the project, but an isolated or reproducible build
// puts it inside, as `$PWD/.vmodules`. Both are covered here, because plain
// containment reads the nested one as project code.
import os
import v.cmdexec

const vexe = os.getenv('VEXE')

const workspace_dir = os.join_path(os.vtmp_dir(), 'v_global_shadow_scope_${os.getpid()}')

const tmp_root = os.join_path(workspace_dir, 'fixture')

const app_dir = os.join_path(tmp_root, 'app')

const nested_entry_dir = os.join_path(app_dir, 'cmd', 'tool')

const sibling_modules_dir = os.join_path(tmp_root, 'vmods')

const installed_app_dir = os.join_path(sibling_modules_dir, 'my_package')

const nested_modules_dir = os.join_path(app_dir, '.vmodules')

const private_modules_dir = os.join_path(tmp_root, 'private_modules')

// `-os cross` checks the branches that the host target selects, and only resolves
// the ones that are kept for other targets. Keep the platform part of the mixed
// conditions selected, so that the type part decides whether the branch is checked.
const host_target_condition = if os.user_os() == 'windows' { 'windows' } else { '!windows' }

fn write_file(path string, content string) {
	os.mkdir_all(os.dir(path)) or { panic(err) }
	os.write_file(path, content) or { panic(err) }
}

// write_project_at lays the app out with its dependency installed under
// `modules_dir`, and the module the project owns shadowing the global or not.
fn write_project_at(project_dir string, modules_dir string, helper_shadows bool) {
	os.rmdir_all(tmp_root) or {}
	write_file(os.join_path(project_dir, 'v.mod'), "Module {\n\tname: 'app'\n}\n")
	write_file(os.join_path(project_dir, 'main.v'), '@[has_globals]\nmodule main\n\nimport shadowdep\nimport helpers\n\n__global (\n\tcounter int\n)\n\nfn main() {\n\tprintln(shadowdep.compute() + helpers.helper())\n}\n')
	helper_local := if helper_shadows { 'counter' } else { 'total' }
	// A module the project owns: not the entry file, so only the directory
	// widening reaches it.
	write_file(os.join_path(project_dir, 'helpers', 'helpers.v'), 'module helpers\n\npub fn helper() int {\n\t${helper_local} := 7\n\treturn ${helper_local}\n}\n')
	// The dependency, resolved through VMODULES.
	write_file(os.join_path(modules_dir, 'shadowdep', 'shadowdep.v'), 'module shadowdep\n\npub fn compute() int {\n\tcounter := 41\n\treturn counter + 1\n}\n')
}

fn write_project(modules_dir string, helper_shadows bool) {
	write_project_at(app_dir, modules_dir, helper_shadows)
}

fn testsuite_begin() {
	os.mkdir(workspace_dir) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(workspace_dir) or {}
}

fn shadow_host_flags() []string {
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			// The Ubuntu shard uses glibc for the host builds.
			return ['-enable-globals', '-d', 'glibc']
		}
	}
	return ['-enable-globals']
}

fn compile_project_with_path(project_dir string, modules_dir string, module_path string) os.Result {
	out := os.join_path(tmp_root, 'app.c')
	path_options := if module_path.len > 0 { ['-path', module_path] } else { []string{} }
	return cmdexec.run_in_merged_with_env(vexe, [...shadow_host_flags(), ...path_options, '-o',
		out, project_dir], '', {
		'VCOLORS':  'never'
		'VMODULES': modules_dir
	})
}

fn compile_app_with_path(modules_dir string, module_path string) os.Result {
	return compile_project_with_path(app_dir, modules_dir, module_path)
}

fn compile_app(modules_dir string) os.Result {
	return compile_app_with_path(modules_dir, '')
}

fn test_project_module_shadow_is_reported() {
	write_project(sibling_modules_dir, true)
	res := compile_app(sibling_modules_dir)
	assert res.exit_code != 0, res.output
	assert res.output.contains('variable `counter` shadows a global variable'), res.output
	assert res.output.contains(os.join_path('helpers', 'helpers.v')), res.output
	assert !res.output.contains('shadowdep.v'), res.output
}

// Imports resolve from the nearest `v.mod`, even when the explicit entry is a
// nested directory. The same project root must own sibling modules for diagnostics.
fn test_vmod_root_owns_sibling_module_of_nested_entry() {
	write_project(sibling_modules_dir, true)
	main_file := os.join_path(app_dir, 'main.v')
	main_source := os.read_file(main_file) or { panic(err) }
	write_file(os.join_path(nested_entry_dir, 'main.v'), main_source)
	os.rm(main_file) or { panic(err) }
	res := compile_project_with_path(nested_entry_dir, sibling_modules_dir, '')
	assert res.exit_code != 0, res.output
	assert res.output.contains(os.join_path('helpers', 'helpers.v')), res.output
	assert res.output.contains('variable `counter` shadows a global variable'), res.output
	assert !res.output.contains('shadowdep.v'), res.output
}

const generic_shadow_header = '@[has_globals]
module main

__global (
	counter int
)
'

const generic_shadow_specialization = r'
fn specialized[T](x T) T {
	$if T is int {
		counter := 1
		println(counter)
	}
	return x
}
'

const generic_shadow_error = 'variable `counter` shadows a global variable'

fn assert_generic_shadow_diagnostics(source string, result os.Result, expected_count int) {
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines().filter(it.contains(': error: '))
	mut shadow_count := 0
	for i, line in source.split_into_lines() {
		if line.contains('counter := ') {
			location := 'main.v:${i + 1}:'
			assert diagnostics.any(it.contains(location) && it.contains(generic_shadow_error)), result.output
			shadow_count++
		}
	}
	assert shadow_count == expected_count, source
}

const generic_bindings_source = 'module main

fn local_value[T](x T) T {
	generic_counter := x
	return generic_counter
}

fn maybe[T](x T) ?T {
	return x
}

fn guarded[T](x T) T {
	if generic_counter := maybe(x) {
		return generic_counter
	}
	return x
}
'

fn test_selected_specialized_comptime_branch_reports_shadow() {
	os.rmdir_all(tmp_root) or {}
	write_file(os.join_path(app_dir, 'v.mod'), "Module {\n\tname: 'app'\n}\n")
	source := generic_shadow_header + generic_shadow_specialization + "
fn main() {
	println(specialized[int](1))
	println(specialized[string]('ok'))
}
"
	write_file(os.join_path(app_dir, 'main.v'), source)
	res := compile_project_with_path(app_dir, sibling_modules_dir, '')
	assert_generic_shadow_diagnostics(source, res, 1)
}

fn test_check_mode_selected_specialized_comptime_branch_reports_shadow() {
	os.rmdir_all(tmp_root) or {}
	write_file(os.join_path(app_dir, 'v.mod'), "Module {\n\tname: 'app'\n}\n")
	write_file(os.join_path(app_dir, 'main.v'), '@[has_globals]\nmodule main\n\n__global (\n\tcounter int\n)\n\nfn get[T](x T) T {\n\t\$if T is int {\n\t\tcounter := 1\n\t\tprintln(counter)\n\t}\n\treturn x\n}\n\nfn main() {\n\tprintln(get[int](1))\n}\n')
	res := cmdexec.run_in_merged_with_env(vexe, ['-check', ...shadow_host_flags(), app_dir], '', {
		'VCOLORS': 'never'
	})
	assert res.exit_code != 0, res.output
	assert res.output.contains('variable `counter` shadows a global variable'), res.output
}

fn test_cross_target_mixed_conditions_respect_specializations() {
	os.rmdir_all(tmp_root) or {}
	write_file(os.join_path(app_dir, 'v.mod'), "Module {\n\tname: 'app'\n}\n")
	declarations := '
fn type_condition[T](x T) T {
	\$if ${host_target_condition} && T is int {
		counter := 1
		println(counter)
	}
	return x
}

fn metadata_condition[T](x T) T {
	\$if ${host_target_condition} && T.indirections != 0 {
		counter := 1
		println(counter)
	}
	return x
}
'
	out := os.join_path(tmp_root, 'app.c')
	for selected in [false, true] {
		calls := if selected {
			'println(type_condition[int](1))\n\tvalue := 1\n\tprintln(metadata_condition[&int](&value))'
		} else {
			"println(type_condition[string]('ok'))\n\tprintln(metadata_condition[int](1))"
		}
		source := generic_shadow_header + declarations + '\nfn main() {\n\t${calls}\n}\n'
		write_file(os.join_path(app_dir, 'main.v'), source)
		res := cmdexec.run_in_merged_with_env(vexe, ['-os', 'cross', '-enable-globals', '-o', out,
			app_dir], '', {
			'VCOLORS': 'never'
		})
		if selected {
			assert_generic_shadow_diagnostics(source, res, 2)
		} else {
			assert res.exit_code == 0, res.output
			assert !res.output.contains(generic_shadow_error), res.output
		}
	}
}

const static_comptime_shadow_cases = {
	'declaration':      r'
		$for field in Item.fields {
			counter := field.name
			println(counter)
		}'
	'loop_binding':     r'
		$for field in TaggedItem.fields {
			for counter in field.attrs {
				println(counter)
			}
		}'
	'loop_body':        r'
		$for field in TaggedItem.fields {
			for attr in field.attrs {
				counter := attr
				println(counter)
			}
		}'
	'initializer':      r'
		$for field in Item.fields {
			cb := fn (counter string) string {
				return field.name + counter
			}
			println(cb(" value"))
		}'
	'call_argument':    r'
		$for field in Item.fields {
			print_value(fn (counter string) string {
				return field.name + counter
			})
		}'
	'immediate_callee': r'
		$for field in Item.fields {
			fn (counter string) {
				println(field.name + counter)
			}(" value")
		}'
	'assignment':       r'
		mut cb := fn (value string) string {
			return value
		}
		$for field in Item.fields {
			cb = fn (counter string) string {
				return field.name + counter
			}
		}
		println(cb(" value"))'
	'deferred_body':    r'
		$for field in Item.fields {
			defer {
				counter := field.name
				println(counter)
			}
		}'
	'match_branch':     r'
		$for item in Choice.values {
			match item.value {
				.foo {
					counter := item.name
					println(counter)
				}
				.bar {
					println(item.name)
				}
			}
		}'
	'select_receive':   r"
		ch := chan string{cap: 1}
		ch <- 'value'
		$for field in Item.fields {
			select {
				counter := <-ch {
					nested := field.name
					println(field.name + counter + nested)
				}
			}
		}"
	'c_style_loop':     r'
		$for field in Item.fields {
			for loop_counter := 0; loop_counter < field.name.len; loop_counter++ {
				nested := field.name
				println(loop_counter)
				println(nested)
			}
		}'
}

fn test_static_comptime_and_generic_bindings_report_shadows() {
	os.rmdir_all(tmp_root) or {}
	write_file(os.join_path(app_dir, 'v.mod'), "Module {\n\tname: 'app'\n}\n")
	mut calls := []string{cap: static_comptime_shadow_cases.len}
	for name, body in static_comptime_shadow_cases {
		write_file(os.join_path(app_dir, '${name}.v'), 'module main\n\nfn check_${name}() {${body}\n}\n')
		calls << '\tcheck_${name}()'
	}
	// Check the source bindings of reachable generic bodies in the same compile.
	write_file(os.join_path(app_dir, 'generic_bindings.v'), generic_bindings_source)
	calls << ['\tprintln(local_value[int](1))', '\tprintln(guarded[int](1))']
	write_file(os.join_path(app_dir, 'main.v'), '@[has_globals]
module main

struct Item {
	name string
}

struct TaggedItem {
	name string @[json: "name"]
}

enum Choice {
	foo
	bar
}

__global (
	counter string
	loop_counter int
	generic_counter int
	nested string
)

fn print_value(callback fn (string) string) {
	println(callback(" value"))
}

fn main() {
${calls.join('\n')}
}
')
	res := compile_project_with_path(app_dir, sibling_modules_dir, '')
	assert res.exit_code != 0, res.output
	diagnostics := res.output.split_into_lines().filter(it.contains(': error: '))
	for line in [4, 13] {
		assert diagnostics.any(it.contains('generic_bindings.v:${line}:')
			&& it.contains('variable `generic_counter` shadows a global variable')), res.output
	}
	for name, _ in static_comptime_shadow_cases {
		counter := if name == 'c_style_loop' { 'loop_counter' } else { 'counter' }
		assert diagnostics.any(it.contains('${name}.v:')
			&& it.contains('variable `${counter}` shadows a global variable')), res.output
	}
	for name in ['select_receive', 'c_style_loop'] {
		assert diagnostics.any(it.contains('${name}.v:')
			&& it.contains('variable `nested` shadows a global variable')), res.output
	}
	assert !res.output.contains('unknown identifier'), res.output
}

fn test_warm_owned_module_cache_reports_new_global_shadow() {
	$if windows {
		return
	}
	os.rmdir_all(tmp_root) or {}
	write_file(os.join_path(app_dir, 'v.mod'), "Module {\n\tname: 'app'\n}\n")
	write_file(os.join_path(app_dir, 'helpers', 'helpers.v'), 'module helpers\n\npub fn helper() int {\n\tcounter := 7\n\treturn counter\n}\n')
	write_file(os.join_path(app_dir, 'main.v'), 'module main\n\nimport helpers\n\nfn main() {\n\tprintln(helpers.helper())\n}\n')
	cache_dir := os.join_path(tmp_root, 'cache')
	environment := {
		'VCOLORS': 'never'
		'VFLAGS':  ''
		'V3CACHE': cache_dir
	}
	// Use the production cache path without optimizing C for this diagnostics test.
	mut flags := ['-prod', '-no-prod-options', '-gc', 'none', ...shadow_host_flags()]
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			flags << ['-d', 'no_segfault_handler']
		}
	}
	// The first build only needs to publish the cache for the warm builds.
	mut refresh_environment := environment.clone()
	refresh_environment['V3_CACHE_REFRESH'] = '1'
	first_output := os.join_path(tmp_root, 'first')
	first := cmdexec.run_in_merged_with_env(vexe, [...flags, '-o', first_output, app_dir], '', refresh_environment)
	assert first.exit_code == 0, first.output
	assert !os.exists(first_output), first.output
	cache_headers := os.walk_ext(cache_dir, '.vh')
	assert cache_headers.any(os.file_name(it).starts_with('helpers_')), '${first.output}\ncache headers: ${cache_headers}'
	write_file(os.join_path(app_dir, 'main.v'), 'module main\n\nimport helpers\n\nfn main() {\n\tprintln(helpers.helper() + 1)\n}\n')
	warm_output := os.join_path(tmp_root, 'warm')
	warm := cmdexec.run_in_merged_with_env(vexe, [...flags, '-o', warm_output, app_dir], '', environment)
	assert warm.exit_code == 0, warm.output
	warm_run := cmdexec.run_in_merged_with_env(warm_output, [], '', {
		'VCOLORS': 'never'
		'VFLAGS':  ''
	})
	assert warm_run.exit_code == 0, warm_run.output
	assert warm_run.output.trim_space() == '8', warm_run.output
	write_file(os.join_path(app_dir, 'main.v'), '@[has_globals]\nmodule main\n\nimport helpers\n\n__global (\n\tcounter int\n)\n\nfn main() {\n\tprintln(helpers.helper())\n}\n')
	second_output := os.join_path(tmp_root, 'second')
	second := cmdexec.run_in_merged_with_env(vexe, [...flags, '-o', second_output, app_dir], '', environment)
	assert second.exit_code != 0, second.output
	assert second.output.contains(os.join_path('helpers', 'helpers.v')), second.output
	assert second.output.contains('variable `counter` shadows a global variable'), second.output
}

// Dependency locals keep their own values even when they share a name with
// a global in main or in another project module.
fn test_dependency_local_named_like_project_module_global_keeps_its_value() {
	write_project(sibling_modules_dir, false)
	write_file(os.join_path(app_dir, 'state', 'state.v'), '@[has_globals]\nmodule state\n\npub struct Point {\npub:\n\tx u64\n}\n\n__global point Point\n\npub fn x() u64 {\n\treturn point.x\n}\n')
	write_file(os.join_path(sibling_modules_dir, 'shadowdep', 'format.v'), 'module shadowdep

pub fn format_point(text string) string {
	point := text.len - 2
	return text[..point] + "." + text[point..] + (point + 1).str()
}
')
	write_file(os.join_path(app_dir, 'main.v'), '@[has_globals]
module main

import helpers
import shadowdep
import state

__global counter int
' + generic_shadow_specialization + r'

fn custom_flag[T](x T) T {
	$if shadow_branch ? {
		counter := 1
		println(counter)
	}
	return x
}

fn main() {
	println(custom_flag[int](1))
	println(specialized[string]("ok"))
	println(shadowdep.compute() + helpers.helper())
	println(state.x())
	println(shadowdep.format_point("12345"))
}
')
	mut flags := shadow_host_flags()
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			flags << ['-gc', 'none']
		} else if os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' {
			flags << ['-gc', 'none']
			$if glibc ? {
				flags << '-glibc'
			}
		}
	}
	res := cmdexec.run_in_merged_with_env(vexe, [...flags, 'run', app_dir], '', {
		'VCOLORS':  'never'
		'VMODULES': sibling_modules_dir
	})
	assert res.exit_code == 0, res.output
	assert !res.output.contains('shadows a global variable'), res.output
	assert res.output.split_into_lines() == ['1', 'ok', '49', '0', '123.454'], res.output
}

// The module root inside the project root is the case plain containment gets
// wrong: the dependency passes the prefix check and is read as project code.
fn test_nested_module_root_dependency_is_not_reported() {
	write_project(nested_modules_dir, false)
	res := compile_app(nested_modules_dir)
	assert res.exit_code == 0, res.output
	assert !res.output.contains('shadows a global variable'), res.output
	assert !res.output.contains('shadowdep.v'), res.output
}

// Excluding the nested root must not take the project's own modules with it.
fn test_nested_module_root_still_reports_the_project() {
	write_project(nested_modules_dir, true)
	res := compile_app(nested_modules_dir)
	assert res.exit_code != 0, res.output
	assert res.output.contains(os.join_path('helpers', 'helpers.v')), res.output
	assert !res.output.contains('shadowdep.v'), res.output
}

// An installed root that contains the explicit project root is an ancestor,
// not a reason to exclude the project's own imported modules.
fn test_project_inside_module_root_still_reports_the_project() {
	write_project_at(installed_app_dir, sibling_modules_dir, true)
	res := compile_project_with_path(installed_app_dir, sibling_modules_dir, '')
	assert res.exit_code != 0, res.output
	assert res.output.contains(os.join_path('helpers', 'helpers.v')), res.output
	assert res.output.contains('variable `counter` shadows a global variable'), res.output
	assert !res.output.contains('shadowdep.v'), res.output
}

// An explicit `-path` root can hold project-private modules, so it remains
// eligible for diagnostics even though it participates in module resolution.
fn test_private_path_module_is_reported() {
	write_project(sibling_modules_dir, false)
	write_file(os.join_path(private_modules_dir, 'privatehelper', 'privatehelper.v'), 'module privatehelper\n\npub fn helper() int {\n\tcounter := 7\n\treturn counter\n}\n')
	main_file := os.join_path(app_dir, 'main.v')
	main_source := os.read_file(main_file) or { panic(err) }
	write_file(main_file, main_source.replace('import helpers', 'import helpers\nimport privatehelper').replace('helpers.helper()', 'helpers.helper() + privatehelper.helper()'))
	module_path := '${private_modules_dir}|@vlib|@vmodules'
	res := compile_app_with_path(sibling_modules_dir, module_path)
	assert res.exit_code != 0, res.output
	assert res.output.contains(os.join_path('privatehelper', 'privatehelper.v')), res.output
	assert res.output.contains('variable `counter` shadows a global variable'), res.output
	assert !res.output.contains('shadowdep.v'), res.output
}

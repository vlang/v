module fastc

import os
import time
import v.cmdexec
import v.pref

const interleaved_import_compiler_env = {
	'VFLAGS':  ''
	'VOSARGS': ''
}

fn test_fastc_import_scan_bound_ignores_longer_identifiers() {
	assert fastc_source_last_word_index('', 'import') == -1
	assert fastc_source_last_word_index('imp', 'import') == -1
	assert fastc_source_last_word_index('imported imports _import import2', 'import') == -1
	assert fastc_source_last_word_index('import os\nfn imported() { imports := 1 }', 'import') == 0
	assert fastc_source_last_word_index('import os\nimport strings\nfn imported() {}', 'import') == 10
	// Comments and strings remain conservative candidates for the lexer.
	assert fastc_source_last_word_index('// import absent', 'import') == 3
	assert fastc_source_last_word_index('"import absent"', 'import') == 1
	prefs := pref.new_preferences()
	header := fastc_scan_source_header('module main\nimport os\nconst imported = 1\nimport strings\nfn imports() {}\n', 'import_word_bound.v', prefs) or { panic(err) }
	assert header.import_order == ['os', 'strings']
}

fn test_fastc_imports_after_declarations_keep_source_order() {
	prefs := pref.new_preferences()
	header := fastc_scan_source_header(r'module main
import strings
const marker = 1
import (
	v.token as tok
	v.flat { NodeId }
)
struct Holder { value int }
fn ignored() string { return "import absent" }
import os
// import absent
', 'interleaved_imports.v', prefs) or { panic(err) }
	assert header.import_order == ['strings', 'v.token', 'v.flat', 'os']
	assert header.imports['tok'] == 'v.token'
	assert header.imports[fastc_selective_import_key('NodeId')] == 'v.flat'
	assert header.imports['os'] == 'os'
	assert 'absent' !in header.imports
}

const fastc_interleaved_app_source = r'module main
import positions
fn check_interleaved() { assert positions.location().value == 42; println("interleaved imports work") }
'

const fastc_selected_app_source = r'module main
import alpha { label, make_value, describe }
fn check_selected() {
	assert from_alpha() == "alpha"
	assert from_beta() == "beta"
	value := make_value(17)
	assert describe(value) == "number=17"
	callback := label
	assert callback() == "alpha"
	assert "${label()}" == "alpha"
}
'

const fastc_import_dispatch_source = 'module main

fn C.getenv(&char) &char

fn main() {
	selected := unsafe { C.getenv(c"FASTC_IMPORT_CASE") }
	if selected == unsafe { nil } { panic("missing test case") }
	match unsafe { cstring_to_vstring(selected) } {
		"interleaved" { check_interleaved() }
		"selected" { check_selected() }
		else { panic("unknown test case") }
	}
}
'

const fastc_import_batch_root = os.join_path(os.vtmp_dir(),
	'fastc_import_batch_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fastc_import_batch_root) or {}
}

fn write_fastc_selected_import_files(root string) {
	os.mkdir_all(os.join_path(root, 'alpha')) or { panic(err) }
	os.mkdir_all(os.join_path(root, 'beta')) or { panic(err) }
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "selected_functions" }') or { panic(err) }
	os.write_file(os.join_path(root, 'alpha', 'alpha.v'), r'module alpha
pub struct Value {
pub:
	number int
}
pub fn label() string { return "alpha" }
pub fn make_value(number int) Value { return Value{number: number} }
pub fn describe(value &Value) string { return "number=${value.number}" }
fn hidden() int { return 99 }
') or { panic(err) }
	os.write_file(os.join_path(root, 'beta', 'beta.v'), r'module beta
pub fn label() string { return "beta" }
') or { panic(err) }
	os.write_file(os.join_path(root, 'a.v'), r'module main
import alpha { label }
fn from_alpha() string { return label() }
') or { panic(err) }
	os.write_file(os.join_path(root, 'b.v'), r'module main
import beta { label }
fn from_beta() string { return label() }
') or { panic(err) }
}

fn fastc_import_case_program(backend string) string {
	root := os.join_path(fastc_import_batch_root, backend)
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	write_fastc_selected_import_files(root)
	os.mkdir_all(os.join_path(root, 'positions')) or { panic(err) }
	os.mkdir_all(os.join_path(root, 'coordinates')) or { panic(err) }
	os.write_file(os.join_path(root, 'coordinates', 'coordinates.v'), r'module coordinates
pub struct Position { pub: value int }
') or { panic(err) }
	// The C checker diagnoses interleaved imports in user fixtures; keep its
	// oracle equivalent while exercising compiler-source order in FastC.
	declarations := if backend == 'fastc' {
		'const marker = 42\nimport coordinates\n'
	} else {
		'import coordinates\nconst marker = 42\n'
	}
	os.write_file(os.join_path(root, 'positions', 'positions.v'), 'module positions\n' +
		declarations + 'pub fn location() coordinates.Position { return coordinates.Position{value: marker} }\n') or { panic(err) }
	os.write_file(os.join_path(root, 'selected.v'), fastc_selected_app_source) or { panic(err) }
	os.write_file(os.join_path(root, 'interleaved.v'), fastc_interleaved_app_source) or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), fastc_import_dispatch_source) or { panic(err) }
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', backend, '-nocache', '-gc', 'none', '-o',
		program, root], '', interleaved_import_compiler_env)
	assert build.exit_code == 0, '${backend}: ${build.output}'
	return program
}

fn run_fastc_import_case(backend string, name string) os.Result {
	return cmdexec.run_in_merged_with_env(fastc_import_case_program(backend), [], '', {
		'FASTC_IMPORT_CASE': name
	})
}

fn test_fastc_import_after_constant_resolves_qualified_return_type() {
	$if !macos && !linux {
		return
	}
	for backend in ['c', 'fastc'] {
		run := run_fastc_import_case(backend, 'interleaved')
		assert run.exit_code == 0, '${backend}: ${run.output}'
		assert run.output.trim_space() == 'interleaved imports work', '${backend}: ${run.output}'
	}
}

fn test_fastc_selected_functions_keep_each_files_import_context() {
	$if !macos && !linux {
		return
	}
	for backend in ['c', 'fastc'] {
		run := run_fastc_import_case(backend, 'selected')
		assert run.exit_code == 0, '${backend}: ${run.output}'
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_selected_functions_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	write_fastc_selected_import_files(root)
	main_path := os.join_path(root, 'main.v')
	os.write_file(main_path, r'module main
import alpha { hidden }
fn main() { println(hidden()) }
') or { panic(err) }
	for backend in ['c', 'fastc'] {
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', backend, '-nocache', '-gc', 'none',
			'-o', os.join_path(root, 'private_${backend}'), main_path], '', interleaved_import_compiler_env)
		assert build.exit_code != 0, backend
		assert build.output.contains('private'), '${backend}: ${build.output}'
	}
}

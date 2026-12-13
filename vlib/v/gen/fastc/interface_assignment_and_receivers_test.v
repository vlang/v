module fastc

import os
import v.cmdexec
import v.flat
import v.pref

const fastc_global_option_interface_source = r'module main
interface Clipboard {
	text() string
}
struct Fake {}
fn (f Fake) text() string {
	return "fake"
}
__global g_override = ?Clipboard(none)
__global g_err = ?IError(none)
fn current() string {
	if override := g_override {
		return override.text()
	}
	return "system"
}
fn current_error() string {
	if e := g_err {
		return e.msg()
	}
	return "no error"
}
fn main() {
	println(current())
	g_override = Fake{}
	println(current())
	println(current_error())
	g_err = error("boom")
	println(current_error())
}
'

fn fastc_global_option_interface_assignment(generated string, name string) string {
	lines := generated.split_into_lines().filter(it.trim_space().starts_with('${name}='))
	assert lines.len == 1, generated
	return lines[0]
}

// A concrete value assigned to a `__global` option of an interface type must be
// wrapped as that interface (object plus type id) before it becomes the option
// payload, the same as for an option local (issue #32169).
fn test_fastc_global_option_interface_assignment_boxes_interface_payload() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	prefs.enable_globals = true
	generated := generate(fastc_global_option_interface_source, 'global_option_interface.v',
		prefs) or { panic(err) }
	override := fastc_global_option_interface_assignment(generated, 'g_override')
	assert override.contains('._typ=__v_typeid_Fake'), override
	assert override.contains('sizeof(Clipboard)'), override
}

// The full build also checks that an `IError` assigned to a `?IError` global is its
// payload, not an error state; `generate` alone has no builtin `error()`.
fn test_fastc_global_option_interface_assignment_runs() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_global_option_interface_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), fastc_global_option_interface_source) or {
		panic(err)
	}
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-enable-globals', '-gc', 'none',
		'-nocache', '-o', program, root], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.split_into_lines() == ['system', 'fake', 'no error', 'boom'], run.output
}

fn test_fastc_interface_dispatch_keeps_invalid_mutability_contracts_rejected() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_interface_invalid_mutability_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	for i, source in [
		r'module first_reader
interface Reader { read() int }
struct Counter { mut: value int }
fn (mut counter Counter) read() int { counter.value++; return counter.value }
pub fn reject() { _ := Reader(Counter{}) }
',
		r'module second_reader
struct Counter { mut: value int }
interface Reader { read(mut total Counter) int }
struct Source {}
fn (source Source) read(total Counter) int { return total.value }
pub fn reject() { _ := Reader(Source{}) }
',
	] {
		name := if i == 0 { 'first_reader' } else { 'second_reader' }
		folder := os.join_path(root, name)
		os.mkdir_all(folder) or { panic(err) }
		os.write_file(os.join_path(folder, 'invalid_${i}.v'), source) or { panic(err) }
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main\nimport first_reader\nimport second_reader\nfn main() { first_reader.reject(); second_reader.reject() }\n') or {
		panic(err)
	}
	ordinary := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'c', '-nocache', '-gc', 'none', '-o',
		os.join_path(root, 'invalid'), root], @VEXEROOT, {
		'VEXE':    @VEXE
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert ordinary.exit_code != 0, ordinary.output
	diagnostics := ordinary.output.split_into_lines().filter(it.contains(': error: '))
	for file in ['invalid_0.v', 'invalid_1.v'] {
		assert diagnostics.any(it.contains('${file}:') && it.contains('read')), ordinary.output
	}
	read_only := FastcFunctionSignature{
		parameter_types:      flat.TypeTextList.from_names(['Reader'])
		parameter_mutability: [false]
		return_type:          flat.source_type_id('int')
	}
	mutating := FastcFunctionSignature{
		parameter_types:      flat.TypeTextList.from_names(['Counter*'])
		parameter_mutability: [true]
		return_type:          flat.source_type_id('int')
	}
	assert !fastc_interface_method_signatures_match(read_only, mutating)
	mutable_argument := FastcFunctionSignature{
		parameter_types:      flat.TypeTextList.from_names(['Reader', 'Counter*'])
		parameter_mutability: [true, true]
		return_type:          flat.source_type_id('int')
	}
	read_only_argument := FastcFunctionSignature{
		parameter_types:      flat.TypeTextList.from_names(['Source', 'Counter*'])
		parameter_mutability: [false, false]
		return_type:          flat.source_type_id('int')
	}
	assert !fastc_interface_method_signatures_match(mutable_argument, read_only_argument)
}

fn test_fastc_mutable_interface_accepts_minimal_value_receiver_implementation() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	source := generate('module main
interface Worker {
mut:
	work()
}
struct Good {}
fn (good Good) work() {}
fn main() {
	mut worker := Worker(Good{})
	worker.work()
}
', 'mutable_interface_read_only_implementation.v', prefs) or { panic(err) }
	assert source.contains('case __v_typeid_Good: Good_work(*(Good *)value._object); return;'), source
}

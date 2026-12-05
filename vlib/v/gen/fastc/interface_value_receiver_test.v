module fastc

import os
import v.cmdexec
import v.flat
import v.pref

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

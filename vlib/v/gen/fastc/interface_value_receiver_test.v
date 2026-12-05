module fastc

import os
import v.cmdexec
import v.flat
import v.pref

fn test_fastc_mutable_interface_dispatches_value_and_pointer_receivers() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_interface_value_receiver_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), $embed_file('testdata/oracle_interface_receiver.vv').to_string()) or { panic(err) }
	for target_headers in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.vroot = @VEXEROOT
		prefs.building_v = true
		prefs.backend = 'fastc'
		prefs.ccompiler = 'clang'
		prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend']
		if target_headers {
			prefs.target_libc_headers = true
			prefs.target = pref.target_from('vinix', pref.host_arch()) or { panic(err) }
			prefs.exclude = [os.join_path(@VEXEROOT, 'vlib/builtin/backtraces_nix.c.v')]
		}
		generated := generate_files([root], prefs) or { panic(err) }
		assert generated.contains('ValueFactory_instantiate(*(ValueFactory *)value._object,arg1)'), generated
		assert generated.contains('PointerFactory_instantiate((PointerFactory *)value._object,arg1)'), generated
		c_path := os.join_path(root, 'main_${target_headers}.c')
		program := os.join_path(root, 'fastc_${target_headers}')
		os.write_file(c_path, generated) or { panic(err) }
		build := cmdexec.run('cc', ['-std=gnu11', '-pthread', '-O2', '-fno-strict-aliasing',
			'-Werror=incompatible-pointer-types', '-o', program, c_path])
		assert build.exit_code == 0, build.output
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
		assert run.output == 'interface receiver ABI works\n', run.output
	}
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

module fastc

import os
import v.cmdexec
import v.flat
import v.pref
import v.scanner
import v.token

fn test_fastc_qualified_test_source_identifies_its_entry_module() {
	mut prefs := pref.new_preferences()
	prefs.is_test = true
	prefs.backend = 'fastc'
	sources := [FastcSourceFile{
		path:   '/project/generic_test.c.v'
		header: FastcSourceHeader{
			module_name: 'sample'
		}
	}]
	assert fastc_is_entry_module(sources, 'sample', prefs)
	assert !fastc_is_entry_module(sources, 'different', prefs)
}

fn test_fastc_compound_generic_arguments_do_not_use_the_first_literal_type() {
	source := 'f(1 + 0.5, 2, Box{n: 1}, x)'
	mut prefs := pref.new_preferences()
	mut scan := scanner.new_scanner(prefs, .normal)
	scan.init(token.File.unindexed('arguments.v', source.len), source)
	assert scan.scan() == .name
	assert scan.scan() == .lpar
	assert fastc_call_argument_simple_types(mut scan, {
		'x': flat.source_type_string
	}, map[string]bool{}) == [
		flat.source_type_f64,
		flat.source_type_int,
		flat.source_type_id('Box'),
		flat.source_type_string,
	]
}

fn test_fastc_qualified_test_modules_monomorphize_their_generics() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_qualified_generic_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'generic_test.c.v')
	os.write_file(os.join_path(root, 'sample.v'), r'module sample
struct Holder[T] {
	value T
}
fn echo[T](value T) T {
	return value
}
') or { panic(err) }
	os.write_file(source, r'module sample
fn test_generic() {
	item := Holder[int]{value: 42}
	assert echo(item.value) == 42
	println("qualified generic ran")
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-gc', 'none', '-nocache', '-o',
		program, source], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.contains('qualified generic ran'), run.output
}

fn test_fastc_unknown_compound_generic_argument_requires_explicit_types() {
	$if !macos && !linux {
		return
	}
	source := 'module main
fn first[T, H](value T, hint H) T { return value }
fn number() f64 { return 0.5 }
fn main() { println(first(1 + number(), 2)) }
'
	check_fastc_unknown_generic_arguments(source, true)
}

fn test_fastc_unknown_arguments_outside_generic_declarations_are_rejected() {
	$if !macos && !linux {
		return
	}
	for source in [
		'module main
struct T { value int }
fn unused[T](value T) T { return value }
fn first[A, B](value A, hint B) A { return value }
fn number() f64 { return 0.5 }
fn main() { marker := T{value: 1}; println(marker.value); println(first(1 + number(), 2)) }
',
		'module main
fn first[A, B](value A, hint B) A { return value }
fn number() f64 { return 0.5 }
fn unused[T](value T) T { return value }
const answer = first(1 + number(), 2)
fn main() { println(answer) }
',
	] {
		check_fastc_unknown_generic_arguments(source, false)
	}
}

fn check_fastc_unknown_generic_arguments(source string, requires_explicit bool) {
	mut prefs := pref.new_preferences()
	prefs.backend = 'fastc'
	prefs.building_v = true
	prefs.user_defines = ['gc_none', 'v3_backend']
	if _ := generate(source, 'generic_arguments.v', prefs) {
		assert false, 'FastC accepted a call without inferable type arguments'
	} else {
		assert err.msg().contains('cannot infer generic type arguments for `first`'), err.msg()
		if requires_explicit {
			assert err.msg().contains('use explicit type arguments'), err.msg()
		}
	}
}

fn test_map_argument_inference_keeps_parameter_identity() {
	mut prefs := pref.new_preferences()
	g := Parser{ prefs: prefs, s: scanner.new_scanner(prefs, .normal) }
	source := FastcGenericMethodSource{ type_param: 'K,T', params_source: '(val map[K]T)', type_param_parameter_index: 0 }
	assert g.infer_mono_map_arguments(source, flat.source_type_id('Map_string_int')) == flat.source_type_id('string,int')
}

fn test_json_map_methods_infer_both_type_parameters() ! {
	root := os.join_path(os.vtmp_dir(), 'fastc_json_map_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main
import x.json2
struct Writer { mut: count int }
fn (mut writer Writer) record[A, B](values map[B]A) { writer.count = values.len }
fn main() {
	assert json2.encode({"answer": 42}) == "{\"answer\":42}"
	assert json2.encode({"nested": {"value": true}}) == "{\"nested\":{\"value\":true}}"
	mut writer := Writer{}
	writer.record({"one": 1, "two": 2})
	assert writer.count == 2
}
')!
	program := os.join_path(root, 'program')
	built := cmdexec.run(@VEXE, ['-b', 'fastc', '-cc', 'tcc', '-no-retry-compilation', '-nocache',
		'-o', program, root])
	assert built.exit_code == 0, built.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
}

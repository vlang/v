import json2
import os
import rand
import strings
import v.cmdexec

const v_bin = @VEXE
const type_checker_fixture_dir = os.join_path(os.vtmp_dir(), 'v_type_checker_errors_${rand.ulid()}')

fn testsuite_begin() {
	os.mkdir(type_checker_fixture_dir) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(type_checker_fixture_dir) or {}
}

fn run_type_checker_compiler(compiler string, args []string) os.Result {
	return cmdexec.run_in_merged_with_env(compiler, args, '', {
		'VFLAGS':  ''
		'V3CACHE': os.join_path(type_checker_fixture_dir, 'cache')
	})
}

fn unique_temp_path(name string) string {
	return os.join_path(type_checker_fixture_dir, 'v_${name}_${rand.ulid()}')
}

fn error_index(output string, needle string) int {
	idx := output.index(needle) or { -1 }
	assert idx >= 0, 'missing `${needle}` in\n${output}'
	return idx
}

// run_bad supports run bad handling for v3 tests.
fn run_bad(compiler string, name string, src string, expected string) {
	run_bad_with_flags(compiler, name, src, expected, '')
}

struct TypeCheckerRejection {
	name     string
	source   string
	expected string
}

struct TypeCheckerDiagnostic {
	file     string
	severity string
	message  string
}

struct TypeCheckerRejectionResult {
	output      string
	diagnostics map[string][]string
}

fn run_bad_module_batch(compiler string, cases []TypeCheckerRejection, flags ...string) {
	result := compile_bad_module_batch(compiler, cases, ...flags)
	result.check(cases)
}

fn compile_bad_module_batch(compiler string, cases []TypeCheckerRejection, flags ...string) TypeCheckerRejectionResult {
	root := unique_temp_path('rejections')
	mut imports := []string{cap: cases.len}
	for case in cases {
		name := case.name
		write_project_file(root, '${name}/${name}.v', 'module ${name}\n\n' + case.source)
		imports << 'import ${name} as _'
	}
	write_project_file(root, 'main.v', 'module main\n\n${imports.join('\n')}\n\nfn main() {}\n')
	result := run_type_checker_compiler(compiler, ['-nocache', root, ...flags, '-json-errors',
		'-b', 'c', '-o', unique_temp_path('rejected_program')])
	assert result.exit_code != 0, 'expected compile failure, got success: ${result.output}'
	assert !result.output.contains('C compilation failed'), result.output
	project_prefix := os.file_name(root) + '.'
	mut diagnostics := map[string][]string{}
	for line in result.output.split_into_lines() {
		if !line.starts_with('{') {
			continue
		}
		diagnostic := json2.decode[TypeCheckerDiagnostic](line) or { panic(err) }
		if diagnostic.severity == 'error' {
			diagnostics[os.file_name(diagnostic.file)] << diagnostic.message.replace(project_prefix, '')
		}
	}
	return TypeCheckerRejectionResult{
		output:      result.output
		diagnostics: diagnostics
	}
}

fn (result TypeCheckerRejectionResult) check(cases []TypeCheckerRejection) {
	for case in cases {
		assert result.diagnostics['${case.name}.v'].any(it.contains(case.expected)), '${case.name}: expected ${case.expected} in ${result.output}'
	}
}

fn run_bad_with_flags(compiler string, name string, src string, expected string, flags string) {
	out := unique_temp_path(name)
	bad_src := out + '.v'
	os.write_file(bad_src, src) or { panic(err) }
	bad_bin := out
	result := run_type_checker_compiler(compiler, ['-nocache', '${bad_src}',
		...(os.split_args(flags) or { panic(err) }), '-b', 'c', '-o', bad_bin])
	assert result.exit_code != 0, '${name}: expected compile failure, got success: ${result.output}'
	assert result.output.contains(expected), '${name}: expected `${expected}` in ${result.output}'
	assert !result.output.contains('C compilation failed'), '${name}: C compilation failed: ${result.output}'
}

fn compile_good_input(compiler string, name string, input_path string, good_bin string) {
	compile := run_type_checker_compiler(compiler, ['-nocache', '-enable-globals', input_path,
		'-b', 'c', '-o', good_bin])
	assert compile.exit_code == 0, '${name}: compile failed: ${compile.output}'
	assert !compile.output.contains('C compilation failed'), '${name}: C compilation failed: ${compile.output}'
}

fn run_good_binary(name string, good_bin string, args ...string) string {
	run := os.exec([good_bin, ...args])
	assert run.exit_code == 0, '${name}: run failed: ${run.output}'
	return run.output.trim_space()
}

fn run_runtime_bad_cases(compiler string, name string, src string, cases map[string]string) {
	out := unique_temp_path(name)
	src_path := out + '.v'
	os.write_file(src_path, src) or { panic(err) }
	compile := run_type_checker_compiler(compiler, ['-nocache', src_path, '-b', 'c', '-o', '${out}'])
	assert compile.exit_code == 0, '${name}: compile failed: ${compile.output}'
	assert !compile.output.contains('C compilation failed'), '${name}: C compilation failed: ${compile.output}'
	for case, expected in cases {
		run := os.exec([out, case])
		assert run.exit_code != 0, '${case}: expected runtime failure, got success: ${run.output}'
		assert run.output.contains(expected), '${case}: expected `${expected}` in ${run.output}'
	}
}

// write_project_file writes project file output for v3 tests.
fn write_project_file(root string, rel string, src string) {
	path := os.join_path(root, rel)
	os.mkdir_all(os.dir(path)) or { panic(err) }
	os.write_file(path, src) or { panic(err) }
}

// run_bad_project supports run bad project handling for v3 tests.
fn run_bad_project(compiler string, name string, files map[string]string, input string, expected string) {
	root := unique_temp_path('${name}_project')
	if os.exists(root) {
		os.rmdir_all(root) or { panic(err) }
	}
	os.mkdir_all(root) or { panic(err) }
	for rel, src in files {
		write_project_file(root, rel, src)
	}
	input_path := if input.len == 0 { root } else { os.join_path(root, input) }
	bad_bin := unique_temp_path(name)
	result := run_type_checker_compiler(compiler, ['-nocache', input_path, '-b', 'c', '-o', bad_bin])
	assert result.exit_code != 0, '${name}: expected compile failure, got success: ${result.output}'
	assert result.output.contains(expected), '${name}: expected `${expected}` in ${result.output}'
	assert !result.output.contains('C compilation failed'), '${name}: C compilation failed: ${result.output}'
}

// run_good_project supports run good project handling for v3 tests.
fn run_good_project(compiler string, name string, files map[string]string, input string) string {
	good_bin := compile_good_project(compiler, name, files, input)
	return run_good_binary(name, good_bin)
}

fn compile_good_project(compiler string, name string, files map[string]string, input string) string {
	root := unique_temp_path('${name}_project')
	if os.exists(root) {
		os.rmdir_all(root) or { panic(err) }
	}
	os.mkdir_all(root) or { panic(err) }
	for rel, src in files {
		write_project_file(root, rel, src)
	}
	input_path := if input.len == 0 { root } else { os.join_path(root, input) }
	good_bin := unique_temp_path(name)
	compile_good_input(compiler, name, input_path, good_bin)
	return good_bin
}

struct TypeCheckerRuntimeCase {
	name     string
	source   string
	expected string
}

fn run_good_module_batch(compiler string, name string, cases []TypeCheckerRuntimeCase) {
	good_bin := compile_good_module_batch(compiler, name, cases)
	run_good_batch_cases(good_bin, cases)
}

fn compile_good_module_batch(compiler string, name string, cases []TypeCheckerRuntimeCase) string {
	mut files := map[string]string{}
	mut imports := []string{cap: cases.len}
	mut calls := []string{cap: cases.len}
	for i, case in cases {
		module_name := 'fixture_${i}'
		imports << 'import ${module_name}'
		calls << "\t\t'${case.name}' { ${module_name}.exercise() }"
		source := 'module ${module_name}\n\n' + case.source
		files['${module_name}/${case.name}.v'] = source.replace_once('\nfn main()', '\npub fn exercise()')
	}
	files['main.v'] = "module main\n\n${imports.join('\n')}\n\nfn main() {\n\tmatch arguments()[1] {\n${calls.join('\n')}\n\t\telse { panic('unknown fixture') }\n\t}\n}\n"
	return compile_good_project(compiler, name, files, '')
}

struct MainModuleFixtures {
mut:
	bin string
}

const main_module_fixtures = &MainModuleFixtures{}

// Build once, whichever main-module test runs first.
fn main_module_binary() string {
	mut fixtures := main_module_fixtures
	if fixtures.bin == '' {
		fixtures.bin = compile_main_module_fixtures()
	}
	return fixtures.bin
}

fn compile_main_module_fixtures() string {
	mut cases := main_module_qualification_cases()
	cases << main_module_storage_cases()
	cases << bare_thread_wait_case()
	cases << capitalized_fixed_array_field_case()
	mut files := main_module_support_files()
	mut calls := []string{cap: cases.len}
	for case in cases {
		files['${case.name}.v'] = case.source.replace_once('fn main() {', 'fn ${case.name}() {')
		calls << "\t\t'${case.name}' { ${case.name}() }"
	}
	files['main.v'] = "module main\n\nfn main() {\n\tmatch arguments()[1] {\n${calls.join('\n')}\n\t\telse { panic('unknown fixture') }\n\t}\n}\n"
	return compile_good_project(v_bin, 'main_module', files, '')
}

fn run_good_batch_cases(good_bin string, cases []TypeCheckerRuntimeCase) {
	for case in cases {
		out := run_good_binary(case.name, good_bin, case.name)
		assert out == case.expected, '${case.name}: expected `${case.expected}`, got `${out}`'
	}
}

fn main_module_qualification_cases() []TypeCheckerRuntimeCase {
	return [
		TypeCheckerRuntimeCase{'qualified_import_calls', 'module main

import moda

fn main() {
	println(int_str(moda.answer()))
	println(int_str(moda.after_chain()))
}
', '7\n7'},
		TypeCheckerRuntimeCase{'disabled_if_declarations', 'module main

import moda as m

__global hit int

@[if trace ?]
fn trace(x int) {}

fn side_effect() int {
	hit = 99
	return 1
}

@[if trace ?]
struct DisabledStruct {
	bad MissingDisabledType
}

struct EnabledStruct {
	value int
}

fn main() {
	trace(side_effect())
	println(int_str(hit))
	m.trace(side_effect())
	println(int_str(hit))
	println(int_str(m.run()))
	println(int_str(EnabledStruct{value: 7}.value))
}
', '0\n0\n0\n7'},
		TypeCheckerRuntimeCase{'good_aliased_sum_uses_full_suffix', 'module main\n\nimport other as _\nimport sub.tast\n\nfn main() {\n\tvalue := tast.make_beta()\n\tif value is tast.Beta {\n\t\tprintln(int_str(value.n))\n\t} else {\n\t\tprintln("wrong")\n\t}\n}\n', '9'},
		TypeCheckerRuntimeCase{'good_module_local_error_type', 'module main\n\nimport fixture\n\nfn main() {\n\terr := fixture.make_error()\n\tprintln(err.msg())\n}\n', 'local'},
		TypeCheckerRuntimeCase{'good_module_qualified_enum_if_expression', "module main\n\nimport mode\n\nfn selected() mode.Kind {\n\treturn if true {\n\t\tmode.Kind.hybrid\n\t} else {\n\t\tmode.Kind.portable\n\t}\n}\n\nfn main() {\n\tassert selected() == .hybrid\n\tprintln('ok')\n}\n", 'ok'},
		TypeCheckerRuntimeCase{'good_module_qualified_enum_alias_selector', "module main\n\nimport mode\n\nfn main() {\n\tvalue := mode.KindAlias.hybrid\n\tassert value == .hybrid\n\tprintln('ok')\n}\n", 'ok'},
		TypeCheckerRuntimeCase{'good_shadowed_const_fixed_storage', 'module main\n\nimport fixture\n\nconst xs = [10, 20, 30]\n\nfn all() []int {\n\treturn xs\n}\n\nfn main() {\n\tys := all()\n\tprintln(int_str(fixture.first() + ys.len + ys[2]))\n}\n', '34'},
	]
}

fn main_module_support_files() map[string]string {
	return {
		'moda/moda.v':     'module moda

pub fn answer() int {
	return 7
}

fn choose[T](x T) T {
	$if T is u8 {
		return x
	} $else $if T is int {
		return x
	} $else {}
	return x
}

pub fn after_chain() int {
	return 7
}

__global hit int

struct Tracer {}

@[if trace ?]
fn (t Tracer) trace(x int) {}

fn side_effect() int {
	hit = 99
	return 1
}

pub fn run() int {
	t := Tracer{}
	t.trace(side_effect())
	return hit
}

@[if trace ?]
pub fn trace(x int) {}
'
		'v.mod':           "Module { name: 'aliased_sum_full_suffix' }\n"
		'other/other.v':   'module other\n\npub struct Alpha {\npub:\n\tn int\n}\n\npub struct Beta {\npub:\n\tn int\n}\n\npub type Value = Beta | Alpha\n'
		'sub/tast/tast.v': 'module tast\n\npub struct Alpha {\npub:\n\tn int\n}\n\npub struct Beta {\npub:\n\tn int\n}\n\npub type Value = Alpha | Beta\n\npub fn make_beta() Value {\n\treturn Beta{\n\t\tn: 9\n\t}\n}\n'
		'fixture/fi.v':    "module fixture\n\npub struct Error {\n\tmessage string\n}\n\npub fn make_error() Error {\n\treturn Error{\n\t\tmessage: 'local'\n\t}\n}\n\npub fn (err Error) msg() string {\n\treturn err.message\n}\n" + '\npub const xs = [1, 2, 3]\n\npub fn first() int {\n\treturn xs[0]\n}\n'
		'mode/mode.v':     'module mode\n\npub enum Kind {\n\tportable\n\thybrid\n}\n\npub type KindAlias = Kind\n'
	}
}

fn test_main_module_qualification() {
	good_bin := main_module_binary()
	run_good_batch_cases(good_bin, main_module_qualification_cases())
	shadowed_c := os.read_file(good_bin + '.c') or { panic(err) }
	shadowed_compact := shadowed_c.replace('\t', '').replace(' ', '').replace('\n', '')
	assert shadowed_compact.contains('Arraymain__xs;'), shadowed_c
	assert shadowed_compact.contains('returnmain__xs;'), shadowed_c
	assert shadowed_compact.contains('fixture__xs[3]'), shadowed_c
	assert shadowed_compact.contains('returnfixture__xs[0];'), shadowed_c
}

fn main_module_storage_cases() []TypeCheckerRuntimeCase {
	return [
		TypeCheckerRuntimeCase{'c_extern_suffix_does_not_hide_v_fn', 'fn C.answer() int

fn answer() int {
	return 42
}

fn main() {
	println(answer())
}
', '42'},
		TypeCheckerRuntimeCase{'global_amp_initializers', 'struct Point {\n\tx int\n\ty int\n}\n\ninterface Reader {\n\tn int\n\tread() int\n}\n\nstruct Box {\n\tn int\n}\n\nfn (b Box) read() int {\n\treturn b.n + 1\n}\n\n__global (\n\tbase_point = Point{x: 1, y: 2}\n\tassoc_point = &Point{...base_point, y: 5}\n\treader_box = Box{n: 7}\n\treader_ref = &Reader(reader_box)\n)\n\nfn main() {\n\tprintln(int_str(assoc_point.y))\n\tprintln(int_str(reader_ref.n))\n\tprintln(int_str(reader_ref.read()))\n}\n', '5\n7\n8'},
		TypeCheckerRuntimeCase{'good_callback_guarded_recursive_alias', 'type Handlers = map[string]fn (Handlers)\n\nfn main() {\n\thandlers := Handlers{}\n\tprintln(int_str(handlers.len))\n}\n', '0'},
		TypeCheckerRuntimeCase{'good_indexed_const_returned_dynamic_array', 'const indexed_values = [1, 2, 3]\nfn first_value() int {\n\treturn indexed_values[0]\n}\nfn length_score() int {\n\treturn indexed_values.len\n}\nfn all_values() []int {\n\treturn indexed_values\n}\nfn main() {\n\tys := all_values()\n\tprintln(int_str(first_value() + length_score() + ys.len + ys[2]))\n}\n', '10'},
		TypeCheckerRuntimeCase{'good_aligned_pointer_alias_heap_copy_run', '@[aligned: 64]\nstruct Aligned {\n\tx int\n}\nfn make() &Aligned {\n\tmut x := Aligned{\n\t\tx: 5\n\t}\n\tp := &x\n\treturn p\n}\nfn main() {\n\tp := make()\n\tprintln(int_str(p.x))\n\tunsafe {\n\t\tfree(p)\n\t}\n}\n', '5'},
	]
}

fn test_main_module_storage_and_symbols() {
	good_bin := main_module_binary()
	run_good_batch_cases(good_bin, main_module_storage_cases())
	c_source := os.read_file(good_bin + '.c') or { panic(err) }
	mixed_const_compact := c_source.replace('\t', '').replace(' ', '').replace('\n', '')
	// v3 lowers V `int` to the target's pointer width (FlatGen.set_target picks
	// `i32` when target.pointer_bits is 32), so spell the expected C type from
	// the host width instead of hard-coding the 64-bit one.
	int_ct := $if x32 { 'i32' } $else { 'i64' }
	assert mixed_const_compact.contains('Arraymain__indexed_values;'), c_source
	assert mixed_const_compact.contains('main__indexed_values=new_array_from_c_array(3,3,sizeof(${int_ct}),(${int_ct}[3]){1,2,3});'), c_source

	assert mixed_const_compact.contains('return(*(${int_ct}*)array_get(main__indexed_values,0));'), c_source
	assert mixed_const_compact.contains('${int_ct}length_score(void){returnmain__indexed_values.len;}'), c_source
	assert mixed_const_compact.contains('Arrayall_values(void){returnmain__indexed_values;}'), c_source
	assert !mixed_const_compact.contains('returnnew_array_from_c_array(3,3,sizeof(${int_ct}),&main__indexed_values);'), c_source

	// Returning a pointer alias of an aligned local must use the aligned heap-copy helper, matching
	// the free path for `&Aligned` values.
	aligned_c := c_source.all_after('main__Aligned* make(void) {\n').all_before('\n}')
	assert aligned_c.contains('v_aligned_memdup('), aligned_c
	assert !c_source.contains('memdup(p, sizeof(Aligned))'), c_source
	assert !c_source.contains('memdup_noscan(p, sizeof(Aligned))'), c_source
	aligned_run := c_source.all_after('void good_aligned_pointer_alias_heap_copy_run(void) {\n').all_before('\n}')
	assert aligned_run.contains('v_aligned_free(p)'), aligned_run
}

fn test_parallel_checker_preserves_diagnostic_order() {
	out := unique_temp_path('parallel_checker_error_order')
	src_path := out + '.v'
	mut src := strings.new_builder(32_000)
	for i in 0 .. 270 {
		src.writeln('fn f_${i}() int {')
		src.writeln('\treturn missing_${i}')
		src.writeln('}')
	}
	src.writeln('fn main() {}')
	os.write_file(src_path, src.str()) or { panic(err) }
	old_vjobs := os.getenv_opt('VJOBS')
	os.setenv('VJOBS', '4', true)
	defer {
		if value := old_vjobs {
			os.setenv('VJOBS', value, true)
		} else {
			os.unsetenv('VJOBS')
		}
	}
	result := run_type_checker_compiler(v_bin, ['-nocache', src_path, '-b', 'c', '-o', '${out}'])
	assert result.exit_code != 0, result.output
	first := error_index(result.output, 'undefined ident: `missing_0`')
	second := error_index(result.output, 'undefined ident: `missing_1`')
	third := error_index(result.output, 'undefined ident: `missing_2`')
	assert first < second
	assert second < third
}

// test_type_checker_reports_core_semantic_errors validates this v3 regression case.
fn test_type_checker_reports_core_semantic_errors() {
	run_bad_module_batch(v_bin, [
		TypeCheckerRejection{'bad_assignment', "fn main() {\n\tmut x := 1\n\tx = 'bad'\n}\n", 'cannot assign to `x`: expected `int`, not `string`'},
		TypeCheckerRejection{'bad_return', "fn f() int {\n\treturn 'bad'\n}\nfn main() {}\n", 'cannot use `string` as type `int` in return argument'},
		TypeCheckerRejection{'bad_call_arg', "fn takes_int(x int) {}\nfn main() {\n\ttakes_int('bad')\n}\n", 'cannot use `string` as `int` in argument 1 to `bad_call_arg.takes_int`'},
		TypeCheckerRejection{'bad_field', 'struct Foo {\n\tx int\n}\nfn main() {\n\tf := Foo{}\n\t_ := f.y\n}\n', 'type `bad_field.Foo` has no field named `y`'},
		TypeCheckerRejection{'bad_index', 'fn main() {\n\tx := 1\n\t_ := x[0]\n}\n', 'type `int` does not support indexing'},
		TypeCheckerRejection{'bad_comma_index', 'fn main() {\n\txs := [1]\n\t_ := xs[0, 0]\n}\n', 'index expression accepts one index'},
		TypeCheckerRejection{'bad_condition', "fn main() {\n\tif 'bad' {}\n}\n", 'non-bool type `string` used as if condition'},
		TypeCheckerRejection{'bad_zero_arg_call', 'fn f() {}\nfn main() {\n\tf(1)\n}\n', 'expected 0 arguments, but got 1'},
		TypeCheckerRejection{'bad_int_condition', "fn main() {\n\tif 1 {\n\t\tprintln('bad')\n\t}\n}\n", 'non-bool type `int literal` used as if condition'},
		TypeCheckerRejection{'bad_missing_return', 'fn f(x bool) int {\n\tif x {\n\t\treturn 1\n\t}\n}\nfn main() {}\n', 'missing return at end of function `f`'},
		TypeCheckerRejection{'bad_interface_method_set', 'interface Speaker {\n\tspeak() string\n}\nstruct Person {}\nfn takes_speaker(s Speaker) {}\nfn main() {\n\ttakes_speaker(Person{})\n}\n', "`Person` doesn't implement method `speak` of interface `Speaker`"},
		TypeCheckerRejection{'bad_fn_value_call', "fn add(a int, b int) int {\n\treturn a + b\n}\nfn main() {\n\tf := add\n\t_ := f('bad', 4)\n}\n", 'cannot use `string` as `int` in argument 1 to `f`'},
		TypeCheckerRejection{'bad_struct_default', "struct Foo {\n\tx int = 'bad'\n}\nfn main() {}\n", 'cannot initialize field `x` with `string`; expected `int`'},
		TypeCheckerRejection{'bad_enum_value', "enum Color {\n\tred = 'bad'\n}\nfn main() {}\n", 'the default value for an enum has to be an integer'},
		TypeCheckerRejection{'bad_enum_shorthand', 'enum Color {\n\tred\n}\nfn paint(c Color) {}\nfn main() {\n\tpaint(.blue)\n}\n', 'unknown enum field `blue` for `bad_enum_shorthand.Color`'},
		TypeCheckerRejection{'bad_interface_field', 'interface Named {\n\tname string\n}\nstruct Person {}\nfn takes_named(n Named) {}\nfn main() {\n\ttakes_named(Person{})\n}\n', "`Person` doesn't implement field `name` of interface `Named`"},
		TypeCheckerRejection{'bad_interface_match_unrelated_sum_variant', 'interface Shape {\n\tarea() int\n}\nstruct Rect {\n\tw int\n}\nfn (r Rect) area() int {\n\treturn r.w\n}\nstruct Other {\n\tx int\n}\ntype Unrelated = Other\nfn describe(s Shape) int {\n\treturn match s {\n\t\tOther { 1 }\n\t\telse { s.area() }\n\t}\n}\nfn main() {}\n', "`Other` doesn't implement method `area` of interface `Shape`"},
		TypeCheckerRejection{'bad_interface_is_unrelated_sum_variant', 'interface Shape {\n\tarea() int\n}\nstruct Rect {\n\tw int\n}\nfn (r Rect) area() int {\n\treturn r.w\n}\nstruct Other {\n\tx int\n}\ntype Unrelated = Other\nfn check(s Shape) bool {\n\treturn s is Other\n}\nfn main() {}\n', "`Other` doesn't implement method `area` of interface `Shape`"},
		TypeCheckerRejection{'bad_interface_match_unresolved_pattern', 'interface Shape {\n\tarea() int\n}\nstruct Rect {\n\tw int\n}\nfn (r Rect) area() int {\n\treturn r.w\n}\nfn describe(s Shape) int {\n\treturn match s {\n\t\tMissingType { 1 }\n\t\telse { 0 }\n\t}\n}\nfn main() {}\n', 'unknown type `MissingType`'},
		TypeCheckerRejection{'bad_interface_is_unresolved_pattern', 'interface Shape {\n\tarea() int\n}\nstruct Rect {\n\tw int\n}\nfn (r Rect) area() int {\n\treturn r.w\n}\nfn check(s Shape) bool {\n\treturn s is MissingType\n}\nfn main() {}\n', 'unknown type `MissingType`'},
		TypeCheckerRejection{'bad_sum_missing_shared_field', 'struct A {\n\tid int\n}\nstruct B {\n\tname string\n}\ntype Node = A | B\nfn main() {\n\tn := Node(A{\n\t\tid: 1\n\t})\n\t_ := n.id\n}\n', 'field `id` does not exist or have the same type in these sumtype `bad_sum_missing_shared_field.Node` variants'},
		TypeCheckerRejection{'bad_sum_and_smartcast_rhs', 'struct Cat {\n\tage int\n}\nstruct Dog {\n\ttricks int\n}\ntype Animal = Cat | Dog\nfn main() {\n\ta := Animal(Cat{\n\t\tage: 2\n\t})\n\tif a is Cat && a.tricks == 2 {}\n}\n', 'type `bad_sum_and_smartcast_rhs.Cat` has no field named `tricks`'},
		TypeCheckerRejection{'bad_sum_is_variant', 'struct Cat {\n\tage int\n}\nstruct Dog {\n\ttricks int\n}\nstruct Bird {\n\twings int\n}\ntype Animal = Cat | Dog\nfn main() {\n\ta := Animal(Cat{\n\t\tage: 2\n\t})\n\tif a is Bird {}\n}\n', '`bad_sum_is_variant.Animal` has no variant `bad_sum_is_variant.Bird`'},
		TypeCheckerRejection{'bad_stale_bool_smartcast_after_mutation', 'struct Cat {\n\tage int\n}\nstruct Dog {}\ntype Animal = Cat | Dog\nfn main() {\n\tmut animal := Animal(Cat{\n\t\tage: 2\n\t})\n\tis_cat := animal is Cat\n\tanimal = Animal(Dog{})\n\tif is_cat {\n\t\tprintln(animal.age)\n\t}\n}\n', 'field `age` does not exist or have the same type in these sumtype `bad_stale_bool_smartcast_after_mutation.Animal` variants'},
		TypeCheckerRejection{'bad_sum_match_variant', 'struct Cat {\n\tage int\n}\nstruct Dog {\n\ttricks int\n}\nstruct Bird {\n\twings int\n}\ntype Animal = Cat | Dog\nfn main() {\n\ta := Animal(Cat{\n\t\tage: 2\n\t})\n\tmatch a {\n\t\tBird {}\n\t\telse {}\n\t}\n}\n', '`bad_sum_match_variant.Animal` has no variant `Bird`'},
		TypeCheckerRejection{'bad_unknown_decl_type', 'fn f(x Missing) {}\nfn main() {}\n', 'unknown type `Missing`'},
		TypeCheckerRejection{'bad_unknown_generic_application_base', 'fn f(x Missing[int]) {}\nfn main() {}\n', 'unknown type `Missing`'},
		TypeCheckerRejection{'bad_unknown_generic_application_arg', 'struct Box[T] {\n\tvalue T\n}\nfn f(x Box[Missing]) {}\nfn main() {}\n', 'unknown type `Missing`'},
		TypeCheckerRejection{'bad_single_letter_struct_arg', 'struct A {}\nfn takes_a(a A) {}\nfn main() {\n\ttakes_a(1)\n}\n', 'cannot use `int literal` as `bad_single_letter_struct_arg.A` in argument 1 to `bad_single_letter_struct_arg.takes_a`'},
		TypeCheckerRejection{'bad_unknown_single_letter_type', 'fn f(x Z) {}\nfn main() {}\n', 'unknown type `Z`'},
		TypeCheckerRejection{'bad_repeated_unknown_single_letter_type', 'fn f(x Z) Z {\n\treturn x\n}\nfn main() {}\n', 'unknown type `Z`'},
		TypeCheckerRejection{'bad_undeclared_generic_fn_param', 'fn f[T](x T, y Z) {}\nfn main() {}\n', 'generic type name `Z` is not mentioned in fn `f[T]`'},
		TypeCheckerRejection{'bad_undeclared_generic_struct_field', 'struct Box[T] {\n\tother U\n}\nfn main() {}\n', 'generic type name `U` is not mentioned in struct `Box[T]`'},
		TypeCheckerRejection{'required_options_param', "struct Options {\n\tlimit int\n}\n\nfn connect(url string, opts Options) int {\n\treturn opts.limit\n}\n\nfn main() {\n\t_ := connect('db')\n}\n", 'expected 2 arguments, but got 1'},
		// A field whose type does not match the concrete instantiation is rejected by the
		// checker (rather than adopting the type and emitting broken C).
		TypeCheckerRejection{'bad_bare_generic_literal_field_mismatch', "struct Box[T] {\n\tv T\n}\nfn make() Box[int] {\n\treturn Box{\n\t\tv: 'str'\n\t}\n}\nfn main() {\n\t_ := make()\n}\n", 'cannot use `bad_bare_generic_literal_field_mismatch.Box[string]` as type `bad_bare_generic_literal_field_mismatch.Box[int]` in return argument'},
		// A bare generic struct literal with POSITIONAL fields (`Box{'str'}`) must validate
		// each value against the struct field order before adopting the expected concrete
		// instance; a wrong positional type is a definite mismatch, not a silent adoption
		// that codegen would init an `int` field from a string.
		TypeCheckerRejection{'bad_positional_generic_literal_field_mismatch', "struct Box[T] {\n\tv T\n}\nfn make() Box[int] {\n\treturn Box{'str'}\n}\nfn main() {\n\t_ := make()\n}\n", 'cannot use `bad_positional_generic_literal_field_mismatch.Box[string]` as type `bad_positional_generic_literal_field_mismatch.Box[int]` in return argument'},
		// A `&Box{...}` value must not be accepted where a `Box[int]` value is expected
		// (pointer shape must match in the generic-base relaxation).
		TypeCheckerRejection{'bad_generic_pointer_shape_arg', 'struct Box[T] {\n\tv T\n}\nfn take(b Box[int]) int {\n\treturn b.v\n}\nfn main() {\n\t_ := take(&Box{\n\t\tv: 1\n\t})\n}\n', 'cannot use `&bad_generic_pointer_shape_arg.Box[int]` as `bad_generic_pointer_shape_arg.Box[int]` in argument 1 to `bad_generic_pointer_shape_arg.take`'},
		// A bare *value* generic literal must not adopt a *pointer* expectation: `&Box[int]`
		// expected from a plain `Box{...}` is a definite mismatch (cgen would emit a `Box_int`
		// value where a `Box_int*` is required), so it is rejected rather than silently typed
		// as `&Box[int]`.
		TypeCheckerRejection{'bad_value_literal_pointer_expectation', 'struct Box[T] {\n\tv T\n}\nfn make() &Box[int] {\n\treturn Box{\n\t\tv: 1\n\t}\n}\nfn main() {\n\t_ := make()\n}\n', 'fn `make` expects you to return a reference type `&bad_value_literal_pointer_expectation.Box[int]`, but you are returning `bad_value_literal_pointer_expectation.Box[int]` instead'},
		TypeCheckerRejection{'nested_local_redefinition', 'fn main() {\n\ta := 10\n\t{\n\t\ta := 20\n\t}\n}\n', 'redefinition of `a`'},
		TypeCheckerRejection{'bad_container_recursive_alias', 'type A = []A\n\nfn main() {}\n', 'recursive declarations of aliases are not allowed - the alias `A` is used in the array'},
		TypeCheckerRejection{'bad_cyclic_recursive_aliases', 'type A = B\ntype B = A\n\nfn main() {}\n', 'alias `A` forms a cycle through `B`'},
		// Regression tests for the post-PR review fixes: fixed-array literals must match
		// the expected fixed length, and genuine fixed-array if-branches of different
		// lengths must mismatch — while bare array literals stay length-agnostic.
		// A literal passed where a fixed array is expected must have the exact length.
		TypeCheckerRejection{'bad_fixed_array_arg_len', 'fn take4(a [4]int) int {\n\treturn a[0]\n}\nfn main() {\n\t_ := take4([1, 2])\n}\n', 'cannot use `[]int` as `[4]int` in argument 1 to `bad_fixed_array_arg_len.take4`'},
		// Genuine fixed arrays of different lengths in if-branches must mismatch.
		TypeCheckerRejection{'bad_if_branch_fixed_array_len', 'fn main() {\n\ta := [2]int{}\n\tb := [3]int{}\n\tc := true\n\t_ := if c { a } else { b }\n}\n', 'mismatched types `[2]int` and `[3]int`'},
		TypeCheckerRejection{'bad_voidptr_variadic_int_spread', 'fn sink(args ...voidptr) int {\n\treturn args.len\n}\n\nfn main() {\n\txs := [1, 2]\n\tprintln(int_str(sink(...xs)))\n}\n', 'cannot use `...int` as `...voidptr` in argument 1 to `bad_voidptr_variadic_int_spread.sink`'},
		TypeCheckerRejection{'bad_voidptr_variadic_void_arg', 'fn side() {}\n\nfn sink(args ...voidptr) int {\n\treturn args.len\n}\n\nfn main() {\n\tprintln(int_str(sink(side())))\n}\n', 'cannot use `void`'},
		TypeCheckerRejection{'bad_voidptr_variadic_none_arg', 'fn sink(args ...voidptr) int {\n\treturn args.len\n}\n\nfn main() {\n\tprintln(int_str(sink(none)))\n}\n', 'cannot use `?void`'},
		TypeCheckerRejection{'bad_voidptr_variadic_multi_return_arg', 'fn pair() (int, int) {\n\treturn 1, 2\n}\n\nfn sink(args ...voidptr) int {\n\treturn args.len\n}\n\nfn main() {\n\tprintln(int_str(sink(pair())))\n}\n', 'cannot use `(int, int)`'},
		TypeCheckerRejection{'bad_voidptr_variadic_enum_shorthand_arg', 'enum Color {\n\tred\n}\n\nfn sink(args ...voidptr) int {\n\treturn args.len\n}\n\nfn main() {\n\tprintln(int_str(sink(.red)))\n}\n', 'cannot use `int`'},
		// The fixed-array literal length guard evaluates a shift length: `[1, 2]` (two
		// elements) does not match an expected `[1 << 2]int` (four), so it is rejected.
		TypeCheckerRejection{'bad_shift_fixed_array_literal_len', 'fn take(a [1 << 2]int) int {\n\treturn a[0]\n}\nfn main() {\n\t_ := take([1, 2]!)\n}\n', 'cannot use `[2]int` as `[1 << 2]int` in argument 1 to `bad_shift_fixed_array_literal_len.take`'},
		// V's unsigned right shift `>>>` is a valid constant-length operator. It must fold in
		// the const evaluator (so the array dimension is emitted as a numeric literal, since
		// `>>>` has no C form) and in the literal-length guard. `8 >>> 1` = 4, `16 >>> 2` = 4,
		// `(1 << 5) >>> 2` = 8.
		// The fixed-array literal-length guard evaluates `>>>` too: `[1, 2]` (two elements)
		// does not match an expected `[8 >>> 1]int` (four), so it is rejected.
		TypeCheckerRejection{'bad_unsigned_shift_fixed_array_literal_len', 'fn take(a [8 >>> 1]int) int {\n\treturn a[0]\n}\nfn main() {\n\t_ := take([1, 2]!)\n}\n', 'cannot use `[2]int` as `[8 >>> 1]int` in argument 1 to `bad_unsigned_shift_fixed_array_literal_len.take`'},
		// Non-decimal integer literals (hex `0x`, octal `0o`, binary `0b`) fold in const
		// fixed-array lengths: `0xF & 6` = 6, `0b1100 >> 1` = 6, `0o17 & 8` = 8.
		// The length guard evaluates non-decimal too: `[1, 2]` does not match `[0xF & 6]int`.
		TypeCheckerRejection{'bad_non_decimal_fixed_array_literal_len', 'fn take(a [0xF & 6]int) int {\n\treturn a[0]\n}\nfn main() {\n\t_ := take([1, 2]!)\n}\n', 'cannot use `[2]int` as `[0xF & 6]int` in argument 1 to `bad_non_decimal_fixed_array_literal_len.take`'},
		// The fixed-array literal-length guard uses the same folded length: a `[1 << 2 + 1]int`
		// parameter (length 5) rejects a 4-element literal.
		TypeCheckerRejection{'bad_shift_add_precedence_literal_len', 'fn take(a [1 << 2 + 1]int) int {\n\treturn a[0]\n}\nfn main() {\n\t_ := take([1, 2, 3, 4]!)\n}\n', 'cannot use `[4]int` as `[1 << 2 + 1]int` in argument 1 to `bad_shift_add_precedence_literal_len.take`'},
		TypeCheckerRejection{'bad_if_branch_primitive_mismatch', "fn main() {\n\tc := true\n\t_ := if c { 1 } else { 'bad' }\n}\n", 'mismatched types `int literal` and `string`'},
		TypeCheckerRejection{'bad_if_branch_value_pointer_mismatch', 'struct Foo {}\n\nfn main() {\n\tc := true\n\t_ := if c { Foo{} } else { &Foo{} }\n}\n', 'mismatched types `bad_if_branch_value_pointer_mismatch.Foo` and `&bad_if_branch_value_pointer_mismatch.Foo`'},
		// A write to the loop-narrowed value inside the body drops the narrowing for the
		// rest of that iteration; the lexical loop fallback must not reconstruct it.
		TypeCheckerRejection{'bad_for_loop_smartcast_after_write', 'struct Foo {\n\tfoo int\n}\n\nstruct Bar {\n\tbar int\n}\n\ntype FB = Foo | Bar\n\nfn main() {\n\tmut x := FB(Foo{})\n\tfor x is Foo {\n\t\tx = Bar{}\n\t\tprintln(x.foo)\n\t}\n}\n', 'field `foo` does not exist or have the same type in these sumtype `bad_for_loop_smartcast_after_write.FB` variants:'},
		// A recorded `p.value is Foo` reads the sum through an immutable pointer; the pointee
		// can be reassigned through another alias before the guard, so the smartcast must not
		// be reused for `p.value` in the then-branch.
		TypeCheckerRejection{'bad_bool_condition_alias_pointer_pointee', 'struct Foo {\n\tfoo int\n}\n\nstruct Bar {\n\tbar int\n}\n\ntype FB = Foo | Bar\n\nstruct Holder {\nmut:\n\tvalue FB\n}\n\nfn main() {\n\tmut holder := Holder{\n\t\tvalue: Foo{}\n\t}\n\tp := &holder\n\twas_foo := p.value is Foo\n\tholder.value = Bar{}\n\tif was_foo {\n\t\tprintln(p.value.foo)\n\t}\n}\n', 'field `foo` does not exist or have the same type in these sumtype `bad_bool_condition_alias_pointer_pointee.FB` variants:'},
		TypeCheckerRejection{'bad_multi_return_match_overlong_tuple_tail_decl_assign', 'fn main() {\n\tflag := true\n\ta, b := match flag {\n\t\ttrue { 1, 2, 3 }\n\t\tfalse { 4, 5 }\n\t}\n\tprintln(int_str(a + b))\n}\n', 'match expression branches cannot produce multiple assignment values'},
		TypeCheckerRejection{'bad_multi_return_match_call_non_exhaustive_decl_assign', 'fn pair(n int) (int, int) {\n\treturn n, n + 1\n}\nfn main() {\n\tflag := true\n\ta, b := match flag {\n\t\ttrue {\n\t\t\tpair(1)\n\t\t}\n\t}\n\tprintln(int_str(a + b))\n}\n', 'match expression must be exhaustive'},
		TypeCheckerRejection{'bad_multi_return_match_call_non_exhaustive_assign', 'fn pair(n int) (int, int) {\n\treturn n, n + 1\n}\nfn main() {\n\tflag := true\n\tmut a := 0\n\tmut b := 0\n\ta, b = match flag {\n\t\ttrue {\n\t\t\tpair(1)\n\t\t}\n\t}\n\tprintln(int_str(a + b))\n}\n', 'match expression must be exhaustive'},
		TypeCheckerRejection{'bad_multi_return_match_preceding_expr_decl_assign', "fn log() int {\n\tprintln('log')\n\treturn 9\n}\nfn main() {\n\tflag := true\n\ta, b := match flag {\n\t\ttrue {\n\t\t\tlog()\n\t\t\t1\n\t\t}\n\t\tfalse { 2, 3 }\n\t}\n\tprintln(int_str(a + b))\n}\n", 'match expression branches cannot produce multiple assignment values'},
		TypeCheckerRejection{'bad_multi_return_match_preceding_expr_assign', "fn log() int {\n\tprintln('log')\n\treturn 9\n}\nfn main() {\n\tflag := true\n\tmut a := 0\n\tmut b := 0\n\ta, b = match flag {\n\t\ttrue {\n\t\t\tlog()\n\t\t\t1\n\t\t}\n\t\tfalse { 2, 3 }\n\t}\n\tprintln(int_str(a + b))\n}\n", 'match expression branches cannot produce multiple assignment values'},
		TypeCheckerRejection{'bad_bool_pointer_match_not_exhaustive', 'fn f(b &bool) int {\n\tmatch b {\n\t\ttrue, false {\n\t\t\treturn 1\n\t\t}\n\t}\n}\n\nfn main() {\n\tmut b := true\n\tprintln(int_str(f(&b)))\n}\n', 'missing return'},
		// A `[flag]` enum match that lists only single-field branches is NOT exhaustive
		// (combined/zero values fall through), so a non-void fn needs `else`/missing-return.
		TypeCheckerRejection{'bad_flag_enum_match_not_exhaustive', '@[flag]\nenum Perm {\n\tread\n\twrite\n}\nfn f(p Perm) int {\n\tmatch p {\n\t\t.read { return 1 }\n\t\t.write { return 2 }\n\t}\n}\nfn main() {\n\tprintln(int_str(f(Perm.read)))\n}\n', 'missing return'},
		TypeCheckerRejection{'bad_multi_return_if_tail_return', 'fn pair(flag bool) (int, int) {\n\treturn if flag {\n\t\t1\n\t\t2\n\t} else {\n\t\t3\n\t\t4\n\t}\n}\nfn main() {\n\ta, b := pair(true)\n\tprintln(int_str(a + b))\n}\n', 'if expression branches cannot produce multiple return values'},
		TypeCheckerRejection{'bad_option_if_error_branch', "fn f(ok bool) ?int {\n\treturn if ok { error('bad') } else { 1 }\n}\nfn main() {}\n", 'cannot use `!int` as type `?int` in return argument'},
		TypeCheckerRejection{'bad_option_const_if_error_branch', "fn f() ?int {\n\treturn if true { error('bad') } else { 1 }\n}\nfn main() {}\n", 'cannot use `!int` as type `?int` in return argument'},
		TypeCheckerRejection{'bad_option_return_error', "fn f() ?int {\n\treturn error('bad')\n}\nfn main() {}\n", 'Option and Result types have been split'},
		// Because a bare `[]thread`.wait() is `void` (not the receiver `[]thread`), its
		// result cannot be bound to a variable — guards against the old fallback that typed
		// the call as the receiver array.
		TypeCheckerRejection{'bad_bare_thread_void_wait_assign', "fn work() {\n\tprintln('w')\n}\nfn main() {\n\tmut threads := []thread{}\n\tthreads << spawn work()\n\tx := threads.wait()\n\tprintln(x)\n}\n", 'assignment mismatch: 1 variable but `wait()` returns 0 values'},
		TypeCheckerRejection{'bad_multi_return_if_void_tail_decl_assign', 'fn side() {}\nfn main() {\n\tflag := true\n\ta, b := if flag {\n\t\tside()\n\t\t1\n\t} else {\n\t\tside()\n\t\t2\n\t}\n\tprintln(int_str(b))\n}\n', 'multi-return assignment mismatch'},
		TypeCheckerRejection{'bad_void_defer_result', 'fn f() {\n\tdefer {\n\t\t_ := $res()\n\t}\n}\nfn main() {\n\tf()\n}\n', '`res` can only be used in functions that returns something'},
		TypeCheckerRejection{'bad_result_defer_result', 'fn f() !int {\n\tdefer {\n\t\t_ := $res()\n\t}\n\treturn 1\n}\nfn main() {\n\t_ := f() or { 0 }\n}\n', '`res` cannot be used in functions that returns a Result'},
		TypeCheckerRejection{'bad_unindexed_multi_return_defer_result', 'fn f() (int, int) {\n\tdefer {\n\t\t_ := $res()\n\t}\n\treturn 1, 2\n}\nfn main() {\n\t_, _ := f()\n}\n', '`res` requires an index of the returned value'},
		TypeCheckerRejection{'bad_out_of_range_multi_return_defer_result', 'fn f() (int, int) {\n\tdefer {\n\t\t_ := $res(2)\n\t}\n\treturn 1, 2\n}\nfn main() {\n\t_, _ := f()\n}\n', 'index 2 out of range of 2 return types'},
		TypeCheckerRejection{'bad_indexed_scalar_defer_result', 'fn f() int {\n\tdefer {\n\t\t_ := $res(0)\n\t}\n\treturn 1\n}\nfn main() {\n\t_ := f()\n}\n', '`res` index can only be used with multi-return functions'},
		TypeCheckerRejection{'bad_nongeneric_unknown_is_pattern', 'fn check(err IError) bool {
	return err is T
}

fn main() {}
', 'not compatible with `IError`'},
		TypeCheckerRejection{'bad_nongeneric_unknown_receiver_call', 'fn main() {
	missing.method()
}
', 'undefined ident: `missing`'},
		TypeCheckerRejection{'bad_nongeneric_placeholder_call', 'fn main() {
	missing[T]()
}
', 'unknown function: missing[T]'},
		// Two *different concrete* instantiations are incompatible: `Box[string]` must
		// not satisfy an expected `Box[int]` (value or pointer form).
		TypeCheckerRejection{'bad_generic_concrete_value_arg', "struct Box[T] {\n\tval T\n}\nfn use_int(b Box[int]) int {\n\treturn b.val\n}\nfn main() {\n\tbs := Box[string]{\n\t\tval: 'hi'\n\t}\n\t_ := use_int(bs)\n}\n", 'cannot use `bad_generic_concrete_value_arg.Box[string]` as `bad_generic_concrete_value_arg.Box[int]` in argument 1 to `bad_generic_concrete_value_arg.use_int`'},
		TypeCheckerRejection{'bad_generic_concrete_ptr_arg', "struct Box[T] {\n\tval T\n}\nfn use_int(b &Box[int]) int {\n\treturn b.val\n}\nfn main() {\n\tbs := &Box[string]{\n\t\tval: 'hi'\n\t}\n\t_ := use_int(bs)\n}\n", 'cannot use `&bad_generic_concrete_ptr_arg.Box[string]` as `&bad_generic_concrete_ptr_arg.Box[int]` in argument 1 to `bad_generic_concrete_ptr_arg.use_int`'},
		TypeCheckerRejection{'bad_non_variadic_array_struct_field_args', 'struct Point {\n\tx int\n\ty int\n}\n\nfn total(points []Point) int {\n\treturn points.len\n}\n\nfn main() {\n\t_ := total(x: 1, y: 2)\n}\n', 'cannot use `key: value` arguments as `[]bad_non_variadic_array_struct_field_args.Point`'},
		TypeCheckerRejection{'bad_nested_pointer_struct_field_args', 'struct Box[T] {\n\tmut:\n\t\tv T\n}\n\nfn read_box[T](b &&Box[T]) T {\n\treturn b.v\n}\n\nfn main() {\n\t_ := read_box(v: 7)\n}\n', 'cannot use `key: value` arguments as `&&bad_nested_pointer_struct_field_args.Box[int]` in call to `read_box`'},
		TypeCheckerRejection{'bad_nested_pointer_struct_alias_field_args', 'struct Box[T] {\n\tmut:\n\t\tv T\n}\n\ntype BoxRef = &&Box[int]\n\nfn read_box_alias(b BoxRef) {}\n\nfn main() {\n\tread_box_alias(v: 7)\n}\n', 'cannot use `key: value` arguments as `bad_nested_pointer_struct_alias_field_args.BoxRef` in call to `read_box_alias`'},
		TypeCheckerRejection{'bad_plain_collapsed_struct_field_type', 'struct Config {
	cap int
}

fn make(config Config) int {
	return config.cap
}

fn main() {
	_ := make(cap: "bad")
}
', 'cannot assign to field `cap`: expected `int`, not `string`'},
		TypeCheckerRejection{'bad_collapsed_params_field_ignores_earlier_struct', 'struct Context {
	retries string
}

@[params]
struct Options {
	retries int
}

fn compile(context Context, options Options) {
	_ = context
	_ = options
}

fn main() {
	compile(Context{}, retries: "bad")
}
', 'cannot assign to field `retries`: expected `int`, not `string`'},
		TypeCheckerRejection{'bad_collapsed_unknown_field_ignores_earlier_struct', 'struct Context {
	retries string
}

struct Target {
	count int
}

fn compile(context Context, target Target) {
	_ = context
	_ = target
}

fn main() {
	compile(Context{}, retries: 3)
}
', 'unknown field `retries` in struct literal of type `Target`'},
		TypeCheckerRejection{'bad_method_collapsed_field_ignores_receiver', 'struct Builder {
	cap string
}

struct Config {
	cap int
}

fn (builder Builder) make(config Config) int {
	_ = builder
	return config.cap
}

fn main() {
	_ := Builder{}.make(cap: "bad")
}
', 'cannot assign to field `cap`: expected `int`, not `string`'},
		TypeCheckerRejection{'bad_variadic_collapsed_struct_field_type', 'struct Point {
	x int
}

fn total(points ...Point) int {
	return points.len
}

fn main() {
	_ := total(x: "bad")
}
', 'cannot assign to field `x`: expected `int`, not `string`'},
		TypeCheckerRejection{'bad_later_variadic_collapsed_struct_field_type', 'struct Point {
	x int
}

fn total(points ...Point) int {
	return points.len
}

fn main() {
	_ := total(Point{x: 1}, x: "bad")
}
', 'cannot assign to field `x`: expected `int`, not `string`'},
		TypeCheckerRejection{'bad_collapsed_fn_field_uses_target_diagnostic', 'struct Context {
	callback fn (string)
}

@[params]
struct Options {
	callback fn (int)
}

fn run(context Context, options Options) {
	_ = context
	_ = options
}

fn string_callback(value string) {
	_ = value
}

fn main() {
	run(Context{}, callback: string_callback)
}
', 'cannot assign to field `callback`: expected `fn (int)`, not `fn (string)`'},
		TypeCheckerRejection{'bad_alias_collapsed_struct_field_type', 'struct Config {
	count int
}

type ConfigAlias = Config

fn use(config ConfigAlias) {
	_ = config
}

fn main() {
	use(count: "bad")
}
', 'cannot assign to field `count`: expected `int`, not `string`'},
		TypeCheckerRejection{'bad_pointer_params_collapsed_field_type', '@[params]
struct Config {
	count int
}

fn use(config &Config) {
	_ = config
}

fn main() {
	use(count: "bad")
}
', 'cannot assign to field `count`: expected `int`, not `string`'},
		TypeCheckerRejection{'bad_pointer_alias_collapsed_field_type', 'struct Earlier {
	count int
}

struct Config {
	count int
}

type ConfigRef = &Config

fn use(earlier Earlier, config ConfigRef) {
	_ = earlier
	_ = config
}

fn main() {
	use(Earlier{}, count: "bad")
}
', 'cannot assign to field `count`: expected `int`, not `string`'},
		TypeCheckerRejection{'bad_generic_collapsed_field_type', 'struct Config[T] {
	value T
}

fn use[T](config Config[T]) {
	_ = config
}

fn main() {
	use[int](value: "bad")
}
', 'cannot assign to field `value`: expected `int`, not `string`'},
		TypeCheckerRejection{'bad_fn_value_collapsed_field_type', 'struct Config {
	count int
}

fn use(config Config) {
	_ = config
}

fn call(callback fn (Config)) {
	callback(count: "bad")
}

fn main() {
	call(use)
}
', 'cannot assign to field `count`: expected `int`, not `string`'},
		TypeCheckerRejection{'bad_collapsed_interface_target', 'interface Runnable {
	run()
}

fn use(value Runnable) {
	_ = value
}

fn main() {
	use(count: 1)
}
', 'cannot instantiate interface `Runnable`'},
		TypeCheckerRejection{'bad_nonempty_interface_as_array_pattern', 'interface Speaker {\n\tspeak()\n}\nfn check(x Speaker) []int {\n\treturn x as []int\n}\nfn main() {}\n', '`[]int` is not compatible with interface `bad_nonempty_interface_as_array_pattern.Speaker`'},
	])
	run_good_module_batch(v_bin, 'interface_variadics_and_core_semantics', [
		TypeCheckerRuntimeCase{'v_array_and_interface_mut_compatibility', 'interface Writer {
	write(mut dst []u8)
}

struct ByteWriter {}

fn (w ByteWriter) write(mut dst []u8) {
	dst[0] = 7
}

interface Sized {
	size() int
}

struct Item {}

fn (i Item) size() int {
	return 3
}

fn item_size(item Item) int {
	return item.size()
}

fn interface_size(item Sized) int {
	return item.size()
}

fn sum(values []int) int {
	return values[0]
}

fn modify(mut values []int) {
	assert sum(values) == 1
	values[0] = 9
}

fn first(values &[]int) int {
	return values[0]
}

fn main() {
	mut bytes := [u8(0)]
	writer := Writer(ByteWriter{})
	writer.write(mut bytes)
	mut values := [1, 2]
	modify(mut values[..1])
	assert values == [9, 2]
	assert []int{} == []
	unsafe {
		ptr := &values
		assert ptr == [9, 2]
	}
	item := Item{}
	println(int(bytes[0]))
	println(first(&values))
	println(item_size(item))
	println(interface_size(&item))
}
', '7\n9\n3\n3'},
		TypeCheckerRuntimeCase{'embedded_interface_mut_parameter', 'interface Reader {
mut:
	read(mut buf []u8) int
}

interface ReaderWriter {
	Reader
}

struct Device {}

fn (_ Device) read(mut buf []u8) int {
	buf[0] = 7
	return 1
}

fn fill(mut stream ReaderWriter) int {
	mut buf := [u8(0)]
	stream.read(mut buf)
	return int(buf[0])
}

fn main() {
	mut stream := ReaderWriter(Device{})
	println(fill(mut stream))
}
', '7'},
		TypeCheckerRuntimeCase{'empty_interface_as_array_pattern', 'interface Any {}\nfn values(x Any) []int {\n\treturn x as []int\n}\nfn main() {\n\txs := values(Any([1, 2]))\n\tprintln(xs[0] + xs[1])\n}\n', '3'},
		TypeCheckerRuntimeCase{'empty_interface_as_map_pattern', "interface Any {}\nfn values(x Any) map[string]int {\n\treturn x as map[string]int\n}\nfn main() {\n\tm := values(Any({'answer': 42}))\n\tprintln(m['answer'])\n}\n", '42'},
		TypeCheckerRuntimeCase{'good_variadic_struct_field_args', 'struct Point {\n\tx int\n\ty int\n}\n\nfn total(points ...Point) int {\n\treturn points[0].x + points[0].y\n}\n\nfn main() {\n\tprintln(int_str(total(x: 3, y: 4)))\n}\n', '7'},
		TypeCheckerRuntimeCase{'good_gated_scalar_and_fixed_array_indexes', 'struct Box {\n\titems [10]int\n}\n\nfn main() {\n\ta := [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]\n\tprintln(int_str(a#[-1]))\n\tprintln(int_str(a#[-11] or { 42 }))\n\tprintln(a#[-2..].str())\n\tprintln("0123456789"#[-1].ascii_str())\n\tfixed := [10]int{init: index}\n\tprintln(int_str(fixed#[-1]))\n\tprintln(fixed#[-2..].str())\n\tbox := Box{\n\t\titems: fixed\n\t}\n\tprintln(int_str(box.items#[-1]))\n}\n', '9\n42\n[8, 9]\n9\n9\n[8, 9]\n9'},
		TypeCheckerRuntimeCase{'good_voidptr_variadic_voidptr_spread', 'fn sink(args ...voidptr) int {\n\treturn args.len\n}\n\nfn main() {\n\tx := 7\n\txs := [voidptr(&x)]\n\tprintln(int_str(sink(...xs)))\n\tprintln(int_str(sink(1)))\n}\n', '1\n1'},
		// `char` values passed through `...voidptr` use the same int-width storage as other small
		// integer varargs, so callees that read `%c`/small-integer slots do not read past the value.
		TypeCheckerRuntimeCase{'good_voidptr_variadic_char_promotes_to_int', 'fn sink(args ...voidptr) int {\n\treturn unsafe { *(&int(args[0])) }\n}\nfn main() {\n\tch := char(66)\n\tprintln(int_str(sink(ch)))\n}\n', '66'},
		TypeCheckerRuntimeCase{'good_empty_interface_container_patterns', "interface Any {}\nfn main() {\n\tarr := Any([1, 2])\n\tprintln(arr is []int)\n\tprintln(arr is []string)\n\tm := Any({\n\t\t'a': 1\n\t})\n\tprintln(m is map[string]int)\n\tprintln(m is map[string]string)\n\tprintln(match arr {\n\t\t[]int { 1 }\n\t\telse { 0 }\n\t})\n}\n", 'true\nfalse\ntrue\nfalse\n1'},
		TypeCheckerRuntimeCase{'alias_receiver_implements_interface', "type Text = string\n\nfn (t Text) display() string {\n\treturn t\n}\n\ninterface Displayable {\n\tdisplay() string\n}\n\nfn print_displayable(ds ...Displayable) {\n\tfor d in ds {\n\t\tprintln(d.display())\n\t}\n}\n\nfn main() {\n\tprint_displayable(Text('test'), Text('hehe'))\n}\n", 'test\nhehe'},
		TypeCheckerRuntimeCase{'alias_method', 'type UserId = int\n\nfn (id UserId) str() string {\n\treturn int_str(int(id))\n}\n\nfn main() {\n\tid := UserId(1)\n\tprintln(id.str())\n}\n', '1'},
		TypeCheckerRuntimeCase{'local_err_binding', 'fn main() {\n\terr := 2\n\tprintln(int_str(err + 1))\n}\n', '3'},
		TypeCheckerRuntimeCase{'local_args_contains', "fn main() {\n\targs := [1, 2]\n\tif args.contains(2) {\n\t\tprintln('ok')\n\t}\n}\n", 'ok'},
		TypeCheckerRuntimeCase{'custom_codec_methods', 'struct Codec {}\n\nfn (c Codec) decode() int {\n\treturn 7\n}\n\nfn (c Codec) encode() int {\n\treturn 8\n}\n\nfn (c Codec) use(x int) int {\n\treturn x + 1\n}\n\nfn (c Codec) run_at(x int) int {\n\treturn x + 2\n}\n\nfn main() {\n\tc := Codec{}\n\tprintln(int_str(c.decode()))\n\tprintln(int_str(c.encode()))\n\tprintln(int_str(c.use(9)))\n\tprintln(int_str(c.run_at(5)))\n}\n', '7\n8\n10\n7'},
		TypeCheckerRuntimeCase{'item_with_user_initializer', 'struct ItemWithUserFoo {\n\titem int\n}\n\nfn main() {\n\tx := ItemWithUserFoo{\n\t\titem: 7\n\t}\n\tprintln(int_str(x.item))\n}\n', '7'},
		TypeCheckerRuntimeCase{'struct_default_literals', 'type GetFn = fn () int\n\nfn default_num() int {\n\treturn 6\n}\n\nstruct Defaults {\n\tx int = 5\n\tget GetFn = default_num\n}\n\nfn main() {\n\ta := Defaults{}\n\tb := &Defaults{}\n\tprintln(int_str(a.x))\n\tprintln(int_str(b.x))\n\tprintln(int_str(a.get()))\n}\n', '5\n5\n6'},
		TypeCheckerRuntimeCase{'nested_embedded_method', 'struct Leaf {}\n\nfn (leaf Leaf) value() int {\n\treturn 9\n}\n\nstruct Middle {\n\tLeaf\n}\n\nstruct Outer {\n\tMiddle\n}\n\nfn main() {\n\touter := Outer{}\n\tprintln(int_str(outer.value()))\n}\n', '9'},
		TypeCheckerRuntimeCase{'aliased_embedded_method', 'struct Leaf {}\n\nfn (leaf Leaf) value() int {\n\treturn 11\n}\n\nstruct Outer {\n\tLeaf\n}\n\ntype AliasOuter = Outer\n\nfn main() {\n\touter := AliasOuter{}\n\tprintln(int_str(outer.value()))\n}\n', '11'},
		TypeCheckerRuntimeCase{'nested_embedded_field', 'struct Leaf {\n\tx int\n}\n\nstruct Middle {\n\tLeaf\n}\n\nstruct Outer {\n\tMiddle\n}\n\nfn main() {\n\touter := Outer{\n\t\tMiddle: Middle{\n\t\t\tLeaf: Leaf{\n\t\t\t\tx: 12\n\t\t\t}\n\t\t}\n\t}\n\tprintln(int_str(outer.x))\n}\n', '12'},
		TypeCheckerRuntimeCase{'map_mutation_lowering', "fn main() {\n\tmut m := map[string]int{}\n\tm['a'] = 1\n\tm['a'] += 2\n\tm['a']++\n\tm['a'] -= 1\n\tprintln(int_str(m['a']))\n}\n", '3'},
		TypeCheckerRuntimeCase{'map_array_append_lowering', "fn main() {\n\tmut m := map[string][]int{}\n\tm['a'] << 1\n\tm['a'] << 2\n\tprintln(int_str(m['a'].len))\n}\n", '2'},
		TypeCheckerRuntimeCase{'assoc_selector_type', 'struct Point {\n\tx int\n\ty int\n}\n\nfn main() {\n\tp := Point{\n\t\tx: 10\n\t\ty: 20\n\t}\n\tq := Point{\n\t\t...p\n\t\tx: 99\n\t}\n\tprintln(int_str(q.x + q.y))\n}\n', '119'},
		TypeCheckerRuntimeCase{'array_literal_push_many', 'fn main() {\n\tmut xs := [1, 2]\n\tys := [3, 4]\n\txs << ys\n\txs << [5, 6]\n\tprintln(int_str(xs.len))\n}\n', '6'},
		TypeCheckerRuntimeCase{'nested_array_push', 'fn main() {\n\tmut xs := [][]int{}\n\ty := [1, 2]\n\txs << y\n\tprintln(int_str(xs.len))\n\tprintln(int_str(xs[0][1]))\n}\n', '1\n2'},
		TypeCheckerRuntimeCase{'mut_array_for_in', 'struct Item {\nmut:\n\tn int\n}\n\nfn main() {\n\tmut xs := []Item{}\n\txs << Item{n: 1}\n\tfor mut item in xs {\n\t\titem.n = 7\n\t}\n\tprintln(int_str(xs[0].n))\n}\n', '7'},
		TypeCheckerRuntimeCase{'mut_array_for_scalar_updates', 'fn main() {\n\tmut xs := []int{}\n\txs << 1\n\txs << 2\n\tfor mut x in xs {\n\t\tx++\n\t\tx += 10\n\t}\n\tprintln(int_str(xs[0]))\n\tprintln(int_str(xs[1]))\n}\n', '12\n13'},
		TypeCheckerRuntimeCase{'const_forward', 'const first_value = second_value\nconst second_value = 2\nfn main() {\n\tprintln(int_str(first_value))\n}\n', '2'},
		TypeCheckerRuntimeCase{'strings_builder_from_vlib', "import strings\n\nfn main() {\n\tmut sb := strings.new_builder(16)\n\tsb.write_string('ok')\n\tsb.write_u8(u8(33))\n\tprintln(sb.last_n(3))\n\tprintln(sb.str())\n}\n", 'ok!\nok!'},
		TypeCheckerRuntimeCase{'v_numeric_coercions', 'fn takes_f64(value f64) f64 {
	return value
}

fn takes_i64(value i64) i64 {
	return value
}

fn negative_one() f64 {
	return -1
}

fn main() {
	mut result := 2.0
	sign := -1
	result *= sign
	small := f32(1.5)
	base := 2
	println(takes_f64(small))
	println(takes_i64(base))
	println(result)
	println(negative_one())
}
', '1.5\n2\n-2.0\n-1.0'},
	])
	run_bad_project(v_bin, 'bad_imported_sum_constructor_extra_arg', {
		'trees/trees.v': 'module trees\n\npub struct Empty {}\n\npub struct Node[T] {\n\tpub:\n\tvalue T\n}\n\npub type Tree[T] = Empty | Node[T]\n\npub fn side_effect() Node[int] {\n\treturn Node[int]{\n\t\tvalue: 1\n\t}\n}\n'
		'main.v':        'import trees { Empty, Tree, side_effect }\n\nfn main() {\n\t_ := Tree[int](Empty{}, side_effect())\n}\n'
	}, 'main.v', 'invalid expression: unexpected token `)`')
	run_bad_project(v_bin, 'bad_aliased_sum_constructor_extra_arg', {
		'trees/trees.v': 'module trees\n\npub struct Empty {}\n\npub struct Node[T] {\n\tpub:\n\tvalue T\n}\n\npub type Tree[T] = Empty | Node[T]\n\npub fn side_effect() Node[int] {\n\treturn Node[int]{\n\t\tvalue: 1\n\t}\n}\n'
		'main.v':        'import trees as tr\n\nfn main() {\n\t_ := tr.Tree[int](tr.Empty{}, tr.side_effect())\n}\n'
	}, 'main.v', 'invalid expression: unexpected token `)`')
	run_bad_module_batch(v_bin, [
		TypeCheckerRejection{'bad_generic_param', 'fn id[T](x T) T {\n\treturn x\n}\nfn main() {\n\t_ := id(1)\n}\n', 'unsupported generic type parameter `T`'},
		TypeCheckerRejection{'bad_generic_type_application', 'fn takes_box(x Box[int]) {}\nfn main() {}\n', 'unsupported generic type application `Box[int]`'},
	], '-selfhost')
	run_bad_project(v_bin, 'bad_bare_imported_call', {
		'main.v':      'module main\n\nimport moda\n\nfn main() {\n\t_ := answer()\n}\n'
		'moda/moda.v': 'module moda\n\nfn answer() int {\n\treturn 7\n}\n'
	}, 'main.v', 'unknown function: answer')
	run_bad_project(v_bin, 'bad_import_leak', {
		'main.v':      'module main\n\nimport moda\n\nfn main() {}\n'
		'other.v':     'module main\n\nfn use_it() int {\n\treturn moda.answer()\n}\n'
		'moda/moda.v': 'module moda\n\nfn answer() int {\n\treturn 7\n}\n'
	}, '', 'undefined ident: `moda`')
	init_order_out := run_good_project(v_bin, 'module_init_order', {
		'main.v':               'module main

import moda
import parent.child
import foo.user
import bar as shortbar
import relay

__global (
	seen int
	child_seen int
	transitive_seen int
)

fn init() {
	seen = moda.value()
	child_seen = child.value()
	transitive_seen = relay.value()
}

fn main() {
	println(int_str(seen))
	println(int_str(moda.value()))
	println(int_str(child_seen))
	println(int_str(child.value()))
	println(int_str(user.value()))
	println(int_str(shortbar.value()))
	println(int_str(transitive_seen))
	println(int_str(relay.value()))
}
'
		'moda/moda.v':          'module moda

__global flag int

fn init() {
	flag = 41
}

pub fn value() int {
	return flag
}
'
		'parent/child/child.v': 'module child\n\n__global flag int\n\nfn init() {\n\tflag = 41\n}\n\npub fn value() int {\n\treturn flag\n}\n'
		'foo/user/user.v':      'module user\n\nimport foo.bar as foobar\n\n__global seen int\n\nfn init() {\n\tseen = foobar.value() + 1\n}\n\npub fn value() int {\n\treturn seen\n}\n'
		'foo/bar/bar.v':        'module bar\n\n__global flag int\n\nfn init() {\n\tflag = 40\n}\n\npub fn value() int {\n\treturn flag\n}\n'
		'bar/bar.v':            'module bar\n\n__global flag int\n\nfn init() {\n\tflag = 3\n}\n\npub fn value() int {\n\treturn flag\n}\n'
		'relay/relay.v':        'module relay\n\nimport modb\n\npub fn value() int {\n\treturn modb.value()\n}\n'
		'modb/modb.v':          'module modb\n\n__global flag int\n\nfn init() {\n\tflag = 41\n}\n\npub fn value() int {\n\treturn flag\n}\n'
	}, 'main.v')
	assert init_order_out == '41\n41\n41\n41\n41\n3\n41\n41'
	run_bad_project(v_bin, 'array_append_distinct_module_types', {
		'main.v':      'module main\n\nimport moda\nimport modb\n\nfn main() {\n\tmut xs := []moda.Foo{}\n\tys := []modb.Foo{}\n\txs << ys\n}\n'
		'moda/moda.v': 'module moda\n\npub struct Foo {\n\ta int\n}\n'
		'modb/modb.v': 'module modb\n\npub struct Foo {\n\tb int\n}\n'
	}, 'main.v', 'cannot append `[]modb.Foo` to `[]moda.Foo`')
}

fn test_vv_input_with_comma_in_decl_assign_is_rejected_without_overwrite() {
	source_path := unique_temp_path('comma_in_decl_assign') + '.vv'
	default_output := source_path.all_before_last('.vv')
	source := 'fn main() {\n\ta := [1, 2, 3]\n\tmut b := a.clone(), a.clone()\n\tprintln(b)\n}\n'
	os.write_file(source_path, source) or { panic(err) }
	defer {
		os.rm(source_path) or {}
		os.rm(default_output) or {}
	}
	result := run_type_checker_compiler(v_bin, ['-nocache', source_path])
	assert result.exit_code != 0, 'expected compile failure, got success: ${result.output}'
	assert result.output.contains('unexpected `,` in expression, use `;` or a new line to separate statements'), result.output

	assert (os.read_file(source_path) or { panic(err) }) == source
}

fn test_interface_container_as_cast_requirements() {
	bad_casts := "interface Any {}
fn values(x Any) []int {
	return x as []int
}
fn map_values(x Any) map[string]int {
	return x as map[string]int
}
fn main() {
	match arguments()[1] {
		'empty_interface_as_array_non_array_payload' {
			_ := values(Any('not an array'))
		}
		'empty_interface_as_array_wrong_element_payload' {
			_ := values(Any(['wrong element type']))
		}
		'empty_interface_as_map_wrong_value_payload' {
			_ := map_values(Any({'answer': 'wrong value type'}))
		}
		else { panic('unknown fixture') }
	}
}
"
	run_runtime_bad_cases(v_bin, 'bad_interface_container_casts', bad_casts, {
		'empty_interface_as_array_non_array_payload':     'as cast: cannot cast interface value to `[]int`'
		'empty_interface_as_array_wrong_element_payload': 'as cast: cannot cast interface value to `[]int`'
		'empty_interface_as_map_wrong_value_payload':     'as cast: cannot cast interface value to `map[string]int`'
	})
}

fn test_review_generic_call_diagnostics() {
	// Earlier errors stop compilation before the concrete generic calls are checked.
	run_bad_module_batch(v_bin, [
		TypeCheckerRejection{'bad_generic_missing_receiver_method', 'fn invoke[T](value T) {
	value.no_such()
}

fn main() {
	invoke(1)
}
', 'unknown method or field: `int.no_such`'},
		TypeCheckerRejection{'bad_generic_array_trim_argument_type', 'fn invoke[T](mut value T) {
	value.trim("bad")
}

fn main() {
	mut values := [1, 2]
	invoke(mut values)
}
', 'cannot use `string` as `int` in argument 1 to `[]int.trim`'},
		TypeCheckerRejection{'bad_generic_receiver_method_for_concrete_type', 'struct HasValue {}

fn (v HasValue) value() int {
	return 1
}

struct NoValue {}

fn read[T](value T) int {
	return value.value()
}

fn main() {
	_ := read(NoValue{})
}
', 'unknown method or field: `NoValue.value`'},
		TypeCheckerRejection{'bad_generic_receiver_method_argument_type', 'struct HasValue {}

fn (v HasValue) value(n int) int {
	return n
}

fn read[T](value T) int {
	return value.value("bad")
}

fn main() {
	_ := read(HasValue{})
}
', 'cannot use `string` as `int` in argument 1 to `bad_generic_receiver_method_argument_type.HasValue.value`'},
		TypeCheckerRejection{'bad_generic_function_field_argument', 'struct HasCallback {
	cb fn (int)
}

fn invoke[T](value T) {
	value.cb("bad")
}

fn main() {
	invoke(HasCallback{
		cb: fn (n int) {}
	})
}
', 'cannot use `string` as `int` in argument 1 to `bad_generic_function_field_argument.HasCallback.cb`'},
		TypeCheckerRejection{'bad_generic_receiver_variadic_spread_type', 'struct Sink {}

fn (s Sink) take(values ...int) {}

fn invoke[T](sink T, values []string) {
	sink.take(...values)
}

fn main() {
	invoke(Sink{}, ["bad"])
}
', 'cannot use `...string` as `...int` in argument 1 to `bad_generic_receiver_variadic_spread_type.Sink.take`'},
		// A generic template body is never return-checked on its own (`[]T` can legally
		// become any `[]U` once `T` is known), so an incompatible element type in a
		// specialization used to reach the transform unreported and be lowered into an
		// element-copy loop between unrelated C types - the build then failed inside the
		// generated C instead of naming the offending return.
		TypeCheckerRejection{'bad_generic_array_elem_return_mismatch', 'struct Foo {\n\tv int\n}\n\nstruct Bar {\n\tv int\n}\n\nfn take[T](items []T) []Bar {\n\treturn items\n}\n\nfn main() {\n\t_ := take([Foo{\n\t\tv: 1\n\t}])\n}\n', generic_array_return_error('[]bad_generic_array_elem_return_mismatch.Foo', '[]bad_generic_array_elem_return_mismatch.Bar')},
		TypeCheckerRejection{'bad_generic_array_elem_return_unrelated_scalar', 'fn take[T](items []T) []string {\n\treturn items\n}\n\nfn main() {\n\t_ := take([1, 2])\n}\n', generic_array_return_error('[]int', '[]string')},
		// Elements of another number or enum type are not converted either: the array
		// would be read with the wrong element size, so a specialization is rejected as
		// `fn f(items []int) []f64 { return items }` is, an integer array also for a
		// `@[flag]` enum array.
		TypeCheckerRejection{'bad_generic_array_elem_int_to_float', 'fn take[T](items []T) []f64 {\n\treturn items\n}\n\nfn main() {\n\tprintln(take([1, 2, 3])[0] + 0.5)\n}\n', generic_array_return_error('[]int', '[]f64')},
		TypeCheckerRejection{'bad_generic_array_elem_float_to_float', 'fn take[T](items []T) []f32 {\n\treturn items\n}\n\nfn main() {\n\tprintln(take([1.5, 2.5])[0])\n}\n', generic_array_return_error('[]f64', '[]f32')},
		TypeCheckerRejection{'bad_generic_array_elem_int_to_flag_enum', '@[flag]\nenum Access {\n\tread\n\twrite\n}\n\nfn take[T](items []T) []Access {\n\treturn items\n}\n\nfn main() {\n\tprintln(int_str(take([1, 2]).len))\n}\n', generic_array_return_error('[]int', '[]bad_generic_array_elem_int_to_flag_enum.Access')},
		TypeCheckerRejection{'bad_generic_array_elem_int_to_enum', 'enum Color {\n\tred\n\tgreen\n}\n\nfn take[T](items []T) []Color {\n\treturn items\n}\n\nfn main() {\n\t_ := take([0, 1])\n}\n', generic_array_return_error('[]int', '[]bad_generic_array_elem_int_to_enum.Color')},
		// Having a lowering is not the same as being legal: the element copy boxes
		// any struct into an interface, so an element that does not implement the
		// target has to be rejected here rather than at `.id = src.id` in the C.
		TypeCheckerRejection{'bad_generic_array_elem_unimplemented_interface', 'interface HasId {\n\tid int\n}\n\nstruct NoId {\n\tv int\n}\n\nfn take[T](items []T) []HasId {\n\treturn items\n}\n\nfn main() {\n\t_ := take([NoId{\n\t\tv: 1\n\t}])\n}\n', generic_array_return_error('[]bad_generic_array_elem_unimplemented_interface.NoId', '[]bad_generic_array_elem_unimplemented_interface.HasId')},
	])
}

// These diagnostics are emitted after instantiation without source locations.
fn check_generic_instantiation_rejections(cases []TypeCheckerRejection) {
	root := unique_temp_path('generic_instantiation_rejections')
	mut imports := []string{cap: cases.len}
	mut calls := []string{cap: cases.len}
	for case in cases {
		name := case.name
		imports << 'import ${name}'
		calls << '\t${name}.exercise()'
		source := 'module ${name}\n\n' + case.source.replace_once('\nfn main()', '\npub fn exercise()')
		write_project_file(root, '${name}/${name}.v', source)
	}
	write_project_file(root, 'main.v', 'module main\n\n${imports.join('\n')}\n\nfn main() {\n${calls.join('\n')}\n}\n')
	result := run_type_checker_compiler(v_bin, ['-nocache', root, '-json-errors', '-b', 'c', '-o',
		unique_temp_path('rejected_program')])
	assert result.exit_code != 0, result.output
	assert !result.output.contains('C compilation failed'), result.output
	project_prefix := os.file_name(root) + '.'
	mut errors := map[string]int{}
	for line in result.output.split_into_lines() {
		if !line.starts_with('{') {
			continue
		}
		diagnostic := json2.decode[TypeCheckerDiagnostic](line) or { panic(err) }
		if diagnostic.severity == 'error' {
			errors[diagnostic.message.replace(project_prefix, '')]++
		}
	}
	// Specialization errors may have no source location. Compare the exact counts,
	// including errors reported by more than one receiver context.
	mut expected_errors := map[string]int{}
	for case in cases {
		expected_errors[case.expected]++
	}
	assert errors == expected_errors, result.output
}

fn test_generic_instantiation_rejections() {
	// Call arity is checked before the remaining generic bodies are instantiated.
	check_generic_instantiation_rejections([
		TypeCheckerRejection{'bad_generic_receiver_method_argument_count', 'struct HasValue {}

fn (v HasValue) value() int {
	return 1
}

fn read[T](value T) int {
	return value.value(1)
}

fn main() {
	_ := read(HasValue{})
}
', 'expected 0 arguments, but got 1'},
		TypeCheckerRejection{'bad_generic_function_field_argument_count', 'struct HasCallback {
	cb fn (int)
}

fn invoke[T](value T) {
	value.cb()
}

fn main() {
	invoke(HasCallback{
		cb: fn (n int) {}
	})
}
', 'expected 1 argument, but got 0'},
	])
	check_generic_instantiation_rejections([
		TypeCheckerRejection{'bad_generic_receiver_method_return_context', 'struct HasValue {}

fn (v HasValue) value() int {
	return 1
}

fn read[T](value T) bool {
	return value.value()
}

fn main() {
	_ := read(HasValue{})
}
', 'cannot return `int` as `bool`'},
		TypeCheckerRejection{'bad_generic_receiver_method_condition_context', 'struct HasValue {}

fn (v HasValue) value() int {
	return 1
}

fn read[T](value T) {
	if value.value() {}
}

fn main() {
	read(HasValue{})
}
', 'cannot use `int` as `bool`'},
		TypeCheckerRejection{'bad_generic_receiver_method_negated_condition', 'struct HasValue {}

fn (v HasValue) value() int {
	return 1
}

fn read[T](value T) {
	if !(value.value()) {}
}

fn main() {
	read(HasValue{})
}
', 'cannot use `int` as `bool`'},
		TypeCheckerRejection{'bad_generic_receiver_method_logical_condition', 'struct HasValue {}

fn (v HasValue) value() int {
	return 1
}

fn read[T](value T) {
	if true && value.value() {}
}

fn main() {
	read(HasValue{})
}
', 'cannot use `int` as `bool`'},
		TypeCheckerRejection{'bad_generic_receiver_method_comparison_operand', 'struct HasValue {}

fn (v HasValue) value() int {
	return 1
}

fn read[T](value T) bool {
	return value.value() == true
}

fn main() {
	_ := read(HasValue{})
}
', 'cannot use `int` as `bool`'},
		TypeCheckerRejection{'bad_generic_receiver_method_assignment_context', 'struct HasValue {}

fn (v HasValue) value() int {
	return 1
}

fn read[T](value T) {
	mut ok := false
	ok = value.value()
}

fn main() {
	read(HasValue{})
}
', 'cannot use `int` as `bool`'},
		TypeCheckerRejection{'bad_generic_missing_explicit_call', 'fn invoke[T]() {
	missing[T]()
}

fn main() {
	invoke[int]()
}
', 'unknown function `missing[int]`'},
		TypeCheckerRejection{'bad_generic_missing_array_receiver_method', 'fn invoke[T](value T) {
	value.no_such()
}

fn main() {
	invoke([]int{})
}
', 'unknown function `value.no_such`'},
		TypeCheckerRejection{'bad_generic_array_pop_argument_count', 'fn invoke[T](mut value T) {
	value.pop(1)
}

fn main() {
	mut values := [1, 2]
	invoke(mut values)
}
', 'argument count mismatch for `value.pop`: expected 0, got 1'},
		TypeCheckerRejection{'bad_generic_is_on_concrete_non_sum', 'fn matches[T](value int) bool {
	return value is T
}

fn main() {
	_ := matches[string](1)
}
', '`is` can only be used with sum type or interface values, not `int`'},
		TypeCheckerRejection{'bad_generic_is_pattern_for_sum', 'struct Cat {}
struct Dog {}

type Animal = Cat | Dog

fn matches[T](value Animal) bool {
	return value is T
}

fn main() {
	_ := matches[string](Animal(Cat{}))
}
', '`string` is not a variant of sum type `bad_generic_is_pattern_for_sum.Animal`'},
		TypeCheckerRejection{'bad_generic_is_pattern_for_interface', 'interface Shape {
	area() int
}

struct Rect {}

fn (r Rect) area() int {
	return 1
}

struct Other {}

fn matches[T](value Shape) bool {
	return value is T
}

fn main() {
	_ := matches[Other](Rect{})
}
', '`bad_generic_is_pattern_for_interface.Other` is not compatible with interface `bad_generic_is_pattern_for_interface.Shape`'},
		TypeCheckerRejection{'bad_generic_is_pattern_for_ierror', 'struct NotError {}

fn matches[T](value IError) bool {
	return value is T
}

fn main() {
	_ := matches[NotError](error("x"))
}
', '`bad_generic_is_pattern_for_ierror.NotError` is not compatible with `IError`'},
		TypeCheckerRejection{'bad_generic_receiver_params_field_type', '@[params]
struct OpenOptions {
	limit int
}

struct Service {}

fn (s Service) open(opts OpenOptions) {}

fn invoke[T](service T) {
	service.open(limit: "bad")
}

fn main() {
	invoke(Service{})
}
', 'cannot initialize field `limit` with `string`; expected `int`'},
		TypeCheckerRejection{'bad_generic_receiver_params_unknown_field', '@[params]
struct OpenOptions {
	limit int
}

struct Service {}

fn (s Service) open(opts OpenOptions) {}

fn invoke[T](service T) {
	service.open(missing: 1)
}

fn main() {
	invoke(Service{})
}
', 'unknown field `missing` in `OpenOptions`'},
		TypeCheckerRejection{'bad_generic_receiver_narrow_unsigned_literal', 'struct Sink {}

fn (s Sink) take(value u8) {}

fn invoke[T](sink T) {
	sink.take(300)
}

fn main() {
	invoke(Sink{})
}
', 'cannot use `int` as argument 1 to `sink.take`; expected `u8`'},
		TypeCheckerRejection{'bad_generic_receiver_narrow_signed_literal', 'struct Sink {}

fn (s Sink) take(value i8) {}

fn invoke[T](sink T) {
	sink.take(128)
}

fn main() {
	invoke(Sink{})
}
', 'cannot use `int` as argument 1 to `sink.take`; expected `i8`'},
	])
}

struct ValueFlowFixtures {
mut:
	bin string
}

const value_flow_fixtures = &ValueFlowFixtures{}

// Share compilation across the three tests, but run each case in its own process.
fn run_value_flow_cases(cases []TypeCheckerRuntimeCase) {
	mut fixtures := value_flow_fixtures
	if fixtures.bin == '' {
		mut all := conditional_value_cases()
		all << pointer_assignment_cases()
		all << for_loop_smartcast_case()
		fixtures.bin = compile_good_module_batch(v_bin, 'value_flow', all)
	}
	run_good_batch_cases(fixtures.bin, cases)
}

fn test_conditional_values_and_result_paths() {
	run_value_flow_cases(conditional_value_cases())
}

fn conditional_value_cases() []TypeCheckerRuntimeCase {
	return [
		TypeCheckerRuntimeCase{'statement_if_mixed_tail_exprs', "fn main() {\n\tmut n := 0\n\tmut errors := []string{}\n\tif true {\n\t\tn++\n\t} else {\n\t\terrors << 'bad'\n\t}\n\tprintln(int_str(n + errors.len))\n}\n", '1'},
		TypeCheckerRuntimeCase{'good_bool_match_single_branch_exhaustive', 'fn f(b bool) int {\n\tmatch b {\n\t\ttrue, false {\n\t\t\treturn 1\n\t\t}\n\t}\n}\n\nfn main() {\n\tprintln(int_str(f(true) + f(false)))\n}\n', '2'},
		TypeCheckerRuntimeCase{'good_bool_alias_match_single_branch_exhaustive', 'type Flag = bool\nfn f(b Flag) int {\n\tmatch b {\n\t\ttrue, false {\n\t\t\treturn 1\n\t\t}\n\t}\n}\n\nfn main() {\n\tprintln(int_str(f(true) + f(false)))\n}\n', '2'},
		// An immutable local value cannot change, so its condition alias stays valid.
		TypeCheckerRuntimeCase{'good_bool_condition_alias_immutable_local', 'struct Foo {\n\tfoo int\n}\n\nstruct Bar {\n\tbar int\n}\n\ntype FB = Foo | Bar\n\nfn main() {\n\tx := FB(Foo{\n\t\tfoo: 7\n\t})\n\twas_foo := x is Foo\n\tif was_foo {\n\t\tprintln(x.foo)\n\t}\n}\n', '7'},
		TypeCheckerRuntimeCase{'good_result_if_error_branch', "fn f(ok bool) !int {\n\treturn if ok { error('bad') } else { 1 }\n}\nfn main() {\n\tprintln(int_str(f(false) or { -1 }))\n\t_ := f(true) or {\n\t\tprintln(err.msg())\n\t\treturn\n\t}\n}\n", '1\nbad'},
		TypeCheckerRuntimeCase{'good_result_const_if_error_branch', "fn f() !int {\n\treturn if true { error('bad') } else { 1 }\n}\nfn main() {\n\t_ := f() or {\n\t\tprintln(err.msg())\n\t\treturn\n\t}\n}\n", 'bad'},
		TypeCheckerRuntimeCase{'good_option_or_error_in_result_match', "fn maybe_number(text string) ?f64 {\n\treturn text.f64()\n}\n\nfn convert(text string) !f64 {\n\treturn match text {\n\t\t'' { 0.0 }\n\t\telse { maybe_number(text) or { error('bad number') } }\n\t}\n}\n\nfn main() {\n\tprintln(convert('2.5') or { 0.0 })\n}\n", '2.5'},
		TypeCheckerRuntimeCase{'good_multi_return_or_tuple_fallback', '
fn pair() !(string, string) {
	return error("no pair")
}

fn main() {
	first, second := pair() or { "first", "second" }
	println("\${first} \${second}")
}
', 'first second'},
		TypeCheckerRuntimeCase{'good_or_assert_false_fallback', '
fn main() {
	values := {
		"answer": u64(42)
	}
	answer := values["answer"] or { assert false, "missing answer" }
	println(answer)
}
', '42'},
		// Regression tests for the second PR-review batch (vlang/v#27557).
		// or-block binds `err` (IError) only inside the or-body; an outer `err` keeps its
		// type afterwards (was emitted as `err.message` on an int).
		TypeCheckerRuntimeCase{
			name:     'good_or_block_err_scope'
			source:   'fn maybe() ?int {\n\treturn 1\n}\nfn main() {\n\terr := 7\n\t_ := maybe() or { 0 }\n\tprintln(int_str(err))\n}\n'
			expected: '7'
		},
		// Generic receiver params are substituted by declared name: `Pair[L, R].right()`
		// returns `R` (int), not the first arg `L` (string).
		TypeCheckerRuntimeCase{
			name:     'good_generic_receiver_param_by_name'
			source:   "struct Pair[L, R] {\n\tleft  L\n\tright R\n}\nfn (p Pair[L, R]) right_val() R {\n\treturn p.right\n}\nfn main() {\n\tp := Pair[string, int]{\n\t\tleft:  'hi'\n\t\tright: 42\n\t}\n\tprintln(int_str(p.right_val()))\n}\n"
			expected: '42'
		},
		// `[flag]` enum stringification renders combined values as `Enum{.a | .b}`.
		TypeCheckerRuntimeCase{
			name:     'good_flag_enum_str'
			source:   '@[flag]\nenum Perm {\n\tread\n\twrite\n\texec\n}\nfn main() {\n\ta := Perm.read | Perm.write\n\tprintln(a.str())\n\tb := Perm.read\n\tprintln(b.str())\n}\n'
			expected: 'Perm{.read | .write}\nPerm{.read}'
		},
		// spawn of an option-returning fn stores/reads the `__Vo_T` ABI layout.
		TypeCheckerRuntimeCase{
			name:     'good_spawn_option_return'
			source:   "fn work() ?string {\n\treturn 'hello'\n}\nfn main() {\n\tmut ts := []thread ?string{}\n\tts << spawn work()\n\trs := ts.wait() or { []string{} }\n\tx := rs[0] or { 'none' }\n\tprintln(x)\n}\n"
			expected: 'hello'
		},
		// A global V function passed to a method `fn ()` param keeps the function-pointer
		// typedef (not `(void*)`).
		TypeCheckerRuntimeCase{
			name:     'good_method_fn_ptr_arg'
			source:   "struct S {\n\tn int\n}\nfn (s S) run(cb fn ()) {\n\tcb()\n}\nfn greet() {\n\tprintln('hi')\n}\nfn main() {\n\ts := S{\n\t\tn: 1\n\t}\n\ts.run(greet)\n}\n"
			expected: 'hi'
		},
		TypeCheckerRuntimeCase{'good_result_multi_return_error_return', "fn pair(fail bool) !(int, int) {\n\tif fail {\n\t\treturn error('x')\n\t}\n\treturn 1, 2\n}\nfn main() {\n\ta, b := pair(false) or { panic(err.msg()) }\n\tprintln(int_str(a + b))\n\t_, _ := pair(true) or {\n\t\tprintln(err.msg())\n\t\treturn\n\t}\n}\n", '3\nx'},
		TypeCheckerRuntimeCase{'good_multi_return_if_common_pointer_tail', 'fn main() {\n\tx := 7\n\tp, n := if false {\n\t\tnil\n\t\t0\n\t} else {\n\t\t&x\n\t\t1\n\t}\n\tprintln(typeof(p).name)\n\tprintln(int_str(n))\n}\n', 'voidptr\n1'},
		TypeCheckerRuntimeCase{'good_multi_return_if_promoted_numeric_tail', 'fn main() {\n\tcond := false\n\tx, _ := if cond {\n\t\t1\n\t\t0\n\t} else {\n\t\t1.5\n\t\t0\n\t}\n\tprintln(typeof(x).name)\n\tprintln((x > 1.4).str())\n}\n', 'f64\ntrue'},
		TypeCheckerRuntimeCase{'good_multi_return_if_call_decl_assign', 'fn pair(n int) (int, int) {\n\treturn n, n + 1\n}\nfn main() {\n\tflag := false\n\ta, b := if flag {\n\t\tpair(1)\n\t} else {\n\t\tpair(3)\n\t}\n\tprintln(int_str(a + b))\n}\n', '7'},
		TypeCheckerRuntimeCase{'good_multi_return_if_call_assign', 'fn pair(n int) (int, int) {\n\treturn n, n + 1\n}\nfn main() {\n\tflag := false\n\tmut a := 0\n\tmut b := 0\n\ta, b = if flag {\n\t\tpair(1)\n\t} else {\n\t\tpair(3)\n\t}\n\tprintln(int_str(a + b))\n}\n', '7'},
		TypeCheckerRuntimeCase{'good_multi_return_if_assign_enum_and_none_tail', "enum Color {\n\tred\n\tblue\n}\n\nfn main() {\n\tcond := false\n\tmut c := Color.red\n\tmut n := 0\n\tc, n = if cond {\n\t\t.red\n\t\t1\n\t} else {\n\t\t.blue\n\t\t2\n\t}\n\tmut opt := ?int(0)\n\tmut label := ''\n\topt, label = if cond {\n\t\tnone\n\t\t'none'\n\t} else {\n\t\t?int(7)\n\t\t'some'\n\t}\n\tvalue := opt or { 0 }\n\tif c == .blue && label == 'some' {\n\t\tprintln(int_str(n + value))\n\t}\n}\n", '9'},
		TypeCheckerRuntimeCase{'good_multi_return_if_assign_stages_tail_values', "fn main() {\n\tcond := true\n\tmut a := 1\n\tmut b := 2\n\ta, b = if cond {\n\t\tb\n\t\ta\n\t} else {\n\t\ta\n\t\tb\n\t}\n\tprintln(int_str(a) + ':' + int_str(b))\n}\n", '2:1'},
		TypeCheckerRuntimeCase{'good_nested_if_tail_decl_assign', 'fn main() {\n\tc := true\n\td := false\n\ta, b := if c {\n\t\tif d {\n\t\t\t1\n\t\t\t2\n\t\t} else {\n\t\t\t3\n\t\t\t4\n\t\t}\n\t} else {\n\t\t5\n\t\t6\n\t}\n\tprintln(int_str(a + b))\n}\n', '7'},
		TypeCheckerRuntimeCase{'good_prefixed_nested_block_tail_decl_assign', "fn main() {\n\tc := true\n\ta, b := if c {\n\t\t{\n\t\t\tprintln('side')\n\t\t\t1\n\t\t\t2\n\t\t}\n\t} else {\n\t\t3\n\t\t4\n\t}\n\tprintln(int_str(a + b))\n}\n", 'side\n3'},
		TypeCheckerRuntimeCase{'good_multi_return_if_branch_return_values', "fn choose(cond bool) (string, string) {\n\ta, b := if cond {\n\t\treturn 'x', 'y'\n\t} else {\n\t\t1\n\t\t2\n\t}\n\treturn int_str(a), int_str(b)\n}\n\nfn main() {\n\ta, b := choose(false)\n\tprintln(a + ':' + b)\n\tc, d := choose(true)\n\tprintln(c + ':' + d)\n}\n", '1:2\nx:y'},
		TypeCheckerRuntimeCase{'good_multi_return_if_branch_bare_return', "fn emit(cond bool) {\n\ta, b := if cond {\n\t\treturn\n\t} else {\n\t\t3\n\t\t4\n\t}\n\tprintln(int_str(a + b))\n}\n\nfn main() {\n\temit(false)\n\tprintln('done')\n}\n", '7\ndone'},
		TypeCheckerRuntimeCase{'good_multi_return_if_branch_panic_tail', "fn main() {\n\tbad := false\n\ta, b := if bad {\n\t\tpanic('x')\n\t} else {\n\t\t5\n\t\t6\n\t}\n\tprintln(int_str(a + b))\n}\n", '11'},
		TypeCheckerRuntimeCase{'good_multi_rhs_if_expr_decl_assign', 'fn main() {\n\tcond := true\n\ta, b := if cond { 1 } else { 2 }, 3\n\tprintln(int_str(a + b))\n}\n', '4'},
		TypeCheckerRuntimeCase{'good_multi_rhs_if_expr_assign', 'fn main() {\n\tcond := false\n\tmut a := 0\n\tmut b := 0\n\ta, b = if cond { 1 } else { 2 }, 3\n\tprintln(int_str(a + b))\n}\n', '5'},
		TypeCheckerRuntimeCase{'good_multi_return_match_call_return', 'fn pair(n int) (int, int) {\n\treturn n, n + 1\n}\nfn pick(flag bool) (int, int) {\n\treturn match flag {\n\t\ttrue {\n\t\t\tpair(1)\n\t\t}\n\t\tfalse {\n\t\t\tpair(3)\n\t\t}\n\t}\n}\nfn main() {\n\ta, b := pick(false)\n\tprintln(int_str(a + b))\n}\n', '7'},
		TypeCheckerRuntimeCase{'good_multi_return_match_call_decl_assign', 'fn pair(n int) (int, int) {\n\treturn n, n + 1\n}\nfn main() {\n\tflag := false\n\ta, b := match flag {\n\t\ttrue {\n\t\t\tpair(1)\n\t\t}\n\t\tfalse {\n\t\t\tpair(3)\n\t\t}\n\t}\n\tprintln(int_str(a + b))\n}\n', '7'},
		TypeCheckerRuntimeCase{'good_multi_return_match_call_assign', 'fn pair(n int) (int, int) {\n\treturn n, n + 1\n}\nfn main() {\n\tflag := false\n\tmut a := 0\n\tmut b := 0\n\ta, b = match flag {\n\t\ttrue {\n\t\t\tpair(1)\n\t\t}\n\t\tfalse {\n\t\t\tpair(3)\n\t\t}\n\t}\n\tprintln(int_str(a + b))\n}\n', '7'},
		TypeCheckerRuntimeCase{'good_multi_return_match_tuple_decl_assign', 'fn main() {\n\tflag := false\n\ta, b := match flag {\n\t\ttrue { 1, 2 }\n\t\tfalse { 3, 4 }\n\t}\n\tprintln(int_str(a + b))\n}\n', '7'},
		TypeCheckerRuntimeCase{'good_multi_return_match_tuple_assign', 'fn main() {\n\tflag := true\n\tmut a := 0\n\tmut b := 0\n\ta, b = match flag {\n\t\ttrue { 1, 2 }\n\t\tfalse { 3, 4 }\n\t}\n\tprintln(int_str(a + b))\n}\n', '3'},
		TypeCheckerRuntimeCase{'good_multi_return_match_call_promoted_numeric_types', 'fn pair_int() (int, int) {\n\treturn 1, 2\n}\nfn pair_f64() (f64, int) {\n\treturn 1.5, 2\n}\nfn main() {\n\tflag := true\n\ta, b := match flag {\n\t\ttrue {\n\t\t\tpair_int()\n\t\t}\n\t\tfalse {\n\t\t\tpair_f64()\n\t\t}\n\t}\n\tprintln(int_str(b))\n\tprintln(a)\n}\n', '2\n1.0'},
		TypeCheckerRuntimeCase{'good_multi_return_match_call_compatible_alias_assign', "type Count = int\n\nfn pair_alias() (Count, string) {\n\treturn Count(3), 'alias'\n}\n\nfn pair_int() (int, string) {\n\treturn 4, 'int'\n}\n\nfn main() {\n\tflag := false\n\tmut n := Count(0)\n\tmut label := ''\n\tn, label = match flag {\n\t\ttrue {\n\t\t\tpair_alias()\n\t\t}\n\t\tfalse {\n\t\t\tpair_int()\n\t\t}\n\t}\n\tprintln(int_str(n) + ':' + label)\n}\n", '4:int'},
	]
}

fn test_multi_return_if_tail_infers_common_type() {
	run_bad(v_bin, 'bad_multi_return_if_call_mixed_tuple_tail_decl_assign', 'fn pair(n int) (int, int) {\n\treturn n, n + 1\n}\nfn main() {\n\tflag := true\n\ta, b := if flag {\n\t\tpair(1)\n\t} else {\n\t\t3\n\t\t4\n\t}\n\tprintln(int_str(a + b))\n}\n', 'expression evaluated but not used')
}

fn test_match_multi_return_tails_require_explicit_tuple() {
	run_bad_module_batch(v_bin, [
		TypeCheckerRejection{'bad_multi_return_match_tail_decl_assign', 'fn main() {\n\tflag := true\n\ta, b := match flag {\n\t\ttrue {\n\t\t\t1\n\t\t\t2\n\t\t}\n\t\tfalse {\n\t\t\t3\n\t\t\t4\n\t\t}\n\t}\n\tprintln(int_str(a + b))\n}\n', 'match expression branches cannot produce multiple assignment values'},
		TypeCheckerRejection{'bad_multi_return_match_call_mixed_tuple_tail_decl_assign', 'fn pair(n int) (int, int) {\n\treturn n, n + 1\n}\nfn main() {\n\tflag := true\n\ta, b := match flag {\n\t\ttrue {\n\t\t\tpair(1)\n\t\t}\n\t\tfalse {\n\t\t\t3\n\t\t\t4\n\t\t}\n\t}\n\tprintln(int_str(a + b))\n}\n', 'match expression branches cannot produce multiple assignment values'},
		TypeCheckerRejection{'bad_multi_return_match_tail_return', 'fn pair(flag bool) (int, int) {\n\treturn match flag {\n\t\ttrue {\n\t\t\t1\n\t\t\t2\n\t\t}\n\t\tfalse {\n\t\t\t3\n\t\t\t4\n\t\t}\n\t}\n}\nfn main() {\n\ta, b := pair(true)\n\tprintln(int_str(a + b))\n}\n', 'match expression branches cannot produce multiple return values'},
		TypeCheckerRejection{'bad_nested_mixed_tuple_tail_branch_type', "fn pair() (int, string) {\n\treturn 1, 'pair'\n}\nfn main() {\n\touter := false\n\tinner := false\n\ta, b := if outer {\n\t\tpair()\n\t} else {\n\t\tif inner {\n\t\t\t1\n\t\t\t'a'\n\t\t} else {\n\t\t\ttrue\n\t\t\t'b'\n\t\t}\n\t}\n\tprintln(int_str(a) + b)\n}\n", 'mismatched types `(int, string)` and `string`'},
	], '-check')
}

fn test_pr_review_struct_sum_scope_and_gated_regressions() {
	run_bad_project(v_bin, 'bad_module_type_does_not_bind_main_type', {
		'v.mod':  "Module { name: 'module_unknown_scope' }\n"
		'main.v': 'module main\n\nimport m\n\nstruct Foo {}\n\nfn main() {\n\t_ = m.consume(Foo{})\n}\n'
		'm/m.v':  'module m\n\npub const value = 1\n\npub fn consume(x Foo) int {\n\treturn value\n}\n'
	}, 'main.v', 'unknown type')
}

fn test_collapsed_struct_fields_use_positional_target() {
	interface_src := 'interface Runnable {
	run()
}

struct Impl {}

fn (Impl) run() {}

fn use(values ...Runnable) {
	_ = values
}

fn main() {
	use(Impl{}, value: 1)
}
'
	interface_out := unique_temp_path('bad_later_variadic_collapsed_interface')
	interface_src_path := interface_out + '.v'
	os.write_file(interface_src_path, interface_src) or { panic(err) }
	interface_result :=
		run_type_checker_compiler(v_bin, ['-nocache', interface_src_path, '-b', 'c', '-o',
			'${interface_out}'])
	assert interface_result.exit_code != 0, interface_result.output
	assert interface_result.output.contains(':14:14: error: cannot instantiate interface `Runnable`'), interface_result.output

	run_bad_project(v_bin, 'bad_collapsed_private_target_field', {
		'v.mod':             "Module { name: 'collapsed_private_target' }\n"
		'main.v':            'module main\n\nimport fixture\n\nfn main() {\n\tfixture.use(secret: 1)\n}\n'
		'fixture/fixture.v': 'module fixture\n\n@[params]\npub struct Config {\n\tsecret int\npub:\n\tcount int\n}\n\npub fn use(config Config) {\n\t_ = config\n}\n'
	}, 'main.v', 'cannot access private field `secret` on `fixture.Config`')
}

struct MethodValueFixtures {
mut:
	bin string
}

const method_value_fixtures = &MethodValueFixtures{}

// Build both groups on first use, then run each test's cases in separate processes.
fn run_method_value_cases(cases []TypeCheckerRuntimeCase) {
	mut fixtures := method_value_fixtures
	if fixtures.bin == '' {
		mut all := static_method_value_cases()
		all << stored_method_value_cases()
		fixtures.bin = compile_good_module_batch(v_bin, 'method_values', all)
	}
	run_good_batch_cases(fixtures.bin, cases)
}

fn test_static_method_values_and_local_type_scope() {
	run_method_value_cases(static_method_value_cases())
}

fn static_method_value_cases() []TypeCheckerRuntimeCase {
	return [
		// A bound method value returning an option, passed to a V `fn () ?string`
		// parameter, must emit a wrapper with the `__Vo_string` ABI return and a
		// function-pointer (not `(void*)`) cast.
		TypeCheckerRuntimeCase{'good_method_value_option_return', "struct G {\n\tn int\n}\nfn (g G) make() ?string {\n\treturn 'hi'\n}\nfn run(cb fn () ?string) {\n\ts := cb() or { 'none' }\n\tprintln(s)\n}\nfn main() {\n\tg := G{\n\t\tn: 1\n\t}\n\trun(g.make)\n}\n", 'hi'},
		// A function whose return type is itself a function pointer (`fn () fn (int) int`) must be
		// declared with the shared `_fn_ptr_N` typedef, not the internal `fn_ptr:...` encoding (which
		// would emit invalid C). Covers a plain fn return and a method returning a fn pointer.
		TypeCheckerRuntimeCase{'good_fn_pointer_return', 'fn add_one(x int) int {\n\treturn x + 1\n}\nfn picker() fn (int) int {\n\treturn add_one\n}\nfn main() {\n\tf := picker()\n\tprintln(int_str(f(41)))\n}\n', '42'},
		TypeCheckerRuntimeCase{'good_method_fn_pointer_return', 'struct Calc {\n\tbase int\n}\nfn dbl(x int) int {\n\treturn x * 2\n}\nfn (c Calc) op() fn (int) int {\n\treturn dbl\n}\nfn main() {\n\tc := Calc{\n\t\tbase: 5\n\t}\n\tf := c.op()\n\tprintln(int_str(f(21)))\n}\n', '42'},
		// A function returning a callback assembled from a reassigned method-value local compiles and
		// returns the (plain) callback through the fn-pointer return type.
		TypeCheckerRuntimeCase{'good_fn_pointer_return_reassigned_method_value', 'struct Counter {\n\tid int\n}\nfn (c Counter) report() int {\n\treturn c.id\n}\nfn plain() int {\n\treturn 7\n}\nfn build_cb(c Counter) fn () int {\n\tmut cb := c.report\n\tcb = plain\n\treturn cb\n}\nfn main() {\n\tf := build_cb(Counter{\n\t\tid: 1\n\t})\n\tprintln(int_str(f()))\n}\n', '7'},
		// A bare generic literal retargeted to a concrete instance must run the fixed-array-field
		// detection against that concrete key (the bare `Box` field table is dropped by
		// monomorphization), so a `[N]T` field is filled by memcpy instead of the invalid C
		// `(Box_int){.data = a}` (a C array member cannot be initialized from another array object).
		TypeCheckerRuntimeCase{
			name:     'good_concrete_generic_fixed_array_field'
			source:   'struct Box[T] {\n\tdata [2]T\n}\nfn f(a [2]int) Box[int] {\n\treturn Box{\n\t\tdata: a\n\t}\n}\nfn main() {\n\tarr := [10, 20]!\n\tb := f(arr)\n\tprintln(int_str(b.data[0] + b.data[1]))\n}\n'
			expected: '30'
		},
		// A generic method value used only in an unreachable function must not drive a concrete
		// specialization: `Box[Pair].doubled` (here `Pair + Pair`) would emit an invalid body and
		// fail C compilation. Only the reachable `Box[int].doubled` is specialized.
		TypeCheckerRuntimeCase{
			name:     'good_dead_generic_method_value_not_specialized'
			source:   'struct Box[T] {\n\tv T\n}\nfn (b Box[T]) doubled() T {\n\treturn b.v + b.v\n}\nstruct Pair {\n\ta int\n}\nfn run_int(cb fn () int) int {\n\treturn cb()\n}\nfn run_pair(cb fn () Pair) Pair {\n\treturn cb()\n}\nfn dead_fn() {\n\tp := Box[Pair]{\n\t\tv: Pair{\n\t\t\ta: 1\n\t\t}\n\t}\n\t_ := run_pair(p.doubled)\n}\nfn main() {\n\tb := Box[int]{\n\t\tv: 5\n\t}\n\tprintln(int_str(run_int(b.doubled)))\n}\n'
			expected: '10'
		},
		// An unused interface must not force every structurally matching generic receiver method to
		// specialize. Keep double_value distinct from the live callback methods in this batch.
		// No value is boxed as Doubler, and the method body is invalid for NoPlus.
		TypeCheckerRuntimeCase{
			name:     'good_unused_interface_no_generic_method_specialization'
			source:   "interface Doubler {\n\tdouble_value() int\n}\nstruct Box[T] {\n\tv T\n}\nfn (b Box[T]) double_value() int {\n\treturn b.v + b.v\n}\nstruct NoPlus {\n\tvalue int\n}\nfn main() {\n\tb := Box[NoPlus]{\n\t\tv: NoPlus{\n\t\t\tvalue: 1\n\t\t}\n\t}\n\t_ = b\n\tprintln('ok')\n}\n"
			expected: 'ok'
		},
		// A reachable generic method value of any instance still specializes correctly.
		TypeCheckerRuntimeCase{
			name:     'good_reachable_generic_method_value_specialized'
			source:   'struct Box[T] {\n\tv T\n}\nfn (b Box[T]) first() T {\n\treturn b.v\n}\nstruct Pair {\n\ta int\n}\nfn run_pair(cb fn () Pair) Pair {\n\treturn cb()\n}\nfn main() {\n\tp := Box[Pair]{\n\t\tv: Pair{\n\t\t\ta: 7\n\t\t}\n\t}\n\tr := run_pair(p.first)\n\tprintln(int_str(r.a))\n}\n'
			expected: '7'
		},
		// Discarding a method value with `_ =` stores nothing, so it is not an escape.
		TypeCheckerRuntimeCase{
			name:     'good_method_value_blank_discard'
			source:   'struct Counter {\n\tid int\n}\nfn (c Counter) report() int {\n\treturn c.id\n}\nfn main() {\n\tc := Counter{\n\t\tid: 5\n\t}\n\tcb := c.report\n\t_ = cb\n\tprintln(int_str(c.report()))\n}\n'
			expected: '5'
		},
		// Static method `Type.method(...)` calls now lower their arguments through the ordinary
		// argument path, so a parameter that needs coercion is emitted against its expected type.
		// Here `Factory.describe` takes a sum type, so the bare `Circle{..}` argument is wrapped as
		// a `Shape` variant instead of being passed as the raw struct (which would be wrong C).
		// `Shader.build()` takes no parameters but shares the short name `build` with `Config.build`
		// (a method, hence has params); the lowering must not adopt that unrelated signature and
		// append a phantom argument to the 0-parameter static call.
		TypeCheckerRuntimeCase{'good_static_method_arg_lowering', "struct Config {\n\tlengths []int\n}\nfn (c Config) build() int {\n\treturn c.lengths.len\n}\nstruct Shader {\n\tid int\n}\nfn Shader.build() Shader {\n\treturn Shader{\n\t\tid: 42\n\t}\n}\ntype Shape = Circle | Square\nstruct Circle {\n\tr int\n}\nstruct Square {\n\ts int\n}\nstruct Factory {}\nfn Factory.describe(sh Shape) int {\n\treturn match sh {\n\t\tCircle { sh.r }\n\t\tSquare { sh.s }\n\t}\n}\nfn main() {\n\ts := Shader.build()\n\td := Factory.describe(Circle{r: 7})\n\tprintln(int_str(s.id) + ',' + int_str(d))\n}\n", '42,7'},
		TypeCheckerRuntimeCase{'good_local_struct_sibling_block_scope', 'fn main() {\n\tmut total := 0\n\tif true {\n\t\tstruct Row {\n\t\t\ta int\n\t\t}\n\t\tr := Row{\n\t\t\ta: 1\n\t\t}\n\t\ttotal += r.a\n\t}\n\tif true {\n\t\tstruct Row {\n\t\t\tb int\n\t\t}\n\t\tr := Row{\n\t\t\tb: 2\n\t\t}\n\t\ttotal += r.b\n\t}\n\tprintln(int_str(total))\n}\n', '3'},
		TypeCheckerRuntimeCase{'good_local_embedded_struct_field', 'fn main() {\n\tstruct Inner {\n\t\tn int\n\t}\n\tstruct Outer {\n\t\tInner\n\t}\n\touter := Outer{\n\t\tInner{\n\t\t\tn: 12\n\t\t}\n\t}\n\tprintln(int_str(outer.n))\n}\n', '12'},
		TypeCheckerRuntimeCase{'good_local_generic_struct_init_local_arg', "fn main() {\n\tstruct Inner {}\n\tstruct Box[T] {}\n\t_ := Box[Inner]{}\n\tprintln('ok')\n}\n", 'ok'},
		// Local type names declared inside sibling function literals must include a closure
		// discriminator. Both closures declare `Row` with different fields; the outer local `Shared`
		// remains visible from both closure scopes.
		TypeCheckerRuntimeCase{'good_fn_literal_local_struct_scope', 'fn main() {\n\tstruct Shared {\n\t\tn int\n\t}\n\tfirst := fn () int {\n\t\tstruct Row {\n\t\t\ta int\n\t\t}\n\t\ts := Shared{\n\t\t\tn: 10\n\t\t}\n\t\tr := Row{\n\t\t\ta: 1\n\t\t}\n\t\treturn s.n + r.a\n\t}\n\tsecond := fn () int {\n\t\tstruct Row {\n\t\t\tb int\n\t\t}\n\t\ts := Shared{\n\t\t\tn: 20\n\t\t}\n\t\tr := Row{\n\t\t\tb: 2\n\t\t}\n\t\treturn s.n + r.b\n\t}\n\tprintln(int_str(first() + second()))\n}\n', '33'},
		// A local type's synthesized name uses an internal marker, so a user-written top-level type
		// that matched the old underscore-only spelling cannot overwrite the local declaration.
		TypeCheckerRuntimeCase{'good_local_type_name_avoids_user_collision', 'struct Row__local_make {\n\tglobal int\n}\nfn make() int {\n\tstruct Row {\n\t\tlocal int\n\t}\n\tlocal := Row{\n\t\tlocal: 3\n\t}\n\tglobal := Row__local_make{\n\t\tglobal: 4\n\t}\n\treturn local.local + global.global\n}\nfn main() {\n\tprintln(int_str(make()))\n}\n', '7'},
		TypeCheckerRuntimeCase{'good_byte_identifier', 'fn main() {\n\tbytes := [u8(2), 3]\n\tmut total := 0\n\tfor index, byte in bytes {\n\t\ttotal += index + int(byte)\n\t}\n\tprintln(int_str(total))\n}\n', '6'},
	]
}

// Regression tests for the fifth PR-review batch (vlang/v#27557).
fn test_pr_review_codegen_batch_five() {
	// A bare `[]thread` (threads with no return value) joins to `void`: `.wait()` is a
	// valid statement that runs every spawned thread to completion.
	fixture := bare_thread_wait_case()
	out := run_good_binary(fixture.name, main_module_binary(), fixture.name)
	// The two workers can interleave their writes.
	assert out.contains(fixture.expected), '${fixture.name}: expected `${fixture.expected}` in `${out}`'
}

fn bare_thread_wait_case() TypeCheckerRuntimeCase {
	return TypeCheckerRuntimeCase{'good_bare_thread_void_wait', "fn work() {\n\tprintln('w')\n}\nfn main() {\n\tmut threads := []thread{}\n\tthreads << spawn work()\n\tthreads << spawn work()\n\tthreads.wait()\n\tprintln('done')\n}\n", 'done'}
}

fn test_local_and_stored_method_value_runtime() {
	run_method_value_cases(stored_method_value_cases())
}

fn stored_method_value_cases() []TypeCheckerRuntimeCase {
	mv := 'struct Counter {\n\tid int\n}\nfn (c Counter) report() int {\n\treturn c.id\n}\n'
	iface_mv := 'interface Runner {\n\trun() int\n}\n\nstruct Job {\n\tid int\n}\n\nfn (j Job) run() int {\n\treturn j.id\n}\n\nstruct Holder {\nmut:\n\tcb fn () int\n}\n'
	return [
		TypeCheckerRuntimeCase{'generic_cgen_array_method_arguments', 'fn invoke[T](mut value T) {
	value.trim(1)
	value.pop()
}

fn main() {
	mut values := [1, 2]
	invoke(mut values)
	println(int_str(values.len))
}
', '0'},
		TypeCheckerRuntimeCase{'good_generic_receiver_method_for_concrete_type', 'struct HasValue {}

fn (v HasValue) value() int {
	return 7
}

fn read[T](value T) int {
	return value.value()
}

fn main() {
	println(int_str(read(HasValue{})))
}
', '7'},
		TypeCheckerRuntimeCase{'good_generic_receiver_method_arguments', 'struct HasValue {}

fn (v HasValue) value(n int) int {
	return n
}

fn read[T](value T) int {
	return value.value(8)
}

fn main() {
	println(int_str(read(HasValue{})))
}
', '8'},
		TypeCheckerRuntimeCase{'good_generic_receiver_params_struct_arguments', '@[params]
struct ValueConfig {
	a int
	b int
}

struct HasValue {}

fn (v HasValue) value(n int, cfg ValueConfig) int {
	return n + cfg.a + cfg.b
}

fn read[T](value T) int {
	return value.value(1, a: 2, b: 3)
}

fn read_defaults[T](value T) int {
	return value.value(4)
}

fn main() {
	println(int_str(read(HasValue{})))
	println(int_str(read_defaults(HasValue{})))
}
', '6\n4'},
		TypeCheckerRuntimeCase{'good_generic_receiver_method_numeric_comparison', 'struct HasValue {}

fn (v HasValue) value() u8 {
	return 1
}

fn read[T](value T) bool {
	return value.value() == 1
}

fn main() {
	println(read(HasValue{}))
}
', 'true'},
		TypeCheckerRuntimeCase{'good_generic_function_field_argument', 'struct HasCallback {
	cb fn (int) int
}

fn invoke[T](value T) int {
	return value.cb(3)
}

fn main() {
	println(int_str(invoke(HasCallback{
		cb: fn (n int) int {
			return n + 1
		}
	})))
}
', '4'},
		TypeCheckerRuntimeCase{'good_generic_receiver_narrow_literal_boundaries', 'struct Sink {}

fn (s Sink) take_unsigned(value u8) {}
fn (s Sink) take_signed(value i8) {}

fn invoke[T](sink T) {
	sink.take_unsigned(255)
	sink.take_signed(-128)
}

fn main() {
	invoke(Sink{})
	println("ok")
}
', 'ok'},
		TypeCheckerRuntimeCase{'good_generic_receiver_none_for_option', 'struct Sink {}

fn (s Sink) take(value ?int) {}

fn invoke[T](sink T) {
	sink.take(none)
}

fn main() {
	invoke(Sink{})
	println("ok")
}
', 'ok'},
		TypeCheckerRuntimeCase{'good_generic_receiver_variadic_spread_type', 'struct Sink {}

fn (s Sink) take(values ...int) {}

fn invoke[T](sink T, values []int) {
	sink.take(...values)
}

fn main() {
	invoke(Sink{}, [1, 2])
	println("ok")
}
', 'ok'},
		TypeCheckerRuntimeCase{'good_nested_bound_generic_method', 'struct Box[T] {
	value T
}

fn (b Box[T]) get[T]() T {
	return b.value
}

fn (b Box[T]) take[T](x T) T {
	return x
}

fn (b Box[T]) nested[T]() T {
	return b.take(b.get())
}

fn main() {
	println(Box[int]{
		value: 7
	}.nested())
}
', '7'},
		// A generic method on the open `Box[T]` receiver works for every instantiation.
		TypeCheckerRuntimeCase{'good_generic_method_instances', "struct Box[T] {\n\tval T\n}\nfn (b Box[T]) get() T {\n\treturn b.val\n}\nfn main() {\n\tbi := Box[int]{\n\t\tval: 42\n\t}\n\tbs := Box[string]{\n\t\tval: 'hi'\n\t}\n\tprintln(int_str(bi.get()))\n\tprintln(bs.get())\n}\n", '42\nhi'},
		TypeCheckerRuntimeCase{'good_generic_return_open_struct_param', 'struct Match[T] {\n\tvalue T\n\thas   bool\n}\nfn choose[T](use_second bool, first Match[T], second Match[T]) Match[T] {\n\tif use_second {\n\t\treturn second\n\t}\n\treturn first\n}\nfn (m Match[T]) or[T](other Match[T]) Match[T] {\n\tif m.has {\n\t\treturn m\n\t}\n\treturn other\n}\nfn main() {\n\ta := Match[int]{\n\t\tvalue: 1\n\t\thas: true\n\t}\n\tb := Match[int]{\n\t\tvalue: 2\n\t}\n\tprintln(int_str(choose(true, a, b).value))\n\tprintln(int_str(b.or(a).value))\n}\n', '2\n1'},
		// A bare generic literal (`Box{..}` / `&Box{..}`) specializes to the expected
		// concrete instance — and the heap literal must materialize the same concrete
		// C type (`Box_int`) as the value literal, not the bare template.
		TypeCheckerRuntimeCase{'good_generic_bare_value_and_heap_args', 'struct Box[T] {\n\tval T\n}\nfn take_val(b Box[int]) int {\n\treturn b.val\n}\nfn take_heap(b &Box[int]) int {\n\treturn b.val\n}\nfn main() {\n\tprintln(int_str(take_val(Box{\n\t\tval: 7\n\t}) + take_heap(&Box{\n\t\tval: 9\n\t})))\n}\n', '16'},
		TypeCheckerRuntimeCase{'good_bare_generic_literal_return', 'struct Box[T] {\n\tv T\n}\nfn make() Box[int] {\n\treturn Box{\n\t\tv: 7\n\t}\n}\nfn main() {\n\tprintln(int_str(make().v))\n}\n', '7'},
		TypeCheckerRuntimeCase{'good_bare_generic_literal_heap_return', 'struct Box[T] {\n\tv T\n}\nfn make() &Box[int] {\n\treturn &Box{\n\t\tv: 9\n\t}\n}\nfn main() {\n\tprintln(int_str(make().v))\n}\n', '9'},
		TypeCheckerRuntimeCase{'good_bare_generic_literal_multi_param', "struct Pair[L, R] {\n\tl L\n\tr R\n}\nfn make() Pair[string, int] {\n\treturn Pair{\n\t\tl: 'hi'\n\t\tr: 5\n\t}\n}\nfn main() {\n\tp := make()\n\tprintln(p.l)\n\tprintln(int_str(p.r))\n}\n", 'hi\n5'},
		// A positional bare generic literal whose value matches the concrete field type is
		// accepted and round-trips.
		TypeCheckerRuntimeCase{
			name:     'good_positional_generic_literal'
			source:   'struct Box[T] {\n\tv T\n}\nfn make() Box[int] {\n\treturn Box{5}\n}\nfn main() {\n\tprintln(int_str(make().v))\n}\n'
			expected: '5'
		},
		// A function returning a nested fixed array (`[2][3]int`, whose element is itself a
		// fixed array) must get a C return wrapper (functions cannot return raw arrays) and
		// the caller must type the result as the full nested array (`int[3][2]` round-trips
		// through parse_type), so the values survive the wrapper memcpy.
		TypeCheckerRuntimeCase{
			name:     'good_nested_fixed_array_return'
			source:   'fn make() [2][3]int {\n\tmut m := [2][3]int{}\n\tm[0][0] = 1\n\tm[0][1] = 2\n\tm[0][2] = 3\n\tm[1][0] = 4\n\tm[1][1] = 5\n\tm[1][2] = 6\n\treturn m\n}\nfn main() {\n\tr := make()\n\tprintln(int_str(r[0][0] + r[0][1] + r[0][2] + r[1][0] + r[1][1] + r[1][2]))\n}\n'
			expected: '21'
		},
		// Regression tests for the twelfth PR-review batch (vlang/v#27557).
		// A heap struct literal with POSITIONAL fields must emit positional C values, not a
		// `. = v` designator. For a *generic* heap literal the fields live under the concrete
		// instance key (`Box[int]`), so the per-index field lookup must use that, not the bare
		// `Box`; otherwise `arr << &Box[int]{1, 2}` generates invalid C like `(Box_int){. = 1}`.
		TypeCheckerRuntimeCase{
			name:     'good_positional_generic_heap_struct'
			source:   'struct Box[T] {\n\ta T\n\tb T\n}\nfn main() {\n\tmut arr := []&Box[int]{}\n\tarr << &Box[int]{1, 2}\n\tprintln(int_str(arr[0].a + arr[0].b))\n}\n'
			expected: '3'
		},
		// Non-generic positional heap literals keep working (no regression).
		TypeCheckerRuntimeCase{
			name:     'good_positional_heap_struct'
			source:   'struct Point {\n\tx int\n\ty int\n}\nfn main() {\n\tmut arr := []&Point{}\n\tarr << &Point{1, 2}\n\tprintln(int_str(arr[0].x + arr[0].y))\n}\n'
			expected: '3'
		},
		// A bare generic struct literal (`Box{..}`) inside an array literal whose expected type is
		// a concrete generic instance (`[]Box[int]`) must carry that concrete element type into the
		// array storage AND each element: the array literal emitter passes the element type as the
		// expected type per element so the element is emitted as `Box_int`, not the open `Box` (which
		// has no C type), and the storage and element agree. Covers the reviewer's return example plus
		// the argument and struct-field positions.
		TypeCheckerRuntimeCase{'good_generic_struct_array_literal_positions', "struct Box[T] {\n\tv T\n}\nfn first(a []Box[int]) int {\n\treturn a[0].v\n}\nstruct Holder {\n\titems []Box[int]\n}\nfn make() []Box[int] {\n\treturn [Box{\n\t\tv: 1\n\t}, Box{\n\t\tv: 2\n\t}]\n}\nfn main() {\n\tr := make()\n\ta := first([Box{\n\t\tv: 3\n\t}, Box{\n\t\tv: 4\n\t}])\n\th := Holder{\n\t\titems: [Box{\n\t\t\tv: 5\n\t\t}]\n\t}\n\tprintln(int_str(r[0].v + r[1].v) + ',' + int_str(a) + ',' + int_str(h.items[0].v))\n}\n", '3,3,5'},
		// Elements that only differ in spelling (a registered alias next to its base
		// type, one level down) are storage-identical, so the same slot must keep
		// compiling.
		TypeCheckerRuntimeCase{'good_generic_array_elem_alias_return', 'type NodeId = int\n\nfn take[T](rows [][]T) [][]NodeId {\n\treturn rows\n}\n\nfn main() {\n\trows := take([[1, 2], [3]])\n\tprintln(int_str(rows.len + rows[0].len))\n}\n', '4'},
		TypeCheckerRuntimeCase{'good_generic_array_elem_interface_field', 'interface HasId {\n\tid int\n}\n\nstruct WithId {\n\tid int\n}\n\nfn take[T](items []T) []HasId {\n\treturn items\n}\n\nfn main() {\n\tprintln(int_str(take([WithId{\n\t\tid: 7\n\t}])[0].id))\n}\n', '7'},
		TypeCheckerRuntimeCase{'good_generic_array_elem_interface_method', "interface Speaker {\n\tspeak() string\n}\n\nstruct Dog {}\n\nfn (d Dog) speak() string {\n\treturn 'woof'\n}\n\nfn take[T](items []T) []Speaker {\n\treturn items\n}\n\nfn main() {\n\tprintln(take([Dog{}])[0].speak())\n}\n", 'woof'},
		TypeCheckerRuntimeCase{'good_generic_array_elem_sum_variant', 'struct Foo {\n\tv int\n}\n\nstruct Bar {\n\tw int\n}\n\ntype FB = Bar | Foo\n\nfn take[T](items []T) []FB {\n\treturn items\n}\n\nfn main() {\n\tprintln(int_str(take([Foo{\n\t\tv: 3\n\t}]).len))\n}\n', '1'},
		// A method-value local retains its receiver when returned or appended to an array.
		TypeCheckerRuntimeCase{'good_method_value_local_return_escape', mv + 'fn make_callback(c Counter) fn () int {\n\tcb := c.report\n\treturn cb\n}\nfn main() {\n\tcb := make_callback(Counter{\n\t\tid: 1\n\t})\n\tprintln(int_str(cb()))\n}\n', '1'},
		TypeCheckerRuntimeCase{'good_method_value_local_append_escape', mv + 'fn collect(c Counter) []fn () int {\n\tmut arr := []fn () int{}\n\tcb := c.report\n\tarr << cb\n\treturn arr\n}\nfn main() {\n\tarr := collect(Counter{\n\t\tid: 2\n\t})\n\tprintln(int_str(arr[0]()))\n}\n', '2'},
		// A method-value local passed straight to a callback parameter does not escape and stays valid.
		TypeCheckerRuntimeCase{'good_method_value_local_direct_use', mv + 'fn invoke(cb fn () int) int {\n\treturn cb()\n}\nfn main() {\n\tc := Counter{\n\t\tid: 7\n\t}\n\tcb := c.report\n\tprintln(int_str(invoke(cb)))\n}\n', '7'},
		// Struct fields, array elements, and reassigned callback locals retain the
		// per-instance context when the method value escapes.
		TypeCheckerRuntimeCase{'good_method_value_struct_field_assign', mv + 'struct Holder {\nmut:\n\tcb fn () int\n}\nfn main() {\n\tc := Counter{\n\t\tid: 5\n\t}\n\tmut h := Holder{}\n\th.cb = c.report\n\tprintln(int_str(h.cb()))\n}\n', '5'},
		TypeCheckerRuntimeCase{'good_method_value_index_assign', mv + 'fn main() {\n\tc := Counter{\n\t\tid: 6\n\t}\n\tmut cbs := unsafe { []fn () int{len: 1} }\n\tcbs[0] = c.report\n\tprintln(int_str(cbs[0]()))\n}\n', '6'},
		TypeCheckerRuntimeCase{'good_method_value_local_eq_then_return_escape', mv + 'fn dummy() int {\n\treturn 0\n}\nfn make_callback(c Counter) fn () int {\n\tmut cb := dummy\n\tcb = c.report\n\treturn cb\n}\nfn main() {\n\tcb := make_callback(Counter{\n\t\tid: 7\n\t})\n\tprintln(int_str(cb()))\n}\n', '7'},
		// Assigning a method value to a local (including reassignment) and passing it straight to a
		// callback parameter does not escape, so it stays valid.
		TypeCheckerRuntimeCase{'good_method_value_local_assign_direct_use', mv + 'fn invoke(cb fn () int) int {\n\treturn cb()\n}\nfn main() {\n\tc := Counter{\n\t\tid: 7\n\t}\n\tmut cb := c.report\n\tcb = c.report\n\tprintln(int_str(invoke(cb)))\n}\n', '7'},
		TypeCheckerRuntimeCase{'good_interface_method_value_struct_field_escape', iface_mv + 'fn main() {\n\tr := Runner(Job{\n\t\tid: 8\n\t})\n\th := Holder{\n\t\tcb: r.run\n\t}\n\tprintln(int_str(h.cb()))\n}\n', '8'},
		TypeCheckerRuntimeCase{'good_interface_method_value_struct_field_assign', iface_mv + 'fn main() {\n\tr := Runner(Job{\n\t\tid: 9\n\t})\n\tmut h := Holder{}\n\th.cb = r.run\n\tprintln(int_str(h.cb()))\n}\n', '9'},
		TypeCheckerRuntimeCase{'good_interface_method_value_direct_callback', iface_mv + 'fn invoke(cb fn () int) int {\n\treturn cb()\n}\n\nfn main() {\n\tr := Runner(Job{\n\t\tid: 7\n\t})\n\tprintln(int_str(invoke(r.run)))\n}\n', '7'},
		TypeCheckerRuntimeCase{'good_interface_method_value_captured_alias_return', iface_mv + 'fn escape(r Runner) fn () int {\n\tcb := r.run\n\treturn fn [cb] () fn () int {\n\t\treturn cb\n\t}()\n}\n\nfn main() {\n\tcb := escape(Runner(Job{\n\t\tid: 10\n\t}))\n\tprintln(int_str(cb()))\n}\n', '10'},
		TypeCheckerRuntimeCase{'good_interface_method_value_fn_literal_local_scoped', iface_mv + 'fn plain() int {\n\treturn 11\n}\n\nfn outer(cb fn () int) fn () int {\n\t_ = fn () {\n\t\tr := Runner(Job{\n\t\t\tid: 5\n\t\t})\n\t\tinner_cb := r.run\n\t\t_ = inner_cb\n\t}\n\treturn cb\n}\n\nfn main() {\n\tf := outer(plain)\n\tprintln(int_str(f()))\n}\n', '11'},
		TypeCheckerRuntimeCase{'good_interface_method_value_lambda_local_scoped', iface_mv + 'fn plain() int {\n\treturn 13\n}\n\nfn call(cb fn ()) {\n\tcb()\n}\n\nfn outer(cb fn () int) fn () int {\n\tcall(|| {\n\t\tinner_cb := Runner(Job{\n\t\t\tid: 7\n\t\t}).run\n\t\t_ = inner_cb\n\t})\n\treturn cb\n}\n\nfn main() {\n\tf := outer(plain)\n\tprintln(int_str(f()))\n}\n', '13'},
		// A method value on a concrete generic receiver resolves the open `Box[T].get`,
		// types the value, and codegen materialises the `Box_int__get` wrapper.
		TypeCheckerRuntimeCase{'good_generic_receiver_method_value', 'struct Box[T] {\n\tv T\n}\nfn (b Box[T]) get() T {\n\treturn b.v\n}\nfn run(cb fn () int) int {\n\treturn cb()\n}\nfn main() {\n\tb := Box[int]{\n\t\tv: 7\n\t}\n\tprintln(int_str(run(b.get)))\n}\n', '7'},
		// A V function passed to a parameter whose type is a `fn`-type *alias* keeps the
		// function pointer (not `(void*)`).
		TypeCheckerRuntimeCase{'good_fn_type_alias_callback', 'type Cb = fn () int\nfn run(cb Cb) int {\n\treturn cb()\n}\nfn five() int {\n\treturn 5\n}\nfn main() {\n\tprintln(int_str(run(five)))\n}\n', '5'},
		// A method value passed through a function-type *alias* parameter (`type Cb = fn ()`)
		// must be cast to the generated `_fn_ptr_*` typedef, not `(void*)` (which strict C
		// rejects for a function pointer). `fn_type_from` unwraps the alias.
		TypeCheckerRuntimeCase{'good_method_value_fn_alias', "struct Game {\n\tscore int\n}\nfn (g Game) draw() {\n\tprintln('drawing')\n}\ntype Cb = fn ()\nfn run(cb Cb) {\n\tcb()\n}\nfn main() {\n\tg := Game{\n\t\tscore: 5\n\t}\n\trun(g.draw)\n}\n", 'drawing'},
		// Regression tests for the eleventh PR-review batch (vlang/v#27557).
		// Each stored method value owns a per-instance receiver context, so callbacks
		// appended from the same evaluation site keep distinct receivers.
		TypeCheckerRuntimeCase{'good_method_value_array_append', 'struct Counter {\n\tid int\n}\nfn (c Counter) report() int {\n\treturn c.id\n}\nfn main() {\n\tmut cbs := []fn () int{}\n\tfor i in 0 .. 3 {\n\t\tc := Counter{\n\t\t\tid: i * 10\n\t\t}\n\t\tcbs << c.report\n\t}\n\tprintln(int_str(cbs[0]()) + "," + int_str(cbs[1]()) + "," + int_str(cbs[2]()))\n}\n', '0,10,20'},
		// Array literals retain their bound receivers too.
		TypeCheckerRuntimeCase{'good_method_value_array_literal', 'struct Counter {\n\tid int\n}\nfn (c Counter) report() int {\n\treturn c.id\n}\nfn main() {\n\ta := Counter{\n\t\tid: 1\n\t}\n\tb := Counter{\n\t\tid: 2\n\t}\n\tcbs := [a.report, b.report]\n\tprintln(int_str(cbs[0]()) + "," + int_str(cbs[1]()))\n}\n', '1,2'},
		// The supported single-use forms still work: a method value passed directly as a
		// callback argument, and an `arr << int` append / `int << int` shift are not flagged.
		// 7 + 2 (xs has [1, 4]) = 9
		TypeCheckerRuntimeCase{'good_method_value_immediate_after_guard', 'struct Counter {\n\tid int\n}\nfn (c Counter) report() int {\n\treturn c.id\n}\nfn run(cb fn () int) int {\n\treturn cb()\n}\nfn main() {\n\tc := Counter{\n\t\tid: 7\n\t}\n\tmut xs := [1]\n\txs << (2 << 1)\n\tprintln(int_str(run(c.report) + xs.len))\n}\n', '9'},
		// A generic-receiver method with a function-type parameter substitutes the type params
		// inside the signature, so `Box[string].apply` expects `fn (string) int`, and a matching
		// callback is accepted and emitted with the right fn-pointer type.
		TypeCheckerRuntimeCase{'good_generic_method_fn_type_param', "struct Box[T] {\n\tv T\n}\nfn (b Box[T]) apply(cb fn (T) int) int {\n\treturn cb(b.v)\n}\nfn slen(s string) int {\n\treturn s.len\n}\nfn main() {\n\tb := Box[string]{\n\t\tv: 'hello'\n\t}\n\tprintln(int_str(b.apply(slen)))\n}\n", '5'},
		// The same substitution also handles named parameters inside the callback type:
		// `fn (x T) int` specializes the type part to `fn (int) int`.
		TypeCheckerRuntimeCase{'good_generic_fn_named_callback_param', 'fn run[T](cb fn (x T) int, v T) int {\n\treturn cb(v)\n}\nfn inc(x int) int {\n\treturn x + 1\n}\nfn main() {\n\tprintln(int_str(run(inc, 4)))\n}\n', '5'},
		// Escaped method values carry durable receiver contexts when returned from
		// factories or stored in struct fields.
		TypeCheckerRuntimeCase{'good_method_value_return_escape', 'struct Counter {\n\tid int\n}\nfn (c Counter) report() int {\n\treturn c.id\n}\nfn make_callback(c Counter) fn () int {\n\treturn c.report\n}\nfn main() {\n\tcb := make_callback(Counter{\n\t\tid: 1\n\t})\n\tprintln(int_str(cb()))\n}\n', '1'},
		TypeCheckerRuntimeCase{'good_method_value_struct_field_escape', 'struct Counter {\n\tid int\n}\nfn (c Counter) report() int {\n\treturn c.id\n}\nstruct Engine {\n\tcb fn () int\n}\nfn main() {\n\te := Engine{\n\t\tcb: Counter{\n\t\t\tid: 2\n\t\t}.report\n\t}\n\tprintln(int_str(e.cb()))\n}\n', '2'},
	]
}

fn test_pointer_assignments_and_escaping_aliases() {
	run_value_flow_cases(pointer_assignment_cases())
}

fn pointer_assignment_cases() []TypeCheckerRuntimeCase {
	mv := 'struct Counter {\n\tid int\n}\nfn (c Counter) report() int {\n\treturn c.id\n}\nfn plain() int {\n\treturn 0\n}\n'
	return [
		// Correct fixed-array length is accepted and round-trips.
		TypeCheckerRuntimeCase{'good_fixed_array_arg_len', 'fn take4(a [4]int) int {\n\treturn a[0] + a[1] + a[2] + a[3]\n}\nfn main() {\n\tprintln(int_str(take4([10, 20, 30, 40])))\n}\n', '100'},
		// Bare array literals are dynamic `[]T`, so different-length branches are fine.
		TypeCheckerRuntimeCase{'good_if_branch_array_literal_len', 'fn main() {\n\tc := true\n\tx := if c { [1, 2, 3] } else { [4, 5] }\n\tprintln(int_str(x.len))\n}\n', '3'},
		// `return if cond { ... } else { ... }` with fixed-array-const branches must
		// coerce each branch to the dynamic `[]T` return type (like a plain return and
		// the `return match` path), not return the bare C fixed array.
		TypeCheckerRuntimeCase{'good_return_if_fixed_const', 'const wp3 = [1, 2, 3]\nconst wp2 = [4, 5]\nfn pick(c bool) []int {\n\treturn if c { wp3 } else { wp2 }\n}\nfn main() {\n\tprintln(int_str(pick(true).len + pick(false).len))\n}\n', '5'},
		TypeCheckerRuntimeCase{'good_return_if_array_literal', 'fn pick(c bool) []int {\n\treturn if c { [1, 2, 3] } else { [4, 5] }\n}\nfn main() {\n\tprintln(int_str(pick(true).len + pick(false).len))\n}\n', '5'},
		// Struct field `[segs + 1]f32` was emitted as `void verts[4]` (element lost,
		// size = segs); it must be `[5]f32` with `.len == 5`.
		// Regression tests: a const-expression fixed-array length must work as a STRUCT
		// FIELD type (not only as a literal) and must fold whether or not the operators
		// are spaced (`segs+1` as well as `segs + 1`).
		TypeCheckerRuntimeCase{'good_const_expr_fixed_array_field', 'const segs = 4\nstruct Mesh {\n\tverts [segs + 1]f32\n}\nfn main() {\n\tm := Mesh{}\n\tprintln(int_str(m.verts.len))\n}\n', '5'},
		// Spaced, unspaced, and nested const-expression sizes all fold to a literal.
		TypeCheckerRuntimeCase{'good_const_expr_fixed_array_forms', 'const segs = 3\nconst mult = 2\nfn main() {\n\ta := [segs + 1]int{}\n\tb := [segs+1]int{}\n\tc := [segs * mult]int{}\n\td := [segs - 1]int{}\n\te := [segs * mult + 1]int{}\n\tprintln(int_str(a.len + b.len + c.len + d.len + e.len))\n}\n', '23'},
		// Const fixed-array lengths may use shifts and bitwise operators, in both the string
		// evaluator (recovered length text) and the AST const evaluator (`const n = 1 << 2`).
		// `1 << 2`=4, `8 >> 1`=4, `3 | 4`=7, `0xF & 6`=6, `(1 << 3) + 2`=10, `16 >> 2 << 1`=8.
		// 4 + 4 + 4 + 7 + 6 + 10 + 8 = 43
		TypeCheckerRuntimeCase{'good_shift_bitwise_fixed_array_len', 'const shift_amt = 1 << 2\nconst my_mask = 0xF & 6\nfn main() {\n\ta := [1 << 2]int{}\n\tb := [shift_amt]int{}\n\tc := [8 >> 1]int{}\n\td := [3 | 4]int{}\n\te := [my_mask]int{}\n\tf := [(1 << 3) + 2]int{}\n\tg := [16 >> 2 << 1]int{}\n\tprintln(int_str(a.len + b.len + c.len + d.len + e.len + f.len + g.len))\n}\n', '43'},
		// A function returning a fixed array of structs gets a C return wrapper (emitted after
		// the struct is defined), so it compiles and round-trips instead of emitting a raw
		// `Array_fixed_Foo_2` return type C rejects.
		TypeCheckerRuntimeCase{'good_fixed_array_struct_return', 'struct Foo {\n\tx int\n}\nfn make() [2]Foo {\n\treturn [Foo{\n\t\tx: 1\n\t}, Foo{\n\t\tx: 2\n\t}]!\n}\nfn main() {\n\tr := make()\n\tprintln(int_str(r[0].x + r[1].x))\n}\n', '3'},
		// Likewise a fixed array of `string` returns through a wrapper.
		TypeCheckerRuntimeCase{'good_fixed_array_string_return', "fn make() [2]string {\n\treturn ['hi', 'yo']!\n}\nfn main() {\n\tr := make()\n\tprintln(r[0] + r[1])\n}\n", 'hiyo'},
		// A fixed array whose length is a const round-trips through the checker as the postfix name
		// `int[seg_count]`. The transform's fixed-array predicate (now const-aware) folds `.len` to the
		// constant instead of emitting a struct field access on the C array, and parse_type treats the
		// builtin-base postfix as a fixed array (not a bogus generic), so the decl uses memcpy.
		TypeCheckerRuntimeCase{'good_const_len_fixed_array_call_len', 'const seg_count = 3\nfn f() [seg_count]int {\n\tmut r := [seg_count]int{}\n\treturn r\n}\nfn main() {\n\tprintln(int_str(f().len))\n}\n', '3'},
		TypeCheckerRuntimeCase{'good_const_len_fixed_array_decl_len', "const seg_count = 3\nfn f() [seg_count]int {\n\tmut r := [seg_count]int{}\n\tr[0] = 10\n\treturn r\n}\nfn main() {\n\ta := f()\n\tprintln(int_str(a[0]) + ',' + int_str(a.len))\n}\n", '10,3'},
		// An expression length (`[segs + 1]int`) likewise folds, iterates, and indexes correctly.
		TypeCheckerRuntimeCase{'good_expr_len_fixed_array', "const segs = 2\nfn f() [segs + 1]int {\n\tmut r := [segs + 1]int{}\n\tr[0] = 5\n\tr[1] = 6\n\tr[2] = 7\n\treturn r\n}\nfn main() {\n\ta := f()\n\tmut sum := 0\n\tfor x in a {\n\t\tsum += x\n\t}\n\tprintln(int_str(a.len) + ',' + int_str(a[1]) + ',' + int_str(sum))\n}\n", '3,6,18'},
		// Regression tests for the post-PR review fixes: const-expression fixed-array
		// lengths must be folded to a literal (not c_name-mangled into `segs_+_1`), and the
		// `[]thread T.wait()` helper name must sanitize a pointer payload C type (`Foo*`).
		// `[segs + 1]f32` must emit `[5]` for both the array dimension and `.len`.
		TypeCheckerRuntimeCase{
			name:     'good_const_expr_fixed_array_len'
			source:   'const segs = 4\nfn main() {\n\tmut x := [segs + 1]f32{}\n\tx[0] = 1.5\n\tx[segs] = 2.5\n\tprintln(int_str(x.len))\n\tprintln(int_str(int(x[0] + x[segs])))\n}\n'
			expected: '5\n4'
		},
		// `[]thread &Foo.wait()` returns `[]&Foo`; the wait helper symbol must not contain
		// the `*` from the `Foo*` payload C type.
		TypeCheckerRuntimeCase{
			name:     'good_thread_ptr_payload_wait'
			source:   'struct Foo {\n\tx int\n}\nfn work(n int) &Foo {\n\treturn &Foo{\n\t\tx: n\n\t}\n}\nfn main() {\n\tmut threads := []thread &Foo{}\n\tthreads << spawn work(40)\n\tthreads << spawn work(2)\n\tresults := threads.wait()\n\tmut sum := 0\n\tfor r in results {\n\t\tsum += r.x\n\t}\n\tprintln(int_str(sum))\n}\n'
			expected: '42'
		},
		// A bare heap generic literal (`&Box{v: 1}` where `&Box[int]` is expected) must read its
		// omitted-field defaults from the concrete instance key: monomorphization drops the bare `Box`
		// entry, so an omitted `items []T` needs its `array_new` default or the field has invalid
		// zeroed array metadata (here a later append would silently drop the elements).
		TypeCheckerRuntimeCase{
			name:     'good_heap_generic_omitted_array_default'
			source:   "struct Box[T] {\n\tv T\nmut:\n\titems []T\n}\nfn make() &Box[int] {\n\treturn &Box{\n\t\tv: 1\n\t}\n}\nfn main() {\n\tmut b := make()\n\tb.items << 10\n\tb.items << 20\n\tprintln(int_str(b.v) + ',' + int_str(b.items.len) + ',' + int_str(b.items[0]) + ',' + int_str(b.items[1]))\n}\n"
			expected: '1,2,10,20'
		},
		// `[]thread T.wait()` recovers the spawned return type from the thread name; a fixed-array
		// return with a non-decimal length (`[0x10]u8`) must reconstruct the same `_v_ret_*` wrapper
		// ABI type the spawn wrapper stored, not a bogus generic application of `u8`.
		TypeCheckerRuntimeCase{
			name:     'good_thread_wait_nondecimal_fixed_array'
			source:   "fn work() [0x10]u8 {\n\tmut r := [0x10]u8{}\n\tr[0] = 42\n\tr[15] = 7\n\treturn r\n}\nfn main() {\n\tmut threads := []thread [0x10]u8{}\n\tthreads << spawn work()\n\tresults := threads.wait()\n\tprintln(int_str(results[0][0]) + ',' + int_str(results[0][15]))\n}\n"
			expected: '42,7'
		},
		// A const-expression fixed-array length using `/` and `%` (and mixed precedence)
		// must fold to the right literal, not mangle the raw expression into an identifier:
		// `segs / 2` = 4, `segs % 3` = 2, `segs * 2 + 1` = 17, `segs / 2 * 2` = 8.
		// 4 + 2 + 17 + 8 = 31
		TypeCheckerRuntimeCase{'good_const_expr_fixed_array_divmod', 'const segs = 8\nstruct Buf {\n\ta [segs / 2]u8\n\tb [segs % 3]u8\n\tc [segs * 2 + 1]u8\n\td [segs / 2 * 2]u8\n}\nfn main() {\n\tx := Buf{}\n\tprintln(int_str(x.a.len + x.b.len + x.c.len + x.d.len))\n}\n', '31'},
		// 4 + 4 + 8 = 16
		TypeCheckerRuntimeCase{'good_unsigned_shift_fixed_array_len', 'const shamt = 16 >>> 2\nfn main() {\n\ta := [8 >>> 1]int{}\n\tb := [shamt]int{}\n\tc := [(1 << 5) >>> 2]int{}\n\tprintln(int_str(a.len + b.len + c.len))\n}\n', '16'},
		// 6 + 6 + 8 + 14 = 34
		TypeCheckerRuntimeCase{'good_non_decimal_const_fixed_array_len', 'const flags = 0b1010 | 0b0100\nfn main() {\n\ta := [0xF & 6]int{}\n\tb := [0b1100 >> 1]int{}\n\tc := [0o17 & 8]int{}\n\td := [flags]int{}\n\tprintln(int_str(a.len + b.len + c.len + d.len))\n}\n', '34'},
		// The string length evaluator folds with the same operator precedence as the v3 parser
		// and AST const evaluator. Shifts share product precedence, so `1 << 2 + 1` is
		// `(1 << 2) + 1` = 5 whether the length is recovered from a const's source text or a
		// literal expression. Both must agree, or the literal check and C dimension diverge.
		// 5 + 5 + 5 = 15
		TypeCheckerRuntimeCase{'good_shift_add_precedence_fixed_array_len', 'const seg_count = 1 << 2 + 1\nfn main() {\n\ta := [1 << 2 + 1]u8{}\n\tb := [seg_count]u8{}\n\tc := [1 + 2 << 1]u8{}\n\tprintln(int_str(a.len + b.len + c.len))\n}\n', '15'},
		// An fn-pointer type whose return is a non-early fixed array (`string`/struct element) gets
		// a return-wrapper struct. The wrapper is forward-declared before the fn-pointer typedef and
		// completed after the element type, so the C compiles; the wrapped value is unwrapped to
		// `.ret_arr` at the indirect call, whether the callback is reached through a param or a
		// struct field.
		TypeCheckerRuntimeCase{'good_fn_ptr_returns_fixed_string_array', "type MakeArr = fn () [2]string\nfn mk() [2]string {\n\treturn ['hi', 'there']!\n}\nfn run(f MakeArr) string {\n\tr := f()\n\treturn r[0]\n}\nstruct Holder {\n\tf MakeArr\n}\nfn main() {\n\th := Holder{\n\t\tf: mk\n\t}\n\tprintln(run(mk) + h.f()[1])\n}\n", 'hithere'},
		TypeCheckerRuntimeCase{'good_fn_ptr_returns_fixed_struct_array', 'struct P {\n\tx int\n}\ntype MakeP = fn () [2]P\nfn mkp() [2]P {\n\treturn [P{\n\t\tx: 3\n\t}, P{\n\t\tx: 4\n\t}]!\n}\nfn runp(f MakeP) int {\n\tr := f()\n\treturn r[0].x + r[1].x\n}\nfn main() {\n\tprintln(int_str(runp(mkp)))\n}\n', '7'},
		// Regression tests for the seventh PR-review batch (vlang/v#27557).
		// A parenthesized const fixed-array length must fold by ignoring operators inside the
		// parentheses: `2 * (segs + 1)` is 10 (not split at the inner `+`), `(segs + 2) / 2`
		// is 5, so the array dimensions are real numbers, not mangled raw text.
		// 10 + 3 = 13
		TypeCheckerRuntimeCase{
			name:     'good_paren_const_fixed_array_len'
			source:   'const segs = 4\nfn main() {\n\ta := [2 * (segs + 1)]int{}\n\tb := [(segs + 2) / 2]int{}\n\tprintln(int_str(a.len + b.len))\n}\n'
			expected: '13'
		},
		// A generic method whose signature mentions the receiver type (`Box[T].clone() Box[T]`)
		// must resolve, on `Box[int]`, to the concrete `Box[int]` return (not the bare `Box`
		// the collapsed open signature would yield), so the caller types and codegens correctly.
		TypeCheckerRuntimeCase{
			name:     'good_generic_method_returns_receiver'
			source:   'struct Box[T] {\n\tv T\n}\nfn (b Box[T]) clone() Box[T] {\n\treturn Box[T]{\n\t\tv: b.v\n\t}\n}\nfn (b Box[T]) get() T {\n\treturn b.v\n}\nfn main() {\n\tb := Box[int]{\n\t\tv: 9\n\t}\n\tc := b.clone()\n\tprintln(int_str(c.get()))\n}\n'
			expected: '9'
		},
		// An operator overload on a generic struct is specialized only for instances whose
		// operator is actually used: `Box[NoPlus]` is merely stored (its `+` is never applied),
		// so the unused `Box[NoPlus].+` body — which would do `NoPlus + NoPlus` — is not
		// emitted, while `Box[int] + Box[int]` is.
		TypeCheckerRuntimeCase{
			name:     'good_operator_specialization_gated'
			source:   "struct Box[T] {\n\tv T\n}\nfn (a Box[T]) + (b Box[T]) Box[T] {\n\treturn Box[T]{\n\t\tv: a.v + b.v\n\t}\n}\nstruct NoPlus {\n\tname string\n}\nfn main() {\n\tx := Box[int]{\n\t\tv: 1\n\t}\n\ty := Box[int]{\n\t\tv: 2\n\t}\n\tz := x + y\n\tprintln(int_str(z.v))\n\tw := Box[NoPlus]{\n\t\tv: NoPlus{\n\t\t\tname: 'hi'\n\t\t}\n\t}\n\tprintln(w.v.name)\n}\n"
			expected: '3\nhi'
		},
		// A concrete generic with multiple arguments including a later pointer argument
		// (`Pair[int, &Node]`) must parse as a generic instance, not a fixed array: the `&` only
		// leads a type argument because of the preceding comma, so a comma-bearing bracket is never
		// a fixed-array length (which is always a single integer expression).
		TypeCheckerRuntimeCase{'good_generic_multi_arg_pointer', 'struct Node {\n\tval int\n}\nstruct Pair[A, B] {\n\tfirst  A\n\tsecond B\n}\nfn main() {\n\tn := Node{\n\t\tval: 5\n\t}\n\tp := Pair[int, &Node]{\n\t\tfirst:  1\n\t\tsecond: &n\n\t}\n\tprintln(int_str(p.first + p.second.val))\n}\n', '6'},
		// A whole-value assignment between two heaped locals (both moved to `&T` because their
		// addresses escape) must copy the value through the pointers (`*v = *w`), not alias `w`'s
		// object. Here `v = w` then mutating `w` must leave the first returned pointer at w's old value.
		TypeCheckerRuntimeCase{'good_heaped_local_whole_value_assign', "struct Box {\nmut:\n\tx int\n}\nfn split() (&Box, &Box) {\n\tmut v := Box{\n\t\tx: 1\n\t}\n\tmut w := Box{\n\t\tx: 2\n\t}\n\tp := &v\n\tq := &w\n\tv = w\n\tw.x = 100\n\treturn p, q\n}\nfn main() {\n\ta, b := split()\n\tprintln(int_str(a.x) + ',' + int_str(b.x))\n}\n", '2,100'},
		// A method value returned through the branch that does not replace it keeps its receiver.
		TypeCheckerRuntimeCase{'good_method_value_conditional_reassign_escape', mv + 'fn build_cb(c Counter, cond bool) fn () int {\n\tmut cb := c.report\n\tif cond {\n\t\tcb = plain\n\t}\n\treturn cb\n}\nfn main() {\n\tmethod_cb := build_cb(Counter{\n\t\tid: 1\n\t}, false)\n\tplain_cb := build_cb(Counter{\n\t\tid: 2\n\t}, true)\n\tprintln(int_str(method_cb()))\n\tprintln(int_str(plain_cb()))\n}\n', '1\n0'},
		// An unconditional reassignment to a non-method value dominates the later use, so the marker
		// is cleared and the (now plain) callback is accepted.
		TypeCheckerRuntimeCase{'good_method_value_unconditional_reassign', mv + 'fn build_cb(c Counter) int {\n\tmut cb := c.report\n\tcb = plain\n\treturn cb()\n}\nfn main() {\n\tprintln(int_str(build_cb(Counter{\n\t\tid: 1\n\t})))\n}\n', '0'},
		// The escape prepass must only heap-move a local whose address is *actually returned*. A
		// pointer that merely appears in a consuming expression (comparison/boolean here, or a deref)
		// does not escape, so its source local must stay a plain value — otherwise codegen reads it as
		// an `int*` in the integer comparison and the result is wrong. `return p == p && v == 1` and
		// `return *p` both keep `v` on the stack.
		TypeCheckerRuntimeCase{'good_escape_only_returned_pointer', "fn check() bool {\n\tmut v := 1\n\tp := &v\n\treturn p == p && v == 1\n}\nfn deref() int {\n\tmut v := 3\n\tp := &v\n\tv = 8\n\treturn *p\n}\nfn main() {\n\tprintln(check().str() + ',' + int_str(deref()))\n}\n", 'true,8'},
		// A pointer that *is* returned (directly, and inside a returned aggregate) must still heap-move
		// its source local, so the returned pointer observes mutations made after the address was taken.
		TypeCheckerRuntimeCase{'good_escape_returned_pointer_and_aggregate', "fn direct() &int {\n\tmut v := 10\n\tp := &v\n\tv += 5\n\treturn p\n}\nfn aggregate() []&int {\n\tmut v := 7\n\tp := &v\n\tv = 9\n\treturn [p]\n}\nfn main() {\n\tarr := aggregate()\n\tprintln(int_str(*direct()) + ',' + int_str(*arr[0]))\n}\n", '15,9'},
		// An optional fixed-array return (`?[N]T`) with a pending `defer` routes through the deferred
		// return path; that path must apply the same temp + memcpy handling as the direct path (the
		// `.value` member is a fixed array and cannot be set via a compound literal), so the array value
		// is preserved instead of being dropped to `{.ok = false}`.
		TypeCheckerRuntimeCase{'good_optional_fixed_array_return_with_defer', "fn f() ?[2]int {\n\tdefer {\n\t\t_ := 0\n\t}\n\treturn [1, 2]!\n}\nfn main() {\n\ta := f() or { [0, 0]! }\n\tprintln(int_str(a[0]) + ',' + int_str(a[1]))\n}\n", '1,2'},
		// A local pointer initialized from a call must not be treated as an alias of the first
		// same-pointee pointer argument: the callee can return another argument. Here `choose` returns
		// `&y`, so returning `p` must not heap-copy `x`.
		TypeCheckerRuntimeCase{'good_call_return_pointer_alias_not_inferred', 'struct Box {\nmut:\n\tx int\n}\nfn choose(a &Box, b &Box) &Box {\n\t_ = a\n\treturn b\n}\nfn leak() &Box {\n\tmut x := Box{\n\t\tx: 1\n\t}\n\tmut y := Box{\n\t\tx: 2\n\t}\n\tp := choose(&x, &y)\n\treturn p\n}\nfn main() {\n\tb := leak()\n\tprintln(int_str(b.x))\n}\n', '2'},
		// Reassigning a local pointer updates the stack-local alias source used when the pointer
		// escapes. Returning `p` after `p = &y` must heap-copy `y`, not the initializer's `x`.
		TypeCheckerRuntimeCase{'good_reassigned_pointer_alias_source', 'struct Box {\nmut:\n\tx int\n}\nfn leak() &Box {\n\tmut x := Box{\n\t\tx: 1\n\t}\n\tmut y := Box{\n\t\tx: 2\n\t}\n\tmut p := &x\n\tp = &y\n\treturn p\n}\nfn main() {\n\tb := leak()\n\tprintln(int_str(b.x))\n}\n', '2'},
		// Returning a pointer alias inside a child scope must copy through the pointer itself even
		// when another aggregate local is present in that scope.
		TypeCheckerRuntimeCase{'good_returned_pointer_alias_child_scope', 'struct Box {\nmut:\n\tx int\n}\nfn leak() &Box {\n\tmut a := Box{\n\t\tx: 1\n\t}\n\tp := &a\n\ta.x = 2\n\t{\n\t\tmut inner := Box{\n\t\t\tx: 9\n\t\t}\n\t\tinner.x = 10\n\t\treturn p\n\t}\n}\nfn main() {\n\tb := leak()\n\tprintln(int_str(b.x))\n}\n', '2'},
		// A pointer alias of a mut parameter already points at caller-owned storage. Returning the
		// alias must preserve that identity instead of heap-copying the current pointee.
		TypeCheckerRuntimeCase{'good_returned_mut_param_pointer_alias_identity', 'fn keep[T](mut x T) &T {\n\tp := &x\n\treturn p\n}\nfn main() {\n\tmut n := 1\n\tp := keep[int](mut n)\n\tunsafe {\n\t\t*p = 7\n\t}\n\tprintln(int_str(n))\n}\n', '7'},
		TypeCheckerRuntimeCase{'function_defer_runs_each_loop_execution', '__global hit int\n\nfn run() {\n\tfor _ in 0 .. 3 {\n\t\tdefer(fn) {\n\t\t\thit += 100\n\t\t}\n\t}\n}\n\nfn main() {\n\trun()\n\tprintln(int_str(hit))\n}\n', '300'},
		// An interface-returning function with a pending `defer` saves its return value into a temp
		// before running the defers. That temp must hold the boxed interface value (`_typ`/`_object`),
		// not a zeroed `(Iface){0}`; otherwise the later dynamic dispatch panics. The boxing must match
		// the direct (defer-free) return path.
		TypeCheckerRuntimeCase{'good_interface_return_with_defer', 'interface Speaker {\n\tspeak() int\n}\nstruct Dog {\n\tvolume int\n}\nfn (d Dog) speak() int {\n\treturn d.volume\n}\nfn make() Speaker {\n\tdefer {\n\t\t_ := 0\n\t}\n\treturn Dog{\n\t\tvolume: 42\n\t}\n}\nfn main() {\n\ts := make()\n\tprintln(int_str(s.speak()))\n}\n', '42'},
		// A local whose address escapes (returned via a pointer) is moved to the heap, so the local is
		// now a `&T`. Its compound (`v += 1`) and postfix (`v++`) mutations must store through the
		// pointer (`*v += 1`, `(*v)++`), not perform pointer arithmetic; the returned pointer reflects
		// the mutated value.
		TypeCheckerRuntimeCase{'good_heaped_local_compound_mutation', "fn compound() int {\n\tmut v := 1\n\tp := &v\n\tv += 1\n\treturn *p\n}\nfn postfix() int {\n\tmut v := 5\n\tp := &v\n\tv++\n\tv++\n\treturn *p\n}\nfn main() {\n\tprintln(int_str(compound()) + ',' + int_str(postfix()))\n}\n", '2,7'},
		TypeCheckerRuntimeCase{'good_defer_result_prefixed_local', 'fn f() int {\n\t__v_defer_result := 7\n\t__v_defer_result_value := 8\n\treturn __v_defer_result + __v_defer_result_value\n}\nfn main() {\n\tprintln(int_str(f()))\n}\n', '15'},
		TypeCheckerRuntimeCase{'good_defer_result_value', 'fn f() int {\n\tdefer {\n\t\tprintln(int_str($res()))\n\t}\n\treturn 9\n}\nfn main() {\n\tprintln(int_str(f()))\n}\n', '9\n9'},
		TypeCheckerRuntimeCase{'good_indexed_defer_result_value', 'fn f() (int, int) {\n\tdefer {\n\t\tprintln(int_str($res(1)))\n\t}\n\treturn 4, 5\n}\nfn main() {\n\ta, b := f()\n\tprintln(int_str(a) + "," + int_str(b))\n}\n', '5\n4,5'},
		// A value local whose address escapes (`p := &v` with `p` returned) is moved to the heap at
		// its declaration, so a mutation between the alias and the return is observed by the caller —
		// matching V's auto-heap semantics. Copying eagerly at `p := &v` returned stale data (x == 1).
		TypeCheckerRuntimeCase{
			name:     'good_escaped_pointer_alias_mutation'
			source:   'struct Box {\nmut:\n\tx int\n}\nfn make() &Box {\n\tmut v := Box{\n\t\tx: 1\n\t}\n\tp := &v\n\tv.x = 2\n\treturn p\n}\nfn main() {\n\tb := make()\n\tprintln(int_str(b.x))\n}\n'
			expected: '2'
		},
		// A static-method call returning a fixed array (`Type.make() [N]T`) is lowered to a selector
		// whose base is a type, not a receiver value; its `_v_ret_*` wrapper must still be unwrapped to
		// `.ret_arr`, so the assignment/indexing below sees the array, not the wrapper struct.
		TypeCheckerRuntimeCase{
			name:     'good_static_method_fixed_array_return'
			source:   'struct Maker {}\nfn Maker.make() [3]int {\n\treturn [10, 20, 30]!\n}\nfn main() {\n\ta := Maker.make()\n\tprintln(int_str(a[0] + a[1] + a[2]))\n}\n'
			expected: '60'
		},
		// An escaping pointer returned through a copy (`p := &v; q := p; return q`) must still move
		// `v` to the heap, so a mutation after the alias is seen by the caller (not a dangling stack
		// pointer). The pointer-alias chain is followed when deciding what escapes.
		TypeCheckerRuntimeCase{
			name:     'good_returned_pointer_alias_heap'
			source:   'struct Box {\nmut:\n\tx int\n}\nfn make() &Box {\n\tmut v := Box{\n\t\tx: 1\n\t}\n\tp := &v\n\tq := p\n\tv.x = 2\n\treturn q\n}\nfn main() {\n\tb := make()\n\tprintln(int_str(b.x))\n}\n'
			expected: '2'
		},
		// An interface method returning a fixed array gets its dispatch stub declared with the
		// `_v_ret_*` wrapper, not a bare `Array_fixed_*` (a C function cannot return an array). This
		// holds both when only the concrete implementer is called and through a real interface call.
		TypeCheckerRuntimeCase{
			name:     'good_iface_fixed_array_concrete_only'
			source:   'interface Maker {\n\tmake() [3]int\n}\nstruct S {}\nfn (s S) make() [3]int {\n\treturn [1, 2, 3]!\n}\nfn main() {\n\ts := S{}\n\ta := s.make()\n\tprintln(int_str(a[0] + a[1] + a[2]))\n}\n'
			expected: '6'
		},
		TypeCheckerRuntimeCase{
			name:     'good_iface_fixed_array_dispatch'
			source:   'interface Maker {\n\tmake() [3]int\n}\nstruct S {}\nfn (s S) make() [3]int {\n\treturn [4, 5, 6]!\n}\nfn use_iface(i Maker) int {\n\ta := i.make()\n\treturn a[0] + a[1] + a[2]\n}\nfn main() {\n\ts := S{}\n\tprintln(int_str(use_iface(s)))\n}\n'
			expected: '15'
		},
		// A pointer-receiver method value taken on an rvalue base (`Foo{..}.tick`) copies the receiver
		// into durable static storage instead of capturing `&(temporary)` that dies before the
		// callback runs.
		TypeCheckerRuntimeCase{
			name:     'good_ptr_receiver_method_value_rvalue'
			source:   'struct Foo {\nmut:\n\tn int\n}\nfn (f &Foo) tick() int {\n\treturn f.n\n}\nfn run(cb fn () int) int {\n\treturn cb()\n}\nfn main() {\n\tprintln(int_str(run(Foo{\n\t\tn: 5\n\t}.tick)))\n}\n'
			expected: '5'
		},
	]
}

fn test_pr_review_codegen_batch_twentynine() {
	// A capitalized field followed by a const-sized fixed array is a named field whose type is
	// `[n]int`, not a failed generic embedded-field probe that skips `[n]` and leaves `int`.
	run_good_batch_cases(main_module_binary(), [capitalized_fixed_array_field_case()])
}

fn capitalized_fixed_array_field_case() TypeCheckerRuntimeCase {
	return TypeCheckerRuntimeCase{'good_capitalized_fixed_array_field', '@[translated]\nmodule main\n\nconst n = 2\nstruct S {\n\tFoo [n]int\n}\nfn main() {\n\ts := S{\n\t\tFoo: [1, 2]!\n\t}\n\tprintln(int_str(s.Foo.len) + ":" + int_str(s.Foo[1]))\n}\n', '2:2'}
}

fn test_defer_result_review_regressions() {
	// Keep parser errors in their own build so the checker can report its diagnostics.
	run_bad_module_batch(v_bin, [
		TypeCheckerRejection{'bad_defer_result_trailing_argument_tokens', 'fn f() (int, int) {\n\tdefer {\n\t\t_ := $res(0 + 1)\n\t}\n\treturn 1, 2\n}\nfn main() {\n\t_, _ := f()\n}\n', 'expected `)` immediately after the `$res` index'},
		TypeCheckerRejection{'bad_bare_defer_result', 'fn f() int {\n\tdefer {\n\t\t_ := $res\n\t}\n\treturn 1\n}\nfn main() {\n\t_ := f()\n}\n', 'expected `(` after `$res`'},
		TypeCheckerRejection{'bad_nested_block_defer_result', 'fn f() int {\n\t{\n\t\tdefer {\n\t\t\tprintln(int_str($res()))\n\t\t}\n\t}\n\treturn 7\n}\nfn main() {\n\tprintln(int_str(f()))\n}\n', '`res` can only be used in function-exit defer blocks'},
		TypeCheckerRejection{'bad_loop_defer_result', 'fn f() int {\n\tfor _ in 0 .. 1 {\n\t\tdefer {\n\t\t\tprintln(int_str($res()))\n\t\t}\n\t}\n\treturn 7\n}\nfn main() {\n\tprintln(int_str(f()))\n}\n', '`res` can only be used in function-exit defer blocks'},
		TypeCheckerRejection{'bad_sum_constructor_extra_arg', 'struct Empty {}\nstruct Node[T] {\n\tvalue T\n}\ntype Tree[T] = Empty | Node[T]\nfn side_effect() Node[int] {\n\treturn Node[int]{\n\t\tvalue: 1\n\t}\n}\nfn main() {\n\t_ := Tree[int](Empty{}, side_effect())\n}\n', 'invalid expression: unexpected token `)`'},
		TypeCheckerRejection{'bad_sum_constructor_extra_arg_as_call_arg', 'struct Empty {}\nstruct Node[T] {\n\tvalue T\n}\ntype Tree[T] = Empty | Node[T]\nfn side_effect() Node[int] {\n\treturn Node[int]{\n\t\tvalue: 1\n\t}\n}\nfn use(t Tree[int]) {}\nfn main() {\n\tuse(Tree[int](Empty{}, side_effect()))\n}\n', 'invalid expression: unexpected token `)`'},
		TypeCheckerRejection{'bad_direct_recursive_alias', 'type A = A\n\nfn main() {}\n', 'a type alias can not refer to itself: A'},
		TypeCheckerRejection{'bad_if_guard_or_handled_value', 'fn maybe() ?int {\n\treturn 1\n}\nfn main() {\n\tif value := maybe() or { return } {\n\t\tprintln(int_str(value))\n\t}\n}\n', 'if guard condition expression is illegal, it should return an Option'},
	])
}

fn test_recursive_alias_review_regressions() {
}

fn test_module_qualified_type_chaining_only_allows_enums() {
	run_bad_project(v_bin, 'bad_module_qualified_struct_field_selector', {
		'main.v':        'module main\n\nimport model\n\nfn main() {\n\tprintln(model.Item.value)\n}\n'
		'model/model.v': 'module model\n\npub struct Item {\npub:\n\tvalue int\n}\n'
	}, 'main.v', '`model.Item` must be initialized')
}

fn test_for_loop_smartcast_survives_until_write() {
	run_value_flow_cases([for_loop_smartcast_case()])
}

fn for_loop_smartcast_case() TypeCheckerRuntimeCase {
	// Uses that precede the write stay narrowed, so the fallback must still apply there.
	good := 'struct Foo {\n\tfoo int\n}\n\nstruct Bar {\n\tbar int\n}\n\ntype FB = Foo | Bar\n\nfn main() {\n\tmut x := FB(Foo{\n\t\tfoo: 7\n\t})\n\tfor x is Foo {\n\t\tprintln(x.foo)\n\t\tx = Bar{}\n\t\tbreak\n\t}\n}\n'
	return TypeCheckerRuntimeCase{'good_for_loop_smartcast_before_write', good, '7'}
}

// generic_array_return_error is the error for an array of `actual` returned as
// one of `expected` by a specialization, when their elements are stored
// differently or have another type. The check of the program's instances
// reports it with the wording of any other function.
fn generic_array_return_error(actual string, expected string) string {
	return 'cannot use `${actual}` as type `${expected}` in return argument'
}

// A `match` over a plain enum must list every field or end with `else`: an
// unlisted value would otherwise run whichever branch the generated code reaches.
const enum_kind = 'enum Kind {\n\ta\n\tb\n\tc\n}\n'
// Under @[_allow_multiple_values] naming one field covers every field of its value.
const multi_enum = '@[_allow_multiple_values]\nenum Mv {\n\ta\n\tb = 9\n\tc = 9\n\td\n}\n'
// A character initializer is valid even when the static enum evaluator cannot fold it.
const letters = '@[_allow_multiple_values]\nenum Letter {\n\talias = `a`\n\ta = 97\n\tb = 98\n\tc = 99\n}\n'
const nested_enum_kind = 'enum Kind {\n\ta\n\tb\n\tc\n\td\n}\n'

struct EnumMatchFixtures {
mut:
	bin        string
	rejections ?TypeCheckerRejectionResult
}

const enum_match_fixtures = &EnumMatchFixtures{}

// Compile the valid matches on first use. Each test runs only its own cases.
fn run_enum_match_cases(cases []TypeCheckerRuntimeCase) {
	mut fixtures := enum_match_fixtures
	if fixtures.bin == '' {
		mut all := exhaustive_enum_match_cases()
		all << parenthesized_enum_match_case()
		all << unknown_enum_match_cases()
		all << nested_enum_match_case()
		fixtures.bin = compile_good_module_batch(v_bin, 'enum_matches', all)
	}
	run_good_batch_cases(fixtures.bin, cases)
}

// Keep each rejection in its own module so the file identifies the missing match.
fn check_enum_match_rejections(cases []TypeCheckerRejection) {
	mut fixtures := enum_match_fixtures
	if result := fixtures.rejections {
		result.check(cases)
		return
	}
	mut all := exhaustive_enum_match_rejections()
	all << parenthesized_enum_match_rejection()
	all << unknown_enum_match_rejection()
	all << distinct_enum_match_rejections()
	all << nested_enum_match_rejections()
	result := compile_bad_module_batch(v_bin, all)
	fixtures.rejections = result
	result.check(cases)
}

fn test_plain_enum_match_must_be_exhaustive() {
	check_enum_match_rejections(exhaustive_enum_match_rejections())
	run_enum_match_cases(exhaustive_enum_match_cases())
}

fn exhaustive_enum_match_rejections() []TypeCheckerRejection {
	return [
		TypeCheckerRejection{'bad_enum_match_expr_missing_field', enum_kind + 'fn f(k Kind) int {\n\treturn match k {\n\t\t.a { 1 }\n\t\t.b { 2 }\n\t}\n}\nfn main() {\n\tprintln(int_str(f(.c)))\n}\n', 'match must be exhaustive (add match branches for: `.c` or `else {}` at the end)'},
		TypeCheckerRejection{'bad_enum_match_stmt_missing_fields', enum_kind + "fn main() {\n\tk := Kind.c\n\tmatch k {\n\t\t.a {\n\t\t\tprintln('a')\n\t\t}\n\t}\n}\n", 'match must be exhaustive (add match branches for: `.b`, `.c` or `else {}` at the end)'},
		TypeCheckerRejection{'bad_enum_match_qualified_missing_field', enum_kind + 'fn f(k Kind) int {\n\treturn match k {\n\t\tKind.a, Kind.c { 1 }\n\t}\n}\nfn main() {\n\tprintln(int_str(f(.b)))\n}\n', 'match must be exhaustive (add match branches for: `.b` or `else {}` at the end)'},
		TypeCheckerRejection{'bad_enum_alias_match_missing_field', enum_kind + 'type Kind2 = Kind\nfn f(k Kind2) int {\n\treturn match k {\n\t\t.a { 1 }\n\t\t.c { 3 }\n\t}\n}\nfn main() {\n\tprintln(int_str(f(.b)))\n}\n', 'match must be exhaustive (add match branches for: `.b` or `else {}` at the end)'},
		TypeCheckerRejection{'bad_enum_match_many_missing_fields', 'enum Big {\n\tf0\n\tf1\n\tf2\n\tf3\n\tf4\n\tf5\n\tf6\n\tf7\n\tf8\n\tf9\n\tf10\n\tf11\n\tf12\n}\nfn f(k Big) int {\n\treturn match k {\n\t\t.f0 { 1 }\n\t}\n}\nfn main() {\n\tprintln(int_str(f(.f1)))\n}\n', 'match must be exhaustive (add match branches for: `.f1`, `.f2`, `.f3`, `.f4`, `.f5`, `.f6`, `.f7`, `.f8`, `.f9`, `.f10`, and 2 others ... or `else {}` at the end)'},
		TypeCheckerRejection{'bad_enum_match_shared_value_missing_field', multi_enum + 'fn f(k Mv) int {\n\treturn match k {\n\t\t.a { 1 }\n\t\t.b { 9 }\n\t}\n}\nfn main() {\n\tprintln(int_str(f(.d)))\n}\n', 'match must be exhaustive (add match branches for: `.d` or `else {}` at the end)'},
	]
}

fn exhaustive_enum_match_cases() []TypeCheckerRuntimeCase {
	return [
		TypeCheckerRuntimeCase{'good_enum_match_all_fields', enum_kind + 'fn f(k Kind) int {\n\treturn match k {\n\t\t.a { 1 }\n\t\t.b { 2 }\n\t\t.c { 3 }\n\t}\n}\nfn main() {\n\tprintln(int_str(f(.a) + f(.b) + f(.c)))\n}\n', '6'},
		TypeCheckerRuntimeCase{'good_enum_match_several_per_branch', enum_kind + 'fn f(k Kind) int {\n\treturn match k {\n\t\t.a, Kind.b { 1 }\n\t\tKind.c { 3 }\n\t}\n}\nfn main() {\n\tprintln(int_str(f(.a) + f(.b) + f(.c)))\n}\n', '5'},
		TypeCheckerRuntimeCase{'good_enum_match_else', enum_kind + 'fn f(k Kind) int {\n\treturn match k {\n\t\t.a { 1 }\n\t\telse { 9 }\n\t}\n}\nfn main() {\n\tprintln(int_str(f(.a) + f(.c)))\n}\n', '10'},
		TypeCheckerRuntimeCase{'good_enum_alias_match_all_fields', enum_kind + 'type Kind2 = Kind\nfn f(k Kind2) int {\n\treturn match k {\n\t\t.a { 1 }\n\t\t.b, .c { 2 }\n\t}\n}\nfn main() {\n\tprintln(int_str(f(.a) + f(.c)))\n}\n', '3'},
		TypeCheckerRuntimeCase{'good_enum_match_stmt_all_fields', enum_kind + "fn main() {\n\tk := Kind.b\n\tmatch k {\n\t\t.a {\n\t\t\tprintln('a')\n\t\t}\n\t\t.b, .c {\n\t\t\tprintln('bc')\n\t\t}\n\t}\n}\n", 'bc'},
		// A constant condition leaves the covered fields unknown, so it is not diagnosed.
		TypeCheckerRuntimeCase{'good_enum_match_const_condition', enum_kind + 'const first = Kind.a\nfn f(k Kind) int {\n\treturn match k {\n\t\tfirst { 1 }\n\t\t.b, .c { 2 }\n\t}\n}\nfn main() {\n\tprintln(int_str(f(.a) + f(.c)))\n}\n', '3'},
		TypeCheckerRuntimeCase{'good_enum_match_shared_value', multi_enum + 'fn f(k Mv) int {\n\treturn match k {\n\t\t.a { 1 }\n\t\t.c { 9 }\n\t\t.d { 4 }\n\t}\n}\nfn main() {\n\tprintln(int_str(f(.a) + f(.b) + f(.d)))\n}\n', '14'},
	]
}

fn parenthesized_enum_match_case() TypeCheckerRuntimeCase {
	return TypeCheckerRuntimeCase{'good_enum_match_parenthesized_all_fields', enum_kind + 'fn f(k Kind) int {\n\treturn match k {\n\t\t(Kind.a), ((Kind.b)) { 1 }\n\t\t(Kind.c) { 3 }\n\t}\n}\nfn main() {\n\tprintln(int_str(f(.a) + f(.b) + f(.c)))\n}\n', '5'}
}

fn test_plain_enum_match_parenthesized_fields_must_be_exhaustive() {
	check_enum_match_rejections([parenthesized_enum_match_rejection()])
	run_enum_match_cases([parenthesized_enum_match_case()])
}

fn parenthesized_enum_match_rejection() TypeCheckerRejection {
	return TypeCheckerRejection{'bad_enum_match_parenthesized_missing_field', enum_kind + 'fn f(k Kind) int {\n\treturn match k {\n\t\t(Kind.a) { 1 }\n\t\t((Kind.b)) { 2 }\n\t}\n}\nfn main() {\n\tprintln(int_str(f(.c)))\n}\n', 'match must be exhaustive (add match branches for: `.c` or `else {}` at the end)'}
}

fn test_plain_enum_match_unknown_discriminants() {
	// Unknown unnamed values do not hide a known value missing from known conditions.
	check_enum_match_rejections([unknown_enum_match_rejection()])
	run_enum_match_cases(unknown_enum_match_cases())
}

fn unknown_enum_match_rejection() TypeCheckerRejection {
	return TypeCheckerRejection{'bad_enum_match_unknown_and_known_missing_values', letters + 'fn f(k Letter) int {\n\treturn match k {\n\t\t.a { 1 }\n\t\t.b { 2 }\n\t}\n}\nfn main() {\n\tprintln(int_str(f(.c)))\n}\n', 'match must be exhaustive (add match branches for: `.c` or `else {}` at the end)'}
}

fn unknown_enum_match_cases() []TypeCheckerRuntimeCase {
	return [
		TypeCheckerRuntimeCase{'good_enum_match_unnamed_unknown_value', letters + 'fn f(k Letter) int {\n\treturn match k {\n\t\t.a { 1 }\n\t\t.b { 2 }\n\t\t.c { 3 }\n\t}\n}\nfn main() {\n\tprintln(int_str(f(.alias) + f(.a) + f(.b) + f(.c)))\n}\n', '7'},
		TypeCheckerRuntimeCase{'good_enum_match_named_unknown_value', letters + 'fn f(k Letter) int {\n\treturn match k {\n\t\t.alias { 1 }\n\t\t.b { 2 }\n\t\t.c { 3 }\n\t}\n}\nfn main() {\n\tprintln(int_str(f(.alias) + f(.a) + f(.b) + f(.c)))\n}\n', '7'},
		TypeCheckerRuntimeCase{'good_enum_match_conditional_duplicate_value', '@[_allow_multiple_values]\nenum Choice {\n\talias = if true { 9 } else { 10 }\n\ta = 9\n\tb = 10\n}\nfn f(k Choice) int {\n\treturn match k {\n\t\t.a { 1 }\n\t\t.b { 2 }\n\t}\n}\nfn main() {\n\tprintln(int_str(f(.alias) + f(.a) + f(.b)))\n}\n', '4'},
	]
}

fn test_plain_enum_match_unknown_values_without_multiple_values_attribute() {
	check_enum_match_rejections(distinct_enum_match_rejections())
}

fn distinct_enum_match_rejections() []TypeCheckerRejection {
	// Without @[_allow_multiple_values] field values are distinct, so a value
	// that V cannot fold never covers another field.
	return [
		TypeCheckerRejection{'bad_enum_match_c_values_missing_fields', '#include <errno.h>\nenum Er {\n\ta = C.EPERM\n\tb = C.ENOENT\n\tc = C.ESRCH\n}\nfn f(k Er) int {\n\treturn match k {\n\t\t.a { 1 }\n\t}\n}\nfn main() {\n\tprintln(int_str(f(.c)))\n}\n', 'match must be exhaustive (add match branches for: `.b`, `.c` or `else {}` at the end)'},
		TypeCheckerRejection{'bad_enum_match_char_values_missing_fields', 'enum Ch {\n\tx = `x`\n\ty = `y`\n\tz = `z`\n}\nfn f(k Ch) int {\n\treturn match k {\n\t\t.x { 1 }\n\t}\n}\nfn main() {\n\tprintln(int_str(f(.z)))\n}\n', 'match must be exhaustive (add match branches for: `.y`, `.z` or `else {}` at the end)'},
	]
}

fn nested_enum_match_case() TypeCheckerRuntimeCase {
	return TypeCheckerRuntimeCase{'good_enum_match_nested_narrowed', nested_enum_kind + 'fn f(k Kind) int {\n\tmut x := 0\n\tmatch k {\n\t\t.a { x = 1 }\n\t\t.b, .c, .d {\n\t\t\tx = match k {\n\t\t\t\t.b { 2 }\n\t\t\t\t.c { 3 }\n\t\t\t\t.d { 4 }\n\t\t\t}\n\t\t}\n\t}\n\treturn x\n}\nfn main() {\n\tprintln(int_str(f(.a) + f(.b) + f(.c) + f(.d)))\n}\n', '10'}
}

// A match nested in a branch of another match on the same immutable enum value
// only has to list the fields that branch named (vsl and vtl quantile methods).
fn test_nested_enum_match_is_narrowed_by_outer_branch() {
	run_enum_match_cases([nested_enum_match_case()])
	check_enum_match_rejections(nested_enum_match_rejections())
}

fn nested_enum_match_rejections() []TypeCheckerRejection {
	return [
		TypeCheckerRejection{'bad_enum_match_nested_narrowed_missing_field', nested_enum_kind + 'fn f(k Kind) int {\n\treturn match k {\n\t\t.a { 1 }\n\t\t.b, .c, .d {\n\t\t\tmatch k {\n\t\t\t\t.b { 2 }\n\t\t\t\t.c { 3 }\n\t\t\t}\n\t\t}\n\t}\n}\nfn main() {\n\tprintln(int_str(f(.d)))\n}\n', 'match must be exhaustive (add match branches for: `.d` or `else {}` at the end)'},
		// A mutable binding can change inside the branch, so it is not narrowed.
		TypeCheckerRejection{'bad_enum_match_nested_mut_not_narrowed', nested_enum_kind + 'fn f(k Kind) int {\n\tmut m := k\n\treturn match m {\n\t\t.a { 1 }\n\t\t.b, .c, .d {\n\t\t\tm = .a\n\t\t\tmatch m {\n\t\t\t\t.b { 2 }\n\t\t\t\t.c { 3 }\n\t\t\t\t.d { 4 }\n\t\t\t}\n\t\t}\n\t}\n}\nfn main() {\n\tprintln(int_str(f(.d)))\n}\n', 'match must be exhaustive (add match branches for: `.a` or `else {}` at the end)'},
	]
}

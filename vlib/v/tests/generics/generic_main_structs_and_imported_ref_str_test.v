import os
import datatypes
import math
import v.cmdexec
import generic_ref_str_mod

struct ImportedGenericDefaultsCase {
	name   string
	shared bool
	fixed  bool
}

fn test_imported_generic_main_struct_literal_keeps_defaults() {
	root := os.join_path(os.vtmp_dir(), 'generic_main_defaults_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'factory')) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	mut factory_source := 'module factory
pub struct Maker {}
pub fn make[T]() T { return T{} }
pub fn make_result[T]() !T { mut value := T{} return value }
pub fn (mut maker Maker) make_result[T]() !T { mut value := T{} return value }
pub fn make_pointer[T]() &T { return &T{} }
'
	mut main_source := 'module main
import factory
'
	mut main_body := 'fn main() {\n'
	for fixture in [
		ImportedGenericDefaultsCase{
			name: 'Payload'
		},
		ImportedGenericDefaultsCase{
			name:  'FixedPayload'
			fixed: true
		},
		ImportedGenericDefaultsCase{
			name:   'SharedPayload'
			shared: true
		},
		ImportedGenericDefaultsCase{
			name:   'SharedFixedPayload'
			shared: true
			fixed:  true
		},
	] {
		// Each specialization must use main's struct even when factory has the same name.
		factory_source += 'pub struct ${fixture.name} { other int = 99 }\n'
		main_source += imported_generic_defaults_case_source(fixture)
		main_body += '\trun_${fixture.name.to_lower()}()!\n'
	}
	os.write_file(os.join_path(root, 'factory', 'factory.v'), factory_source) or { panic(err) }
	source := os.join_path(root, 'main.v')
	os.write_file(source, main_source + main_body + '}\n') or { panic(err) }
	mut compiler := [@VEXE]
	job := os.getenv('GITHUB_JOB')
	if job in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] {
		compiler << ['-gc', 'none']
	}
	$if linux {
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang' || asan_glibc {
			// Match host inference's define order so the builds share the module cache.
			compiler << '-glibc'
		}
	}
	app := os.join_path(root, 'app')
	for flags in [['-b', 'c', '-nocache'], []string{}] {
		compiled := os.exec([...compiler, ...flags, '-o', app, source])
		assert compiled.exit_code == 0, compiled.output
		run := os.exec([app])
		assert run.exit_code == 0, run.output
	}
}

fn imported_generic_defaults_case_source(fixture ImportedGenericDefaultsCase) string {
	mut fields := ''
	mut checks := ''
	if fixture.shared {
		fields += 'shared_values shared []int
	shared_counts shared map[string]int
	shared_count shared int
	'
		checks += 'lock value.shared_values {
		assert value.shared_values.len == 0
		value.shared_values << 23
		assert value.shared_values == [23]
	}
	lock value.shared_counts {
		assert value.shared_counts.len == 0
		value.shared_counts["answer"] = 42
		assert value.shared_counts["answer"] == 42
	}
	lock value.shared_count {
		assert value.shared_count == 0
		value.shared_count = 17
		assert value.shared_count == 17
	}
	'
	}
	if fixture.fixed {
		fields += 'fixed [2]int = [5, 7]!'
		checks += 'assert value.fixed == [5, 7]!'
	}
	check := 'check_${fixture.name.to_lower()}'
	return 'struct ${fixture.name} {
mut:
	values []string
	numbers []int
	counts map[string]int
	marker int = 42
	${fields}
}
fn ${check}(mut value ${fixture.name}) {
	assert value.marker == 42
	value.values << "España ñ"
	value.numbers << 17
	value.counts["one"] = 3
	assert value.values == ["España ñ"]
	assert value.numbers == [17]
	assert value.counts == {"one": 3}
	${checks}
}
fn run_${fixture.name.to_lower()}() ! {
	mut plain := factory.make[${fixture.name}]()
	${check}(mut plain)
	mut fallible := factory.make_result[${fixture.name}]()!
	${check}(mut fallible)
	mut maker := factory.Maker{}
	mut method := maker.make_result[${fixture.name}]()!
	${check}(mut method)
	mut pointer := factory.make_pointer[${fixture.name}]()
	${check}(mut pointer)
}
'
}

// A program type spelled like a generic parameter (`struct T`) must not make the
// generic templates of an imported module concrete: `math.Saturating[T]` and its
// methods would otherwise be specialized for `main.T`, which fails C compilation.
struct T {
	x int
}

fn test_module_templates_keep_their_parameter() {
	sum := math.saturating(u8(250)) + math.saturating(u8(10))
	assert sum.value == 255
	assert sum.str() == '255'
	wrapped := math.wrapping(u8(250)) + math.wrapping(u8(10))
	assert wrapped.value == 4
}

fn test_module_generic_struct_of_main_struct_named_t() {
	mut stack := datatypes.Stack[T]{}
	stack.push(T{
		x: 3
	})
	top := stack.pop() or { T{} }
	assert top.x == 3
}

// The display type of an explicit generic call into another module keeps that module.
fn test_explicit_generic_call_returns_module_qualified_type() {
	a := generic_ref_str_mod.Matrix.new[f64](1)
	assert typeof(a).name == '&generic_ref_str_mod.Matrix[f64]'
	b := generic_ref_str_mod.Matrix.new_value[f64](2)
	assert typeof(b).name == 'generic_ref_str_mod.Matrix[f64]'
	c := generic_ref_str_mod.new_matrix[f64](3)
	assert typeof(c).name == '&generic_ref_str_mod.Matrix[f64]'
	assert '${a} ${b} ${c}' == '&custom 1 custom 2 &custom 3'
}

const generic_ref_str_body = 'a := generic_ref_str_mod.Matrix.new[f64](3)
println(a)
b := generic_ref_str_mod.Matrix.new_value[f64](4)
println(b)
c := generic_ref_str_mod.new_matrix[f64](5)
println(c)
'

const generic_ref_str_expected = '&custom 3\ncustom 4\n&custom 5'

// println selects the custom str() of the imported generic type in a script and in fn main,
// with and without the module cache. Without the cache, the automatic formatter it used
// instead called an unmarked f64__str and failed to link (issue #32302).
fn test_println_uses_imported_generic_custom_str_with_and_without_cache() ! {
	os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'imported_generic_ref_str_${os.getpid()}')
	module_dir := os.join_path(root, 'modules', 'generic_ref_str_mod')
	os.mkdir_all(module_dir)!
	defer { os.rmdir_all(root) or {} }
	os.cp(os.join_path(@DIR, 'generic_ref_str_mod', 'generic_ref_str_mod.v'), os.join_path(module_dir,
		'generic_ref_str_mod.v'))!
	// Select cache use explicitly; a parent test runner may pass -nocache in VFLAGS.
	environment := {
		'VFLAGS':   ''
		'VOSARGS':  ''
		'VMODULES': os.join_path(root, 'modules')
	}
	script := os.join_path(root, 'script.v')
	os.write_file(script, 'import generic_ref_str_mod\n\n${generic_ref_str_body}')!
	in_main := os.join_path(root, 'in_main.v')
	os.write_file(in_main, 'import generic_ref_str_mod\n\nfn main() {\n${generic_ref_str_body}}\n')!
	output := os.join_path(root, 'program')
	for source in [script, in_main] {
		for nocache in [true, false] {
			mut args := ['-gc', 'none', '-cc', 'cc']
			if nocache {
				args << '-nocache'
			}
			args << ['-o', output, source]
			build := cmdexec.run_in_merged_with_env(@VEXE, args, '', environment)
			assert build.exit_code == 0, '${source} nocache=${nocache}: ${build.output}'
			run := cmdexec.run_in_merged_with_env(output, [], '', environment)
			assert run.exit_code == 0, run.output
			assert run.output.trim_space() == generic_ref_str_expected, '${source} nocache=${nocache}: ${run.output}'
		}
	}
}

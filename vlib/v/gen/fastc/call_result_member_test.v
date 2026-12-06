module fastc

import os
import time
import v.cmdexec
import v.pref

const fastc_call_result_root = os.join_path(os.vtmp_dir(),
	'fastc_call_result_${os.getpid()}_${time.now().unix_nano()}')

const fastc_call_result_marker = '__fastc_call_result_case__'

fn testsuite_end() {
	os.rmdir_all(fastc_call_result_root) or {}
}

fn fastc_call_result_program(backend string) !string {
	root := os.join_path(fastc_call_result_root, backend)
	suffix := $if windows { '.exe' } $else { '' }
	program := os.join_path(root, 'program${suffix}')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'call_result.v'), fastc_call_result_source)!
	mut fastc_cases := []string{}
	if backend == 'fastc' {
		os.write_file(os.join_path(root, 'integer_storage.v'), fastc_integer_storage_source)!
		mut names := ['call_result', 'integer_storage']
		fastc_cases << '"integer_storage" { check_integer_storage() }'
		$if macos || linux {
			os.write_file(os.join_path(root, 'struct_array.v'), fastc_struct_array_source)!
			fastc_cases << '"struct_array" { check_struct_array() }'
			names << 'struct_array'
		}
		$if linux && glibc {
			os.write_file(os.join_path(root, 'backtrace.c.v'), fastc_cached_backtrace_source)!
			fastc_cases << '"backtrace" { check_backtrace() }'
			names << 'backtrace'
		}
		// The initialization counters belong to individual probes, and backtrace
		// releases its own symbol buffer.
		calls := names.map('println("${fastc_call_result_marker}${it}"); check_${it}()')
		fastc_cases << '"all_cases" {
			${calls.join('\n')}
			println("${fastc_call_result_marker}end")
		}'
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main
fn C.getenv(&char) &char
fn main() {
	selected := unsafe { C.getenv(c"FASTC_CALL_RESULT_CASE") }
	if selected == unsafe { nil } { panic("missing test case") }
	match unsafe { cstring_to_vstring(selected) } {
		"call_result" { check_call_result() }
		${fastc_cases.join('\n\t\t')}
		else { panic("unknown test case") }
	}
}
')!
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', backend, '-enable-globals', '-o', program,
		root], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, '${backend}: ${build.output}'
	return program
}

fn execute_fastc_call_result(program string, name string) !string {
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_CALL_RESULT_CASE': name
	})
	if run.exit_code != 0 {
		return error('${name} (${program}): ${run.output}')
	}
	return run.output
}

fn run_fastc_call_result_case(backend string, name string) !string {
	program := fastc_call_result_program(backend)!
	if backend != 'fastc' || os.getenv('VTEST_ONLY_FN') != '' {
		return execute_fastc_call_result(program, name)
	}
	output_path := '${program}.cases.out'
	output := if os.is_file(output_path) {
		os.read_file(output_path)!
	} else {
		combined := execute_fastc_call_result(program, 'all_cases')!
		assert combined.starts_with(fastc_call_result_marker), combined
		assert combined.ends_with('${fastc_call_result_marker}end\n'), combined
		os.write_file(output_path, combined)!
		combined
	}
	marker := '${fastc_call_result_marker}${name}\n'
	start := (output.index(marker) or { return error('missing call result case ${name}: ${output}') }) + marker.len
	end := output.index_after(fastc_call_result_marker, start) or {
		return error('missing end of call result case ${name}: ${output}')
	}
	return output[start..end]
}

const fastc_call_result_source = r'module main
__global calls int
struct Values { items map[u64]u8 }
fn values(keys []u64) &Values {
    calls++
    return &Values{items: {keys[0]: u8(7)}}
}
fn key() u64 { return 41 }
fn check_call_result() {
    assert values([key()]).items[key()] == 7
    assert calls == 1
    assert values([key()]).items[99] == 0
    assert calls == 2
    println("pointer call map fields work")
}
'

fn test_fastc_map_field_of_pointer_call_result_is_evaluated_once() ! {
	for backend in ['c', 'fastc'] {
		output := run_fastc_call_result_case(backend, 'call_result')!
		assert output.trim_space() == 'pointer call map fields work', output
	}
}

const fastc_integer_storage_source = r'module main
__global configured = uint(7)
const initial_value = read_configured()
fn read_configured() uint { return configured }
fn check_integer_storage() {
 assert initial_value == 7
 assert configured == 7
}
'

fn test_fastc_uint_global_is_initialized_before_runtime_constants() {
	run_fastc_call_result_case('fastc', 'integer_storage')!
}

fn test_fastc_generated_call_result_fields_lower_array_literal_arguments() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	source := $embed_file('testdata/array_call_result.vv').to_string()
	c_source := generate(source, 'call_result_member.v', prefs) or { panic(err) }
	assert !c_source.contains('run([flag])'), c_source
}

fn test_fastc_pointer_type_sizeof_and_empty_array_use_c_type_syntax() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	c_source := generate('module main
struct CachedName { value int }
struct array { len int }
fn consume(size int) {}
fn main() {
	ar := array{}
	size := int(sizeof(&CachedName))
	consume(int(3) * int(sizeof(&CachedName)))
	assert sizeof(&CachedName) == sizeof(voidptr)
	println(1 + sizeof(&CachedName))
	println(ar.len)
	println(size)
}
', 'pointer_sizeof_empty_array.v', prefs) or { panic(err) }
	assert c_source.contains('(array){0}'), c_source
	assert !c_source.contains('((array)0)'), c_source
	assert c_source.contains('sizeof(CachedName*)'), c_source
	assert !c_source.contains('sizeof(&CachedName)'), c_source
}

const fastc_struct_array_source = r'module main
struct Range {
	lo u16
	hi u16
	stride u16
}
struct Table {
	ranges []Range
}
const literals = Table{ranges: [Range{1, 2, 3}, Range{4, 5, 6}]}
__global initializer_calls int
fn next() u16 {
	initializer_calls += 1
	return u16(initializer_calls)
}
fn make_range() Range {
	return Range{next(), next(), next()}
}
fn make_table() Table {
	return Table{ranges: [make_range(), make_range()]}
}
fn check_struct_array() {
	table := Table{ranges: [Range{next(), next(), next()}, Range{next(), next(), next()}]}
	assert initializer_calls == 6
	assert "ranges ${table.ranges.len}" == "ranges 2"
	for i in 0 .. 2 {
		assert table.ranges[i].lo == literals.ranges[i].lo
		assert table.ranges[i].hi == literals.ranges[i].hi
		assert table.ranges[i].stride == literals.ranges[i].stride
	}
	returned := make_table()
	assert initializer_calls == 12
	assert returned.ranges[0].lo == 7
	assert returned.ranges[1].stride == 12
	println("initialized")
}
'

fn test_fastc_struct_array_initializers_evaluate_each_field_once() {
	$if macos || linux {
		output := run_fastc_call_result_case('fastc', 'struct_array')!
		assert output.trim_space() == 'initialized', output
	}
}

const fastc_cached_backtrace_source = r'module main
fn check_backtrace() {
	mut frames := [8]voidptr{}
	count := C.backtrace(&frames[0], 8)
	assert count > 0
	symbols := C.backtrace_symbols(voidptr(&frames[0]), count)
	assert symbols != unsafe { nil }
	C.free(symbols)
	println("backtrace")
}
'

fn test_fastc_linux_backtrace_accepts_erased_pointer_arguments() {
	$if linux && glibc {
		output := run_fastc_call_result_case('fastc', 'backtrace')!
		assert output.trim_space() == 'backtrace', output
	}
}

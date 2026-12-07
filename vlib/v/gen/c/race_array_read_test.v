import os
import time
import v.cmdexec

const race_read_codegen_root = os.join_path(os.vtmp_dir(),
	'race_read_codegen_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(race_read_codegen_root) or {}
}

const race_array_read_probe = 'struct Cell {
mut:
	values []int
}
struct Counter {
mut:
	value int
}
fn first(values []int) int { return values[0] }
fn copy_values(mut dst []int, cell &Cell) { copy(mut dst, cell.values) }
fn read_value(cell &Cell) int { return first(cell.values) }
fn read_element(cell &Cell) int { return cell.values[0] }
fn next_index(mut calls Counter) int { calls.value++; return 0 }
fn read_indexed(values [][]int, mut calls Counter) int {
	return first(values[next_index(mut calls)])
}
type Values = []int
fn read_alias(values Values) int { return first(values) }
fn read_reference(values &[]int) int { return first(*values) }
fn read_slice(cell &Cell) []int { return cell.values[1..2] }
fn read_gated_slice(cell &Cell) []int { return cell.values#[1..20] }
fn read_slice_from_start(cell &Cell) []int { return cell.values[..1] }
fn read_slice_to_end(cell &Cell) []int { return cell.values[1..] }
fn read_slice_all(cell &Cell) []int { return cell.values[..] }
fn read_slice_alias(values Values) []int { return values[0..1] }
fn read_slice_reference(values &[]int) []int { return (*values)[0..1] }
fn read_slice_pointer(values &[]int) []int { return values[0..1] }
fn read_slice_indexed(values [][]int, mut calls Counter) []int {
	return values[next_index(mut calls)][1..2]
}
type OverloadedLists = [][]int
type OverloadedFixedLists = [1][]int
fn (values OverloadedLists) [] (index int) []int { return [42] }
fn (values OverloadedFixedLists) [] (index int) []int { return [43] }
fn read_overloaded(values OverloadedLists, mut calls Counter) int {
	return first(values[next_index(mut calls)])
}
fn read_fixed_overloaded(values OverloadedFixedLists, mut calls Counter) int {
	return first(values[next_index(mut calls)])
}
fn returned_values() []int { return [6] }
fn read_temporary() int { return first(returned_values()) }
fn returned_cell() Cell { return Cell{values: [7]} }
fn read_temporary_selector() int { return first(returned_cell().values) }
fn read_slice_temporary() []int { return returned_values()[0..1] }
fn read_slice_temporary_selector() []int { return returned_cell().values[0..1] }
fn read_slice_fixed(values [2]int) []int { return values[1..2] }
fn change_values(mut values []int) { values[0] = 9 }
fn forward_mut(mut cell Cell) { change_values(mut cell.values) }
fn pointer_len(values &[]int) int { return values.len }
fn forward_pointer(values &[]int) int { return pointer_len(values) }
fn fixed_first(values [2]int) int { return values[0] }
fn forward_fixed(values [2]int) int { return fixed_first(values) }
fn main() {
	cell := Cell{values: [2, 3]}
	mut dst := []int{len: 2}
	copy_values(mut dst, &cell)
	assert dst == [2, 3]
	assert read_value(&cell) == 2
	assert read_element(&cell) == 2
	mut calls := Counter{}
	assert read_indexed([[4]], mut calls) == 4
	assert calls.value == 1
	assert read_alias(Values([5])) == 5
	assert read_reference(&cell.values) == 2
	assert read_slice(&cell) == [3]
	assert read_gated_slice(&cell) == [3]
	assert read_slice_from_start(&cell) == [2]
	assert read_slice_to_end(&cell) == [3]
	assert read_slice_all(&cell) == [2, 3]
	assert read_slice_alias(Values([5])) == [5]
	assert read_slice_reference(&cell.values) == [2]
	assert read_slice_pointer(&cell.values) == [2]
	mut slice_calls := Counter{}
	assert read_slice_indexed([[4, 5]], mut slice_calls) == [5]
	assert slice_calls.value == 1
	mut overloaded_calls := Counter{}
	assert read_overloaded(OverloadedLists([[0]]), mut overloaded_calls) == 42
	assert overloaded_calls.value == 1
	mut fixed_calls := Counter{}
	assert read_fixed_overloaded(OverloadedFixedLists([[0]]!), mut fixed_calls) == 43
	assert fixed_calls.value == 1
	assert read_temporary() == 6
	assert read_temporary_selector() == 7
	assert read_slice_temporary() == [6]
	assert read_slice_temporary_selector() == [7]
	assert read_slice_fixed([8, 9]!) == [9]
	mut changed := Cell{values: [1]}
	forward_mut(mut changed)
	assert changed.values == [9]
	assert forward_pointer(&cell.values) == 2
	assert forward_fixed([8, 9]!) == 8
}
'

const race_string_read_probe = 'const constant_string = "hello"
struct Cell {
mut:
	value string
}
struct Counter {
mut:
	value int
}
fn read_concat(cell &Cell) string { return cell.value + "!" }
fn read_compare(cell &Cell, other string) bool { return cell.value == other }
fn read_slice(cell &Cell) string { return cell.value[1..3] }
fn next_index(mut calls Counter) int { calls.value++; return 0 }
fn read_indexed(values []string, mut calls Counter) string {
	return values[next_index(mut calls)] + "!"
}
type LabelList = []string
type FixedLabels = [1]string
type PlainLabels = []string
fn (values LabelList) [] (index int) string { return "overloaded" }
fn (values FixedLabels) [] (index int) string { return "fixed" }
fn read_overloaded(values LabelList, mut calls Counter) string {
	return values[next_index(mut calls)] + "!"
}
fn read_fixed_overloaded(values FixedLabels, mut calls Counter) string {
	return values[next_index(mut calls)] + "!"
}
fn read_alias(values PlainLabels) string { return values[0] + "!" }
fn returned_string() string { return "hello" }
fn read_temporary() string { return returned_string() + "!" }
fn returned_cell() Cell { return Cell{value: "hello"} }
fn read_temporary_selector() string { return returned_cell().value + "!" }
fn read_map(values map[string]string) string { return values["key"] + "!" }
fn next_key(mut calls Counter) string { calls.value++; return "key" }
fn read_indexed_map(values map[string]string, mut calls Counter) string {
	return values[next_key(mut calls)] + "!"
}
fn read_const() string { return constant_string + "!" }
fn read_optional(value ?string) string { return (value or { "fallback" }) + "!" }
fn read_reference(value &string) string { return *value + "!" }
fn replace_value(mut cell Cell) { cell.value = "world" }
fn forward_mut(mut cell Cell) { replace_value(mut cell) }
fn main() {
	cell := Cell{value: "hello"}
	assert read_concat(&cell) == "hello!"
	assert read_compare(&cell, "hello")
	assert read_slice(&cell) == "el"
	mut calls := Counter{}
	assert read_indexed(["hello"], mut calls) == "hello!"
	assert calls.value == 1
	mut overloaded_calls := Counter{}
	assert read_overloaded(LabelList(["ignored"]), mut overloaded_calls) == "overloaded!"
	assert overloaded_calls.value == 1
	mut fixed_calls := Counter{}
	assert read_fixed_overloaded(FixedLabels(["ignored"]!), mut fixed_calls) == "fixed!"
	assert fixed_calls.value == 1
	assert read_alias(PlainLabels(["hello"])) == "hello!"
	assert read_temporary() == "hello!"
	assert read_temporary_selector() == "hello!"
	assert read_map({"key": "hello"}) == "hello!"
	assert read_map(map[string]string{}) == "!"
	mut key_calls := Counter{}
	assert read_indexed_map({"key": "hello"}, mut key_calls) == "hello!"
	assert key_calls.value == 1
	assert read_const() == "hello!"
	assert read_optional("hello") == "hello!"
	assert read_optional(none) == "fallback!"
	plain := "hello"
	assert read_reference(&plain) == "hello!"
	mut value := Cell{value: "hello"}
	forward_mut(mut value)
	assert value.value == "world"
}
'

fn race_read_codegen(race bool) !string {
	root := race_read_codegen_root
	output := os.join_path(root, if race { 'race.c' } else { 'normal.c' })
	if os.is_file(output) {
		return os.read_file(output)!
	}
	sources := os.join_path(root, 'sources')
	for name, probe in {
		'race_arrays':  race_array_read_probe
		'race_strings': race_string_read_probe
	} {
		folder := os.join_path(sources, name)
		os.mkdir_all(folder)!
		os.write_file(os.join_path(folder, '${name}.v'), 'module ${name}\n' +
			probe.replace_once('fn main() {', 'pub fn check() {'))!
	}
	os.write_file(os.join_path(sources, 'main.v'), 'import race_arrays
import race_strings
fn main() {
	race_arrays.check()
	race_strings.check()
}
')!
	mut flags := ['-nocache', '-cc', 'cc', '-no-retry-compilation', '-o', output]
	if race { flags << '-race' }
	generated := cmdexec.run(@VEXE, [...flags, sources])
	if generated.exit_code != 0 {
		os.rm(output) or {}
		return error(generated.output)
	}
	// Lowered map lookups can expose actual storage. Overloaded indexes and selectors
	// on call results produce C rvalues whose addresses must not be taken.
	checked := cmdexec.run('cc', ['-std=gnu11', '-w', '-fsyntax-only', output])
	if checked.exit_code != 0 {
		os.rm(output) or {}
		return error(checked.output)
	}
	return os.read_file(output)!
}

fn test_race_array_value_reads_preserve_arguments() ! {
	$if !(linux || macos || freebsd || netbsd) {
		return
	}
	for race in [false, true] {
		output := race_read_codegen(race)!
		for name in ['copy_values', 'read_value', 'read_element', 'read_indexed', 'read_alias',
			'read_reference'] {
			body := race_read_function_body(output, 'race_arrays', name)
			assert body.contains('__tsan_read_range((void*)') == race, '${name}: ${body}'
			if race && name in ['copy_values', 'read_value', 'read_element'] {
				assert body.contains('&(cell->values)'), body
			}
		}
		for name in ['read_slice', 'read_gated_slice', 'read_slice_from_start', 'read_slice_to_end',
			'read_slice_all', 'read_slice_alias', 'read_slice_reference', 'read_slice_indexed'] {
			body := race_read_function_body(output, 'race_arrays', name)
			helper := if name == 'read_gated_slice' { 'array__slice_ni' } else { 'array_slice' }
			// The sliced header must be annotated, not just the outer array in an index.
			assert body.contains('${helper}(({ const Array* ') == race, '${name}: ${body}'
			if race && name in ['read_slice', 'read_gated_slice', 'read_slice_from_start',
				'read_slice_to_end', 'read_slice_all'] {
				assert body.contains('&(cell->values)'), body
			}
		}
		for name in ['read_indexed', 'read_overloaded', 'read_fixed_overloaded', 'read_slice_indexed'] {
			body := race_read_function_body(output, 'race_arrays', name)
			assert body.count('next_index(') == 1, body
		}
		for name in ['read_temporary', 'read_temporary_selector', 'forward_mut', 'forward_pointer',
			'forward_fixed', 'read_slice_temporary', 'read_slice_temporary_selector', 'read_slice_fixed'] {
			body := race_read_function_body(output, 'race_arrays', name)
			assert !body.contains('__tsan_read_range((void*)'), '${name}: ${body}'
		}
	}
	// Verify the values and forwarding without requiring a ThreadSanitizer runtime.
	root := race_read_codegen_root
	os.mkdir_all(root)!
	source := os.join_path(root, 'array_runtime.v')
	os.write_file(source, race_array_read_probe)!
	mut args := ['-nocache', '-cc', 'cc', '-no-retry-compilation']
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-gc', 'none']
			$if glibc ? {
				args << '-glibc'
			}
		}
	}
	ran := cmdexec.run(@VEXE, [...args, 'run', source])
	assert ran.exit_code == 0, ran.output
}

fn test_race_string_operations_read_the_original_header_once() ! {
	$if !(linux || macos || freebsd || netbsd) {
		return
	}
	for race in [false, true] {
		output := race_read_codegen(race)!
		for name in ['read_concat', 'read_compare', 'read_slice', 'read_indexed', 'read_alias'] {
			body := race_read_function_body(output, 'race_strings', name)
			assert body.contains('__tsan_read_range((void*)') == race, '${name}: ${body}'
			assert body.contains('const string* ') == race, '${name}: ${body}'
			if race && name in ['read_concat', 'read_compare', 'read_slice'] {
				assert body.replace('\t', '').contains('&(cell->value)'), body
			}
		}
		indexed := race_read_function_body(output, 'race_strings', 'read_indexed')
		assert indexed.count('next_index(') == 1, indexed
		indexed_map := race_read_function_body(output, 'race_strings', 'read_indexed_map')
		assert indexed_map.count('next_key(') == 1, indexed_map
		for name in ['read_overloaded', 'read_fixed_overloaded'] {
			body := race_read_function_body(output, 'race_strings', name)
			// The dynamic-array receiver is read by value; the returned string is
			// a temporary, so only the receiver may have a header-read annotation.
			expected_reads := if race && name == 'read_overloaded' { 1 } else { 0 }
			assert body.count('__tsan_read_range((void*)') == expected_reads, '${name}: ${body}'
			assert body.contains('const Array* ') == (expected_reads == 1), '${name}: ${body}'
			assert !body.contains('const string* '), '${name}: ${body}'
			assert body.count('next_index(') == 1, body
		}
		for name in ['read_temporary', 'read_temporary_selector', 'forward_mut'] {
			body := race_read_function_body(output, 'race_strings', name)
			assert !body.contains('__tsan_read_range((void*)'), '${name}: ${body}'
		}
	}
}

fn race_read_function_body(source string, module_name string, name string) string {
	lines := source.split_into_lines()
	for i, line in lines {
		if line.ends_with(' {') && line.all_before('(').all_after_last(' ') == '${module_name}__${name}' {
			return lines[i + 1..].join('\n').all_before('\n}')
		}
	}
	panic('missing generated function ${module_name}.${name}')
}

// vtest build: macos && arm64

module arm64

import os
import v.util.vtest.native_fixture

const native_test_compiler = os.join_path(os.vtmp_dir(), 'arm64_bounds_check_compiler_${os.getpid()}')

const bounds_check_source = r'module main

import os

struct Point {
mut:
	x int
}

const const_values = [1, 2, 3]

@[direct_array_access]
fn direct_read(values []int, i int) int {
	return values[i]
}

struct Holder[T] {
	items []T
}

@[direct_array_access]
fn generic_direct_read[T](values []T, i int) T {
	return values[i]
}

@[direct_array_access]
fn (h Holder[T]) direct_at(i int) T {
	return h.items[i]
}

fn generic_read[T](values []T, i int) T {
	return values[i]
}

fn mut_read(mut values []int, i int) int {
	return values[i]
}

fn mut_write(mut values []int, i int) {
	values[i] = 9
}

fn fixed_mut_read(mut values [4]int, i int) int {
	return values[i]
}

struct TextHolder {
mut:
 text string
}

fn replace_text(mut h TextHolder) int {
 h.text = "x"
 return 2
}

fn replace_array(mut values []int) int {
 values = [99]
 return 2
}

fn main() {
	mode := os.args[1]
	i := os.args[2].int()
	mut values := [10, 20, 30]
	mut fixed := [4]int{}
	mut points := [Point{}, Point{}]
	text := "abc"
	match mode {
		"string_snapshot" {
			mut h := TextHolder{ text: text }
			println(h.text[replace_text(mut h)])
		}
		"snapshot" { println(values[replace_array(mut values)]) }
		"read" { println(values[i]) }
		"write" { values[i] = 5 println(values) }
		"op_assign" { values[i] += 5 println(values) }
		"mut_read" { println(mut_read(mut values, i)) }
		"mut_write" { mut_write(mut values, i) println(values) }
		"field" { points[i].x = 3 println(points[0].x) }
		"nested" { values[values[i]] = 1 println(values) }
		"fixed_read" { println(fixed[i]) }
		"fixed_write" { fixed[i] = 1 println(fixed) }
		"fixed_mut_read" { println(fixed_mut_read(mut fixed, i)) }
		"string" { println(text[i]) }
		"const" { println(const_values[i]) }
		"unsafe" { x := unsafe { values[i] } println(x == 0 || x != 0) }
		"direct" { x := direct_read(values, i) println(x == 0 || x != 0) }
		"generic_direct" { x := generic_direct_read(values, i) println(x == 0 || x != 0) }
		"generic_method_direct" { x := Holder[int]{ items: values }.direct_at(i) println(x == 0 || x != 0) }
		"generic" { println(generic_read(values, i)) }
		"range" { mut sum := 0 for j in 0 .. values.len { sum += values[j] } println(sum) }
		else {}
	}
}
'

fn testsuite_end() {
	os.rm(native_test_compiler) or {}
}

fn exec_native(args []string) os.Result {
	return native_fixture.run('arm64', @VEXE, native_test_compiler, args)
}

fn compile_bounds_check_program(root string, name string, flags []string) string {
	source := os.join_path(root, 'bounds.v')
	os.write_file(source, bounds_check_source) or { panic(err) }
	binary := os.join_path(root, name)
	mut args := [@VEXE, '-gc', 'none', '-nocache', '-b', 'arm64']
	args << flags
	args << ['-o', binary, source]
	compiled := exec_native(args)
	assert compiled.exit_code == 0, compiled.output
	return binary
}

fn run_bounds_check_case(binary string, mode string, index int) os.Result {
	return os.exec([binary, mode, index.str()])
}

fn assert_bounds_panic(binary string, mode string, index int, message string) {
	result := run_bounds_check_case(binary, mode, index)
	assert result.exit_code == 1, '${mode} ${index}: exit ${result.exit_code}: ${result.output}'
	assert result.output.contains(message), '${mode} ${index}: ${result.output}'
}

fn assert_bounds_ok(binary string, mode string, index int, output string) {
	result := run_bounds_check_case(binary, mode, index)
	assert result.exit_code == 0, '${mode} ${index}: exit ${result.exit_code}: ${result.output}'
	assert result.output.trim_space() == output, '${mode} ${index}: ${result.output}'
}

// Out-of-range indexes panic with the messages of the C backend's checks.
fn test_native_index_out_of_range_panics() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_bounds_check_${os.getpid()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		binary := compile_bounds_check_program(root, 'checked', [])
		get := 'array.get: index out of range (i,a.len):'
		set := 'array.set: index out of range (i,a.len):'
		assert_bounds_panic(binary, 'read', 5, '${get}5, 3')
		assert_bounds_panic(binary, 'read', -1, '${get}-1, 3')
		assert_bounds_panic(binary, 'write', 3, '${set}3, 3')
		assert_bounds_panic(binary, 'op_assign', 5, '${get}5, 3')
		assert_bounds_panic(binary, 'mut_read', 5, '${get}5, 3')
		assert_bounds_panic(binary, 'mut_write', 5, '${set}5, 3')
		assert_bounds_panic(binary, 'field', 2, '${get}2, 2')
		assert_bounds_panic(binary, 'nested', 5, '${get}5, 3')
		assert_bounds_panic(binary, 'fixed_read', 4, 'fixed array index out of range (index: 4, len: 4)')
		assert_bounds_panic(binary, 'fixed_write', -2,
			'fixed array index out of range (index: -2, len: 4)')
		assert_bounds_panic(binary, 'fixed_mut_read', 7,
			'fixed array index out of range (index: 7, len: 4)')
		assert_bounds_panic(binary, 'string', 3, 'string index out of range(idx,s.len):3, 3')
		assert_bounds_panic(binary, 'const', 5, '${get}5, 3')
		assert_bounds_panic(binary, 'generic', 5, '${get}5, 3')

		assert_bounds_ok(binary, 'read', 2, '30')
		assert_bounds_ok(binary, 'snapshot', 0, '30')
		assert_bounds_ok(binary, 'write', 0, '[5, 20, 30]')
		assert_bounds_ok(binary, 'op_assign', 1, '[10, 25, 30]')
		assert_bounds_ok(binary, 'mut_write', 2, '[10, 20, 9]')
		assert_bounds_ok(binary, 'fixed_write', 3, '[0, 0, 0, 1]')
		assert_bounds_ok(binary, 'string', 1, '98')
		assert_bounds_ok(binary, 'string_snapshot', 0, '99')
		assert_bounds_ok(binary, 'const', 0, '1')
		assert_bounds_ok(binary, 'range', 0, '60')
		// `unsafe {}` and `@[direct_array_access]` skip the check, as in the C backend.
		assert_bounds_ok(binary, 'unsafe', 5, 'true')
		assert_bounds_ok(binary, 'direct', 5, 'true')
		// Concrete copies of generic functions and methods keep the attribute.
		assert_bounds_ok(binary, 'generic_direct', 5, 'true')
		assert_bounds_ok(binary, 'generic_method_direct', 5, 'true')
		assert_bounds_ok(binary, 'generic', 1, '20')

		forced := compile_bounds_check_program(root, 'forced', ['-force-bounds-checking'])
		assert_bounds_panic(forced, 'direct', 5, '${get}5, 3')
		assert_bounds_panic(forced, 'generic_direct', 5, '${get}5, 3')
		assert_bounds_panic(forced, 'generic_method_direct', 5, '${get}5, 3')
		assert_bounds_ok(forced, 'unsafe', 5, 'true')

		unchecked := compile_bounds_check_program(root, 'unchecked', ['-no-bounds-checking'])
		assert_bounds_ok(unchecked, 'unsafe', 5, 'true')
		assert_bounds_ok(unchecked, 'read', 2, '30')
		result := run_bounds_check_case(unchecked, 'fixed_read', 4)
		assert !result.output.contains('index out of range'), result.output
	}
}

// Implicit slice clones call the builtin `array.clone_static_to_depth`, which
// the native backends must build from source like any other used function.
fn test_native_implicit_slice_clones_copy_their_source() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64_slice_clone_${os.getpid()}.v')
		output := path.all_before_last('.')
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
		}
		os.write_file(path, r'module main
fn C.exit(int)
struct Holder {
mut:
    items []int
}
fn main() {
    mut bytes := []u8{len: 8}
    for i in 0 .. 8 { bytes[i] = u8(i) }
    view := bytes[2..5]
    bytes[3] = 99
    if view.len != 3 || view[0] != 2 || view[1] != 3 || view[2] != 4 { C.exit(1) }
    values := [1, 2, 3, 4]
    mut tail := values[1..]
    tail[0] = 7
    if tail != [7, 3, 4] || values != [1, 2, 3, 4] { C.exit(2) }
    mut holder := Holder{
        items: values[1..3]
    }
    holder.items[0] = 8
    if holder.items != [8, 3] || values[1] != 2 { C.exit(3) }
    nested := [[1, 2], [3, 4], [5, 6]]
    mut inner := nested[1..]
    inner[0][0] = 9
    inner[1] << 7
    if inner != [[9, 4], [5, 6, 7]] || nested != [[1, 2], [3, 4], [5, 6]] { C.exit(4) }
}
')!
		compiled := exec_native([@VEXE, '-gc', 'none', '-nocache', '-b', 'arm64', '-o', output,
			path])
		assert compiled.exit_code == 0, compiled.output
		result := os.exec([output])
		assert result.exit_code == 0, 'exit ${result.exit_code}: ${result.output}'
	}
}

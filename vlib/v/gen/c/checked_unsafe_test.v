module main

import os
import v.tempname

const checked_unsafe_root = os.join_path(os.vtmp_dir(), 'checked_unsafe_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(checked_unsafe_root) or {}
}

const unsafe_array_read_source = '
fn main() {
	my_unique_arr := [1, 2, 3]
	my_unique_idx := 3
	unsafe {
		println(my_unique_arr[my_unique_idx])
	}
}
'

const unsafe_array_cases = 'import os
' + unsafe_array_read_source.replace_once('fn main()', 'fn read_array()') + '
fn read_in_bounds() {
	my_unique_arr := [1, 2, 3]
	my_unique_idx := 1
	unsafe {
		println(my_unique_arr[my_unique_idx])
	}
}

fn store_array() {
	mut a := [1, 2, 3]
	i := 3
	unsafe {
		a[i] = 42
	}
	println(a)
}

fn read_fixed_array() {
	a := [1, 2, 3]!
	i := 3
	unsafe {
		println(a[i])
	}
}

fn main() {
	match os.args[1] {
		"read" { read_array() }
		"read_ok" { read_in_bounds() }
		"store" { store_array() }
		"fixed" { read_fixed_array() }
		else { panic("unknown array case") }
	}
}
'

// Build once per flag combination, but run every case in its own process so
// a panic in one case cannot prevent the others from running.
fn checked_unsafe_program(tag string, source string, flags []string) !string {
	dir := os.join_path(checked_unsafe_root, tag)
	exe := os.join_path(dir, 'main' + $if windows { '.exe' } $else { '' })
	if os.is_file(exe) {
		return exe
	}
	os.mkdir_all(dir)!
	path := os.join_path(dir, 'main.v')
	os.write_file(path, source)!
	compile := os.exec([@VEXE, '-o', exe, ...flags, path])
	assert compile.exit_code == 0, compile.output
	return exe
}

fn checked_array_case(name string) !os.Result {
	exe := checked_unsafe_program('arrays', unsafe_array_cases, ['-checked-unsafe'])!
	return os.exec([exe, name])
}

fn checked_unsafe_c_output(source string, flags []string, tag string) !string {
	dir := os.join_path(os.vtmp_dir(), 'checked_unsafe_c_${tag}_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'main.v')
	os.write_file(path, source)!
	out := os.join_path(dir, 'main.c')
	mut args := [@VEXE, '-o', out]
	args << flags
	args << path
	compile := os.exec(args)
	assert compile.exit_code == 0, compile.output
	return os.read_file(out)!
}

fn test_checked_unsafe_keeps_dynamic_array_read_bounds() {
	res := checked_array_case('read')!
	assert res.exit_code != 0
	assert res.output.contains('index out of range'), res.output
}

fn test_checked_unsafe_allows_in_bounds_dynamic_array_read() {
	res := checked_array_case('read_ok')!
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '2'
}

fn test_checked_unsafe_keeps_dynamic_array_store_bounds() {
	res := checked_array_case('store')!
	assert res.exit_code != 0
	assert res.output.contains('index out of range'), res.output
}

fn test_checked_unsafe_keeps_fixed_array_read_bounds() {
	res := checked_array_case('fixed')!
	assert res.exit_code != 0
	assert res.output.contains('index out of range'), res.output
}

fn test_checked_unsafe_forces_checked_codegen() {
	checked := checked_unsafe_c_output(unsafe_array_read_source, ['-checked-unsafe'], 'gen_on')!
	unchecked := checked_unsafe_c_output(unsafe_array_read_source, [], 'gen_off')!
	assert checked.contains('array_get(my_unique_arr, my_unique_idx)'), 'checked build did not emit a checked access'
	assert !unchecked.contains('array_get(my_unique_arr, my_unique_idx)'), 'unchecked build emitted a checked access'
}

fn test_checked_unsafe_overrides_no_bounds_checking() {
	exe := checked_unsafe_program('override', unsafe_array_read_source, [
		'-checked-unsafe',
		'-no-bounds-checking',
	])!
	res := os.exec([exe])
	assert res.exit_code != 0
	assert res.output.contains('index out of range'), res.output
}

const in_range_loop_source = '
fn main() {
	a := [1, 2, 3]
	mut total := 0
	for i in 0 .. a.len {
		total += a[i]
	}
	println(total)
}
'

const scalar_store_source = '
@[noinline]
fn idx() int {
	return 1
}

fn main() {
	mut a := [1, 2, 3]
	a[idx()] = 42
	println(a)
}
'

fn test_checked_unsafe_checks_in_range_loop_indexes() {
	checked := checked_unsafe_c_output(in_range_loop_source, ['-checked-unsafe'], 'loop_on')!
	unchecked := checked_unsafe_c_output(in_range_loop_source, [], 'loop_off')!
	assert checked.contains('array_get(a, i)'), 'checked loop did not use the checked accessor'
	assert !unchecked.contains('array_get(a, i)'), 'unchecked loop used the checked accessor'
}

fn test_checked_unsafe_disables_the_scalar_store_fast_path() {
	checked := checked_unsafe_c_output(scalar_store_source, ['-checked-unsafe'], 'store_on')!
	unchecked := checked_unsafe_c_output(scalar_store_source, [], 'store_off')!
	assert !checked.contains('__internal_symbol_scalar_store(i64,'), 'checked store kept the raw fast path'
	assert unchecked.contains('__internal_symbol_scalar_store(i64,'), 'unchecked store lost its fast path'
}

const field_access_valid_source = '
struct FieldFoo {
mut:
	x int
	y int
}

struct FieldInner {
	v int
}

struct FieldOuter {
	FieldInner
}

fn (mut f FieldFoo) bump() {
	f.x++
}

fn main() {
	mut p := &FieldFoo{x: 7, y: 8}
	assert p.x == 7
	p.x = 9
	p.x += 1
	p.x++
	p.bump()
	q := &p.x
	assert *q == 12
	mut stack := FieldFoo{x: 1}
	stack_ptr := &stack
	assert stack_ptr.x == 1
	println(p.x)
}
'

const field_access_cases = 'import os
' + field_access_valid_source.replace_once('fn main()', 'fn valid_access()') + '
fn read_after_free() {
	p := &FieldFoo{x: 7, y: 8}
	unsafe { free(p) }
	println(p.x)
}

fn write_after_free() {
	mut p := &FieldFoo{x: 7, y: 8}
	unsafe { free(p) }
	p.x = 2
}

fn promoted_after_free() {
	o := &FieldOuter{FieldInner: FieldInner{v: 5}}
	unsafe { free(o) }
	println(o.v)
}

fn out_of_bounds() {
	raw := unsafe { malloc(sizeof(int)) }
	p := unsafe { &FieldFoo(raw) }
	println(p.y)
}

fn main() {
	match os.args[1] {
		"read" { read_after_free() }
		"write" { write_after_free() }
		"promoted" { promoted_after_free() }
		"bounds" { out_of_bounds() }
		"valid" { valid_access() }
		else { panic("unknown field case") }
	}
}
'

fn checked_field_case(name string) !os.Result {
	exe := checked_unsafe_program('fields', field_access_cases, ['-checked-unsafe', '-gc', 'none'])!
	return os.exec([exe, name])
}

fn test_checked_field_read_after_free_panics() {
	res := checked_field_case('read')!
	assert res.exit_code != 0, res.output
	assert res.output.contains('checked-unsafe: use of freed memory'), res.output
}

fn test_checked_field_write_after_free_panics() {
	res := checked_field_case('write')!
	assert res.exit_code != 0, res.output
	assert res.output.contains('checked-unsafe: use of freed memory'), res.output
}

fn test_checked_promoted_field_after_free_panics() {
	res := checked_field_case('promoted')!
	assert res.exit_code != 0, res.output
	assert res.output.contains('checked-unsafe: use of freed memory'), res.output
}

fn test_checked_field_out_of_bounds_panics() {
	res := checked_field_case('bounds')!
	assert res.exit_code != 0, res.output
	assert res.output.contains('checked-unsafe: out of bounds pointer access'), res.output
}

fn test_checked_field_access_keeps_lvalues_and_valid_bases() {
	res := checked_field_case('valid')!
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '12'
}

fn test_checked_field_access_is_gated() {
	checked := checked_unsafe_c_output(field_access_valid_source, ['-checked-unsafe'], 'field_on')!
	unchecked := checked_unsafe_c_output(field_access_valid_source, [], 'field_off')!
	assert checked.contains('[cu_checked_index((voidptr)&('), 'checked build did not wrap a field access'
	assert !unchecked.contains('[cu_checked_index((voidptr)&('), 'unchecked build wrapped a field access'
}

const c_bitfield_header = 'typedef struct BF {
	unsigned int a : 3;
	unsigned int b : 5;
	int n;
} BF;
static BF bf_global;
static BF* bf_ptr(void) { return &bf_global; }
'

const c_bitfield_source = '#include "@DIR/bf.h"

@[typedef]
struct C.BF {
mut:
	a u32
	b u32
	n int
}

fn C.bf_ptr() &C.BF

fn main() {
	mut c := C.bf_ptr()
	c.a = 5
	c.b += 2
	c.n = 7
	println("\${c.a} \${c.b} \${c.n}")
}
'

// C forbids `&` and `sizeof` on bit-fields, and V cannot tell whether a `C.`
// struct member is one, so field accesses through `&C.Struct` must stay plain.
fn test_checked_field_access_skips_c_struct_bitfields() {
	dir := os.join_path(os.vtmp_dir(), 'checked_unsafe_c_bitfield_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	os.write_file(os.join_path(dir, 'bf.h'), c_bitfield_header)!
	path := os.join_path(dir, 'main.v')
	os.write_file(path, c_bitfield_source)!
	exe := os.join_path(dir, 'main' + if os.user_os() == 'windows' { '.exe' } else { '' })
	compile := os.exec([@VEXE, '-cc', 'cc', '-checked-unsafe', '-gc', 'none', '-o', exe, path])
	assert compile.exit_code == 0, compile.output
	res := os.exec([exe])
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '5 2 7'
}

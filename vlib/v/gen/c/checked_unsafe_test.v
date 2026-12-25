module main

import os

const unsafe_array_read_source = '
fn main() {
	my_unique_arr := [1, 2, 3]
	my_unique_idx := 3
	unsafe {
		println(my_unique_arr[my_unique_idx])
	}
}
'

const unsafe_array_store_source = '
fn main() {
	mut a := [1, 2, 3]
	i := 3
	unsafe {
		a[i] = 42
	}
	println(a)
}
'

const unsafe_fixed_array_read_source = '
fn main() {
	a := [1, 2, 3]!
	i := 3
	unsafe {
		println(a[i])
	}
}
'

fn checked_unsafe_compile_and_run(source string, flags []string, tag string) !os.Result {
	dir := os.join_path(os.vtmp_dir(), 'checked_unsafe_${tag}_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'main.v')
	os.write_file(path, source)!
	exe := os.join_path(dir, 'main' + if os.user_os() == 'windows' { '.exe' } else { '' })
	mut args := [@VEXE, '-o', exe]
	args << flags
	args << path
	compile := os.exec(args)
	assert compile.exit_code == 0, compile.output
	return os.exec([exe])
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
	res := checked_unsafe_compile_and_run(unsafe_array_read_source, ['-checked-unsafe'], 'read')!
	assert res.exit_code != 0
	assert res.output.contains('index out of range'), res.output
}

fn test_checked_unsafe_allows_in_bounds_dynamic_array_read() {
	source := unsafe_array_read_source.replace('my_unique_idx := 3', 'my_unique_idx := 1')
	res := checked_unsafe_compile_and_run(source, ['-checked-unsafe'], 'read_ok')!
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '2'
}

fn test_checked_unsafe_keeps_dynamic_array_store_bounds() {
	res := checked_unsafe_compile_and_run(unsafe_array_store_source, ['-checked-unsafe'],
		'store')!
	assert res.exit_code != 0
	assert res.output.contains('index out of range'), res.output
}

fn test_checked_unsafe_keeps_fixed_array_read_bounds() {
	res := checked_unsafe_compile_and_run(unsafe_fixed_array_read_source, ['-checked-unsafe'],
		'fixed')!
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
	res := checked_unsafe_compile_and_run(unsafe_array_read_source, [
		'-checked-unsafe',
		'-no-bounds-checking',
	], 'override')!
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

const field_access_prelude = '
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

'

const field_access_valid_source = field_access_prelude + '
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

const field_access_after_free_source = field_access_prelude + '
fn main() {
	p := &FieldFoo{x: 7, y: 8}
	unsafe { free(p) }
	println(p.x)
}
'

const field_access_write_after_free_source = field_access_prelude + '
fn main() {
	mut p := &FieldFoo{x: 7, y: 8}
	unsafe { free(p) }
	p.x = 2
}
'

const field_access_promoted_after_free_source = field_access_prelude + '
fn main() {
	o := &FieldOuter{FieldInner: FieldInner{v: 5}}
	unsafe { free(o) }
	println(o.v)
}
'

const field_access_out_of_bounds_source = field_access_prelude + '
fn main() {
	raw := unsafe { malloc(sizeof(int)) }
	p := unsafe { &FieldFoo(raw) }
	println(p.y)
}
'

fn test_checked_field_read_after_free_panics() {
	res := checked_unsafe_compile_and_run(field_access_after_free_source, [
		'-checked-unsafe',
		'-gc',
		'none',
	], 'field_uaf')!
	assert res.exit_code != 0, res.output
	assert res.output.contains('checked-unsafe: use of freed memory'), res.output
}

fn test_checked_field_write_after_free_panics() {
	res := checked_unsafe_compile_and_run(field_access_write_after_free_source, [
		'-checked-unsafe',
		'-gc',
		'none',
	], 'field_uaf_write')!
	assert res.exit_code != 0, res.output
	assert res.output.contains('checked-unsafe: use of freed memory'), res.output
}

fn test_checked_promoted_field_after_free_panics() {
	res := checked_unsafe_compile_and_run(field_access_promoted_after_free_source, [
		'-checked-unsafe',
		'-gc',
		'none',
	], 'field_uaf_promoted')!
	assert res.exit_code != 0, res.output
	assert res.output.contains('checked-unsafe: use of freed memory'), res.output
}

fn test_checked_field_out_of_bounds_panics() {
	res := checked_unsafe_compile_and_run(field_access_out_of_bounds_source, [
		'-checked-unsafe',
		'-gc',
		'none',
	], 'field_oob')!
	assert res.exit_code != 0, res.output
	assert res.output.contains('checked-unsafe: out of bounds pointer access'), res.output
}

fn test_checked_field_access_keeps_lvalues_and_valid_bases() {
	res := checked_unsafe_compile_and_run(field_access_valid_source, [
		'-checked-unsafe',
		'-gc',
		'none',
	], 'field_valid')!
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

const inline_asm_source = '
fn main() {
	asm volatile amd64 {
		; ; ; memory
	}
	println(1)
}
'

const global_asm_source = '
asm amd64 {
	nop
}

fn main() {
	println(1)
}
'

fn checked_unsafe_compile_result(source string, flags []string, tag string) !os.Result {
	dir := os.join_path(os.vtmp_dir(), 'checked_unsafe_compile_${tag}_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'main.v')
	os.write_file(path, source)!
	exe := os.join_path(dir, 'main' + if os.user_os() == 'windows' { '.exe' } else { '' })
	mut args := [@VEXE, '-o', exe]
	args << flags
	args << path
	return os.exec(args)
}

fn test_checked_unsafe_rejects_inline_asm() {
	res := checked_unsafe_compile_result(inline_asm_source, ['-checked-unsafe'], 'inline_asm')!
	assert res.exit_code != 0, res.output
	assert res.output.contains('inline assembly is not allowed under -checked-unsafe'), res.output
}

fn test_checked_unsafe_rejects_global_asm() {
	res := checked_unsafe_compile_result(global_asm_source, ['-checked-unsafe'], 'global_asm')!
	assert res.exit_code != 0, res.output
	assert res.output.contains('inline assembly is not allowed under -checked-unsafe'), res.output
}

fn test_inline_asm_allowed_without_checked_unsafe() {
	out := checked_unsafe_c_output(inline_asm_source, [], 'inline_asm_ok')!
	assert out.contains('"memory"'), 'inline asm was not lowered without -checked-unsafe'
}

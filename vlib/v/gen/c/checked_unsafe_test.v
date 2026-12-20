module c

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

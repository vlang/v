import os
import v.tempname

const fixed_slice_bounds_root = os.join_path(os.vtmp_dir(), 'v_fixed_slice_bounds_${tempname.unique_token()}')

fn testsuite_begin() {
	os.mkdir(fixed_slice_bounds_root) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(fixed_slice_bounds_root) or {}
}

// Only the two bounds tests use the same compiler flags. Build on first use.
fn fixed_slice_bounds_bin() string {
	bin := os.join_path(fixed_slice_bounds_root, 'app' + $if windows { '.exe' } $else { '' })
	if !os.is_file(bin) {
		src_file := os.join_path(fixed_slice_bounds_root, 'main.v')
		os.write_file(src_file, fixed_slice_bounds_source) or { panic(err) }
		compile := os.exec([@VEXE, '-keepc', src_file, '-b', 'c', '-o', bin])
		assert compile.exit_code == 0, compile.output
	}
	return bin
}

const fixed_slice_bounds_source = "
fn start_idx() int {
	println('eval')
	return 1
}

fn check_once() {
	mut a := [3]int{}
	s := a[start_idx()..3]
	println(s.len)
}

fn index(name string, value int) int {
	println(name)
	return value
}

fn check_order() {
	values := [10, 20, 30, 40, 50]!
	println(values[index('start', 1)..index('end', 4)])
	println(values#[index('gated start', -3)..index('gated end', -1)])
}

fn main() {
	match arguments()[1] {
		'once' { check_once() }
		'order' { check_order() }
		else { panic('unknown slice bounds case') }
	}
}
"

// Slicing a fixed array must evaluate the slice bounds exactly once, so
// side-effecting bound expressions are not run multiple times in the generated C.
fn test_fixed_array_slice_evaluates_bounds_once() {
	bin := fixed_slice_bounds_bin()
	run := os.exec([bin, 'once'])
	assert run.exit_code == 0, run.output
	assert run.output.count('eval') == 1, run.output

	generated_c := os.read_file(bin + '.c') or { panic(err) }
	assert !generated_c.contains('(int[3]){a[0], a[1], a[2]}'), generated_c
}

// A fixed-array slice is materialized as an owning array, so under manual
// memory management `unsafe { s.free() }` releases it instead of leaking a
// hidden heap copy of the whole fixed array (#35421).
fn test_fixed_array_slice_copy_is_freeable() {
	root := os.join_path(os.vtmp_dir(), 'v_fixed_slice_free_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }

	src := '
fn take(s []f64) f64 {
	return s[0]
}

fn main() {
	arr := [4]f64{init: 1.0}
	s := arr[1..3]
	_ = take(s)
	unsafe {
		s.free()
	}
}
'
	src_file := os.join_path(root, 'v_fixed_slice_free.v')
	os.write_file(src_file, src) or { panic(err) }
	bin := os.join_path(root, 'v_fixed_slice_free_bin')
	compile := os.exec([@VEXE, '-gc', 'none', '-d', 'trace_free', src_file, '-b', 'c', '-o', bin])
	assert compile.exit_code == 0, compile.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.count('free ptr:') == 1, run.output
}

// C does not order the arguments of a call, so the bounds have to be evaluated
// into temporaries, start first, before the runtime helper is called.
fn test_fixed_array_slice_evaluates_bounds_in_order() {
	bin := fixed_slice_bounds_bin()
	run := os.exec([bin, 'order'])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == ['start', 'end', '[20, 30, 40]', 'gated start',
		'gated end', '[30, 40]'], run.output
	generated_c := os.read_file(bin + '.c') or { panic(err) }
	for line in generated_c.split_into_lines() {
		if line.contains('new_array_from_c_array_range') && line.contains('index(') {
			assert !line.all_after_last('new_array_from_c_array_range').contains('index('), line
		}
	}
}

// A call that returns a fixed array yields a C temporary, which ends with its full
// expression. The slice has to copy the array out of it before it evaluates the bounds.
// Only an optimizing C compiler reuses the stack slot of the temporary.
fn test_fixed_array_slice_of_call_result() {
	$if windows {
		return
	}
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'v_fixed_slice_call_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }

	src := "
struct Holder {
	values [4]int
}

fn numbers() [4]int {
	println('numbers')
	return [1, 2, 3, 4]!
}

fn names() [3]string {
	return ['a\${1}', 'b\${2}', 'c\${3}']!
}

fn pairs() [3][2]int {
	return [[1, 2]!, [3, 4]!, [5, 6]!]!
}

fn maybe() ?[4]int {
	return [1, 2, 3, 4]!
}

fn holder() Holder {
	return Holder{
		values: [1, 2, 3, 4]!
	}
}

fn index(name string, value int) int {
	println(name)
	return value
}

fn main() {
	a := numbers()[1..3]
	println(a)
	println(numbers()[index('start', 1)..index('end', 3)])
	println(numbers()#[index('gated start', -3)..index('gated end', -1)])
	println(names()[1..3])
	println(names()#[-2..3])
	println(pairs()[1..3])
	println((maybe() or { [9, 9, 9, 9]! })[1..3])
	println(holder().values[1..3])
}
"
	src_file := os.join_path(root, 'v_fixed_slice_call.v')
	os.write_file(src_file, src) or { panic(err) }
	bin := os.join_path(root, 'v_fixed_slice_call_bin')
	compile := os.exec([@VEXE, '-gc', 'none', '-cc', cc, '-cflags', '-O2', src_file, '-b', 'c',
		'-o', bin])
	assert compile.exit_code == 0, compile.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == ['numbers', '[2, 3]', 'numbers', 'start',
		'end', '[2, 3]', 'numbers', 'gated start', 'gated end', '[2, 3]', "['b2', 'c3']", "['b2', 'c3']",
		'[[3, 4], [5, 6]]', '[2, 3]', '[2, 3]'], run.output
}

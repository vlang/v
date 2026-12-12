// A private fn that only a generic function of its module names is used, even
// when no program instantiates that generic: an exported generic is what other
// programs call, as an uncalled exported fn is. Its body is checked only for
// the instances a program asks for, so neither an explicit generic call such
// as `helper_gen[T](v)` nor a fn passed as a value used to count as a use, and
// the helpers were reported as unused (issue #33873). An explicit generic call
// in an uncalled exported fn was not counted either.
//
// This is not a checker/tests/modules fixture: those run as `-prod run` with the
// module cache on, which does not show notices from imported modules.
import os

const vexe = @VEXE

const mylib_source = 'module mylib

type Cb = fn (int)

struct Reg {}

fn (mut r Reg) register(cb Cb) {
	cb(1)
}

fn helper_cb(_ int) {}

fn helper_gen[T](_ T) {}

fn helper_plain() int {
	return 3
}

fn method_cb(_ int) {}

fn method_gen[T](_ T) {}

fn plain_gen[T](_ T) {}

fn truly_unused_lib() {}

pub fn entry_fn[T](v T) T {
	mut r := Reg{}
	r.register(helper_cb)
	helper_gen[T](v)
	_ := helper_plain()
	return v
}

pub struct Box[T] {
	value T
}

pub fn (b Box[T]) run() T {
	mut r := Reg{}
	r.register(method_cb)
	method_gen[T](b.value)
	return b.value
}

// An uncalled exported fn that calls a generic with explicit type arguments.
pub fn plain_entry(v int) int {
	plain_gen[int](v)
	return v
}

pub fn version() int {
	return 1
}
'

const main_source = 'module main

import mylib

fn truly_unused_main() {}

fn main() {
	println(mylib.version())
}
'

fn test_helpers_of_uninstantiated_generics_are_not_reported_as_unused() {
	dir := os.join_path(os.vtmp_dir(), 'v3_unused_fn_uninstantiated_generic_${os.getpid()}')
	os.rmdir_all(dir) or {}
	defer {
		os.rmdir_all(dir) or {}
	}
	os.mkdir_all(os.join_path(dir, 'mylib'))!
	os.write_file(os.join_path(dir, 'mylib', 'mylib.v'), mylib_source)!
	main_path := os.join_path(dir, 'main.v')
	os.write_file(main_path, main_source)!
	check := os.exec([vexe, '-check', '-nocolor', main_path])
	assert check.exit_code == 0, check.output
	build := os.exec([vexe, '-nocache', '-nocolor', '-o', os.join_path(dir, 'app.exe'), main_path])
	assert build.exit_code == 0, build.output
	for res in [check, build] {
		notices := res.output.split_into_lines().filter(it.contains('notice: unused function'))
		assert notices.len == 2, res.output
		assert res.output.contains('unused function: `truly_unused_lib`'), res.output
		assert res.output.contains('unused function: `truly_unused_main`'), res.output
	}
}

import os

const vexe = @VEXE

// A private fn that its own module calls only in a `$if` branch this build does
// not take is not unused. Two dotted imports that share the short name `util`
// make the loader rename a module declaration to its import path after parsing,
// which used to lose the record of that call, so the fn was reported as unused
// and `-N` rejected the build.
//
// This is not a checker/tests/modules fixture: those run as `-prod run` with the
// module cache on, which does not show notices from imported modules.
fn util_source(m string) string {
	return 'module util

fn used_only_in_skipped_branch_${m}() int {
	return 1
}

fn unused_${m}() int {
	return 2
}

pub fn value() int {
	\$if never_defined ? {
		return used_only_in_skipped_branch_${m}()
	}
	return 3
}
'
}

fn test_skipped_comptime_use_survives_module_canonicalization() {
	dir := os.join_path(os.vtmp_dir(), 'v3_unused_fn_skipped_comptime_same_short_module_${os.getpid()}')
	os.rmdir_all(dir) or {}
	defer {
		os.rmdir_all(dir) or {}
	}
	for m in ['xa', 'xb'] {
		os.mkdir_all(os.join_path(dir, m, 'util'))!
		os.write_file(os.join_path(dir, m, 'util', 'util.v'), util_source(m))!
	}
	os.write_file(os.join_path(dir, 'main.v'), 'module main

import xa.util as ua
import xb.util as ub

fn main() {
	println(ua.value() + ub.value())
}
')!
	out := os.join_path(dir, 'app.exe')
	res := os.exec([vexe, '-nocache', '-o', '${out}', dir])
	assert res.exit_code == 0, res.output
	for m in ['xa', 'xb'] {
		assert res.output.contains('unused function: `unused_${m}`'), res.output
		assert !res.output.contains('unused function: `used_only_in_skipped_branch_${m}`'), res.output
	}
}

// A private fn that only a generic function of its module names is used, even
// when no program instantiates that generic: an exported generic is what other
// programs call, as an uncalled exported fn is. Its body is checked only for
// the instances a program asks for, so neither an explicit generic call such
// as `helper_gen[T](v)` nor a fn passed as a value used to count as a use, and
// the helpers were reported as unused (issue #33873). An explicit generic call
// in an uncalled exported fn was not counted either. A name that the generic
// declares itself, a field, or a name in another module is no such use.
//
// This is not a checker/tests/modules fixture: those run as `-prod run` with the
// module cache on, which does not show notices from imported modules.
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

// Names a generic declares itself, and fields, are not the private fns they spell.
fn neg_local() {}

fn neg_param() {}

fn neg_loop() {}

fn neg_field() {}

// Only `main` names a `neg_cross`, which a private fn of `mylib` cannot be.
fn neg_cross() {}

pub struct S {
pub:
	neg_field int
}

pub fn local_gen[T](x T) T {
	neg_local := 1
	_ = neg_local
	return x
}

pub fn param_gen[T](neg_param T) T {
	return neg_param
}

pub fn loop_gen[T](x T) T {
	for neg_loop in [1, 2] {
		_ = neg_loop
	}
	return x
}

pub fn field_gen[T](s S, x T) int {
	return s.neg_field
}
'

const main_source = 'module main

import mylib

fn truly_unused_main() {}

const neg_cross = 3

pub fn main_gen[T](x T) int {
	return neg_cross
}

struct P {
	m_name string
}

fn m_name() string {
	return "x"
}

// An instantiated generic that reads a field named as a private fn.
fn show[T](p P, x T) string {
	return p.m_name
}

fn main() {
	println(mylib.version())
	println(show(P{"a"}, 1))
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
		expected := ['truly_unused_lib', 'truly_unused_main', 'neg_local', 'neg_param', 'neg_loop',
			'neg_field', 'neg_cross', 'm_name']
		assert notices.len == expected.len, res.output
		for name in expected {
			assert res.output.contains('unused function: `${name}`'), res.output
		}
	}
}

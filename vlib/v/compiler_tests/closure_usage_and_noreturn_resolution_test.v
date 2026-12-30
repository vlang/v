import os
import v.tempname
import v.util

const implicit_closure_vexe = @VEXE

fn implicit_closure_program(name string, source string) string {
	root := os.join_path(os.vtmp_dir(), 'v_implicit_closure_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	main_file := os.join_path(root, 'main.v')
	os.write_file(main_file, source) or { panic(err) }
	return main_file
}

// closure_runtime_files_of returns the sources of `builtin.closure` among the
// files that the program in `main_file` is made of.
fn closure_runtime_files_of(main_file string) []string {
	listed := os.exec([implicit_closure_vexe, '-nocache', '-silent', '-print-v-files', main_file])
	assert listed.exit_code == 0, listed.output
	return listed.output.split_into_lines().filter(it.replace('\\', '/').contains('/builtin/closure/'))
}

// builtin and the modules that it imports are part of every program: a value in
// them that the import scan cannot tell from a bound method loads the closure
// runtime everywhere.
fn test_a_program_without_closures_does_not_load_the_closure_runtime() {
	main_file := implicit_closure_program('hello', "fn main() {
	println('hello')
}
")
	defer {
		os.rmdir_all(os.dir(main_file)) or {}
	}
	assert closure_runtime_files_of(main_file) == []
}

// A name that a branch of a function declares with several others, and another
// branch with a value of its own, is of the type of neither.
fn test_a_program_with_a_bound_method_of_a_name_declared_twice_loads_the_closure_runtime() {
	main_file := implicit_closure_program('bound_method', "struct Item {}

fn (item Item) len() int {
	return 7
}

fn pair() (string, int) {
	return 'text', 1
}

fn use(flag bool, items map[string]Item) int {
	if flag {
		value, _ := pair()
		return value.len
	} else {
		value := items['a']
		callback := value.len
		return callback()
	}
}

fn main() {
	println(use(true, {}) + use(false, {
		'a': Item{}
	}))
}
")
	defer {
		os.rmdir_all(os.dir(main_file)) or {}
	}
	assert closure_runtime_files_of(main_file).len > 0
	ran := os.exec([implicit_closure_vexe, '-nocache', 'run', main_file])
	assert ran.exit_code == 0, ran.output
	assert ran.output.trim_space() == '11', ran.output
}

fn implicit_closure_shadow_program(name string, source string) string {
	main_file := implicit_closure_program(name, source)
	root := os.dir(main_file)
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'closure_runtime_collision' }\n") or {
		panic(err)
	}
	os.mkdir_all(os.join_path(root, 'closure')) or { panic(err) }
	os.write_file(os.join_path(root, 'closure', 'closure.v'), 'module closure
pub fn sample() int { return 7 }
pub fn closure_init() int { return 21 }

pub struct Lifetime {
mut:
	callback fn () int = unsafe { nil }
}

pub fn (mut lifetime Lifetime) frame(callback fn () int) {
	lifetime.callback = callback
}

pub fn (lifetime Lifetime) value() int {
	return lifetime.callback()
}
') or { panic(err) }
	return main_file
}

fn test_project_closure_module_initializer_runs_only_when_called() {
	main_file := implicit_closure_shadow_program('user_initializer', r'module main
import closure

fn main() {
	closure.closure_init()
}
')
	defer {
		os.rmdir_all(os.dir(main_file)) or {}
	}
	// Keep this module free of callbacks so the builtin runtime is not loaded.
	os.write_file(os.join_path(os.dir(main_file), 'closure', 'closure.v'), r'module closure

pub fn closure_init() {
	println("once")
}
') or { panic(err) }
	// The builtin runtime may still be loaded: every program that is not a trivial
	// literal output parses `strings`, whose untyped selectors the import scan
	// cannot tell from bound methods. Its startup must not run the user's
	// `closure_init`, which prints once, when main calls it.
	ran := os.exec([implicit_closure_vexe, '-nocache', 'run', main_file])
	assert ran.exit_code == 0, ran.output
	assert ran.output.trim_space() == 'once', ran.output
}

const implicit_closure_binary = os.join_path(os.vtmp_dir(), 'v_implicit_closure_${tempname.unique_token()}' +
	$if windows { '.exe' } $else { '' })

// Both cases need the project module to shadow the implicitly loaded closure runtime.
fn run_implicit_closure_case(name string) os.Result {
	if os.is_file(implicit_closure_binary) {
		return os.exec([implicit_closure_binary, name])
	}
	main_file := implicit_closure_shadow_program('module_collision', r'module main
import closure

struct Item {
	value int
}

fn (item Item) read() int {
	return item.value
}

fn check_symbols() {
	seed := closure.sample()
	assert closure.closure_init() == 21
	callback := fn [seed] () int {
		return seed + 1
	}
	assert callback() == 8
	captured_thread := spawn callback()
	captured := captured_thread.wait()
	assert captured == 8
	item := Item{value: seed}
	bound := item.read
	assert bound() == 7
	read_thread := spawn item.read()
	read_value := read_thread.wait()
	assert read_value == 7
	values := [seed, 8]
	owned := fn [values] () int {
		return values[0] + values[1]
	}
	assert owned() == 15
	println("ok")
}

fn check_callback() {
	seed := closure.sample()
	mut lifetime := closure.Lifetime{}
	lifetime.frame(fn [seed] () int {
		return seed
	})
	other_seed := seed + 100
	other := fn [other_seed] () int {
		return other_seed
	}
	assert other() == 107
	// The user API retains its callback; it is not the runtime borrowing API.
	assert lifetime.value() == 7
	mut recursive := fn (n int) int {
		return n
	}
	recursive = fn [recursive, seed] (n int) int {
		if n == 0 {
			return seed
		}
		return recursive(n - 1) + 1
	}
	assert recursive(3) == 10
	println("ok")
}

fn main() {
	match arguments()[1] {
		"symbols" { check_symbols() }
		"callback" { check_callback() }
		else { panic("unknown closure case") }
	}
}
')
	defer {
		os.rmdir_all(os.dir(main_file)) or {}
	}
	return os.exec([implicit_closure_vexe, '-nocache', '-o', implicit_closure_binary, 'run', main_file,
		name])
}

fn test_project_closure_module_keeps_implicit_runtime_symbols_distinct() {
	ran := run_implicit_closure_case('symbols')
	assert ran.exit_code == 0, ran.output
	assert ran.output.trim_space() == 'ok', ran.output
}

fn test_project_closure_module_keeps_explicit_runtime_state_distinct() {
	main_file := implicit_closure_shadow_program('lifetime_collision', r'module main
import closure
import builtin.closure as closure_runtime

fn main() {
	assert closure.sample() == 7
	assert closure.closure_init() == 21
	mut empty := closure_runtime.Lifetime{}
	empty.dispose()!
	mut lifetime := closure_runtime.new_lifetime()
	lifetime.reclaim_all()!
	lifetime.dispose()!
	println("ok")
}
')
	defer {
		os.rmdir_all(os.dir(main_file)) or {}
	}
	ran := os.exec([implicit_closure_vexe, '-nocache', 'run', main_file])
	assert ran.exit_code == 0, ran.output
	assert ran.output.trim_space() == 'ok', ran.output
}

fn test_project_closure_module_keeps_callback_ownership_and_self_capture() {
	ran := run_implicit_closure_case('callback')
	assert ran.exit_code == 0, ran.output
	assert ran.output.trim_space() == 'ok', ran.output
}

fn test_optional_match_and_generic_closure_codegen_regressions() {
	root := os.join_path(os.vtmp_dir(), 'v_result_codegen_${tempname.unique_token()}')
	os.mkdir(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	bin := os.join_path(root, 'app')
	src := os.join_path(root, 'main.v')
	os.write_file(src, '
struct Outcome[T] {
	value T
	err   IError = none
}

fn retry_op[T](op fn () Outcome[T]) Outcome[T] {
	result := op()
	if result.err is none {
		return result
	}
	return Outcome[T]{
		value: result.value
		err:   error("fail: \${result.err.msg()}")
	}
}

// #27984: a generic closure can return a struct with an IError field.
fn check_generic_closure() {
	mut count := 0
	operation := fn [mut count] () Outcome[int] {
		count++
		if count == 3 {
			return Outcome[int]{
				value: 42
			}
		}
		return Outcome[int]{
			err: error("boom \${count}")
		}
	}
	result := retry_op(operation)
	println("\${result.value},\${result.err.msg()}")
}

fn convert(value int) !int {
	return value
}

// #27981: an optional binding can propagate a Result inside a match branch.
fn transform(input ?int, flag bool) !int {
	return match flag {
		true {
			if value := input {
				normalized := convert(value)!
				normalized
			} else {
				0
			}
		}
		false {
			0
		}
	}
}

fn main() {
	check_generic_closure()
	println("\${transform(66, true)!},\${transform(none, true)!},\${transform(66, false)!}")
}
') or { panic(err) }
	compile := os.exec([@VEXE, '-nocache', src, '-b', 'c', '-o', bin])
	assert compile.exit_code == 0, compile.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.split_into_lines() == ['0,fail: boom 1', '66,0,0'], run.output
}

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
	dir := os.join_path(os.vtmp_dir(), 'v_unused_fn_skipped_comptime_same_short_module_${os.getpid()}')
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
	dir := os.join_path(os.vtmp_dir(), 'v_unused_fn_uninstantiated_generic_${os.getpid()}')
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

@[noreturn]
fn exit_inner() {
	exit(1)
}

@[noreturn]
fn exit_outer() {
	exit_inner()
}

@[noreturn]
fn imported_exit_outer() {
	util.verror('test error', 'stop')
}

fn test_noreturn_function_can_delegate_to_another_noreturn_function() {
	assert true
}

// compile runs `v <command>` on a project with the supplied local modules.
fn compile(name string, command string, modules map[string]string, main_source string) (int, string) {
	dir := os.join_path(os.vtmp_dir(), 'v_noreturn_${name}_${os.getpid()}')
	os.rmdir_all(dir) or {}
	defer {
		os.rmdir_all(dir) or {}
	}
	write_noreturn_project(dir, name, modules, main_source)
	res := os.exec([vexe, '${command}', dir])
	return res.exit_code, res.output
}

fn write_noreturn_project(dir string, name string, modules map[string]string, main_source string) {
	for mod, source in modules {
		os.mkdir_all(os.join_path(dir, mod)) or { panic(err) }
		os.write_file(os.join_path(dir, mod, '${mod}.v'), source) or { panic(err) }
	}
	os.write_file(os.join_path(dir, 'v.mod'), "Module{ name: '${name}' }\n") or { panic(err) }
	os.write_file(os.join_path(dir, 'main.v'), main_source) or { panic(err) }
}

const logger_source = "module logger

pub struct Logger {
pub:
	level int
}

pub fn panic() Logger {
	return Logger{
		level: 5
	}
}

pub fn same_module() Logger {
	return panic()
}

fn may() !Logger {
	return error('no')
}

pub fn in_or_block() Logger {
	return may() or { panic() }
}
"

const runner_source = "module runner

pub fn exit() int {
	return 4
}

pub fn same_module() int {
	return exit()
}

fn may() !int {
	return error('no')
}

pub fn in_or_block() int {
	return may() or { exit() }
}
"

const noreturn_runtime_dir = os.join_path(os.vtmp_dir(), 'v_noreturn_runtime_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir(noreturn_runtime_dir) or { panic(err) }
}

fn testsuite_end() {
	os.rm(implicit_closure_binary) or {}
	os.rmdir_all(noreturn_runtime_dir) or {}
}

// Share the successful build while running each name collision in its own process.
fn run_noreturn_case(name string) (int, string) {
	output := os.join_path(noreturn_runtime_dir, 'program' + $if windows { '.exe' } $else { '' })
	if os.is_file(output) {
		res := os.exec([output, name])
		return res.exit_code, res.output
	}
	write_noreturn_project(noreturn_runtime_dir, 'runtime_cases', {
		'logger': logger_source
		'runner': runner_source
		'a':      'module a

@[noreturn]
pub fn fail() {
	exit(3)
}
'
		'b':      'module b

pub fn fail() int {
	return 1
}
'
	}, 'module main

import a
import b
import logger
import runner

fn fail() int {
	return 2
}

fn check_panic() {
	println(logger.panic().level)
	println(logger.same_module().level)
	println(logger.in_or_block().level)
}

fn check_leak() {
	println(b.fail() + fail())
	if b.fail() > 1 {
		a.fail()
	}
}

fn check_exit() {
	println(runner.exit())
	println(runner.same_module())
	println(runner.in_or_block())
}

fn main() {
	match arguments()[1] {
		"panic_fn" { check_panic() }
		"leak" { check_leak() }
		"exit_fn" { check_exit() }
		else { panic("unknown noreturn case") }
	}
}
')
	res := os.exec([vexe, '-o', output, 'run', noreturn_runtime_dir, name])
	return res.exit_code, res.output
}

fn test_module_fn_named_like_a_noreturn_builtin_returns_normally() {
	code, output := run_noreturn_case('panic_fn')
	assert code == 0, output
	assert output.trim_space().split_into_lines() == ['5', '5', '5'], output
}

fn test_noreturn_attrib_does_not_leak_to_same_named_functions() {
	code, output := run_noreturn_case('leak')
	assert code == 0, output
	assert output.trim_space() == '3', output
}

fn test_module_fn_named_exit_returns_normally() {
	code, output := run_noreturn_case('exit_fn')
	assert code == 0, output
	assert output.trim_space().split_into_lines() == ['4', '4', '4'], output
}

const invalid_noreturn_modules = {
	'logger': 'module logger

pub struct Logger {}

pub fn panic() Logger {
	return Logger{}
}

pub fn falls_through() int {
	panic()
}
'
	'runner': 'module runner

pub fn exit() int {
	return 4
}

pub fn falls_through() int {
	exit()
}
'
	'a':      'module a

@[noreturn]
pub fn fail() {
	return
}
'
}

struct NoreturnDiagnostics {
mut:
	output string
}

const noreturn_diagnostics = &NoreturnDiagnostics{}

// Both falls_through functions have the same diagnostic. Check its source file
// even when the selected tests share a single compiler invocation.
fn check_noreturn_rejection(name string, expected string) {
	mut diagnostics := noreturn_diagnostics
	flags := os.getenv('VFLAGS')
	separate := flags.contains('-message-limit') || flags.contains('-Wfatal-errors')
	if separate || diagnostics.output == '' {
		mut modules := map[string]string{}
		mut imports := []string{}
		mut calls := []string{}
		for mod, source in invalid_noreturn_modules {
			if separate && mod != name {
				continue
			}
			modules[mod] = source
			imports << 'import ${mod}'
			calls << if mod == 'a' { 'a.fail()' } else { 'println(${mod}.falls_through())' }
		}
		code, output := compile('invalid', 'run', modules, 'module main

${imports.join("\n")}

fn main() {
	${calls.join("\n\t")}
}
')
		assert code != 0, output
		diagnostics.output = output
	}
	lines := diagnostics.output.split_into_lines()
	assert lines.any(os.file_name(it).starts_with('${name}.v:') && it.ends_with(': error: ${expected}')), 'expected ${name}.v: ${expected}\n${diagnostics.output}'
}

fn test_missing_return_after_module_panic_call_is_reported() {
	check_noreturn_rejection('logger', 'missing return at end of function `falls_through`')
}

fn test_missing_return_after_module_exit_call_is_reported() {
	check_noreturn_rejection('runner', 'missing return at end of function `falls_through`')
}

fn test_noreturn_module_fn_with_return_is_still_rejected() {
	check_noreturn_rejection('a', '[noreturn] functions cannot use return statements')
}

const bridge_source = "module bridge

@[noreturn]
fn C.foreign_halt()

pub fn stop() int {
	C.foreign_halt()
}

@[noreturn]
pub fn halt() {
	C.foreign_halt()
}

pub fn wrapped() int {
	halt()
}

fn may() !int {
	return error('no')
}

pub fn in_or_block() int {
	return may() or { C.foreign_halt() }
}
"

fn test_noreturn_foreign_fn_declared_in_a_module_terminates_calls() {
	// -check only: the foreign function is never defined, so nothing is linked.
	code, output := compile('foreign', '-check', {
		'bridge': bridge_source
	}, 'module main

import bridge

fn main() {
	println(bridge.stop())
	println(bridge.wrapped())
	println(bridge.in_or_block())
}
')
	assert code == 0, output
}

fn test_noreturn_foreign_fn_does_not_leak_to_same_named_module_fn() {
	code, output := compile('foreign_leak', '-check', {
		'bridge': 'module bridge

@[noreturn]
fn C.foreign_halt()

pub fn foreign_halt() int {
	return 1
}

pub fn falls_through() int {
	foreign_halt()
}
'
	}, 'module main

import bridge

fn main() {
	println(bridge.foreign_halt())
	println(bridge.falls_through())
}
')
	assert code != 0, output
	assert output.contains('missing return at end of function `falls_through`'), output
	assert !output.contains('[noreturn] functions cannot use return statements'), output
}

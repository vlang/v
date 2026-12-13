import os
import v.tempname

const implicit_closure_vexe = @VEXE

fn implicit_closure_program(name string, source string) string {
	root := os.join_path(os.vtmp_dir(), 'v3_implicit_closure_${name}_${os.getpid()}')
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

fn test_project_closure_module_keeps_implicit_runtime_symbols_distinct() {
	main_file := implicit_closure_shadow_program('module_collision', r'module main
import closure

struct Item {
	value int
}

fn (item Item) read() int {
	return item.value
}

fn main() {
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
')
	defer {
		os.rmdir_all(os.dir(main_file)) or {}
	}
	ran := os.exec([implicit_closure_vexe, '-nocache', 'run', main_file])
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
	main_file := implicit_closure_shadow_program('callback_collision', r'module main
import closure

fn main() {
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
')
	defer {
		os.rmdir_all(os.dir(main_file)) or {}
	}
	ran := os.exec([implicit_closure_vexe, '-nocache', 'run', main_file])
	assert ran.exit_code == 0, ran.output
	assert ran.output.trim_space() == 'ok', ran.output
}

fn test_optional_match_and_generic_closure_codegen_regressions() {
	root := os.join_path(os.vtmp_dir(), 'v3_result_codegen_${tempname.unique_token()}')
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

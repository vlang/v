import os
import time
import v.cmdexec

const generic_mut_argument_compiler_env = {
	'VFLAGS':  ''
	'VOSARGS': ''
}

fn fastc_generic_fixture(name string, source string) string {
	root := os.join_path(os.vtmp_dir(), 'fastc_generic_${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'fastc_generic' }") or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'main.v'), source) or { panic(err) }
	return root
}

const fastc_generic_batch_root = os.join_path(os.vtmp_dir(),
	'fastc_generic_batch_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fastc_generic_batch_root) or {}
}

fn fastc_generic_batch_program() string {
	program := os.join_path(fastc_generic_batch_root, 'program')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(fastc_generic_batch_root) or { panic(err) }
	os.write_file(os.join_path(fastc_generic_batch_root, 'v.mod'), "Module { name: 'fastc_generic' }") or {
		panic(err)
	}
	cases := {
		'mut':               fastc_generic_mut_source
		'stub':              fastc_generic_stub_source
		'shadow':            fastc_generic_shadow_source
		'literal':           fastc_generic_literal_source
		'on_demand_shadow':  fastc_generic_on_demand_shadow_source
		'literal_shadow':    fastc_generic_literal_shadow_source
		'pointer_prototype': fastc_generic_pointer_prototype_source
		'pointer_field':     fastc_generic_pointer_field_source
	}
	// Keep the bracketed prototype and top-level constant in their original entry module.
	entry_cases := {
		'pointer_bracketed': fastc_generic_pointer_bracketed_source
		'after_shadow':      fastc_generic_after_shadow_source
	}
	mut imports := []string{cap: cases.len}
	mut branches := []string{cap: cases.len + entry_cases.len}
	for name, fixture in entry_cases {
		entry_source := fixture.replace_once('\nfn main() {', '\nfn check_${name}() {')
		os.write_file(os.join_path(fastc_generic_batch_root, '${name}.v'), entry_source) or {
			panic(err)
		}
		branches << '"${name}" { check_${name}() }'
	}
	for name, fixture in cases {
		// Each probe keeps its own functions and generic instances.
		module_name := 'probe_${name}'
		assert fixture.starts_with('module main\n') && fixture.contains('\nfn main() {'), name
		module_dir := os.join_path(fastc_generic_batch_root, module_name)
		os.mkdir_all(module_dir) or { panic(err) }
		module_source := 'module ${module_name}\n' +
			fixture.all_after('module main\n').replace_once('\nfn main() {', '\npub fn exercise() {')
		os.write_file(os.join_path(module_dir, '${module_name}.v'), module_source) or { panic(err) }
		imports << 'import ${module_name}'
		branches << '"${name}" { ${module_name}.exercise() }'
	}
	dispatch := 'module main
${imports.join('\n')}

fn C.getenv(&char) &char

fn main() {
	selected := unsafe { C.getenv(c"FASTC_GENERIC_CASE") }
	if selected == unsafe { nil } { panic("missing FastC generic case") }
	match unsafe { cstring_to_vstring(selected) } {
		${branches.join('\n')}
		else { panic("unknown FastC generic case") }
	}
}
'
	os.write_file(os.join_path(fastc_generic_batch_root, 'main.v'), dispatch) or { panic(err) }
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-o', program,
		fastc_generic_batch_root], '', generic_mut_argument_compiler_env)
	assert build.exit_code == 0, build.output
	return program
}

fn run_fastc_generic_case(name string) os.Result {
	return cmdexec.run_in_merged_with_env(fastc_generic_batch_program(), [], '', {
		'FASTC_GENERIC_CASE': name
	})
}

const fastc_generic_sink = 'module main

struct Sink {
mut:
	n int
}

fn (mut s Sink) send(x int) {
	s.n += x
}

struct Holder {
mut:
	sink Sink
}

fn pass[S](mut st S, x int) {
	st.send(x)
}
'

const fastc_generic_mut_source = fastc_generic_sink + '
fn main() {
	mut s := Sink{}
	pass(mut s, 2)
	pass(mut s, 3)
	println(s.n)
}
'

// `f(mut x)` instantiates `f` for x's type, so the body runs on the caller's value.
fn test_fastc_generic_called_with_a_mut_argument_is_instantiated() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_generic_case('mut')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '5'
}

const fastc_generic_stub_source = fastc_generic_sink + '
fn main() {
	mut h := Holder{}
	pass(mut h.sink, 3)
	println(h.sink.n)
}
'

fn test_fastc_generic_called_with_a_mut_field_argument_is_instantiated() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_generic_case('stub')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '3', run.output
}

// A generic callback passed without a concrete instance must report that missing
// instance instead of running a fake body.
fn test_fastc_generic_called_without_an_instance_reports_the_call() {
	$if !macos && !linux {
		return
	}
	root := fastc_generic_fixture('uninferred', fastc_generic_sink + '\nfn invoke(callback fn (mut Sink, int), mut sink Sink) { callback(mut sink, 3) }\nfn main() { mut sink := Sink{}; invoke(pass, mut sink); println(sink.n) }\n')
	defer { os.rmdir_all(root) or {} }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-o', program, root], '', generic_mut_argument_compiler_env)
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code != 0, run.output
	assert run.output.contains('generic function `pass` was called without a concrete instance'), run.output
}

const fastc_generic_shadow_source = fastc_generic_sink + '
fn bump(mut s Sink, x int) {
	s.n += 10 * x
}

fn invoke(pass fn (mut Sink, int), mut s Sink) {
	pass(mut s, 1)
}

fn main() {
	mut s := Sink{}
	invoke(bump, mut s)
	pass(mut s, 2)
	println(s.n)
}
'

// A parameter named like a generic function is the parameter: `pass(mut s)` calls the
// callback it holds, not the generic `pass`.
fn test_fastc_parameter_shadowing_a_generic_is_called_as_the_parameter() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_generic_case('shadow')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '12'
}

const fastc_generic_literal_source = fastc_generic_sink + '
struct Other {
mut:
	pad [4]i64
	n   int
}

fn (mut o Other) send(x int) {
	o.n += x
}

fn main() {
	mut s := Sink{}
	cb := fn () {
		mut s := Other{}
		pass(mut s, 5)
		println(s.n)
	}
	cb()
	pass(mut s, 2)
	println(s.n)
}
'

// A function literal's own `s` ends with the literal: the `pass(mut s)` after it is
// instantiated for the enclosing `s`.
fn test_fastc_generic_after_a_function_literal_uses_the_enclosing_variable() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_generic_case('literal')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '5\n2'
}

const fastc_generic_after_shadow_source = 'module main

fn transform[T](x T) T {
	return x
}

fn hold(transform fn (int) int) int {
	return transform(2)
}

const answer = transform(1)

fn double(x int) int {
	return x * 2
}

fn main() {
	println(answer)
	println(hold(double))
}
'

// A parameter shadows a generic only inside its function: a constant initialized after
// it with a call to that generic gets an instance for the call.
fn test_fastc_generic_called_after_a_function_with_a_shadowing_parameter_is_instantiated() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_generic_case('after_shadow')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '1\n4'
}

const fastc_generic_on_demand_shadow_source = 'module main

struct Box {
	v int
}

fn transform[T](x T) T {
	return x
}

fn hold(transform fn (int) int) int {
	a := transform(2)
	println(transform(3))
	return a + transform(4)
}

fn double(x int) int {
	return x * 2
}

fn main() {
	b := Box{
		v: 3
	}
	println(transform(b.v))
	println(hold(double))
}
'

// A generic left to on-demand instantiation is still never called through a parameter of its
// name: `transform(2)` calls the callback, with the callback's argument and result types.
fn test_fastc_parameter_shadowing_an_on_demand_generic_is_called_as_the_parameter() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_generic_case('on_demand_shadow')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '3\n6\n12'
}

// A single-file build calls a callback parameter, also one named like a generic, through
// the parameter, with or without the real builtin.
fn test_fastc_single_file_calls_callback_parameters() {
	$if !macos && !linux {
		return
	}
	root := fastc_generic_fixture('single_file_callback', 'module main

fn transform[T](x T) T {
	return x
}

fn hold(transform fn (int) int) int {
	return transform(2)
}

fn apply(cb fn (int) int) int {
	return cb(3)
}

fn double(x int) int {
	return x * 2
}

fn main() {
	println(transform(1))
	println(hold(double))
	println(apply(double))
}
')
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	program := os.join_path(root, 'program')
	for defines in [[]string{}, ['-d', 'fastc_real_builtin']] {
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', ...defines, '-o', program,
			source], '', generic_mut_argument_compiler_env)
		assert build.exit_code == 0, '${defines}: ${build.output}'
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '1\n4\n6', defines.str()
	}
}

const fastc_generic_literal_shadow_source = 'module main

fn transform[T](x T) T {
	return x
}

fn double(x int) int {
	return x * 2
}

fn make(transform fn (int) int) fn (int) int {
	println(transform(5))
	return double
}

fn main() {
	apply := fn (transform fn (int) int) int {
		return transform(2)
	}
	check := fn (transform fn (int) int) ?int {
		return transform(3)
	}
	run := fn (transform fn (int) int) {
		println(transform(4))
	}
	println(transform(1))
	println(apply(double))
	println(check(double) or { 0 })
	run(double)
	make(double)
}
'

// A function literal's parameters, and those of a function returning a function type, shadow
// a generic of the same name: `transform(2)` calls the callback.
fn test_fastc_literal_parameter_shadowing_a_generic_is_called_as_the_parameter() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_generic_case('literal_shadow')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '1\n4\n6\n8\n10'
}

const fastc_generic_pointer_prototype_source = 'module main

type Scale = fn (int) int

fn hold(cb fn (int) int) int {
	return cb(-2)
}

fn halve(cb fn (f32) f32) f32 {
	return cb(3.0)
}

fn scale(cb Scale) int {
	return cb(1500000000)
}

fn double(x int) int {
	return x * 2
}

fn half(x f32) f32 {
	return x * 0.5
}

fn main() {
	println(hold(double))
	println(int(halve(half) * 10))
	println(scale(double))
}
'

const fastc_generic_pointer_field_source = 'module main

struct Ops {
	op fn (int) int = unsafe { nil }
}

fn double(x int) int {
	return x * 2
}

fn main() {
	ops := Ops{
		op: double
	}
	big := ops.op(3000000000)
	println(big)
}
'

// A call through a function-typed parameter, alias or field converts its arguments and
// result to the function type's C types, as a direct call does: a negative `int`, an `f32`
// and an `int` past 32 bits reach the callee intact.
fn test_fastc_function_pointer_calls_use_the_prototype() {
	$if !macos && !linux {
		return
	}
	directory_run := run_fastc_generic_case('pointer_prototype')
	assert directory_run.exit_code == 0, directory_run.output
	assert directory_run.output.trim_space() == '-4\n15\n3000000000', directory_run.output
	root := fastc_generic_fixture('function_pointer_prototype', fastc_generic_pointer_prototype_source)
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	program := os.join_path(root, 'program')
	for arguments in [[source], ['-d', 'fastc_real_builtin', source]] {
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-o', program, ...arguments], '', generic_mut_argument_compiler_env)
		assert build.exit_code == 0, '${arguments}: ${build.output}'
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '-4\n15\n3000000000', arguments.str()
	}
	run := run_fastc_generic_case('pointer_field')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '6000000000'
}

fn test_fastc_generic_in_top_level_constant_does_not_inherit_parameter_shadowing() {
	$if !macos && !linux {
		return
	}
	root := fastc_generic_fixture('constant_scope', 'module main
fn transform[T](value T) T { return value }
fn hold(transform fn (int) int) {}
const answer = transform(7)
fn main() { println(answer) }
')
	defer {
		os.rmdir_all(root) or {}
	}
	for backend in ['c', 'fastc'] {
		program := os.join_path(root, 'program_${backend}')
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', backend, '-gc', 'none', '-nocache',
			'-o', program, root], '', generic_mut_argument_compiler_env)
		assert build.exit_code == 0, build.output
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '7', run.output
	}
}

const fastc_generic_pointer_bracketed_source = 'module main

struct Box[T] {
	v T
}

struct Event {
	a int
	b int
}

fn take_events(ch chan Event) int {
	return 11
}

fn total(m map[string]int) int {
	mut t := 0
	for _, v in m {
		t += v
	}
	return t
}

fn unbox(b Box[int]) int {
	return b.v
}

fn sum(xs []int) int {
	mut t := 0
	for x in xs {
		t += x
	}
	return t
}

fn apply_map(cb fn (map[string]int) int, values map[string]int) int {
	return cb(values)
}

fn apply_box(cb fn (Box[int]) int, b Box[int]) int {
	return cb(b)
}

fn apply_arr(cb fn ([]int) int, xs []int) int {
	return cb(xs)
}

fn apply_chan(cb fn (chan Event) int, ch chan Event) int {
	return cb(ch)
}

fn main() {
	println(apply_map(total, {
		"a": 1
		"b": 2
	}))
	println(apply_box(unbox, Box[int]{
		v: -7
	}))
	println(apply_arr(sum, [1, 2, -10]))
	events := chan Event{cap: 1}
	println(apply_chan(take_events, events))
}
'

fn test_fastc_function_pointer_prototype_reads_type_only_bracketed_parameters() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_generic_case('pointer_bracketed')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '3\n-7\n-7\n11'
}

fn test_fastc_function_pointer_prototypes_allow_mixed_parameter_names() {
	$if !macos && !linux {
		return
	}
	root := fastc_generic_fixture('mixed_callback_parameters', 'module main

fn add_float(left f32, right f32) f32 { return left + right }
fn add_int(left int, right int) int { return left + right }
fn unnamed_first(cb fn (f32, right f32) f32) f32 { return cb(3.0, 4.0) }
fn named_first(cb fn (left f32, f32) f32) f32 { return cb(3.0, 4.0) }

struct Ops {
	op fn (int, right int) int = unsafe { nil }
	reverse fn (left int, int) int = unsafe { nil }
}

fn main() {
	println(int(unnamed_first(add_float) * 10))
	println(int(named_first(add_float) * 10))
	ops := Ops{op: add_int, reverse: add_int}
	left_result := ops.op(3, 4)
	right_result := ops.reverse(3, 4)
	println(left_result)
	println(right_result)
}
')
	defer {
		os.rmdir_all(root) or {}
	}
	for backend in ['c', 'fastc'] {
		program := os.join_path(root, 'program_' + backend)
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', backend, '-gc', 'none', '-nocache',
			'-o', program, root], '', generic_mut_argument_compiler_env)
		assert build.exit_code == 0, '${backend}: ${build.output}'
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '70\n70\n7\n7', '${backend}: ${run.output}'
	}
}

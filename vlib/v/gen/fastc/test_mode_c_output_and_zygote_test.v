module main

import os
import time
import v.cmdexec

const test_mode_compiler_env = {
	'VFLAGS':  ''
	'VOSARGS': ''
}

fn fastc_test_mode_root(name string) string {
	root := os.join_path(os.vtmp_dir(), 'fastc_test_mode_${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'fastc_test_mode' }") or {
		panic(err)
	}
	return root
}

// A _test.v file builds, on the full runtime without asking for it, as a program whose main
// runs its tests in source order between testsuite_begin and testsuite_end: a failed assert
// reports itself and ends only its test, a test returning an error fails with its message as
// the C harness reports it, and the exit status is 1 when any test failed.
fn test_fastc_runs_a_test_file() {
	$if !macos && !linux {
		return
	}
	root := fastc_test_mode_root('runner')
	defer {
		os.rmdir_all(root) or {}
	}
	test_file := os.join_path(root, 'calc_test.v')
	os.write_file(test_file, "module main

fn may(n int) !int {
	if n < 0 {
		return error('negative')
	}
	return n
}

fn testsuite_begin() {
	println('begin')
}

fn testsuite_end() {
	println('end')
}

fn test_ok() {
	assert 1 + 1 == 2
	println('ok ran')
}

fn test_fails() {
	assert 2 == 3, 'deliberate'
	println('not reached')
}

fn test_after() {
	println('after ran')
}

fn test_result() ! {
	_ := may(-1)!
	println('not reached')
}

fn test_propagates() {
	x := may(-2) or { 0 }
	assert x == 0
	assert may(5)! == 5
}
") or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-o', program, test_file], '', test_mode_compiler_env)
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 1, run.output
	for line in ['begin', 'ok ran', 'calc_test.v:24: test_fails: assert: deliberate', 'FAIL: test_fails',
		'after ran', 'calc_test.v:33: fn test_result failed propagation with error: negative',
		'FAIL: test_result', 'end', '2 of 5 tests failed'] {
		assert run.output.contains(line), run.output
	}
	assert !run.output.contains('not reached'), run.output
	assert !run.output.contains('FAIL: test_propagates'), run.output
}

// A backend-qualified test file runs too, each test between before_each and after_each: a
// failed before_each skips its test and after_each still runs. The file's own main is an
// ordinary function a test can call.
fn test_fastc_test_file_hooks_and_own_main() {
	$if !macos && !linux {
		return
	}
	root := fastc_test_mode_root('hooks')
	defer {
		os.rmdir_all(root) or {}
	}
	test_file := os.join_path(root, 'hooks_test.c.v')
	os.write_file(test_file, "module main

__global (
	runs int
)

fn main() {
	println('own main')
}

fn before_each() {
	runs++
	println('before \${runs}')
	assert runs != 2, 'setup'
}

fn after_each() {
	println('after \${runs}')
}

fn test_one() {
	main()
}

fn test_skipped() {
	println('not reached')
}

fn test_three() {
	println('three')
}
") or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-enable-globals', '-o', program,
		test_file], '', test_mode_compiler_env)
	assert build.exit_code == 0, build.output
	run := cmdexec.run_in_merged(program, [], '')
	assert run.exit_code == 1, run.output
	assert run.output.trim_space().split_into_lines().map(it.all_after('hooks_test.c.v:')) == [
		'before 1',
		'own main',
		'after 1',
		'before 2',
		'14: before_each: assert: setup',
		'after 2',
		'FAIL: test_skipped',
		'before 3',
		'three',
		'after 3',
		'1 of 3 tests failed',
	], run.output
}

// Tests run in the order they are declared, whatever a comment or string earlier in the file
// spells, and a test returning an error reports the line of its own body. A failed assert runs
// the deferred blocks a return from it would run, innermost first, before its test ends.
fn test_fastc_test_file_declaration_order_and_assert_defers() {
	$if !macos && !linux {
		return
	}
	root := fastc_test_mode_root('order')
	defer {
		os.rmdir_all(root) or {}
	}
	test_file := os.join_path(root, 'order_test.v')
	os.write_file(test_file, "module main

// fn test_late( is declared last
const quoted = 'fn test_middle('

fn test_early() {
	defer {
		println('early cleanup')
	}
	if quoted.len > 0 {
		defer {
			println('inner cleanup')
		}
		assert quoted.len == 0, 'early'
	}
	println('not reached')
}

fn test_middle() {
	println('middle')
}

fn test_late() ! {
	println('late')
	return error('late failed')
}
") or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-o', program, test_file], '', test_mode_compiler_env)
	assert build.exit_code == 0, build.output
	run := cmdexec.run_in_merged(program, [], '')
	assert run.exit_code == 1, run.output
	assert run.output.trim_space().split_into_lines().map(it.all_after('order_test.v:')) == [
		'14: test_early: assert: early',
		'inner cleanup',
		'early cleanup',
		'FAIL: test_early',
		'middle',
		'late',
		'25: fn test_late failed propagation with error: late failed',
		'FAIL: test_late',
		'2 of 3 tests failed',
	], run.output
}

// A test that takes parameters is refused as V refuses it; a method named like a test is not
// a test.
fn test_fastc_refuses_tests_with_parameters() {
	$if !macos && !linux {
		return
	}
	root := fastc_test_mode_root('parameters')
	defer {
		os.rmdir_all(root) or {}
	}
	test_file := os.join_path(root, 'parameters_test.v')
	os.write_file(test_file, 'module main

struct Probe {}

fn (p Probe) test_double(n int) int {
	return n * 2
}

fn test_method_is_not_a_test() {
	assert Probe{}.test_double(2) == 4
}

pub fn test_takes(n int) {
	assert n > 0
}
') or { panic(err) }
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-o', os.join_path(root, 'program'),
		test_file], '', test_mode_compiler_env)
	assert build.exit_code == 1, build.output
	assert build.output.trim_space().split_into_lines().map(it.all_after('parameters_test.v:')) == [
		'13:5: error: invalid test signature: test functions should take 0 parameters',
	], build.output
}

// Constructs blobly_emb's tests use, printed against the C backend's output: iterator
// for-ins, a C-style for without an update, `f(x).len` and `== []`, nested array equality
// (three levels deep too), fixed arrays from raw storage and as `[N]T{init: v}`, an `or` on a
// slice bound, grouped and container globals, `!` on a comparison operand, and equality of
// arrays of fixed arrays.
fn test_fastc_test_suite_constructs_match_the_c_backend() {
	$if !macos && !linux {
		return
	}
	root := fastc_test_mode_root('constructs')
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), "module main

__global (
	order  []int
	counts map[string]int
	slots  [4]u8
)

struct Count {
mut:
	i int
	n int
}

fn (mut c Count) next() ?int {
	if c.i >= c.n {
		return none
	}
	c.i++
	return c.i * 10
}

struct Holder {
mut:
	key [4]u8
}

fn tail(req []u8) []u8 {
	return req[1..]
}

fn key_sum(k [4]u8) int {
	mut s := 0
	for b in k {
		s += b
	}
	return s
}

fn first_word(s string) string {
	return s[0..s.index(' ') or { s.len }]
}

fn half(n int) !int {
	if n % 2 != 0 {
		return error('odd')
	}
	return n / 2
}

fn total() !int {
	return if half(8)! == 4 { 1 } else { 0 }
}

fn main() {
	mut runes := 0
	for r in 'aé b'.runes_iterator() {
		if r != ` ` {
			runes++
		}
	}
	mut sum := 0
	for i, v in Count{
		n: 3
	} {
		sum += v + i
	}
	mut k := 0
	for ; k < 3; {
		k++
	}
	order << 5
	counts['x']++
	slots[2] = 9
	mut h := Holder{}
	h.key[1] = 4
	nested := [[u8(1), 2], [u8(3)]]
	tail_two := tail([u8(1), 2, 3]).len == 2
	nested_equal := nested == [[u8(1), 2], [u8(3)]]
	tail_empty := tail([u8(1)]) == []
	pairs := [[1, 2]!, [3, 4]!]
	grid := [pairs]
	println('\${runes} \${sum} \${k} \${tail_two}')
	println('\${nested_equal} \${tail_empty} \${key_sum(h.key)} \${key_sum([4]u8{init: 2})}')
	println('\${first_word('hi there')} \${first_word('solo')} \${order.len} \${counts['x']} \${slots[2]} \${total()!}')
	println('\${pairs == [[1, 2]!, [3, 4]!]} \${pairs == [[1, 2]!, [3, 5]!]} \${grid == [[[1, 2]!, [3, 4]!]]}')
	cube := [[[1, 2], [3]], [[4]]]
	println('\${cube == [[[1, 2], [3]], [[4]]]} \${cube == [[[1, 2], [3]], [[5]]]}')
}
") or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-enable-globals', '-o', program,
		root], '', test_mode_compiler_env)
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == ['3 63 3 true', 'true true 4 8',
		'hi solo 1 1 9 1', 'true false true', 'true false']
}

const c_output_compiler_env = {
	'VFLAGS':  ''
	'VOSARGS': ''
}

fn test_fastc_c_piece_output_reports_final_flush_errors() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_c_flush_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, r'module main
import os
import v.gen.fastc
#include <sys/resource.h>
struct C.rlimit {
	rlim_cur uint
	rlim_max uint
}
fn C.setrlimit(int, &C.rlimit) int
fn main() {
	// Limit only this child, after compilation and before the buffered output.
	os.signal_opt(.xfsz, os.SignalHandler(C.SIG_IGN)) or { panic(err) }
	limit := C.rlimit{}
	assert C.setrlimit(C.RLIMIT_FSIZE, &limit) == 0
	if os.args[1] == "publish" {
		os.execvp(os.args[2], os.args[3..]) or { panic(err) }
		return
	}
	pieces := []string{len: 64, init: "x".repeat(1024)}
	fastc.write_c_pieces(os.args[1], pieces) or {
		assert err.code() == C.EFBIG, err.msg()
		println("write error")
		return
	}
	eprintln("buffered output incorrectly succeeded")
	exit(1)
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-gc', 'none', '-o', program, source], '', c_output_compiler_env)
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [os.join_path(root, 'pieces.c')])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'write error', run.output
	output := os.join_path(root, 'published.c')
	input := os.join_path(root, 'input.v')
	os.write_file(input, 'fn main() { println(42) }') or { panic(err) }
	// Warm the optional backend compiler before imposing the child's file size limit.
	warm := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-o', output, input], '', c_output_compiler_env)
	assert warm.exit_code == 0, warm.output
	os.write_file(output, 'previous successful output') or { panic(err) }
	publish := cmdexec.run_in_merged_with_env(program, ['publish', @VEXE, '-b', 'fastc', '-nocache',
		'-o', output, input], '', c_output_compiler_env)
	assert publish.exit_code != 0, publish.output
	assert publish.output.contains('error writing fastc output'), publish.output
	assert os.read_file(output) or { panic(err) } == 'previous successful output'
	assert (os.ls(root) or { panic(err) }).all(!it.starts_with('published.c.stage.'))
}

fn test_fastc_c_output_does_not_compile_or_link_native_inputs() {
	root := os.join_path(os.vtmp_dir(), 'fastc_c_output_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, 'module main\n#include <fastc_c_output_missing_header.h>\nfn main() { println(42) }\n') or { panic(err) }
	for compiler_flags in [[]string{}, ['-cc', 'clang']] {
		output := os.join_path(root, 'program.c')
		mut args := ['-b', 'fastc', '-showcc']
		args << compiler_flags
		args << ['-o', output, source]
		build := cmdexec.run_in_merged_with_env(@VEXE, args, '', c_output_compiler_env)
		assert build.exit_code == 0, build.output
		generated := os.read_file(output) or { panic(err) }
		assert generated.contains('#include <fastc_c_output_missing_header.h>')
		assert !build.output.contains(' -c '), build.output
		assert !os.exists(output.all_before_last('.c'))
		args[args.len - 2] = '-'
		stdout := cmdexec.run_in_merged_with_env(@VEXE, args, '', c_output_compiler_env)
		assert stdout.exit_code == 0, stdout.output
		assert stdout.output == generated
	}
}

const fastc_clang_runtime_root = os.join_path(os.vtmp_dir(),
	'fastc_clang_runtime_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fastc_clang_runtime_root) or {}
	os.rmdir_all(generated_c_probe_root) or {}
}

fn fastc_clang_runtime_program() !string {
	root := fastc_clang_runtime_root
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(os.join_path(root, 'setup'))!
	os.write_file(os.join_path(root, 'setup', 'setup.v'), fastc_clang_runtime_setup)!
	os.write_file(os.join_path(root, 'imported_generic.v'), fastc_clang_runtime_imported_generic)!
	mut entries := []string{}
	for index in 0 .. 256 {
		entries << 'Entry{short: {Key.left: ${index}}, long: {Key_Long.right: ${index + 1}}, alias: {Key_Alias(Key.left): ${index + 2}}, numbers: [${index}, ${index + 1}]!}'
	}
	os.write_file(os.join_path(root, 'nested_table.v'), 'module main\nenum Key { left }\nenum Key_Long { right }\ntype Key_Alias = Key\nstruct Entry { short map[Key]int long map[Key_Long]int alias map[Key_Alias]int numbers [2]int }\nconst entries = [${entries.join(',\n')}]\nfn check_nested_table() { for index, entry in entries { assert entry.short[.left] == index; assert entry.long[.right] == index + 1; assert entry.alias[Key_Alias(Key.left)] == index + 2; assert entry.numbers == [index, index + 1]! } }\n')!
	os.write_file(os.join_path(root, 'main.v'), r'module main
fn C.getenv(&char) &char
fn main() {
	selected := unsafe { C.getenv(c"FASTC_CLANG_RUNTIME_CASE") }
	if selected == unsafe { nil } { panic("missing test case") }
	match unsafe { cstring_to_vstring(selected) } {
		"nested_table" { check_nested_table() }
		"all" {
			check_nested_table()
			println("nested table passed")
			check_imported_generic()
		}
		"imported_generic" { check_imported_generic() }
		else { panic("unknown test case") }
	}
}
')!
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-cc', 'clang', '-o', program,
		root], '', c_output_compiler_env)
	assert build.exit_code == 0, build.output
	return program
}

fn run_fastc_clang_runtime_case(name string) !string {
	program := fastc_clang_runtime_program()!
	batch := os.getenv('VTEST_ONLY_FN') == ''
	output_path := program + '.cases.out'
	if batch && os.is_file(output_path) {
		return os.read_file(output_path)
	}
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_CLANG_RUNTIME_CASE': if batch { 'all' } else { name }
	})
	assert run.exit_code == 0, run.output
	if batch {
		marker := 'nested table passed\n'
		assert run.output.starts_with(marker), run.output
		imported_output := run.output[marker.len..]
		os.write_file(output_path, imported_output)!
		return imported_output
	}
	return run.output
}

fn test_fastc_nested_table_initializers_preserve_enum_and_alias_map_keys() {
	$if macos || linux {
		run_fastc_clang_runtime_case('nested_table')!
	}
}

fn test_fastc_imported_generic_specializes_nested_call_statements() ! {
	$if macos || linux {
		output := run_fastc_clang_runtime_case('imported_generic')!
		assert output.trim_space() == '2\n4', output
	}
}

const fastc_clang_runtime_setup = r'module setup

pub fn prepare[T]() {
	announce[T]()
}

fn announce[T]() {
	println(sizeof(T))
}
'

const fastc_clang_runtime_imported_generic = r'module main

import setup

fn check_imported_generic() {
	setup.prepare[u16]()
	setup.prepare[u32]()
}
'

const generated_c_probe_root = os.join_path(os.vtmp_dir(),
	'fastc_generated_c_${os.getpid()}_${time.now().unix_nano()}')

fn generate_fastc_probe_c(root string, c_path string) ! {
	os.mkdir_all(os.join_path(root, 'procdata'))!
	os.mkdir_all(os.join_path(root, 'filedata'))!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'member_prefix' }")!
	os.write_file(os.join_path(root, 'procdata', 'procdata.v'), fastc_generated_c_procdata)!
	os.write_file(os.join_path(root, 'filedata', 'filedata.v'), fastc_generated_c_filedata)!
	probes := {
		'fixed_array_condition': fastc_generated_c_fixed_array_condition
		'raw_memory_store':      fastc_generated_c_raw_memory_store
		'member_prefix':         fastc_generated_c_member_prefix
		'option_guard_shadow':   fastc_generated_c_option_guard_shadow
	}
	mut dispatch := 'module main
fn C.getenv(&char) &char
fn main() {
	selected := unsafe { C.getenv(c"FASTC_GENERATED_C_CASE") }
	if selected == unsafe { nil } { panic("missing FastC generated C case") }
	match unsafe { cstring_to_vstring(selected) } {
'
	for name, source in probes {
		os.write_file(os.join_path(root, '${name}.v'), source)!
		dispatch += '\t\t"${name}" { check_${name}() }\n'
	}
	dispatch += '
		"optimized_cases" {
			check_fixed_array_condition()
			check_raw_memory_store()
		}
		"strict_cases" {
			check_member_prefix()
			println("option_guard_shadow")
			check_option_guard_shadow()
		}
'
	dispatch += '\t\telse { panic("unknown FastC generated C case") }\n\t}\n}\n'
	os.write_file(os.join_path(root, 'main.v'), dispatch)!
	generated := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-gc', 'none', '-nocache',
		'-no-prealloc', '-no-parallel', '-d', 'no_backtrace', '-cc', 'clang', '-o', c_path, root], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert generated.exit_code == 0, generated.output
}

fn fastc_generated_c_program(optimized bool) !string {
	root := generated_c_probe_root
	program := os.join_path(root, if optimized { 'program_optimized' } else { 'program' })
	if os.is_executable(program) {
		return program
	}
	c_path := os.join_path(root, 'main.c')
	if !os.is_file(c_path) {
		generate_fastc_probe_c(root, c_path)!
	}
	mut args := ['-std=gnu11', '-pthread']
	if optimized {
		args << '-O2'
	} else {
		args << '-Werror=incompatible-pointer-types'
	}
	args << ['-o', program, c_path]
	build := cmdexec.run('cc', args)
	assert build.exit_code == 0, build.output
	return program
}

fn run_fastc_generated_c_program(program string, name string) string {
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_GENERATED_C_CASE': name
	})
	assert run.exit_code == 0, '${name}: ${run.output}'
	return run.output
}

fn run_fastc_generated_c_probe(name string) ! {
	// The fixed-array and raw-store probes originally compile their C with -O2.
	optimized := name in ['fixed_array_condition', 'raw_memory_store']
	program := fastc_generated_c_program(optimized)!
	if os.getenv('VTEST_ONLY_FN') != '' {
		output := run_fastc_generated_c_program(program, name)
		if name == 'option_guard_shadow' {
			assert output.trim_space() == 'guard bindings work', output
		}
		return
	}
	completion := '${program}.passed'
	if os.is_file(completion) {
		return
	}
	batch := if optimized { 'optimized_cases' } else { 'strict_cases' }
	output := run_fastc_generated_c_program(program, batch)
	if !optimized {
		assert output.trim_space().split_into_lines() == ['option_guard_shadow', 'guard bindings work'], output
	}
	os.write_file(completion, '')!
}

const fastc_generated_c_fixed_array_condition = r'module main
struct State {
mut:
	mac [6]u8
	ready bool
	fault bool
}
fn update(mut state State) {
	if state.mac == [6]u8{} || state.mac[0] & 1 != 0 {
		state.fault = true
		return
	}
	state.ready = true
}
fn check_fixed_array_condition() {
	mut zero := State{}
	update(mut zero)
	assert zero.fault && !zero.ready
	mut multicast := State{}
	multicast.mac[0] = 1
	update(mut multicast)
	assert multicast.fault && !multicast.ready
	mut valid := State{}
	valid.mac[0] = 2
	update(mut valid)
	assert valid.ready && !valid.fault
	mut words := [2]u16{}
	mut comparisons := 0
	if [2]u16{} == words { comparisons++ }
	words[1] = 3
	if words != [2]u16{} && words[1] == 3 { comparisons++ }
	assert comparisons == 2
	mut iterations := 0
	for words != [2]u16{} {
		words[1] = 0
		iterations++
	}
	assert iterations == 1 && words == [2]u16{}
}
'

fn test_fastc_fixed_array_condition_braces_preserve_following_statements() {
	$if macos || linux {
		run_fastc_generated_c_probe('fixed_array_condition')!
	}
}

const fastc_generated_c_raw_memory_store = r'module main
struct Slots {
mut:
	values [2]u32
}
fn check_raw_memory_store() {
	mut memory := [u64(0), u64(0), u64(0)]!
	address := unsafe { u64(&memory[0]) }
	mut count := u16(9)
	unsafe {
		*&u64(address) = u64(0x1122334455667788)
		*&u32(address + 8) = u32(0xaabbccdd)
		*&u16(address + 12) = count++
		*&u16(address + 14) = u16(17)
		*&u16(address + 16 + 4) = u16(19)
	}
	unsafe {
		assert *&u64(address) == u64(0x1122334455667788)
		assert *&u32(address + 8) == u32(0xaabbccdd)
		assert *&u16(address + 12) == 9 && count == 10
		assert *&u16(address + 14) == 17
		assert *&u16(address + 20) == 19
	}
	mut first := u32(0)
	mut second := u32(0)
	first_pointer := &first
	second_pointer := &second
	mut slots := Slots{}
	pointers := [first_pointer, second_pointer]
	unsafe {
		*first_pointer = u32(21)
		*second_pointer = u32(22)
		*pointers[0] = u32(31)
		*&slots.values[0] = u32(41)
		*&slots.values[1] = u32(42)
	}
	assert first == 31 && second == 22
	assert slots.values == [u32(41), u32(42)]!
	mut arithmetic := 0
	arithmetic = 6
		* 7
		+ 1
	assert arithmetic == 43
	mut multiplier := 7
	arithmetic = 6
		* multiplier++
	assert arithmetic == 42 && multiplier == 8
	masked := u32(255)
		& u32(42)
	assert masked == 42
	mut previous := u16(0)
	previous = count--
	assert previous == 10 && count == 9
}
'

fn test_fastc_consecutive_pointer_stores_keep_statement_boundaries() {
	$if macos || linux {
		run_fastc_generated_c_probe('raw_memory_store')!
	}
}

const fastc_generated_c_procdata = r'module procdata
pub struct Process {
pub mut:
	unveil u64
}
pub struct Thread {
pub mut:
	process &Process
}
pub struct Ids {
pub:
	ids []u32
}
pub fn Ids.from_names(names []string) Ids {
	return Ids{ids: [u32(names.len)]}
}
pub fn current_thread(thread &Thread, mut calls int) &Thread {
	calls++
	return thread
}
'

const fastc_generated_c_filedata = r'module filedata
pub struct ForeignHandle {
pub mut:
	flags u64
}
'

const fastc_generated_c_member_prefix = r'module main
import procdata
import filedata
struct Child {
mut:
	value u64
}
interface Readable { value() u64 }
struct Handle {
mut:
	flags u64
	child &Child
	slots [2]u64
	children []&Child
}
fn (value Handle) value() u64 { return value.flags }
fn (value Handle) normalize(text string) string { return text }
fn (mut value Handle) address() u64 { return unsafe { u64(value) } }
fn (mut value Handle) erased() voidptr { return unsafe { voidptr(value) } }
fn scalar_value(mut value u64) u64 { return u64(value) }
fn describe(ids []u32) string { return if ids[0] == 2 { "fn(int)" } else { "bad" } }
fn next(mut calls int, value &Readable) &Readable {
	calls++
	return value
}
fn flags(pointer voidptr) u64 { return unsafe { &Handle(pointer).flags } }
fn flag_address(pointer voidptr) &u64 { return unsafe { &(&Handle(pointer).flags) } }
fn imported_flag(pointer voidptr) bool {
	return pointer != unsafe { nil } && unsafe { &filedata.ForeignHandle(pointer).flags & u64(1) != 0 }
}
fn check_member_prefix() {
	mut calls := 0
	mut process := &procdata.Process{ unveil: u64(0x1234567800000001) }
	thread := &procdata.Thread{ process: process }
	assert procdata.current_thread(thread, mut calls).process.unveil == u64(0x1234567800000001)
	assert calls == 1
	procdata.current_thread(thread, mut calls).process.unveil = u64(0x1234567800000002)
	assert calls == 2 && process.unveil == u64(0x1234567800000002)
	mut handle := &Handle{
		flags: u64(0xf123456780000001)
		child: &Child{ value: 5 }
		slots: [u64(7), 8]!
		children: [&Child{ value: 9 }]
	}
	pointer := voidptr(handle)
	assert handle.address() == u64(pointer)
	assert handle.erased() == pointer
	mut scalar := u64(7)
	assert scalar_value(mut scalar) == 7
	foreign := &filedata.ForeignHandle{ flags: 1 }
	assert imported_flag(voidptr(foreign))
	assert !imported_flag(unsafe { nil })
	assert flags(pointer) == u64(0xf123456780000001)
	assert flag_address(pointer) == &handle.flags
	assert unsafe { &Handle(pointer).flags & u64(1) != 0 }
	unsafe { &Handle(pointer).flags |= u64(2) }
	assert handle.flags == u64(0xf123456780000003)
	unsafe { &Handle(pointer).child.value = 12 }
	assert handle.child.value == 12
	assert unsafe { (&Handle(pointer)).slots[1] } == 8
	unsafe { &Handle(pointer).children[0].value = 15 }
	assert handle.children[0].value == 15
	assert unsafe { &Handle(pointer)[0].child.value } == 12
	mut readable := Readable(handle)
	concrete := unsafe { &Handle(&readable) }
	assert concrete == handle
	unsafe { &Handle(next(mut calls, &readable)).flags = 17 }
	assert calls == 3 && handle.flags == 17
	copy := unsafe { Handle(readable) }
	assert copy.flags == 17 && copy.child == handle.child
	assert unsafe { &Handle(next(mut calls, &readable)).children[0].value } == 15
	assert calls == 4
	text := handle.normalize(describe(procdata.Ids.from_names(["left", "right"]).ids))
	assert "${text.replace("fn(", "fn (")}" == "fn (int)"
}
'

fn test_fastc_qualified_call_and_cast_member_roots_preserve_types_and_storage() {
	$if macos || linux {
		run_fastc_generated_c_probe('member_prefix')!
	}
}

const fastc_generated_c_option_guard_shadow = r'module main
struct Lookup {}
struct Item { value int }
fn c_name(value string) string { return value }
fn pointer() int { return 7 }
fn apply(callback fn (string) string, value string) string {
	return callback(value)
}
fn (lookup Lookup) name(present bool) ?string {
	if !present { return none }
	return "answer"
}
fn (lookup Lookup) find_pointer(present bool, value voidptr) ?voidptr {
	if !present { return none }
	return value
}
fn check_option_guard_shadow() {
	lookup := Lookup{}
	assert apply(c_name, "callback") == "callback"
	assert pointer() == 7
	mut branches := 0
	if c_name := lookup.name(true) {
		assert c_name == "answer"
		branches++
	} else { assert false }
	if c_name := lookup.name(false) {
		assert false
	} else { branches++ }
	item := &Item{ value: 42 }
	if pointer := lookup.find_pointer(true, item) {
		assert pointer == voidptr(item)
		branches++
	} else { assert false }
	if pointer := lookup.find_pointer(false, item) {
		assert false
	} else { branches++ }
	existing := 17
	if existing := lookup.name(true) {
		assert existing == "answer"
		branches++
	} else { assert false }
	assert existing == 17
	inline_name := if c_name := lookup.name(true) { c_name } else { "missing" }
	assert inline_name == "answer"
	assert branches == 5
	println("guard bindings work")
}
'

fn test_fastc_option_guards_infer_new_bindings_before_shadowed_names() {
	$if macos || linux {
		run_fastc_generated_c_probe('option_guard_shadow')!
	}
}

// These programs are built without the unit cache. A compiler that holds TinyCC then
// compiles their units from one parse of the shared declarations (see FastcZygote);
// any other compiler gives each unit to a TinyCC process. Both must agree.
fn fastc_uncached_program(name string, files map[string]string, options []string) (os.Result, string) {
	root := os.join_path(os.vtmp_dir(), 'fastc_zygote_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'shapes')) or { panic(err) }
	for path, source in files {
		os.write_file(os.join_path(root, path), source) or { panic(err) }
	}
	program := os.join_path(root, 'program')
	mut args := ['-b', 'fastc', '-nocache', '-enable-globals']
	args << options
	args << ['-o', program, root]
	return cmdexec.run_in_merged_with_env(@VEXE, args, '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	}), program
}

fn fastc_remove_uncached_program(program string) {
	os.rmdir_all(os.dir(program)) or {}
}

const fastc_zygote_program_files = {
	'main.v':          'module main

import shapes

__global visits = 0

const scale = shapes.unit * 3

fn main() {
	mut total := 0
	for side in 1 .. 4 {
		square := shapes.Square{side * scale}
		total += shapes.area(square)
		visits++
	}
	println("\${total} \${visits} \${shapes.Kind.square}")
}
'
	'shapes/shapes.v': 'module shapes

pub const unit = 2

pub enum Kind {
	square
	circle
}

pub struct Square {
pub:
	side int
}

pub fn area(square Square) int {
	return square.side * square.side
}
'
}

fn test_fastc_uncached_program_links_the_definitions_of_all_units() {
	$if !macos && !linux {
		return
	}
	for options in [[]string{}, ['-g']] {
		build, program := fastc_uncached_program('links${options.len}', fastc_zygote_program_files,
			options)
		defer {
			fastc_remove_uncached_program(program)
		}
		assert build.exit_code == 0, build.output
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '504 3 square'
	}
}

fn test_fastc_uncached_program_reports_tinycc_errors() {
	$if !macos && !linux {
		return
	}
	// The missing header fails in the declarations that all units share.
	head, head_program := fastc_uncached_program('head_error', {
		'main.v': 'module main

#include "fastc_zygote_missing_header.h"

fn main() {
	println(1)
}
'
	}, [])
	defer {
		fastc_remove_uncached_program(head_program)
	}
	assert head.exit_code != 0
	assert head.output.contains("include file 'fastc_zygote_missing_header.h' not found"), head.output
	assert !os.exists(head_program)
	// The macro fails where one unit's function uses it.
	body, body_program := fastc_uncached_program('body_error', {
		'main.v': 'module main

#define FASTC_ZYGOTE_BROKEN_VALUE (1 +)

fn broken() int {
	return C.FASTC_ZYGOTE_BROKEN_VALUE
}

fn main() {
	println(broken())
}
'
	}, [])
	defer {
		fastc_remove_uncached_program(body_program)
	}
	assert body.exit_code != 0
	assert body.output.contains("error: expression expected before ')'"), body.output
	assert !os.exists(body_program)
}

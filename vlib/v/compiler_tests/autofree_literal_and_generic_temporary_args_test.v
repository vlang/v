import os
import v.compiler_tests.testdir

const argument_modes = [['-no-parallel'], []string{}]

fn run_argument_modes(source string, flags []string, args ...string) []os.Result {
	mut jobs := []thread os.Result{cap: argument_modes.len}
	for mode in argument_modes {
		name := if mode.len == 0 { 'parallel' } else { 'serial' }
		output := os.join_path(os.dir(source), name + $if windows { '.exe' } $else { '' })
		command := if args.len > 0 && os.is_file(output) {
			[output, ...args]
		} else {
			[@VEXE, '-nocache', '-autofree', '-gc', 'none', ...flags, ...mode, '-o', output, 'run',
				source, ...args]
		}
		jobs << spawn os.exec(command)
	}
	return jobs.wait()
}

fn test_autofree_releases_fresh_literal_arguments() {
	root := os.join_path(os.vtmp_dir(), 'autofree_literal_arg_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.cp(os.join_path(@VMODROOT, 'vlib/v/compiler_tests/testdata/autofree_literal_arg.vv'),
		source)!
	for i, out in run_argument_modes(source, ['-no-retry-compilation', '-no-memory-limit', '-d',
		'track_heap']) {
		mode := argument_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space() == '15\nPROBE DROP\nok', out.output
	}
}

const argument_trace_root = testdir.create('autofree_argument_traces') or { panic(err) }

fn testsuite_end() {
	os.rmdir_all(argument_trace_root) or {}
}

// Share the build per compiler mode, keeping each free trace in its own process.
fn run_argument_trace_case(name string) ![]os.Result {
	source := os.join_path(argument_trace_root, 'main.v')
	if !os.is_file(source) {
		os.write_file(source, autofree_generic_temporary_arg_source + autofree_print_fresh_arg_source + '
fn main() {
	match arguments()[1] {
		"print" { check_print_args() }
		"generic" { check_generic_args() }
		else { panic("unknown argument case") }
	}
}
')!
	}
	return run_argument_modes(source, ['-no-retry-compilation', '-no-memory-limit', '-b', 'c',
		'-d', 'trace_free'], name)
}

const autofree_print_fresh_arg_source = 'struct Box {
	name string
}

fn (b Box) str() string {
	return b.name
}

fn id(s string) string {
	return s
}

fn ints(n int) {
	println(n)
	print(i64(n))
	eprintln(i16(n))
	eprint(i32(n))
}

fn print_strings(s string, n int) {
	println("v \${n}")
	println(s + "!")
	eprintln(s.clone())
	println(n.str())
}

fn borrowed(s string, b Box) {
	println(s)
	println(b)
	println(b.str())
}

fn in_loop(n int) {
	for i in 1 .. n + 1 {
		if i == 2 {
			println(i)
			continue
		}
		println(i)
	}
}

fn check_print_args() {
	s := "ab".repeat(2)
	b := Box{"x".repeat(3)}
	eprintln("BEGIN ints")
	ints(12345)
	eprintln("END ints")
	eprintln("BEGIN strings")
	print_strings(s, 7)
	eprintln("END strings")
	eprintln("BEGIN borrowed")
	borrowed(s, b)
	eprintln("END borrowed")
	eprintln("BEGIN returned_copy")
	println(id(s))
	eprintln("END returned_copy")
	eprintln("BEGIN loop")
	in_loop(3)
	eprintln("END loop")
	assert s == "abab"
	assert b.name == "xxx"
}
'

// A fresh string passed straight to a print builtin is freed after the call: a
// `.str()` temporary of a number, an interpolation, a concatenation or a clone.
// Printing the parameter leaves it alive. Returning it through id creates a
// separate string that must be freed after printing.
fn test_autofree_frees_fresh_print_args() {
	for i, out in run_argument_trace_case('print')! {
		mode := argument_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'ints':          4
			'strings':       4
			'borrowed':      0
			'returned_copy': 1
			'loop':          3
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}

const autofree_generic_temporary_arg_source = 'import strings
struct Name { a string }
struct Store { mut: names []Name }
fn (mut store Store) keep[T](value T) int {
 store.names << Name{a: value.a.clone()}
 return store.names.len
}
fn (mut store Store) keep_name(value Name) int {
 store.names << Name{a: value.a.clone()}
 return store.names.len
}
fn make(value string) Name { return Name{value.repeat(2)} }
fn exercise_generic() {
 mut store := Store{}
 assert store.keep(make("a")) == 1
 assert store.names[0].a == "aa"
}
fn explicit_generic() {
 mut store := Store{}
 assert store.keep[Name](make("h")) == 1
 assert store.names[0].a == "hh"
}
fn borrow_name[T](value T) int { return value.a.len }
fn standalone_generic() {
 assert borrow_name(make("i")) == 2
 assert borrow_name[Name](make("j")) == 2
}
struct ManualProbe { live bool }
fn (mut value ManualProbe) free() {
 assert value.live
 eprintln("PROBE DROP")
}
fn make_manual_probe() ManualProbe { return ManualProbe{live: true} }
fn read_manual_probe(value ManualProbe) bool { return value.live }
fn automatic_probe() {
 assert read_manual_probe(make_manual_probe())
}
@[manualfree]
fn manual_probe() {
 assert read_manual_probe(make_manual_probe())
}
fn ordinary() {
 mut store := Store{}
 assert store.keep_name(make("b")) == 1
 assert store.names[0].a == "bb"
}
fn named() {
 mut store := Store{}
 value := make("c")
 assert store.keep(value) == 1
 assert value.a == "cc"
 assert store.names[0].a == "cc"
}
fn identity(value Name) Name { return value }
fn returned() {
 value := identity(make("d"))
 assert value.a == "dd"
}
struct Retained { mut: text string }
fn retain(value Name, mut destination Retained) {
 unsafe { destination.text = value.a }
}
fn retained() {
 mut destination := Retained{}
 retain(make("f"), mut destination)
 assert destination.text == "ff"
}
fn left_argument() int { eprintln("LEFT"); return 1 }
fn right_argument() Name { eprintln("RIGHT"); return make("g") }
fn combine(left int, right int) int { return left + right }
fn nested_call_ordered() {
 assert combine(left_argument(), borrow_name(right_argument())) == 3
}
fn infix_ordered() {
 assert left_argument() + borrow_name(right_argument()) == 3
}
fn (mut store Store) keep_ordered[T](index int, value T) int {
 store.names << Name{a: value.a.clone()}
 return index + store.names.len
}
fn ordered() {
 mut store := Store{}
 assert store.keep_ordered(left_argument(), right_argument()) == 2
 assert store.names[0].a == "gg"
}
fn skipped(enabled bool) {
 mut store := Store{}
 if enabled && store.keep(make("e")) == 1 { assert false }
 assert store.names.len == 0
}
fn string_length(value string) int { return value.len }
fn read_length() {
 assert string_length("length".clone()) == 6
}
fn builtin_borrow() {
 mut builder := strings.new_builder(32)
 builder.write_string("borrow".clone())
 builder.write_string2("one".clone(), "two".clone())
 assert builder.len == 12
 unsafe { builder.free() }
}
fn callback(value []int) []int { return value.clone() }
fn identity_array(value []int) []int { return value }
fn array_length(value []int) int { return value.len }
fn argument_callback(callback fn ([]int) []int) {
 values := [1, 2]
 assert array_length(callback(values)) == 2
 assert values[0] == 1
}
fn sink(value string) string { return value.clone() }
fn identity_string(value string) string { return value }
fn callee_callback(sink fn (string) string) {
 value := sink("shadow".clone())
 assert value == "shadow"
}
fn check_generic_args() {
 eprintln("BEGIN nested_call_ordered")
 nested_call_ordered()
 eprintln("END nested_call_ordered")
 eprintln("BEGIN infix_ordered")
 infix_ordered()
 eprintln("END infix_ordered")
 eprintln("BEGIN explicit_generic")
 explicit_generic()
 eprintln("END explicit_generic")
 eprintln("BEGIN standalone_generic")
 standalone_generic()
 eprintln("END standalone_generic")
 eprintln("BEGIN automatic_probe")
 automatic_probe()
 eprintln("END automatic_probe")
 eprintln("BEGIN manual_probe")
 manual_probe()
 eprintln("END manual_probe")
 eprintln("BEGIN argument_callback")
 argument_callback(identity_array)
 eprintln("END argument_callback")
 eprintln("BEGIN callee_callback")
 callee_callback(identity_string)
 eprintln("END callee_callback")
 eprintln("BEGIN generic")
 exercise_generic()
 eprintln("END generic")
 eprintln("BEGIN ordinary")
 ordinary()
 eprintln("END ordinary")
 eprintln("BEGIN named")
 named()
 eprintln("END named")
 eprintln("BEGIN returned")
 returned()
 eprintln("END returned")
 eprintln("BEGIN retained")
 retained()
 eprintln("END retained")
 eprintln("BEGIN ordered")
 ordered()
 eprintln("END ordered")
 eprintln("BEGIN read")
 read_length()
 eprintln("END read")
 eprintln("BEGIN builtin")
 builtin_borrow()
 eprintln("END builtin")
 eprintln("BEGIN skipped")
 skipped(false)
 eprintln("END skipped")
}
'

fn test_autofree_releases_borrowed_fresh_arguments_after_generic_calls() {
	for i, out in run_argument_trace_case('generic')! {
		mode := argument_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.contains('LEFT\nRIGHT\n'), out.output
		automatic_trace := out.output.all_after('BEGIN automatic_probe\n').all_before('END automatic_probe\n')
		manual_trace := out.output.all_after('BEGIN manual_probe\n').all_before('END manual_probe\n')
		assert automatic_trace.count('PROBE DROP') == 1, out.output
		assert manual_trace.count('PROBE DROP') == 0, out.output
		for region, expected in {
			'nested_call_ordered': 1
			'infix_ordered':       1
			'explicit_generic':    3
			'standalone_generic':  2
			'automatic_probe':     0
			'manual_probe':        0
			'generic':             3
			'ordinary':            3
			'named':               3
			'returned':            1
			'skipped':             0
			'builtin':             4
			'read':                1
			'retained':            1
			'ordered':             3
			'argument_callback':   1
			// `sink` is the parameter, not the function `sink`. It can return a string that
			// something else keeps, so the caller does not free the result.
			'callee_callback':     0
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
			if region in ['ordered', 'nested_call_ordered', 'infix_ordered'] {
				assert trace.contains('LEFT\nRIGHT\n'), '${mode} ${region}: ${out.output}'
			}
		}
	}
}

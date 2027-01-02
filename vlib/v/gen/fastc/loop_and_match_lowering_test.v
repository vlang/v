module fastc

import os
import v.cmdexec
import v.pref

struct FastcGeneratedProgram {
	c_source string
	output   string
}

// run_fastc_generated_program generates `source` with FastC, compiles the emitted C with
// the host C compiler and returns both the C source and the program's output. A host
// without `cc` skips the caller, as the other generated-C tests do.
fn run_fastc_generated_program(source string, name string) ?FastcGeneratedProgram {
	cc := os.find_abs_path_of_executable('cc') or { return none }
	prefs := pref.new_preferences()
	c_source := generate(source, '${name}.v', prefs) or { panic(err) }
	root := os.join_path(os.vtmp_dir(), 'fastc_${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	c_file := os.join_path(root, 'program.c')
	binary := os.join_path(root, 'program' + $if windows { '.exe' } $else { '' })
	os.write_file(c_file, c_source) or { panic(err) }
	mut args := ['-std=gnu11', '-w', '-o', binary, c_file]
	$if windows {
		// FastC names the entry wmain on Windows; -municode selects it.
		args << '-municode'
	}
	compiled := cmdexec.run(cc, args)
	assert compiled.exit_code == 0, compiled.output
	executed := cmdexec.run(binary, [])
	assert executed.exit_code == 0, executed.output
	return FastcGeneratedProgram{
		c_source: c_source
		output:   executed.output
	}
}

// fastc_loop_forms_source uses every loop form the backend lowers itself: ranges
// (fixed and by a variable bound, named and blank index), array iteration by value,
// index and value, and mutable element, string iteration, a C-style loop, a
// condition loop and a bare loop ended by `break`.
const fastc_loop_forms_source = 'module main
fn main() {
	mut arr := [1, 2, 3]
	s := "hi"
	for i in 0 .. 3 { println(i) }
	for _ in 0 .. 2 { println("x") }
	for x in arr { println(x) }
	for i, x in arr { println("\${i}\${x}") }
	for mut x in arr { x++ }
	for i, mut x in arr { x += i }
	for ch in s { println(ch) }
	for i := 0; i < 3; i++ { println(i) }
	mut n := 0
	for n < 3 { n++ }
	for { n--; if n == 0 { break } }
	range_end := 3
	for j in 0 .. range_end { println(j) }
	println(arr[0])
}
'

fn test_fastc_loop_forms_lower_and_run() {
	program := run_fastc_generated_program(fastc_loop_forms_source, 'loop_forms') or { return }
	// Ranges, arrays and strings are indexed by an int counter over the length
	// captured once; the condition forms keep their C condition.
	assert program.c_source.contains('for (__typeof__((0)) i = (__v0); i < (__v1); i++)')
	assert program.c_source.contains('for (int __v6 = 0; __v6 < __v5.len; __v6++)')
	assert program.c_source.contains('for (int i = 0; i < __v7.len; i++)')
	assert program.c_source.contains('for (int __v12 = 0; __v12 < strlen(__v11 ? __v11 : ""); __v12++)')
	assert program.c_source.contains('while (((bool)(n<3)))')
	assert program.c_source.contains('for (;;)')
	expected := ['0', '1', '2', 'x', 'x', '1', '2', '3', '01', '12', '23', '104', '105', '0', '1',
		'2', '0', '1', '2', '2']
	assert program.output.trim_space().split_into_lines() == expected, program.output
}

// Map iteration snapshots the keys (and values) into arrays first, so a value
// binding is a pointer into the map, and a `mut` value binding writes the map.
const fastc_map_iteration_source = 'module main
fn main() {
	mut m := {"a": 1, "b": 2}
	for k, v in m { println("\${k}\${v}") }
	for k in m { println(k) }
	for k, mut v in m { v++ }
}
'

fn test_fastc_map_iteration_emits_key_and_value_snapshots() {
	prefs := pref.new_preferences()
	c_source := generate(fastc_map_iteration_source, 'map_iteration.v', prefs) or {
		panic(err)
	}
	// One snapshot per map loop; the values array only exists when a value is bound.
	assert c_source.count('builtin__map_keys') == 3, c_source
	assert c_source.count('builtin__map_values') == 2, c_source
	// A mut value binds the map's own slot, falling back to the snapshot when the
	// entry was deleted by the body.
	assert c_source.count('builtin__map_get_check((map *)&') == 1, c_source
}

const fastc_iterator_source = 'module main
struct Counter {
mut:
	n int
}

fn (mut c Counter) next() ?int {
	if c.n >= 3 {
		return none
	}
	c.n++
	return c.n
}

fn main() {
	mut c := Counter{}
	for x in c {
		println(x)
	}
}
'

fn test_fastc_iterator_protocol_lowers_to_next_option_loop() {
	mut prefs := pref.new_preferences()
	// `return none` is only lowered when the backend builds V itself.
	prefs.building_v = true
	c_source := generate(fastc_iterator_source, 'iterator.v', prefs) or { panic(err) }
	// A type with a `next() ?T` method iterates through its Option result.
	assert c_source.contains('Option __v1 = Counter_next(&__v0);'), c_source
	assert c_source.contains('for (int __v2 = 0;; __v2++) {'), c_source
}

const fastc_match_forms_source = 'module main
enum Color {
	red
	green
	blue
}

type Sum = int | i64

fn main() {
	x := 3
	match x {
		1, 2 { println("low") }
		3...5 { println("mid") }
		else { println("high") }
	}
	s := "aa"
	match s {
		"aa" { println(1) }
		else { println(2) }
	}
	c := Color.green
	match c {
		.red { println("r") }
		.green { println("g") }
		else { println("b") }
	}
	v := Sum(5)
	match v {
		int, i64 { println("number") }
		else { println("other") }
	}
	w := Sum(7)
	r := match w {
		int, i64 { w }
		else { 0 }
	}
	println(r)
}
'

fn test_fastc_match_lowers_ranges_groups_and_numeric_variants() {
	program := run_fastc_generated_program(fastc_match_forms_source, 'match_forms') or { return }
	// A grouped numeric arm reads a shared numeric view of the boxed variants.
	assert program.c_source.contains('_typ == __v_typeid_int) || ('), program.c_source
	assert program.c_source.contains('_typ == __v_typeid_i64)'), program.c_source
	assert program.c_source.contains('(u64)'), program.c_source
	assert program.output.trim_space() == 'mid\n1\ng\nnumber\n7', program.output
}

fn test_fastc_unsupported_print_of_collection_reports_byte_and_path() {
	if _ := generate('module main
fn main() {
	values := [1, 2]
	println(values)
}
', 'unsupported_print.v', pref.new_preferences()) {
		assert false, 'printing an array was accepted'
	} else {
		assert err.msg().contains('does not support printing value of type `Array_int`'), err.msg()
		assert err.msg().contains('at byte '), err.msg()
		assert err.msg().contains('in unsupported_print.v'), err.msg()
	}
}

fn test_fastc_empty_range_and_duplicate_match_case_are_rejected() {
	if _ := generate('module main
fn main() {
	for i in 3 .. 1 { println(i) }
}
', 'empty_range.v', pref.new_preferences()) {
		assert false, 'an empty literal range was accepted'
	} else {
		assert err.msg().contains('empty range: `3 .. 1` will never execute'), err.msg()
	}
	if _ := generate('module main
fn main() {
	x := 1
	match x {
		1 { println(1) }
		1 { println(2) }
	}
}
', 'duplicate_case.v', pref.new_preferences()) {
		assert false, 'a duplicate match case was accepted'
	} else {
		assert err.msg().contains('duplicate match case `1`'), err.msg()
	}
}

fn test_fastc_invalid_for_mut_and_shared_headers_fall_back() {
	invalid_sources := [
		'module main\nfn main() { for mut i := 0; i < 2; i++ { println(i) } }\n',
		'module main\nfn main() { mut x := 0; for mut x < 2 { x++ } }\n',
		'module main\nfn main() { mut x := 0; for mut ; x < 2; x++ { println(x) } }\n',
		'module main\nfn main() { mut a := [1, 2]; for mut i, x in a { println(i + x) } }\n',
		'module main\nfn main() { for shared i := 0; i < 2; i++ { println(i) } }\n',
	]
	for idx, src in invalid_sources {
		if _ := generate(src, 'invalid_for_${idx}.v', pref.new_preferences()) {
			assert false, 'invalid for header was accepted by fastc: ${src}'
		}
	}
}

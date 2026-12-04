module fastc

import os
import time
import v.cmdexec
import v.pref

const fastc_review_root = os.join_path(os.vtmp_dir(),
	'fastc_review_${os.getpid()}_${time.now().unix_nano()}')

// Nested FastC builds select their own C compiler; a GCC choice inherited from the
// outer runner's VFLAGS (sanitizer and musl jobs) is not a FastC compiler.
fn testsuite_begin() {
	os.unsetenv('VFLAGS')
	os.unsetenv('VOSARGS')
}

fn testsuite_end() {
	os.rmdir_all(fastc_review_root) or {}
}

fn fastc_review_program(backend string) !string {
	program := os.join_path(fastc_review_root, 'program_${backend}')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(fastc_review_root)!
	source := os.join_path(fastc_review_root, 'main.c.v')
	if !os.is_file(source) {
		os.write_file(source, fastc_review_source)!
	}
	pending := program + '_pending'
	build := cmdexec.run(@VEXE, ['-b', backend, '-gc', 'none', '-nocache', '-o', pending,
		fastc_review_root])
	if build.exit_code != 0 {
		return error('${backend}: ${build.output}')
	}
	os.mv(pending, program)!
	return program
}

// Give each probe a fresh process, while sharing one build for each backend.
fn check_fastc_review_case(name string, output string) {
	$if !macos && !linux {
		return
	}
	for backend in ['c', 'fastc'] {
		program := fastc_review_program(backend) or { panic(err) }
		run := cmdexec.run_in_merged_with_env(program, [], '', {
			'FASTC_REVIEW_CASE': name
		})
		assert run.exit_code == 0, '${backend}, ${name}: ${run.output}'
		assert run.output.trim_space() == output, '${backend}, ${name}: ${run.output}'
	}
}

fn test_fastc_function_field_nil_assignment_requires_unsafe() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	for source in [
		'module main\nstruct Handles { mut: callback fn () = unsafe { nil } }\nfn main() { mut handles := Handles{}; handles.callback = nil }\n',
		'module main\nstruct Handles { callback fn () = unsafe { nil } }\nfn main() { handles := Handles{callback: nil}; println(isnil(handles.callback)) }\n',
	] {
		mut message := ''
		_ := generate(source, 'callback_nil.v', prefs) or {
			message = err.msg()
			''
		}
		assert message.contains('`nil` outside an `unsafe` block'), message
	}
}

const fastc_review_source = 'module main

fn C.getenv(&char) &char

type Value = int | voidptr
fn read(value Value) int { if value is int { return value }; return -1 }
fn check_pointer_sum() {
	pointer := voidptr(unsafe { nil })
	mut value := Value(pointer)
	if value !is voidptr { return }
	println(isnil(value))
	println(uint(value))
	mut alternate := Value(pointer)
	if alternate !is voidptr {
		assert false
	} else {
		println(uint(alternate))
		alternate = Value(13)
	}
	println(read(alternate))
	value = Value(12)
	println(read(value))
	number := 7
	address := voidptr(&number)
	mut nonnil := Value(address)
	if nonnil !is voidptr { return }
	assert uint(nonnil) == uint(address)
	println("identity")
	mut scalar := Value(9)
	if scalar !is int { return }
	println(scalar + 1)
	println(1 + scalar)
	println((scalar + 1) * 2)
	println(scalar & 3)
	println(scalar << 1)
}

type Raw = voidptr
fn check_voidptr_alias() {
	value := 7
	mut pointer := Raw(voidptr(&value))
	pointer = nil
	println(isnil(pointer))
	println(isnil(if true { pointer } else { pointer }))
}

type Count = int
type NumericValue = Count | voidptr
fn check_numeric_alias_sum() {
	mut scalar := NumericValue(Count(9))
	if scalar !is Count { return }
	println(scalar + 1)
	println(1 + scalar)
	println((scalar + 1) * 2)
}

const names = ["alpha", "beta"]!
struct Record {
	names [2]string
	fallback []int
}
struct Counter { mut: calls int }
fn make_names(mut counter Counter) [2]string { counter.calls++; return ["gamma", "delta"]! }
fn copy_record(record &Record) Record { return Record{names: record.names} }
fn check_fixed_array_struct_copy() {
	original := Record{names: ["field", "array"]!}
	copied := copy_record(&original)
	parenthesized := Record{names: (original.names)}
	constant := Record{names: names}
	mut counter := Counter{}
	returned := Record{names: make_names(mut counter)}
	assert copied.fallback.len == 0
	assert counter.calls == 1
	println(copied.names[0])
	println(parenthesized.names[1])
	println(constant.names[0])
	println(returned.names[0])
	println(counter.calls)
}

fn initial() int { return 3 }
const a = $if windows { b } $else { initial() }
const b = a + 1
fn check_conditional_constant() { println(b) }

fn check_tab_channel() {\n\tc := chan\tint{cap: 1}\n\tc <- 7\n\tvalue := <-c\n\tprintln(value)\n}

fn main() {
	// getenv returns a C string owned by the process environment.
	selected := unsafe { C.getenv(c"FASTC_REVIEW_CASE") }
	if selected == unsafe { nil } { panic("missing FastC review case") }
	match unsafe { cstring_to_vstring(selected) } {
		"pointer_sum" { check_pointer_sum() }
		"voidptr_alias" { check_voidptr_alias() }
		"numeric_alias_sum" { check_numeric_alias_sum() }
		"fixed_array_struct_copy" { check_fixed_array_struct_copy() }
		"conditional_constant" { check_conditional_constant() }
		"tab_channel" { check_tab_channel() }
		else { panic("unknown FastC review case") }
	}
}
'

fn test_fastc_negated_mutable_sum_pointer_variant_preserves_nil() {
	check_fastc_review_case('pointer_sum', 'true\n0\n0\n13\n12\nidentity\n10\n10\n20\n1\n18')
}

fn test_fastc_voidptr_alias_local_can_be_reset_to_nil() {
	check_fastc_review_case('voidptr_alias', 'true\ntrue')
}

fn test_fastc_negated_mutable_sum_numeric_alias_reads_value() {
	check_fastc_review_case('numeric_alias_sum', '10\n10\n20')
}

fn test_fastc_fixed_array_struct_copies_match_c() {
	check_fastc_review_case('fixed_array_struct_copy', 'field\narray\nalpha\ngamma\n1')
}

fn test_fastc_constant_dependencies_ignore_inactive_comptime_branches() {
	check_fastc_review_case('conditional_constant', '4')
}

fn test_fastc_channel_runtime_import_accepts_tabs_after_chan() {
	check_fastc_review_case('tab_channel', '7')
}

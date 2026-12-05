import os
import time
import v.cmdexec

const backend_value_lifetime_root = os.join_path(os.vtmp_dir(),
	'backend_value_lifetime_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(backend_value_lifetime_root) or {}
}

fn write_backend_value_lifetime_sources(root string) ! {
	main_file := os.join_path(root, 'main.v')
	if os.is_file(main_file) {
		return
	}
	os.mkdir_all(os.join_path(root, 'values'))!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'backend_value_lifetime' }")!
	os.write_file(os.join_path(root, 'values', 'values.v'), backend_value_lifetime_values)!
	cases := {
		'callback_signature_key':    backend_value_lifetime_callback_signature_key
		'fn_array_field_assignment': backend_value_lifetime_fn_array_field_assignment
		'if_guard_option_branch':    backend_value_lifetime_if_guard_option_branch
		'option_control_flow':       backend_value_lifetime_option_control_flow
		'or_block_wrapper_value':    backend_value_lifetime_or_block_wrapper_value
		'sum_conversion_reference':  backend_value_lifetime_sum_conversion_reference
	}
	mut dispatch := 'module main
fn C.getenv(&char) &char
fn main() {
	selected := unsafe { C.getenv(c"BACKEND_VALUE_LIFETIME_CASE") }
	if selected == unsafe { nil } { panic("missing value lifetime case") }
	match unsafe { cstring_to_vstring(selected) } {
'
	for name, source in cases {
		os.write_file(os.join_path(root, '${name}.v'), source)!
		dispatch += '\t\t"${name}" { check_${name}() }\n'
	}
	dispatch += '\t\telse { panic("unknown value lifetime case") }\n\t}\n}\n'
	os.write_file(main_file, dispatch)!
}

fn backend_value_lifetime_program(backend string) !string {
	root := backend_value_lifetime_root
	program := os.join_path(root, 'program_${backend}')
	if os.is_executable(program) {
		return program
	}
	write_backend_value_lifetime_sources(root)!
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', backend, '-nocache', '-o', program, root], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, '${backend}: ${build.output}'
	return program
}

fn run_backend_value_lifetime_case(backend string, name string) !os.Result {
	program := backend_value_lifetime_program(backend)!
	// Keep each probe's process state and output independent.
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'BACKEND_VALUE_LIFETIME_CASE': name
	})
	assert run.exit_code == 0, '${backend}: ${run.output}'
	return run
}

const backend_value_lifetime_callback_signature_key = r'module main
struct Value { items []int }
fn increment(value int) int { return value + 1 }
fn first() {
    callback := increment
    assert callback(2) == 3
}
fn source() ?Value { return Value{items: [4, 2]} }
fn second() int {
    maybe := source()
    value := maybe or { return 0 }
    callback := fn [value] () int {
        mut total := 0
        for item in value.items { total += item }
        return total
    }
    return callback()
}
fn third() int {
    for callback in [increment] { assert callback(6) == 7 }
    maybe := source()
    value := maybe or { return 0 }
    callback := fn [value] () int { return value.items[1] }
    return callback()
}
fn check_callback_signature_key() {
    first()
    assert second() == 6
    assert third() == 2
}
'

fn test_callback_aliases_do_not_retype_option_values_in_other_functions() {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run_backend_value_lifetime_case(backend, 'callback_signature_key')!
		}
	}
}

const backend_value_lifetime_fn_array_field_assignment = "module main
struct Document {
mut:
	cleanup []fn ()
}
fn check_fn_array_field_assignment() {
	mut d := Document{}
	d.cleanup << fn () {
		println('cleanup')
	}
	pending := d.cleanup
	d.cleanup = []fn (){}
	for callback in pending {
		callback()
	}
	mut local := []fn (){}
	local = []fn (){}
	println('\${d.cleanup.len} \${local.len}')
}
"

// `d.callbacks = []fn () {}` assigns an empty array of a function type; the `fn`
// after `[]` is the element type, not a function literal.
fn test_empty_function_array_assignment_to_field() {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run := run_backend_value_lifetime_case(backend, 'fn_array_field_assignment')!
			assert run.output.trim_space() == 'cleanup\n0 0', '${backend}: ${run.output}'
		}
	}
}

const backend_value_lifetime_if_guard_option_branch = "module main
struct Host {
mut:
	flushes int
}
fn (mut h Host) flush(mut messages []string) ?string {
	messages << 'flushed'
	h.flushes++
	return 'next.html'
}
fn navigate(parser_host ?&Host) string {
	mut messages := []string{}
	navigation := if mut host := parser_host { host.flush(mut messages) } else { none }
	if destination := navigation {
		return '\${destination} \${messages.len}'
	}
	return 'none'
}
fn check_if_guard_option_branch() {
	mut host := &Host{}
	println(navigate(host))
	println(navigate(none))
}
"

// `x := if h := opt { h.call() } else { none }` keeps the payload type of the option
// branch, which is resolved while the guard local is in scope.
fn test_if_guard_expression_keeps_option_branch_payload() {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run := run_backend_value_lifetime_case(backend, 'if_guard_option_branch')!
			assert run.output.trim_space() == 'next.html 1\nnone', '${backend}: ${run.output}'
		}
	}
}

const backend_value_lifetime_option_control_flow = r'module main
struct GuardValue { number int }
fn maybe(present bool) ?&GuardValue {
    if !present { return none }
    return &GuardValue{number: 42}
}
fn check_option_control_flow() {
    mut total := 0
    for present in [false, true] {
        optional := maybe(present)
        if optional == none { continue }
        value := optional or { continue }
        wrapped := [(optional or { panic("unreachable fallback") })]
        assert wrapped[0] == value
        total += value.number
    }
    assert total == 42
}
'

fn test_explicit_unwrap_after_terminal_none_guard_retains_option_storage() {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run_backend_value_lifetime_case(backend, 'option_control_flow')!
		}
	}
}

const backend_value_lifetime_or_block_wrapper_value = r'module main

const wrapper_bytes = $if true {
	[
		u8(1), 2,
		3
	]!
} $else {
	[u8(0), 0, 0]!
}

fn missing() !int {
	return error("missing")
}

fn missing_void() ! {
	return error("missing void")
}

struct Counter {
mut:
	n int
}

fn touch(mut counter Counter) int {
	counter.n++
	return counter.n
}

fn void_call_handlers() {
	mut counter := Counter{}
	missing_void() or {
		assert err.msg() == "missing void"
		unsafe { touch(mut counter) }
	}
	assert counter.n == 1
	missing_void() or {
		$if true { touch(mut counter) }
	}
	assert counter.n == 2
	missing_void() or { touch(mut counter) }
	assert counter.n == 3
}

fn void_handlers() int {
	mut total := 0
	missing_void() or {
		$if false { total += 100 }
	}
	missing_void() or {
		$if true {
			assert err.msg() == "missing void"
			total += 1
		}
	}
	missing_void() or {
		unsafe {
			$if false { total += 100 }
		}
	}
	missing_void() or {
		$if true {
			unsafe {
				if total == 1 { total += 2 } else { total += 100 }
			}
		}
	}
	missing_void() or {
		if total == 3 { total += 4 } else { total += 100 }
	}
	missing_void() or {
		match total { 7 { total += 8 } else { total += 100 } }
	}
	return total
}

fn final_comptime(b bool) int {
	return missing() or {
		$if true {
			if b { 1 } else { 2 }
		} $else {
			3
		}
	}
}

fn final_comptime_else(b bool) int {
	return missing() or {
		$if false {
			3
		} $else {
			match b { true { 4 } else { 5 } }
		}
	}
}

fn final_comptime_chain(b bool) int {
	return missing() or {
		$if false {
			3
		} $else $if true {
			if b { 6 } else { 7 }
		} $else {
			8
		}
	}
}

fn final_unsafe(b bool) int {
	return missing() or {
		start := 8
		unsafe { if b { start } else { start + 1 } }
	}
}

fn comptime_loop(b bool) int {
	return missing() or {
		$if true {
			mut total := 0
			for i in 0 .. 3 {
				step := i + 1
				if i == 1 { total += step * 10 } else { total += step }
			}
			if b { total } else { total + 100 }
		} $else {
			0
		}
	}
}

fn unsafe_loop(b bool) int {
	return missing() or {
		start := 1
		unsafe {
			mut total := start
			for i in 0 .. 3 {
				step := i + 1
				match i { 1 { total += step * 10 } else { total += step } }
			}
			match b { true { total } else { total + 100 } }
		}
	}
}

fn nested_wrappers(b bool) int {
	return missing() or {
		start := 1
		unsafe {
			mut total := start
			$if true {
				for i in 0 .. 3 {
					step := i + 1
					if i < 2 { total += step } else { total += 10 }
				}
				if b { total } else { total + 100 }
			} $else {
				0
			}
		}
	}
}

fn nonfinal_wrappers() int {
	return missing() or {
		mut total := 0
		$if true {
			if total == 0 { total += 1 } else { total += 100 }
		}
		unsafe {
			match total { 1 { total += 2 } else { total += 100 } }
		}
		total
	}
}

struct Box { number int }

fn missing_box() !Box {
	return error("missing box")
}

fn comptime_return() !Box {
	box := missing_box() or {
		$if true {
			return err
		} $else {
			Box{number: 1}
		}
	}
	return box
}

fn unsafe_return() !Box {
	box := missing_box() or {
		assert err.msg() == "missing box"
		unsafe { return err }
	}
	return box
}

fn nested_return() !Box {
	box := missing_box() or {
		assert err.msg() == "missing box"
		unsafe {
			$if true {
				return err
			} $else {
				Box{number: 1}
			}
		}
	}
	return box
}

fn check_or_block_wrapper_value() {
	assert wrapper_bytes == [u8(1), 2, 3]!
	assert void_handlers() == 15
	void_call_handlers()
	assert final_comptime(true) == 1
	assert final_comptime(false) == 2
	assert final_comptime_else(true) == 4
	assert final_comptime_else(false) == 5
	assert final_comptime_chain(true) == 6
	assert final_comptime_chain(false) == 7
	assert final_unsafe(true) == 8
	assert final_unsafe(false) == 9
	assert comptime_loop(true) == 24
	assert comptime_loop(false) == 124
	assert unsafe_loop(true) == 25
	assert unsafe_loop(false) == 125
	assert nested_wrappers(true) == 14
	assert nested_wrappers(false) == 114
	assert nonfinal_wrappers() == 3
	if _ := comptime_return() { panic("expected error") } else {
		assert err.msg() == "missing box"
	}
	if _ := unsafe_return() { panic("expected error") } else {
		assert err.msg() == "missing box"
	}
	if _ := nested_return() { panic("expected error") } else {
		assert err.msg() == "missing box"
	}
	println("or block wrapper values work")
}
'

fn test_fastc_final_or_block_wrappers_preserve_values_and_nested_statements() {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run := run_backend_value_lifetime_case(backend, 'or_block_wrapper_value')!
			assert run.output.trim_space() == 'or block wrapper values work', '${backend}: ${run.output}'
		}
	}
}

const backend_value_lifetime_values = r'module values
pub struct Number { pub: value int }
pub enum Flag { no yes }
pub type Value = Number | Flag | string
pub fn boxed(value Value) &Value {
    return match value {
        Number { &Value(value) }
        Flag { &Value(value) }
        string { &Value(value) }
    }
}
'

const backend_value_lifetime_sum_conversion_reference = r'module main
import values
fn copied(value values.Value) &values.Value { return &values.Value(value) }
fn direct() &values.Value { return &values.Value(values.Number{value: 42}) }
fn check_sum_conversion_reference() {
    number := values.boxed(values.Number{value: 21})
    flag := values.boxed(values.Flag.yes)
    text := values.boxed("saved")
    copied_value := copied(values.Number{value: 7})
    original := direct()
    for i in 0 .. 100 {
        overwritten := values.boxed(values.Number{value: i})
        assert ((*overwritten) as values.Number).value == i
    }
    assert ((*number) as values.Number).value == 21
    assert ((*flag) as values.Flag) == .yes
    assert ((*text) as string) == "saved"
    assert ((*copied_value) as values.Number).value == 7
    assert ((*original) as values.Number).value == 42
}
'

fn test_references_to_sum_conversions_keep_the_carrier_and_variant_alive() {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run_backend_value_lifetime_case(backend, 'sum_conversion_reference')!
		}
	}
}

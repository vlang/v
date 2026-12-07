import os
import time
import v.cmdexec

const generated_c_probe_root = os.join_path(os.vtmp_dir(),
	'fastc_generated_c_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(generated_c_probe_root) or {}
}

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

module main

import os
import time
import v.cmdexec

const fastc_channel_batch_source = r'module main

import v.workers

struct Selection {
	items chan []int
}
fn publish(items chan []int) {
	items <- [3, 5, 8]
}
fn finish(channel chan bool) { channel <- true }
fn receive(selection Selection) []int {
	mut values := []int{}
	values = <-selection.items
	return values
}
fn check_channels() {
	big := int(1) << 40
	numbers := chan int{cap: 2}
	select {
		numbers <- big {}
		else { panic("buffered send was not ready") }
	}
	assert numbers.cap == 2
	offsets := [7]
	assert numbers.len + offsets[0] == 8
	assert numbers.len == 1
	value := <-numbers
	assert value == big
	mut empty := false
	select {
		_ := <-numbers { panic("empty receive was ready") }
		else { empty = true }
	}
	assert empty
	numbers <- big + 1
	numbers.close()
	assert numbers.closed
	mut count := 0
	for {
		received := <-numbers or {
			assert err.msg() == "channel closed"
			break
		}
		assert received == big + 1
		count++
	}
	assert count == 1
	selection := Selection{items: chan []int{}}
	thread := spawn publish(selection.items)
	values := receive(selection)
	assert values == [3, 5, 8]
	thread.wait()
	selection.items.close()
	done := chan bool{}
	writer := spawn finish(done)
	select {
		ready := <-done { assert ready }
	}
	writer.wait()
	println("channels work")
}

struct Job { mut: value int }
fn do_job(arg voidptr) voidptr {
	mut job := unsafe { &Job(arg) }
	job.value++
	return unsafe { nil }
}
fn check_workers() {
	mut pool := workers.new(2)
	mut jobs := []&Job{}
	mut tasks := []workers.Task{}
	for _ in 0 .. 64 {
		job := &Job{}
		jobs << job
		tasks << workers.Task{run: do_job, arg: voidptr(job)}
	}
	assert pool.run(tasks)
	assert pool.run(tasks)
	assert pool.tasks_run() == 128
	for job in jobs { assert job.value == 2 }
	pool.close()
	println("workers work")
}

struct Entry {
	text string
mut:
	count u16
}
fn populate(mut texts [4]string, mut numbers [4]u16, mut entries [4]Entry, mut pointers [4]&Entry) {
	texts[1] = "hello"
	assert texts[1].len == 5
	numbers[1] = u16(513)
	entries[1] = Entry{text: texts[1], count: numbers[1]}
	pointers[1] = &entries[1]
	pointers[1].count += 2
}
fn check_fixed_arrays() {
	mut texts := [4]string{}
	mut numbers := [4]u16{}
	mut entries := [4]Entry{}
	mut pointers := [4]&Entry{}
	populate(mut texts, mut numbers, mut entries, mut pointers)
	assert texts[1] == "hello"
	assert numbers[1] == 513
	assert entries[1].count == 515
	assert pointers[1].text == "hello"
	println("fixed arrays work")
}

fn C.getenv(const_name &char) &char

fn main() {
	selected := unsafe { C.getenv(c"FASTC_CHANNEL_CASE") }
	if selected == unsafe { nil } { panic("missing test case") }
	match unsafe { cstring_to_vstring(selected) } {
		"channels" { check_channels() }
		"workers" { check_workers() }
		"fixed_arrays" { check_fixed_arrays() }
		"thread_arrays" { check_thread_arrays() }
		"local_cases" {
			println("__fastc_channel_case__workers")
			check_workers()
			println("__fastc_channel_case__channels")
			check_channels()
			println("__fastc_channel_case__fixed_arrays")
			check_fixed_arrays()
			println("__fastc_channel_case__thread_arrays")
			check_thread_arrays()
			println("__fastc_channel_case__end")
		}
		else { panic("unknown test case") }
	}
}
'

const fastc_channel_batch_root = os.join_path(os.vtmp_dir(),
	'fastc_channel_batch_${os.getpid()}_${time.now().unix_nano()}')

const fastc_channel_case_marker = '__fastc_channel_case__'

fn testsuite_end() {
	os.rmdir_all(fastc_channel_batch_root) or {}
}

fn fastc_run_channel_case(name string) string {
	root := fastc_channel_batch_root
	program := os.join_path(root, 'program')
	if !os.is_executable(program) {
		os.mkdir_all(root) or { panic(err) }
		os.write_file(os.join_path(root, 'main.v'), fastc_channel_batch_source) or { panic(err) }
		os.write_file(os.join_path(root, 'thread_arrays.v'), fastc_thread_arrays_source) or { panic(err) }
		fastc_build_channel_program(root, program)
	}
	return fastc_channel_case_output(program, 'FASTC_CHANNEL_CASE', name) or {
		panic(err)
	}
}

fn run_fastc_channel_program(program string, selector string, name string) string {
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		selector: name
	})
	assert run.exit_code == 0, '${name} (${program}): ${run.output}'
	return run.output
}

fn fastc_channel_case_output(program string, selector string, name string) !string {
	if os.getenv('VTEST_ONLY_FN') != '' {
		return run_fastc_channel_program(program, selector, name)
	}
	output_path := '${program}.cases.out'
	output := if os.is_file(output_path) {
		os.read_file(output_path)!
	} else {
		combined := run_fastc_channel_program(program, selector, 'local_cases')
		assert combined.starts_with(fastc_channel_case_marker), combined
		assert combined.ends_with('${fastc_channel_case_marker}end\n'), combined
		os.write_file(output_path, combined)!
		combined
	}
	marker := '${fastc_channel_case_marker}${name}\n'
	begin := output.index(marker) or { return error('missing output for ${name}: ${output}') }
	start := begin + marker.len
	end := output.index_after(fastc_channel_case_marker, start) or {
		return error('missing end of output for ${name}: ${output}')
	}
	return output[start..end]
}

fn test_fastc_channels_use_the_sync_runtime() {
	$if !macos && !linux {
		return
	}
	assert fastc_run_channel_case('channels').trim_space() == 'channels work'
}

@[unsafe]
fn test_fastc_compiler_workers_run_parallel_batches() {
	$if !macos && !linux {
		return
	}
	assert fastc_run_channel_case('workers').trim_space() == 'workers work'
}

fn test_fastc_mutable_fixed_array_parameters_keep_element_types() {
	$if !macos && !linux {
		return
	}
	assert fastc_run_channel_case('fixed_arrays').trim_space() == 'fixed arrays work'
}

fn fastc_build_channel_program(root string, program string, flags ...string) {
	vroot := os.real_path(os.join_path(@DIR, '../../../..'))
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', ...flags,
		'-o', program, root], vroot, {
		'VEXE':   @VEXE
		'VFLAGS': ''
	})
	assert build.exit_code == 0, '${root}: ${build.output}'
}

const fastc_thread_arrays_source = r'module main
struct Item { value int }
fn integer(value int) int { return value }
fn item(value int) Item { return Item{value: value} }
fn mark(value int, mut values []int) { values[value] = value + 1 }
fn check_thread_arrays() {
	large := int(1) << 40
	mut integers := []thread int{}
	mut items := []thread Item{}
	mut completed := []thread{}
	mut marks := []int{len: 8}
	for i in 0 .. 8 {
		integers << spawn integer(large + i + 100)
		items << spawn item(i + 200)
		completed << spawn mark(i, mut marks)
	}
	values := integers.wait()
	records := items.wait()
	completed.wait()
	for i in 0 .. 8 {
		assert values[i] == large + i + 100
		assert records[i].value == i + 200
		assert marks[i] == i + 1
	}
	mut direct := []thread{}
	direct << spawn mark(0, mut marks)
	for handle in direct { handle.wait() }
	wide := spawn integer(large)
	assert wide.wait() == large
	println("thread arrays work")
}
'

fn test_fastc_spawned_thread_arrays_keep_handles_and_typed_results() {
	$if macos || linux {
		assert fastc_run_channel_case('thread_arrays').trim_space() == 'thread arrays work'
	}
}

fn fastc_real_builtin_probe_program() !string {
	root := os.join_path(fastc_channel_batch_root, 'real_builtin')
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(os.join_path(root, 'model'))!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'fastc_real_builtin_probes' }")!
	os.write_file(os.join_path(root, 'model', 'model.v'), fastc_same_sum_model_source)!
	probes := {
		'global_channels':          fastc_global_channels_source
		'indexed_call':             fastc_indexed_call_source
		'generic_pointer_casts':    fastc_generic_pointer_casts_source
		'same_sum_casts':           fastc_same_sum_casts_source
		'smartcast_pointer_rebind': $embed_file('testdata/smartcast_pointer_rebind.vv').to_string().replace_once('fn main()', 'fn check_smartcast_pointer_rebind()')
	}
	mut dispatch := 'module main
fn C.getenv(&char) &char
fn main() {
	selected := unsafe { C.getenv(c"FASTC_REAL_BUILTIN_CASE") }
	if selected == unsafe { nil } { panic("missing test case") }
	match unsafe { cstring_to_vstring(selected) } {
'
	for name, source in probes {
		os.write_file(os.join_path(root, '${name}.v'), source)!
		dispatch += '\t\t"${name}" { check_${name}() }\n'
	}
	dispatch += '\t\t"local_cases" {\n'
	for name in probes.keys() {
		dispatch += '\t\t\tprintln("${fastc_channel_case_marker}${name}")\n\t\t\tcheck_${name}()\n'
	}
	dispatch += '\t\t\tprintln("${fastc_channel_case_marker}end")\n\t\t}\n'
	dispatch += '\t\telse { panic("unknown test case") }\n\t}\n}\n'
	os.write_file(os.join_path(root, 'main.v'), dispatch)!
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-d', 'fastc_real_builtin',
		'-nocache', '-gc', 'none', '-o', program, root], @VEXEROOT, {
		'VEXE':    @VEXE
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, build.output
	return program
}

fn run_fastc_real_builtin_probe(name string) !string {
	program := fastc_real_builtin_probe_program()!
	return fastc_channel_case_output(program, 'FASTC_REAL_BUILTIN_CASE', name)
}

const fastc_global_channels_source = r'@[has_globals]
module main

__global (
	numbers = chan int{cap: 1}
	ready chan bool
)

fn check_global_channels() {
	value := int(1) << 40
	select {
		numbers <- value {}
		else { panic("global send was not ready") }
	}
	select {
		got := <-numbers { assert got == value }
		else { panic("global receive was not ready") }
	}
	ready = chan bool{cap: 1}
	select {
		ready <- true {}
		else { panic("typed global send was not ready") }
	}
	assert <-ready
	println("global channels work")
}
'

fn test_fastc_select_preserves_global_channel_element_types() {
	$if macos || linux {
		output := run_fastc_real_builtin_probe('global_channels')!
		assert output.trim_space() == 'global channels work', output
	}
}

const fastc_indexed_call_source = r'module main

struct Record {
	value int
}
type Value = Record | int

fn record(value int) &Record { return &Record{value: value} }
fn boxed(value &Value, expected int) &Value { assert expected == 42; return value }
fn read_record(value Record) int { return value.value }
fn read_value(value Value) int {
	return match value {
		Record { value.value }
		int { value }
	}
}
fn identity(value int) int { return value }
fn next(mut calls int) int { calls++; return 0 }
fn slice_len(values []int) int { return values.len }
fn forward(mut values []int) int { return slice_len(values[1..]) }
fn grouped_forward(mut values []int) int { return slice_len((values[1..])) }
fn check_indexed_call() {
	mut values := [42, 43]
	mut calls := 0
	assert read_record(record(values[next(mut calls)])) == 42
	assert calls == 1
	value := Value(Record{value: 42})
	assert read_value(boxed(&value, identity(values[next(mut calls)]))) == 42
	assert calls == 2
	assert read_record((record(values[next(mut calls)]))) == 42
	assert calls == 3
	assert forward(mut values) == 1
	assert grouped_forward(mut values) == 1
}
'

fn test_fastc_pointer_call_with_indexed_arguments_is_passed_by_value() {
	$if macos || linux {
		run_fastc_real_builtin_probe('indexed_call')!
	}
}

const fastc_generic_pointer_casts_source = r'module main

struct Item {
	value int
}

fn replace_last[T](mut values []T, value T) T {
	unsafe {
		mut data := &T(values.data)
		old := data[values.len - 1]
		data[values.len - 1] = value
		return old
	}
}

fn check_generic_pointer_casts() {
	first := &Item{value: 42}
	second := &Item{value: 17}
	mut values := [?&Item(first), ?&Item(none)]
	old := replace_last[?&Item](mut values, ?&Item(second))
	assert old == none
	value := values[1] or { panic("Missing value") }
	assert value.value == 17
	retained := values[0] or { panic("Missing first entry") }
	assert retained.value == 42
}
'

fn test_fastc_generic_pointer_casts_keep_option_storage_types() {
	$if macos || linux {
		run_fastc_real_builtin_probe('generic_pointer_casts')!
	}
}

const fastc_same_sum_model_source = r'module model
pub struct Payload { pub: value int }
pub type Type = Payload | int
pub type Alias = Type
pub struct Holder { pub: value Type }
pub struct Calls { pub mut: count int }
pub fn reference(value Type) &Type { return &value }
pub fn forward(owned Type) &Type { return reference(Type(owned)) }
pub fn copy(value Type) Type { copied := Type(value); return copied }
pub fn from_alias(value Alias) Type { return Type(value) }
pub fn next(mut calls Calls, value int) Type {
	calls.count++
	return Payload{value}
}
pub fn returned(mut calls Calls) Type { return Type(next(mut calls, 21)) }
pub fn collected(mut calls Calls) []Type { return [Type(next(mut calls, 31)), Type(4)] }
pub fn member(holder Holder) Type { return Type(holder.value) }
pub fn narrowed(value Type) Type {
	if value is Payload { return Type(value) }
	return Type(value)
}
pub fn pointer(value &Type) &Type { return &Type(value) }
'

const fastc_same_sum_casts_source = r'module main
import model
fn payload(value model.Type, expected int) {
	if value is model.Payload { assert value.value == expected } else { assert false }
}
fn check_same_sum_casts() {
	mut calls := model.Calls{}
	original := model.next(mut calls, 11)
	assert calls.count == 1
	ref := model.forward(original)
	payload(*ref, 11)
	payload(model.copy(original), 11)
	payload(model.returned(mut calls), 21)
	assert calls.count == 2
	values := model.collected(mut calls)
	assert calls.count == 3
	payload(values[0], 31)
	value := values[1]
	if value is int { assert value == 4 } else { assert false }
	payload(*model.forward(model.next(mut calls, 41)), 41)
	assert calls.count == 4
	payload(model.member(model.Holder{value: original}), 11)
	payload(model.narrowed(original), 11)
	primitive := model.narrowed(model.Type(7))
	if primitive is int { assert primitive == 7 } else { assert false }
	aliased := model.Alias(original)
	payload(model.from_alias(aliased), 11)
	assert voidptr(model.pointer(ref)) == voidptr(ref)
	qualified := model.Type(original)
	payload(qualified, 11)
	println("same sum casts preserve payloads")
}
'

fn test_fastc_same_sum_cast_preserves_imported_payloads_and_evaluation() {
	$if macos || linux {
		output := run_fastc_real_builtin_probe('same_sum_casts')!
		assert output.trim_space() == 'same sum casts preserve payloads', output
	}
}

fn test_fastc_smartcast_pointer_rebinding_preserves_original_storage() {
	$if macos || linux {
		output := run_fastc_real_builtin_probe('smartcast_pointer_rebind')!
		assert output.trim_space() == 'smartcast pointer rebinding preserves original storage', output
	}
}

fn test_fastc_infers_generic_calls_inside_arguments_from_optional_payloads() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_nested_option_argument_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main

struct Leaf {
	label string
}

struct Record {
	leaf ?Leaf
}

fn unwrap[T](value ?T) T {
	return value or { T{} }
}

fn describe[T](value T) string {
	$if T is Leaf {
		return value.label
	} $else {
		return "wrong type"
	}
}

fn main() {
	leaf := Leaf{label: "leaf"}
	value := ?Leaf(leaf)
	record := Record{leaf: leaf}
	assert describe(unwrap(value)) == "leaf"
	assert describe(unwrap(record.leaf)) == "leaf"
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-d', 'fastc_real_builtin',
		'-nocache', '-gc', 'none', '-o', program, root], @VEXEROOT, {
		'VEXE':    @VEXE
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
}

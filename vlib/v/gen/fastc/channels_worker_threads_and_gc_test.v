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
	missing := IError(none)
	assert missing is none
	assert error("closed") !is none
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
	os.rmdir_all(fastc_boehm_header_root) or {}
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

const native_flags_compiler_env = {
	'VFLAGS':  ''
	'VOSARGS': ''
}

fn test_fastc_prealloc_arena_is_separate_for_worker_threads() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_native_tls_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), r'module main
fn arena_root() uint {
	values := []int{len: 64}
	assert values.len == 64
	return uint(g_memory_block)
}

fn main() {
	main_root := arena_root()
	first := spawn arena_root()
	second := spawn arena_root()
	assert main_root != 0
	first_root := first.wait()
	second_root := second.wait()
	assert first_root != 0 && first_root != main_root
	assert second_root != 0 && second_root != main_root
	println("separate arenas")
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-enable-globals', '-prealloc',
		'-o', program, root], '', native_flags_compiler_env)
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'separate arenas', run.output
}

fn test_fastc_backtrace_symbols_accept_erased_frames() {
	$if !macos && !(linux && glibc) {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_backtrace_headers_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.c.v'), r'module main
fn main() {
	mut frames := [8]voidptr{}
	count := C.backtrace(&frames[0], 8)
	assert count > 0
	symbols := C.backtrace_symbols(voidptr(&frames[0]), count)
	assert symbols != unsafe { nil }
	C.free(symbols)
	println("backtrace preserved")
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-enable-globals', '-gc', 'none',
		'-no-prealloc', '-nocache', '-o', program, root], '', native_flags_compiler_env)
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'backtrace preserved'
}

// `v.workers` holds a `C.pthread_t` by value. With the real builtin, the Boehm GC
// bindings declare `C.pthread_t` too; every declaration must say `@[typedef]`, or
// FastC spells the field `struct pthread_t` and the C compiler refuses the
// incomplete type. The program starts no pool, so it checks the declarations only.
// The outer VFLAGS are cleared and the Boehm GC is named: `-cc gcc` stops FastC,
// and `-gc none` leaves out the file the test is about.
fn test_fastc_real_builtin_builds_a_program_that_imports_v_workers() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_pthread_typedef_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, "import v.workers\n\nfn main() {\n\tworkers.limit_pool_size(2)\n\tprintln('pool limit set')\n}\n") or {
		panic(err)
	}
	program := os.join_path(root, 'main')
	compiled := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-d', 'fastc_real_builtin',
		'-gc', 'boehm', '-nocache', '-o', program, source], root, {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert compiled.exit_code == 0, compiled.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output == 'pool limit set\n', run.output
}

const workers_pool_gc_source = "import v.workers

struct Arg {
mut:
	value int
}

fn task(arg voidptr) voidptr {
	mut a := unsafe { &Arg(arg) }
	a.value++
	return unsafe { nil }
}

fn main() {
	mut p := workers.new(2)
	mut first := &Arg{}
	mut second := &Arg{}
	ok := p.run([workers.Task{
		run: task
		arg: first
	}, workers.Task{
		run: task
		arg: second
	}])
	p.close()
	println('pool ran ok=\${ok} first=\${first.value} second=\${second.value}')
}
"

// `v.workers` starts its threads in the static inline `v_pthread_create_with_stack` of
// vlib/v/pthread_helper.h, which FastC includes into its C output, and joins them
// through the Boehm GC's redirected `pthread_join`. The GC redirects must come before
// that header's include, or the header starts threads the collector never registered,
// and joining them through `GC_pthread_join` fails (signal 11 on macOS, exit 255 on
// Linux arm64). The test checks the order of every redirect in the generated C; the
// next test builds and runs the program. The outer VFLAGS are cleared and the Boehm GC
// is named: `-gc none` has no redirects at all.
fn test_fastc_gc_thread_redirects_precede_the_pthread_helper_header() {
	$if !macos && !linux {
		return
	}
	c_source := fastc_shared_boehm_header_c()
	helper := c_source.index('vlib/v/pthread_helper.h"') or { -1 }
	assert helper >= 0, 'the FastC output does not include vlib/v/pthread_helper.h'
	// Every redirect precedes the include, so a header's own calls to these names reach
	// the collector too, as under the C backend, which writes the same redirects before
	// its `#include` headers.
	for name in ['pthread_create', 'pthread_join', 'pthread_detach', 'pthread_sigmask', 'pthread_exit',
		'dlopen', 'pthread_cancel'] {
		redirect := c_source.index('#define ${name} v_gc_${name}') or { -1 }
		assert redirect >= 0, 'no ${name} redirect in the FastC output'
		assert redirect < helper, 'the ${name} redirect follows vlib/v/pthread_helper.h'
	}
}

// The pool program builds only when every `C.pthread_t` declaration says `@[typedef]`
// (`field 'id' has incomplete type` otherwise). With the GC redirects after
// vlib/v/pthread_helper.h it crashes, as the test above describes;
// that test, not this one, fails when the redirects are missing.
// Each task has its own counter, so the output does not depend on how the two run.
fn test_fastc_runs_a_workers_pool_with_the_boehm_gc() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_workers_pool_run_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, workers_pool_gc_source) or { panic(err) }
	assert fastc_preinclude_build(root, source, 'boehm', true) == 'pool ran ok=true first=1 second=1'
}

// The C backend writes `#preinclude` headers at the top of its output, before its GC
// redirects, and the other source includes after them. FastC writes a top-level preinclude
// after its preamble, so it comes before the redirects and before the other source
// includes, even one written earlier in the V file. One inside a C conditional, or of an
// Objective-C file, keeps its place.
fn test_fastc_preinclude_headers_precede_the_gc_thread_redirects() {
	$if !macos && !linux {
		return
	}
	for gc in ['boehm', 'none'] {
		c_source := if gc == 'boehm' {
			fastc_shared_boehm_header_c()
		} else {
			fastc_no_gc_preinclude_c()
		}
		pre := c_source.index('early_pre.h"') or { -1 }
		inc := c_source.index('plain_inc.h"') or { -1 }
		assert pre >= 0, 'no early_pre.h include in the -gc ${gc} output'
		assert inc >= 0, 'no plain_inc.h include in the -gc ${gc} output'
		assert pre < inc, 'the #preinclude header follows the #include header with -gc ${gc}'
		assert c_source.count('early_pre.h"') == 1, 'the #preinclude header is included twice with -gc ${gc}'
		redirect := c_source.index('#define pthread_create v_gc_pthread_create') or { -1 }
		if gc == 'none' {
			assert redirect == -1, 'a GC redirect in the -gc none output'
			continue
		}
		assert redirect >= 0, 'no pthread_create redirect in the -gc ${gc} output'
		assert pre < redirect, 'the #preinclude header follows the GC redirects'
		assert redirect < inc, 'the #include header precedes the GC redirects'
		cond := c_source.index('cond_pre.h"') or { -1 }
		assert cond > redirect, 'the conditional #preinclude moved before the GC redirects'
		cond_block := c_source[..cond].last_index('#ifdef V_PREINCLUDE_PROBE') or { -1 }
		assert cond_block > redirect, 'the conditional #preinclude left its #ifdef block'
		$if macos {
			objc := c_source.index('native_pre.m"') or { -1 }
			assert objc > redirect, 'the Objective-C #preinclude moved before the GC redirects'
		}
	}
}

// fastc_preinclude_build generates the C of `source` (or builds and runs it when `run` is set)
// with FastC, the outer VFLAGS cleared, and returns the C text or the program's output.
fn fastc_preinclude_build(root string, source string, gc string, run bool) string {
	out := os.join_path(root, if run { 'prog_${gc}' } else { 'prog_${gc}.c' })
	built := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-d', 'fastc_real_builtin',
		'-gc', gc, '-nocache', '-o', out, source], root, {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert built.exit_code == 0, built.output
	if !run {
		return os.read_file(out) or { panic(err) }
	}
	ran := cmdexec.run_in_merged(out, [], root)
	assert ran.exit_code == 0, ran.output
	return ran.output.trim_space()
}

// A `#preinclude` reaches the output with no mark on its line, in source order, also from a
// module the program imports and after a closed C conditional; FastC hands the lines over in a
// list of their own, not by a mark that other readers of `#include` lines would see.
fn test_fastc_preincludes_keep_their_order_and_carry_no_mark() {
	$if !macos && !linux {
		return
	}
	c_source := fastc_shared_boehm_header_c()
	assert !c_source.contains('v:preinclude'), 'a #preinclude line carries a mark in the C output'
	a := c_source.index('a_pre.h"') or { -1 }
	b := c_source.index('b_pre.h"') or { -1 }
	sub := c_source.index('sub_pre.h"') or { -1 }
	inc := c_source.index('order_inc.h"') or { -1 }
	redirect := c_source.index('#define pthread_create v_gc_pthread_create') or { -1 }
	assert a >= 0 && b >= 0 && sub >= 0 && inc >= 0 && redirect >= 0
	assert a < b, 'two #preinclude headers of one file lost their order'
	assert b < redirect, 'a #preinclude after a closed #ifdef block follows the GC redirects'
	assert sub < redirect, 'the #preinclude of an imported module follows the GC redirects'
	assert redirect < inc, 'the #include header precedes the GC redirects'
	$if macos {
		root := os.join_path(fastc_boehm_header_root, 'order_only')
		os.mkdir_all(os.join_path(root, 'sub')) or { panic(err) }
		source := os.join_path(root, 'main.v')
		write_fastc_preinclude_order_source(root, source, 'main')
		assert fastc_preinclude_build(root, source, 'none', true) == '10'
	} $else {
		program := fastc_shared_no_gc_header_program()
		ran := cmdexec.run_in_merged(program, [], os.dir(program))
		assert ran.exit_code == 0, ran.output
		assert ran.output.trim_space() == '3\n10', ran.output
	}
}

// An Objective-C file named by `#preinclude` is compiled apart by the TinyCC bridge, as on base,
// in a C conditional too: its include line is not changed, so the bridge still finds its path.
fn test_fastc_objective_c_preinclude_builds_and_runs() {
	$if !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_preinclude_objc_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'objm.m'), '#import <Foundation/Foundation.h>\nint objm_val(void) { @autoreleasepool { NSString *s = @"abcd"; return (int)[s length]; } }\n') or {
		panic(err)
	}
	for name, directive in {
		'plain.v':       '#preinclude "@DIR/objm.m"'
		'conditional.v': '#ifdef __APPLE__\n#preinclude "@DIR/objm.m"\n#endif'
	} {
		source := os.join_path(root, name)
		os.write_file(source, '#flag -framework Foundation\n${directive}\n\nfn C.objm_val() int\n\nfn main() {\n\tprintln(C.objm_val())\n}\n') or {
			panic(err)
		}
		for gc in ['none', 'boehm'] {
			assert fastc_preinclude_build(root, source, gc, true) == '4', '${name} with -gc ${gc}'
		}
	}
}

// For TinyCC on arm64, FastC writes `#define inline ...` and `#undef inline` around an include
// of thirdparty/stdatomic/nix/atomic.h; a `#preinclude` of it moves with both lines.
fn test_fastc_atomic_preinclude_keeps_its_inline_pair() {
	$if !arm64 || (!macos && !linux) {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_preinclude_atomic_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, '#preinclude "@VEXEROOT/thirdparty/stdatomic/nix/atomic.h"\n\nfn main() {\n\tprintln(\'atomic ok\')\n}\n') or {
		panic(err)
	}
	c_lines := fastc_preinclude_build(root, source, 'none', false).split_into_lines()
	includes := c_lines.filter(it.contains('thirdparty/stdatomic/nix/atomic.h"'))
	assert includes.len == 1, 'the atomic.h include is missing or written twice'
	at := c_lines.index(includes[0])
	assert at > 0 && at + 1 < c_lines.len
	assert c_lines[at - 1] == '#define inline __attribute((weak)) inline'
	assert c_lines[at + 1] == '#undef inline'
	assert fastc_preinclude_build(root, source, 'none', true) == 'atomic ok'
}

// An ordinary include of atomic.h keeps the same two lines around it, in place, and another
// C compiler gets neither.
fn test_fastc_atomic_include_keeps_its_inline_pair_in_place() {
	$if !arm64 || (!macos && !linux) {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_include_atomic_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, '#include "@VEXEROOT/thirdparty/stdatomic/nix/atomic.h"\n\nfn main() {\n\tprintln(\'atomic ok\')\n}\n') or {
		panic(err)
	}
	c_lines := fastc_preinclude_build(root, source, 'none', false).split_into_lines()
	includes := c_lines.filter(it.contains('thirdparty/stdatomic/nix/atomic.h"'))
	assert includes.len == 1, 'the atomic.h include is missing or written twice'
	at := c_lines.index(includes[0])
	assert at > 0 && at + 1 < c_lines.len
	assert c_lines[at - 1] == '#define inline __attribute((weak)) inline'
	assert c_lines[at + 1] == '#undef inline'
	clang_c := os.join_path(root, 'clang.c')
	generated := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-d', 'fastc_real_builtin',
		'-gc', 'none', '-cc', 'clang', '-nocache', '-o', clang_c, source], root, {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert generated.exit_code == 0, generated.output
	assert !(os.read_file(clang_c) or { panic(err) }).contains('#define inline __attribute((weak)) inline')
}

const fastc_boehm_header_root = os.join_path(os.vtmp_dir(),
	'fastc_boehm_headers_${os.getpid()}_${time.now().unix_nano()}')

fn fastc_shared_boehm_header_c() string {
	root := fastc_boehm_header_root
	c_file := os.join_path(root, 'program.c')
	if !os.is_file(c_file) {
		os.mkdir_all(os.join_path(root, 'sub')) or { panic(err) }
		workers_source := 'module main\n' +
			workers_pool_gc_source.replace_once('fn main()', 'fn check_workers_redirects()')
		os.write_file(os.join_path(root, 'pool.v'), workers_source) or { panic(err) }
		write_fastc_gc_preinclude_source(root, os.join_path(root, 'gc_preinclude.v'), 'check_gc_preinclude')
		write_fastc_preinclude_order_source(root, os.join_path(root, 'preinclude_order.v'), 'check_preinclude_order')
		os.write_file(os.join_path(root, 'main.v'), 'module main\nfn main() {\n\tcheck_workers_redirects()\n\tcheck_gc_preinclude()\n\tcheck_preinclude_order()\n}\n') or {
			panic(err)
		}
		built := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-d', 'fastc_real_builtin',
			'-gc', 'boehm', '-nocache', '-o', c_file, root], root, {
			'VFLAGS':  ''
			'VOSARGS': ''
		})
		assert built.exit_code == 0, built.output
	}
	return os.read_file(c_file) or { panic(err) }
}

fn fastc_no_gc_preinclude_c() string {
	$if macos {
		// Keep C emission separate from the runtime probe that TinyCC links.
		root := os.join_path(fastc_boehm_header_root, 'gc_order_only')
		os.mkdir_all(root) or { panic(err) }
		source := os.join_path(root, 'main.v')
		write_fastc_gc_preinclude_source(root, source, 'main')
		return fastc_preinclude_build(root, source, 'none', false)
	} $else {
		program := fastc_shared_no_gc_header_program()
		return os.read_file(program + '.c') or { panic(err) }
	}
}

fn fastc_shared_no_gc_header_program() string {
	root := os.join_path(fastc_boehm_header_root, 'no_gc')
	program := os.join_path(root, 'program')
	if !os.is_executable(program) {
		os.mkdir_all(os.join_path(root, 'sub')) or { panic(err) }
		write_fastc_gc_preinclude_source(root, os.join_path(root, 'gc_preinclude.v'), 'check_gc_preinclude')
		write_fastc_preinclude_order_source(root, os.join_path(root, 'preinclude_order.v'),
			'check_preinclude_order')
		os.write_file(os.join_path(root, 'main.v'), 'module main\nfn main() {\n\tcheck_gc_preinclude()\n\tcheck_preinclude_order()\n}\n') or {
			panic(err)
		}
		built := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-d', 'fastc_real_builtin',
			'-gc', 'none', '-nocache', '-keepc', '-o', program, root], root, {
			'VFLAGS':  ''
			'VOSARGS': ''
		})
		assert built.exit_code == 0, built.output
	}
	return program
}

fn write_fastc_gc_preinclude_source(root string, source string, entry string) {
	os.write_file(os.join_path(root, 'early_pre.h'), 'static inline int early_pre(void) { return 1; }\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'plain_inc.h'), 'static inline int plain_inc(void) { return 2; }\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'cond_pre.h'), 'static inline int cond_pre(void) { return 3; }\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'native_pre.m'), 'static inline int native_pre(void) { return 4; }\n') or {
		panic(err)
	}
	// A preinclude inside a C conditional, and one of an Objective-C file, keep their place.
	mut native := ''
	$if macos {
		native = '#preinclude "@DIR/native_pre.m"\n'
	}
	os.write_file(source, '#include "@DIR/plain_inc.h"\n#preinclude "@DIR/early_pre.h"\n#ifdef V_PREINCLUDE_PROBE\n#preinclude "@DIR/cond_pre.h"\n#endif\n${native}\nfn C.early_pre() int\nfn C.plain_inc() int\n\nfn ENTRY() {\n\tprintln(C.early_pre() + C.plain_inc())\n}\n'.replace_once('ENTRY', entry)) or {
		panic(err)
	}
}

fn write_fastc_preinclude_order_source(root string, source string, entry string) {
	for name, value in {
		'a_pre.h':     1
		'b_pre.h':     2
		'sub_pre.h':   3
		'order_inc.h': 4
	} {
		fname := name.all_before('.')
		os.write_file(os.join_path(root, if name == 'sub_pre.h' { 'sub/${name}' } else { name }),
			'static inline int ${fname}(void) { return ${value}; }\n') or { panic(err) }
	}
	os.write_file(os.join_path(root, 'sub', 'sub.v'), 'module sub\n\n#preinclude "@DIR/sub_pre.h"\n\nfn C.sub_pre() int\n\npub fn value() int {\n\treturn C.sub_pre()\n}\n') or {
		panic(err)
	}
	os.write_file(source, 'import sub\n\n#include "@DIR/order_inc.h"\n#ifdef V_PREINCLUDE_ORDER_PROBE\n#else\n#endif\n#preinclude "@DIR/a_pre.h"\n#preinclude "@DIR/b_pre.h"\n\nfn C.a_pre() int\nfn C.b_pre() int\nfn C.order_inc() int\n\nfn ENTRY() {\n\tprintln(C.a_pre() + C.b_pre() + C.order_inc() + sub.value())\n}\n'.replace_once('ENTRY', entry)) or {
		panic(err)
	}
}

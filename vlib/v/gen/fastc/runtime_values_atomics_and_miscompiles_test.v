module main

import os
import time
import v.cmdexec

const fastc_runtime_values_root = os.join_path(os.vtmp_dir(),
	'fastc_runtime_values_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fastc_runtime_values_root) or {}
	os.rmdir_all(fastc_miscompile_root) or {}
}

fn fastc_runtime_values_program(compiler string) !string {
	root := os.join_path(fastc_runtime_values_root, if compiler == '' {
		'default'
	} else {
		compiler
	})
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(os.join_path(root, 'units'))!
	os.write_file(os.join_path(root, 'units', 'units.v'), fastc_project_value_units)!
	os.write_file(os.join_path(root, 'runtime_values.v'), fastc_runtime_values_source)!
	os.write_file(os.join_path(root, 'project_values.v'), fastc_project_values_source)!
	os.write_file(os.join_path(root, 'blank_result.v'), fastc_blank_result_source)!
	mut embed_case := ''
	mut default_checks := ''
	if compiler == '' {
		payload := []u8{len: 256, init: u8(index)}
		os.write_file_array(os.join_path(root, 'payload.bin'), payload)!
		os.write_file(os.join_path(root, 'empty.bin'), '')!
		os.write_file(os.join_path(root, 'embed_descriptor.v'), fastc_embed_descriptor_source)!
		embed_case = '"embed_descriptor" { check_embed_descriptor() }'
		default_checks = 'check_embed_descriptor()\n\t\t\tcheck_blank_result()'
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main
fn C.getenv(&char) &char
fn main() {
	selected := unsafe { C.getenv(c"FASTC_RUNTIME_VALUES_CASE") }
	if selected == unsafe { nil } { panic("missing FastC runtime value case") }
	match unsafe { cstring_to_vstring(selected) } {
		"runtime_values" { check_runtime_values() }
		"project_values" { check_project_values() }
		"blank_result" { check_blank_result() }
		${embed_case}
		"all" {
			check_runtime_values()
			check_project_values()
			${default_checks}
		}
		else { panic("unknown FastC runtime value case") }
	}
}
')!
	mut args := ['-b', 'fastc', '-nocache', '-o', program]
	if compiler != '' {
		args << ['-cc', compiler]
	}
	args << root
	build := cmdexec.run_in_merged_with_env(@VEXE, args, '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, build.output
	if compiler == '' {
		// The executable must use embedded data after both input files are removed.
		os.rm(os.join_path(root, 'payload.bin'))!
		os.rm(os.join_path(root, 'empty.bin'))!
	}
	return program
}

fn run_fastc_runtime_values_program(program string, name string) string {
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_RUNTIME_VALUES_CASE': name
	})
	assert run.exit_code == 0, '${name} (${program}): ${run.output}'
	return run.output
}

fn run_fastc_runtime_values_case(name string, compiler string) ! {
	program := fastc_runtime_values_program(compiler)!
	if os.getenv('VTEST_ONLY_FN') != '' {
		output := run_fastc_runtime_values_program(program, name)
		if name == 'blank_result' {
			assert output.trim_space() == '42', output
		}
		return
	}
	completion := '${program}.passed'
	if os.is_file(completion) {
		return
	}
	output := run_fastc_runtime_values_program(program, 'all')
	if compiler == '' {
		assert output.trim_space() == '42', output
	}
	os.write_file(completion, '')!
}

fn test_fastc_runtime_values_across_closures_options_collections_and_native_compilers() {
	$if macos || linux {
		run_fastc_runtime_values_case('runtime_values', '')!
		if os.find_abs_path_of_executable('clang') != none {
			run_fastc_runtime_values_case('runtime_values', 'clang')!
		}
	}
}

fn test_fastc_project_values_keep_context_and_storage() {
	$if macos || linux {
		run_fastc_runtime_values_case('project_values', '')!
		if os.find_abs_path_of_executable('clang') != none {
			run_fastc_runtime_values_case('project_values', 'clang')!
		}
	}
}

fn test_fastc_blank_void_result_guards() {
	$if macos || linux {
		run_fastc_runtime_values_case('blank_result', '')!
	}
}

const fastc_project_value_units = r'module units
pub type Distance = f64
pub fn Distance.new(value int) Distance { return Distance(value) }
pub fn (value Distance) to_int() int { return int(value) }
'

const fastc_runtime_values_source = r'module main

type Callback = fn (int)
type Hook = fn (int) !
type Values = map[string]int
type Value = Scalar | Nested
struct Scalar { value ?int }
struct Nested { values []Value mapping map[string]int }
struct Item { value int }
interface Reading { read() int }
struct Payload { value int }
fn (payload Payload) read() int { return payload.value }
struct Holder { item Reading }
struct Loader { fetch fn (int) int = send }
enum Slot { first second count }
struct Buckets { values [int(Slot.count)][]Item }
type ChannelCallback = fn (chan int)
fn deliver(channel chan int) { channel <- 42 }
fn send(value int) int { return value + 1 }

fn (item &Item) check() { assert item.value == 42 }
fn notify(value int) { assert value == 42 }
fn hook(value int) ! { assert value == 42 }
fn counter() fn () int {
 mut count := 0
 return fn [mut count] () int { count++; return count }
}
fn wrap(optional ?Hook) fn () {
 return fn [optional] () { if call := optional { call(42) or { panic(err) } } }
}
fn maybe_item() ?&Item { return &Item{42} }
fn check_runtime_values() {
 assert `\u00a0` == rune(160)
 assert `\U0001f600` == rune(0x1f600)
 mut next := counter()
 assert next() == 1
 assert next() == 2
 wrapped := wrap(hook)
 wrapped()
 mut names := Values{}
 mut add := fn [mut names] (name string) { names[name] = 42 }
 nested := fn [mut add] () { add("answer") }
 nested()
 callbacks := [Callback(notify)]
 for callback in callbacks { callback(42) }
 callbacks2 := []fn (int){len: 1, init: notify}
 for callback in callbacks2 { callback(42) }
 mut options := []?string{}
 options << ?string(none)
 options << "hello"
 assert options[0] == none
 assert options[1] or { "" } == "hello"
 if value := options[1] { assert value == "hello" }
 a := Nested{values: [Value(Scalar{value: 42})], mapping: {"a": 1, "b": 2}}
 b := Nested{values: [Value(Scalar{value: 42})], mapping: {"b": 2, "a": 1}}
 c := Nested{values: [Value(Scalar{value: 43})], mapping: {"a": 1, "b": 2}}
 assert Holder{item: Payload{42}} == Holder{item: Payload{42}}
 assert Holder{item: Payload{42}} != Holder{item: Payload{43}}
 assert a == b
 assert a != c
 for item := ?&Item(&Item{42}); item != none; {
  current := item or { break }
  current.check()
  break
 }
 item := &Item{42}
 unsafe { &Item(item) }
 .check()
 assert item.value
  // A comment between the operand and its continuation.
  != 0
 values := [1, 2]
 mut sum := 0
 for _ in 0 .. 1 {
  for value in [options[0] or { continue }, options[1] or { continue }] { sum += value.len }
 }
 assert sum == 0
 _ = values
 mut buckets := Buckets{}
 buckets.values[0] << Item{42}
 assert buckets.values[0][0].value == 42
 channel := chan int{cap: 1}
 callback := ChannelCallback(deliver)
 callback(channel)
 received := <-channel
 assert received == 42
 loader := Loader{fetch: send}
 worker := spawn loader.fetch(41)
 assert worker.wait() == 42

 value := if outer := maybe_item() {
  if inner := maybe_item() { inner.value } else { outer.value }
 } else { 0 }
 assert value == 42
}
'

const fastc_project_values_source = r'module main
import units

type Length = units.Distance
enum Direction { forward backward none }
enum Selection { forward backward none }
enum Axis { x y }
struct Snapshot { direction Selection }
struct ProjectValueItem { value int }
struct Group { mut: values []int flags u32 }
struct Record { mut: groups map[string]Group }
struct Matrix { values [2]int }
type ProjectValuePayload = ProjectValueItem | Group
struct Box { payload ProjectValuePayload }

fn snapshot(direction Direction) Snapshot {
 return Snapshot{direction: match direction {
  .forward { .forward }
  .backward { .backward }
  .none { .none }
 }}
}
fn selection(direction Selection) Selection { return direction }
fn convert(direction Direction) Selection {
 return selection(match direction {
  .forward { .forward }
  .backward { .backward }
  .none { .none }
 })
}
fn length(axis Axis, value Length) Length {
 return if axis == .x { value } else { Length.new(0) }
}
fn mutable_option(mut value ?&ProjectValueItem) int {
 if item := value { return item.value }
 return 0
}
fn ordered_key(mut order []int, value int) int { order << value; return value }
fn item_value(value ProjectValueItem) int { return value.value }
fn boxed_value(box &Box) int {
 match box.payload {
  ProjectValueItem { return item_value(box.payload) }
  Group { return box.payload.values.len }
 }
}
fn choose(value int) int {
 return match value {
  0 { 10 } 1 { 11 } 2 { 12 } 3 { 13 } 4 { 14 }
  5 { 15 } 6 { 16 } 7 { 17 } 8 { 18 } 9 { 19 }
  10 { 20 } 11 { 21 } 12 { 22 } 13 { 23 } 14 { 24 }
  15 { 25 } 16 { 26 } 17 { 27 } 18 { 28 } 19 { 29 }
  else { -1 }
 }
}
fn check_project_values() {
 assert snapshot(.none).direction == .none
 assert snapshot(.forward).direction == .forward
 assert convert(.backward) == .backward
 assert length(.x, Length.new(42)).to_int() == 42
 mut rows := [Record{groups: {"a": Group{flags: 1}}}]
 rows[0].groups["a"].values << 42
 assert rows[0].groups["a"].values == [42]
 assert rows[0].groups["a"].flags & 1 != 0
 assert rows[0].groups["missing"].flags == 0
 assert rows[0].groups.len == 1
 mut order := []int{}
 mut nested := {1: {2: Group{flags: 1}}}
 assert nested[ordered_key(mut order, 1)][ordered_key(mut order, 2)].flags == 1
 assert order == [1, 2]
 order.clear()
 nested[ordered_key(mut order, 1)][ordered_key(mut order, 2)].values << 7
 assert order == [1, 2]
 assert nested[1][2].values == [7]
 values := [1, 2, 3]
 assert values[1..] == [2, 3]
 matrix := Matrix{values: [1, 2]!}
 updated := Matrix{...matrix, values: [3, 4]!}
 assert updated.values[0] == 3
 assert matrix.values[0] == 1
 mut options := []?&ProjectValueItem{len: 2, init: none}
 assert options[0] == none
 options[1] = &ProjectValueItem{42}
 item := options[1] or { panic("missing item") }
 assert item.value == 42
 mut optional := ?&ProjectValueItem(&ProjectValueItem{42})
 assert mutable_option(mut optional) == 42
 assert boxed_value(&Box{payload: ProjectValueItem{42}}) == 42
 for i in 0 .. 20 { assert choose(i) == i + 10 }
 assert choose(20) == -1
}
'

const fastc_blank_result_source = 'module main
fn save(ok bool) ! {
	if !ok { return error("failed") }
}
fn check_blank_result() {
	mut total := 0
	if _ := save(true) { total++ } else { panic(err) }
	if _ := save(false) { panic("unexpected success") } else {
		assert err.msg() == "failed"
		total++
	}
	total += if _ := save(true) { 40 } else { 0 }
	println(total)
}
'

const fastc_embed_descriptor_source = r'module main

const resource = $embed_file("payload.bin")
const empty = $embed_file("empty.bin")

fn check_embed_descriptor() {
	assert resource.len == 256
	assert resource.path == "payload.bin"
	mut bytes := resource.to_bytes()
	assert bytes.len == 256
	for i, value in bytes {
		assert value == u8(i)
	}
	text := resource.to_string()
	assert text.len == 256
	assert text.bytes() == bytes
	assert $embed_file("payload.bin").to_string() == text
	assert $embed_file("payload.bin").to_bytes() == bytes
	local := $embed_file("payload.bin")
	assert local.to_bytes() == bytes
	unsafe { assert local.data()[0] == 0 }
	bytes[0] = 99
	assert resource.to_bytes()[0] == 0
	assert empty.len == 0
	assert empty.to_string() == ""
	assert empty.to_bytes().len == 0
}
'

fn test_fastc_embed_file_descriptors_preserve_binary_payloads() {
	$if macos || linux {
		run_fastc_runtime_values_case('embed_descriptor', '')!
	}
}

// Programs FastC compiled without an error but to code that computes something else than
// the C backend; each was found running vlib's or blobly_emb's tests under FastC.

const fastc_miscompile_root = os.join_path(os.vtmp_dir(),
	'fastc_miscompile_${os.getpid()}_${time.now().unix_nano()}')

const fastc_miscompile_marker = '__fastc_miscompile_case__:'

fn fastc_miscompile_program() string {
	program := os.join_path(fastc_miscompile_root, 'program')
	if os.is_executable(program) {
		return program
	}
	source_dir := os.join_path(fastc_miscompile_root, 'source')
	tmp := os.join_path(fastc_miscompile_root, 'tmp')
	os.mkdir_all(source_dir) or { panic(err) }
	os.mkdir_all(tmp) or { panic(err) }
	// Every case in this executable uses only local state at runtime.
	cases := {
		'mut_section_interface':    mut_section_interface_source
		'custom_error':             custom_error_source
		'result_interface_payload': result_interface_payload_source
		'integer_operators':        integer_operators_source
		'fixed_array_mut':          fixed_array_mut_source
		'packed_struct':            packed_struct_source
	}
	mut dispatch := 'module main\nfn C.getenv(&char) &char\nfn main() {\n'
	dispatch += 'selected := unsafe { C.getenv(c"FASTC_MISCOMPILE_CASE") }\n'
	dispatch += 'if selected == unsafe { nil } { panic("missing FastC miscompile case") }\n'
	dispatch += 'match unsafe { cstring_to_vstring(selected) } {\n'
	for name, source in cases {
		probe := source.replace_once('\nfn main() {', '\nfn probe_${name}() {')
		os.write_file(os.join_path(source_dir, '${name}.v'), probe) or { panic(err) }
		dispatch += '"${name}" { probe_${name}() }\n'
	}
	dispatch += '"all_local_cases" {\n'
	for name in cases.keys() {
		dispatch += 'println("${fastc_miscompile_marker}${name}")\nprobe_${name}()\n'
	}
	dispatch += 'println("${fastc_miscompile_marker}end")\n}\n'
	dispatch += 'else { panic("unknown FastC miscompile case") }\n}\n}\n'
	os.write_file(os.join_path(source_dir, 'main.v'), dispatch) or { panic(err) }
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-keepc', '-o',
		program, source_dir], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':    @VEXE
		'VFLAGS':  ''
		'VOSARGS': ''
		'VTMP':    tmp
	})
	assert build.exit_code == 0, build.output
	return program
}

fn run_fastc_miscompile_case(name string) !string {
	if os.getenv('VTEST_ONLY_FN') != '' {
		return run_fastc_miscompile_program(name)
	}
	output_path := os.join_path(fastc_miscompile_root, 'local_cases.out')
	if !os.is_file(output_path) {
		output := run_fastc_miscompile_program('all_local_cases')!
		assert output.starts_with(fastc_miscompile_marker), output
		assert output.ends_with('${fastc_miscompile_marker}end\n'), output
		os.write_file(output_path, output)!
	}
	output := os.read_file(output_path)!
	marker := '${fastc_miscompile_marker}${name}\n'
	begin := output.index(marker) or { return error('missing output for ${name}: ${output}') }
	start := begin + marker.len
	end := output.index_after(fastc_miscompile_marker, start) or {
		return error('missing end of output for ${name}: ${output}')
	}
	return output[start..end]
}

fn run_fastc_miscompile_program(name string) !string {
	result := cmdexec.run_in_merged_with_env(fastc_miscompile_program(), [], '', {
		'FASTC_MISCOMPILE_CASE': name
	})
	if result.exit_code != 0 {
		return error('${name}: ${result.output}')
	}
	return result.output
}

// An interface method in a `mut:` section may be implemented with an immutable receiver
// (hash.Hash.size() on a crypto Digest); the dispatcher found no case and returned 0.
const mut_section_interface_source = 'module main

interface Sizer {
mut:
	write(p []u8) !int
	size() int
}

struct Digest {
	n int
}

fn (mut d Digest) write(p []u8) !int {
	return p.len
}

fn (d &Digest) size() int {
	return d.n
}

fn new_digest() &Digest {
	return &Digest{
		n: 20
	}
}

fn main() {
	get := fn () Sizer {
		return new_digest()
	}
	mut sizer := get()
	assert sizer.size() == 20
	assert sizer.write([u8(1), 2])! == 2
	println("mut section interfaces work")
}
'

fn test_fastc_mut_section_interface_dispatch_runtime() {
	$if !macos && !linux {
		return
	}
	output := run_fastc_miscompile_case('mut_section_interface')!
	assert output.trim_space() == 'mut section interfaces work', output
}

// An interface method call that matches no implementation must stop the program,
// never return a zero value as if a method had answered.
fn test_fastc_interface_dispatch_without_a_match_panics() {
	$if !macos && !linux {
		return
	}
	_ = fastc_miscompile_program()
	tmp := os.join_path(fastc_miscompile_root, 'tmp')
	files := os.ls(tmp) or { panic(err) }
	kept := files.filter(it.starts_with('program.') && it.ends_with('.tmp.c'))
	assert kept.len == 1, 'expected one retained C file, got ${kept}'
	source := os.read_file(os.join_path(tmp, kept[0])) or { panic(err) }
	// The dispatcher returns the C spelling of `int` for the target (`i64` or `i32`).
	dispatch := source.all_after(' Sizer_size(Sizer value) {').all_before('\n}')
	assert dispatch.contains('case __v_typeid_Digest:'), dispatch
	assert dispatch.contains('builtin__panic('), dispatch
}

// A struct implementing IError, returned from a `!T` function, is that function's error
// (csv's EndOfFileError: read as a success, every reader looped until memory ran out),
// and an interface method an error gets from its embedded `Error` is dispatched to it.
const custom_error_source = 'module main

struct EofError {
	Error
}

fn (e EofError) msg() string {
	return "eof"
}

struct QuoteError {
	Error
}

struct Point {
	Error
	x int
}

fn read(n int) !int {
	if n == 1 {
		return &EofError{}
	}
	if n == 2 {
		return QuoteError{}
	}
	return n * 10
}

fn make_point() !Point {
	return Point{
		x: 3
	}
}

fn main() {
	mut seen := []string{}
	for n in [0, 1, 2, 3] {
		v := read(n) or {
			kind := if err is EofError { "eof" } else if err is QuoteError { "quote" } else { "other" }
			seen << "\${kind}:\${err.msg()}"
			continue
		}
		seen << v.str()
	}
	assert seen == ["0", "eof:eof", "quote:", "30"]
	p := make_point() or { panic(err) }
	assert p.x == 3
	println("custom errors work")
}
'

fn test_fastc_custom_error_returns_runtime() {
	$if !macos && !linux {
		return
	}
	output := run_fastc_miscompile_case('custom_error')!
	assert output.trim_space() == 'custom errors work', output
}

// An IError implementer can also be a successful interface payload. Check every
// required method and field so unrelated interfaces still receive an error.
const result_interface_payload_source = 'module main

struct PayloadError {
	Error
	message string
}

fn (e PayloadError) msg() string {
	return e.message
}

interface MessagePayload {
	msg() string
}

interface FieldPayload {
	message string
}

interface OtherPayload {
	code() string
}

interface WrongFieldPayload {
	message int
}

fn ierror_payload() !IError {
	return PayloadError{ message: "ierror" }
}

fn message_payload() !MessagePayload {
	return PayloadError{ message: "message" }
}

fn pointer_message_payload() !MessagePayload {
	return &PayloadError{ message: "pointer" }
}

fn field_payload() !FieldPayload {
	return PayloadError{ message: "field" }
}

fn generic_payload[T](value T) !MessagePayload {
	return value
}

fn other_payload() !OtherPayload {
	return PayloadError{ message: "failure" }
}

fn wrong_field_payload() !WrongFieldPayload {
	return PayloadError{ message: "field failure" }
}

fn main() {
	ierror_value := ierror_payload() or { panic(err) }
	assert ierror_value.msg() == "ierror"
	message_value := message_payload() or { panic(err) }
	assert message_value.msg() == "message"
	pointer_value := pointer_message_payload() or { panic(err) }
	assert pointer_value.msg() == "pointer"
	_ := field_payload() or { panic(err) }
	generic_value := generic_payload(PayloadError{ message: "generic" }) or { panic(err) }
	assert generic_value.msg() == "generic"
	mut saw_error := false
	other_payload() or {
		assert err.msg() == "failure"
		saw_error = true
	}
	assert saw_error
	mut saw_field_error := false
	wrong_field_payload() or {
		assert err.msg() == "field failure"
		saw_field_error = true
	}
	assert saw_field_error
	println("result interface payloads work")
}
'

fn test_fastc_result_interface_payload_returns_runtime() {
	$if !macos && !linux {
		return
	}
	output := run_fastc_miscompile_case('result_interface_payload')!
	assert output.trim_space() == 'result interface payloads work', output
}

fn test_fastc_result_pointer_payload_returns_runtime() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_result_pointer_payload_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	program := os.join_path(root, 'program')
	fixture := os.real_path(os.join_path(@DIR, '../../tests/options/result_pointer_error_payload_test.v'))
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-gc', 'none', '-nocache', '-o',
		program, fixture], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':    @VEXE
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
}

// V groups `& << >>` with `*` and `| ^` with `+`, and binds all of them tighter than a
// comparison; C binds `+ -` tighter than shifts and `&`, and comparisons tighter than
// `& ^ |`. An integer literal is a V `int` of the platform's width, so `1 << 51` does not
// overflow. ed25519's field arithmetic (`r0.lo & mask_low_51_bits + c4 * 19`, where
// `mask_low_51_bits = u64((1 << 51) - 1)`) depends on both.
const integer_operators_source = 'module main

const mask = u64((1 << 51) - 1)
const big = 1 << 40

fn main() {
	a := u64(0xff)
	b := u64(0x0f)
	c := u64(0x100)
	assert a & b + c == 271
	assert a | b + c == 511
	assert a ^ b + c == 496
	assert a + b & c == 255
	assert a & b == u64(15)
	assert a << 2 + 1 == 1021
	assert a >> 1 + 1 == 128
	assert 1 + a << 1 == 511
	assert a & b * 2 == 30
	x := 5
	y := 3
	assert x & y + 1 == 2
	assert x | y - 1 == 6
	assert x & -y == 5
	assert mask == 2251799813685247
	assert big == 1099511627776
	n := 45
	assert 1 << n == 35184372088832
	assert 0x1e << 40 == 0x1e0000000000
	println("integer operators work")
}
'

fn test_fastc_integer_operator_grouping_and_literal_width_runtime() {
	$if !macos && !linux {
		return
	}
	output := run_fastc_miscompile_case('integer_operators')!
	assert output.trim_space() == 'integer operators work', output
}

// A fixed array passed to a `mut []T` parameter (`copy(mut fixed, src)`) is a view of its own
// storage, whether it is a local, a struct field, or a `mut [N]T` parameter of the caller. A copy
// of it was passed instead, and ed25519's Point.bytes() encoded every point as zeros.
const fixed_array_mut_source = 'module main

struct Holder {
mut:
	s [4]u8
}

fn fill(mut buf [4]u8, src []u8) []u8 {
	copy(mut buf, src)
	return buf[..]
}

fn main() {
	src := [u8(1), 2, 3, 4]
	mut holder := Holder{}
	assert copy(mut holder.s, src) == 4
	assert holder.s[0] == 1 && holder.s[3] == 4
	mut local := [4]u8{}
	copy(mut local, src)
	assert local[0] == 1 && local[3] == 4
	mut param := [4]u8{}
	out := fill(mut param, [u8(5), 6, 7, 8])
	assert out == [u8(5), 6, 7, 8]
	assert param[0] == 5 && param[3] == 8
	println("fixed arrays work")
}
'

fn test_fastc_fixed_array_mut_argument_is_its_storage_runtime() {
	$if !macos && !linux {
		return
	}
	output := run_fastc_miscompile_case('fixed_array_mut')!
	assert output.trim_space() == 'fixed arrays work', output
}

// `@[_pack: '1']` lays a struct out without padding, as net.Ip6 needs; fastc ignored it, so
// net.Addr's address sat two bytes late and `127.0.0.1:81` read back as `0.1.0.0:32512`.
// TinyCC honours only `#pragma pack`, so that is what is emitted.
const packed_struct_source = 'module main

@[_pack: \'1\']
struct Ip6 {
	port      u16
	flow_info u32
	addr      [16]u8
	scope_id  u32
}

@[packed]
struct Pair {
	a u8
	b u32
}

struct Plain {
	a u8
	b u32
}

union Data {
	Pair
	Ip6
}

struct Addr {
	f    u16
	addr Data
}

fn main() {
	assert sizeof(Ip6) == 26
	assert sizeof(Pair) == 5
	assert sizeof(Plain) == 8
	a := Addr{}
	assert u64(voidptr(&a.addr)) - u64(voidptr(&a)) == 2
	println("packed structs work")
}
'

fn test_fastc_packed_struct_layout_runtime() {
	$if !macos && !linux {
		return
	}
	output := run_fastc_miscompile_case('packed_struct')!
	assert output.trim_space() == 'packed structs work', output
}

fn fastc_review_fixture(name string) string {
	root := os.join_path(os.vtmp_dir(), 'fastc_review_${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'fastc_review' }") or {
		panic(err)
	}
	return root
}

fn fastc_review_run(root string, flags []string) string {
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-enable-globals', ...flags,
		'-o', program, root], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	return run.output.trim_space()
}

fn test_fastc_local_capturing_closures_release_runtime_slots() {
	$if !macos && !linux {
		return
	}
	root := fastc_review_fixture('closures')
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), r'module main
import builtin.closure as _

type Callback = fn () int

fn local_return(value int) int {
	callback := fn [value] () int { return value }
	defer { assert callback() == value }
	return callback()
}

fn escaping(value int) Callback {
	callback := fn [value] () int { return value }
	alias := callback
	return alias
}

struct Holder {
	callback Callback
}

fn stored(value int) Holder {
	callback := fn [value] () int { return value }
	return Holder{callback: callback}
}

fn main() {
	baseline := g_closure.live.len
	for i in 0 .. 2048 {
		callback := fn [i] () int { return i }
		other := fn [i] () int { return i + 1 }
		assert callback() == i
		assert other() == i + 1
		assert g_closure.live.len == baseline + 2
		defer { assert callback() == i }
	}
	assert g_closure.live.len == baseline
	for i in 0 .. 16 {
		callback := fn [i] () int { return i }
		assert callback() == i
		if i < 8 { continue }
		break
	}
	assert g_closure.live.len == baseline
	assert local_return(73) == 73
	assert g_closure.live.len == baseline
	{
		value := 42
		callback := fn [value] () int { return value }
		assert "${callback()}" == "42"
	}
	assert g_closure.live.len == baseline
	{
		value := 42
		_ := fn [value] () int { return value }
	}
	assert g_closure.live.len == baseline
	callback := escaping(42)
	holder := stored(73)
	assert callback() == 42
	assert holder.callback() == 73
	assert g_closure.live.len == baseline + 2
	println("released")
}
') or { panic(err) }
	assert fastc_review_run(root, ['-nocache']) == 'released'
}

fn test_fastc_blank_import_retains_native_registration() {
	$if !macos && !linux {
		return
	}
	root := fastc_review_fixture('registration')
	defer {
		os.rmdir_all(root) or {}
	}
	os.mkdir_all(os.join_path(root, 'registration')) or { panic(err) }
	os.write_file(os.join_path(root, 'registration', 'registration.v'), r'module registration
#flag @VMODROOT/registration.c
fn C.unused_registration_function() int
pub struct Marker {}
') or { panic(err) }
	os.write_file(os.join_path(root, 'registration.c'), 'extern int registered;
__attribute__((constructor)) static void register_native(void) { registered = 73; }
int unused_registration_function(void) { return 0; }
') or { panic(err) }
	os.write_file(os.join_path(root, 'reader.c'), 'int registered;
int read_registration(void) { return registered; }
') or { panic(err) }
	os.write_file(os.join_path(root, 'reader.h'), 'int read_registration(void);\n') or {
		panic(err)
	}
	main_path := os.join_path(root, 'main.v')
	os.write_file(main_path, r'module main
import registration as _
#flag @VMODROOT/reader.c
#include "@VMODROOT/reader.h"
fn C.read_registration() int
fn main() { println(C.read_registration()) }
') or { panic(err) }
	assert fastc_review_run(root, ['-nocache']) == '73'
	// A type-only import cannot prove a binary artifact has no side effects.
	tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	object := os.join_path(root, 'registration.o')
	compile := cmdexec.run(tcc, ['-c', '-o', object, os.join_path(root, 'registration.c')])
	assert compile.exit_code == 0, compile.output
	os.write_file(os.join_path(root, 'registration', 'registration.v'), r'module registration
#flag @VMODROOT/registration.o
fn C.unused_registration_function() int
pub struct Marker {}
') or { panic(err) }
	os.write_file(main_path, r'module main
import registration
#flag @VMODROOT/reader.c
#include "@VMODROOT/reader.h"
fn C.read_registration() int
fn main() {
	_ := registration.Marker{}
	println(C.read_registration())
}
') or { panic(err) }
	assert fastc_review_run(root, ['-nocache']) == '73'
}

fn test_fastc_cached_links_notice_replaced_native_artifacts() {
	$if !macos && !linux {
		return
	}
	root := fastc_review_fixture('native_cache')
	defer {
		os.rmdir_all(root) or {}
	}
	tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	source := os.join_path(root, 'native.c')
	object := os.join_path(root, 'native.o')
	archive := os.join_path(root, 'native.a')
	os.write_file(os.join_path(root, 'native.h'), 'int native_answer(void);\n') or {
		panic(err)
	}
	for artifact in ['native.o', 'native.a'] {
		os.write_file(os.join_path(root, 'main.v'), 'module main
#flag @VMODROOT/${artifact}
#include "@VMODROOT/native.h"
fn C.native_answer() int
fn main() { println(C.native_answer()) }
') or { panic(err) }
		for answer in [41, 73] {
			os.write_file(source, 'int native_answer(void) { return ${answer}; }\n') or {
				panic(err)
			}
			compile := cmdexec.run(tcc, ['-c', '-o', object, source])
			assert compile.exit_code == 0, compile.output
			if artifact.ends_with('.a') {
				pack := cmdexec.run(tcc, ['-ar', 'rcs', archive, object])
				assert pack.exit_code == 0, pack.output
			}
			// Keep V source and native path unchanged, with caching enabled.
			assert fastc_review_run(root, []) == answer.str()
		}
	}
}

fn comptime_branch_value_expression(branch int, body string, fallback string) string {
	return match branch {
		0 { '\$if true {\n${body}\n} \$else { ${fallback} }' }
		1 { '\$if false { ${fallback} } \$else {\n${body}\n}' }
		else { '\$if false { ${fallback} } \$else \$if true {\n${body}\n} \$else { ${fallback} }' }
	}
}

fn test_comptime_expression_branches_preserve_values_and_cleanup() ! {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_branch_value_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	template := r'module main
struct Value { number int }
struct Observation { mut: value int }
fn add_one(value int) int { return value + 1 }
fn fallible(ok bool) !int {
    if !ok { return error("failed") }
    return 42
}
fn load(ok bool) bool {
    value := STRUCT_BRANCH
    return value.number == 42
}
fn saved_value_with_cleanup(mut observed Observation) int {
    saved := CLEANUP_BRANCH
    return saved
}
fn main() {
    assert load(true)
    assert !load(false)
    optional := OPTION_BRANCH
    if value := optional {
        assert value.number == 42
    } else {
        panic("lost the branch-local option payload")
    }
    nested_number := NUMBER_BRANCH
    assert nested_number == 42
    nested_call := CALL_BRANCH
    assert nested_call == 42
    old_increment := INCREMENT_BRANCH
    assert old_increment == 41
    old_decrement := DECREMENT_BRANCH
    assert old_decrement == 43
    following_value := POSTFIX_STATEMENT_BRANCH
    assert following_value == 42
    $if check_fastc_cleanup ? {
        mut cleanup_observed := Observation{}
        assert saved_value_with_cleanup(mut cleanup_observed) == 42
        assert cleanup_observed.value == 42
    }
}
'
	mut imports := []string{}
	mut checks := []string{}
	for branch in 0 .. 3 {
		mut source := template.replace('STRUCT_BRANCH', comptime_branch_value_expression(branch,
			r'number := fallible(ok) or { return false }
Value{number: number}', 'Value{}'))
		source = source.replace('OPTION_BRANCH', comptime_branch_value_expression(branch,
			r'wrapped := ?Value(Value{number: 42})
wrapped', '?Value(none)'))
		source = source.replace('NUMBER_BRANCH', comptime_branch_value_expression(branch,
			r'number := 41
$if true { number + 1 } $else { 0 }', '0'))
		source = source.replace('CALL_BRANCH', comptime_branch_value_expression(branch,
			r'number := 41
$if false { 0 } $else $if true { add_one(number) } $else { 0 }', '0'))
		source = source.replace('INCREMENT_BRANCH', comptime_branch_value_expression(branch,
			r'mut number := 41
number++', '0'))
		source = source.replace('DECREMENT_BRANCH', comptime_branch_value_expression(branch,
			r'mut number := 43
number--', '0'))
		source = source.replace('POSTFIX_STATEMENT_BRANCH', comptime_branch_value_expression(branch,
			r'mut number := 41
number++
number', '0'))
		source = source.replace('CLEANUP_BRANCH', comptime_branch_value_expression(branch,
			r'mut number := 41
$if true { number++ }
defer { observed.value = number; number = 0 }
number', '0'))
		name := 'branch_value_${branch}'
		dir := os.join_path(root, name)
		os.mkdir_all(dir)!
		module := source.replace_once('module main', 'module ${name}').replace_once('fn main() {', 'pub fn exercise() {')
		os.write_file(os.join_path(dir, 'case.v'), module)!
		imports << 'import ${name}'
		checks << '\t${name}.exercise()'
	}
	selected_dir := os.join_path(root, 'selected_branch')
	os.mkdir_all(selected_dir)!
	selected := $embed_file('testdata/oracle_selected_branch.vv').to_string().replace_once('module main', 'module selected_branch').replace_once('fn main()', 'pub fn exercise()')
	os.write_file(os.join_path(selected_dir, 'case.v'), selected)!
	for backend in ['c', 'fastc'] {
		// The ordinary backend shares the original selected-branch reference with these variants.
		entry_imports := imports.join('\n') + if backend == 'c' {
			'\nimport selected_branch'
		} else {
			''
		}
		entry_checks := checks.join('\n') + if backend == 'c' {
			'\n\tselected_branch.exercise()'
		} else {
			''
		}
		os.write_file(os.join_path(root, 'main.v'), 'module main\n${entry_imports}\nfn main() {\n${entry_checks}\n}\n')!
		program := os.join_path(root, 'program_${backend}')
		mut args := ['-b', backend, '-gc', 'none', '-nocache', '-o', program]
		if backend == 'fastc' {
			// FastC supports TCC and Clang, not an inherited GCC from VFLAGS.
			// The C backend omits this compile-time branch defer.
			args << ['-cc', 'clang', '-d', 'check_fastc_cleanup']
		}
		args << root
		build := cmdexec.run(@VEXE, args)
		assert build.exit_code == 0, '${backend}: ${build.output}'
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, '${backend}: ${run.output}'
		if backend == 'c' {
			assert run.output == 'selected branch\n', run.output
		}
	}
}

fn test_fastc_generic_atomic_operations_preserve_width_and_pointer_slots() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_generic_atomics_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	// These are real host atomic operations with the same raw-bit contract as
	// Vinix's width-specific CAS assembly entry points.
	os.write_file(os.join_path(root, 'atomic_host.h'), r'#include <stdint.h>
static uint8_t vinix_cas8(void *address, uint8_t expected, uint8_t desired) {
    __atomic_compare_exchange_n((uint8_t *)address, &expected, desired, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);
    return expected;
}
static uint32_t vinix_cas32(void *address, uint32_t expected, uint32_t desired) {
    __atomic_compare_exchange_n((uint32_t *)address, &expected, desired, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);
    return expected;
}
static uint64_t vinix_cas64(void *address, uint64_t expected, uint64_t desired) {
    __atomic_compare_exchange_n((uint64_t *)address, &expected, desired, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);
    return expected;
}
static uint32_t vinix_ldset32(void *address, uint32_t bits) {
    return __atomic_fetch_or((uint32_t *)address, bits, __ATOMIC_SEQ_CST);
}
static uint64_t vinix_ldset64(void *address, uint64_t bits) {
    return __atomic_fetch_or((uint64_t *)address, bits, __ATOMIC_SEQ_CST);
}
') or { panic(err) }
	os.write_file(os.join_path(root, 'main.c.v'), r'module main
#include "atomic_host.h"
fn C.vinix_cas8(voidptr, u8, u8) u8
fn C.vinix_cas32(voidptr, u32, u32) u32
fn C.vinix_cas64(voidptr, u64, u64) u64
fn C.vinix_ldset32(voidptr, u32) u32
fn C.vinix_ldset64(voidptr, u64) u64

type Counter = u32

struct Thread { value u64; guard u64 }
struct State {
mut:
	flag bool
	byte u8 = 99
	number u32
	integer int
	pending_signals u64
	slot &Thread = unsafe { nil }
	guard u64 = 0x123456789abcdef0
}

// Keep the kernel width selection and bit-copying. On x86 use the
// Vinix cmpxchg constraints; ARM uses the equivalent host atomics.
fn cas[T](mut here T, _ifthis T, writethis T) bool {
	if sizeof(T) == 1 {
		mut expected := u8(0)
		mut desired := u8(0)
		unsafe { C.memcpy(&expected, &_ifthis, 1); C.memcpy(&desired, &writethis, 1) }
		$if amd64 {
			mut ret := false
			mut target := unsafe { &u8(here) }
			asm volatile amd64 {
				lock cmpxchg target, desired
				; +a (expected)
				  +m (*target) as target
				  =@ccz (ret)
				; r (desired)
				; memory
			}
			return ret
		} $else { return C.vinix_cas8(voidptr(here), expected, desired) == expected }
	}
	if sizeof(T) == 4 {
		mut expected := u32(0)
		mut desired := u32(0)
		unsafe { C.memcpy(&expected, &_ifthis, 4); C.memcpy(&desired, &writethis, 4) }
		$if amd64 {
			mut ret := false
			mut target := unsafe { &u32(here) }
			asm volatile amd64 {
				lock cmpxchg target, desired
				; +a (expected)
				  +m (*target) as target
				  =@ccz (ret)
				; r (desired)
				; memory
			}
			return ret
		} $else { return C.vinix_cas32(voidptr(here), expected, desired) == expected }
	}
	if sizeof(T) == 8 {
		mut expected := u64(0)
		mut desired := u64(0)
		unsafe { C.memcpy(&expected, &_ifthis, 8); C.memcpy(&desired, &writethis, 8) }
		$if amd64 {
			mut ret := false
			mut target := unsafe { &u64(here) }
			asm volatile amd64 {
				lock cmpxchg target, desired
				; +a (expected)
				  +m (*target) as target
				  =@ccz (ret)
				; r (desired)
				; memory
			}
			return ret
		} $else { return C.vinix_cas64(voidptr(here), expected, desired) == expected }
	}
	panic("unsupported atomic width")
}

fn selected_width[T](value T) int {
	$if T is bool { return 1 }
	$else $if T is u32 || T is i32 { return 4 }
	$else $if T is u64 || T is i64 || T is uint || T is int { return 8 }
	$else { return sizeof(T) }
}

fn bts[T](mut var T, bit u8) bool {
	$if amd64 {
		mut ret := false
		unsafe {
			asm volatile amd64 {
				lock bts var, bit
				; +m (*var) as var
				  =@ccc (ret)
				; r (u16(bit)) as bit
				; memory
			}
		}
		return ret
	} $else {
		mask := unsafe { T(1) << bit }
		$if T is u32 || T is i32 || T is int {
			old := C.vinix_ldset32(voidptr(var), u32(mask))
			return old & u32(mask) != 0
		} $else $if T is u64 || T is i64 || T is uint || T is int || T is voidptr {
			old := C.vinix_ldset64(voidptr(var), u64(mask))
			return old & u64(mask) != 0
		} $else { $compile_error("unsupported bit-set width") }
		return false
	}
}

fn optional_reference(value &u64) ?&u64 { return value }

fn pointer_depth[T](value T) int {
	$if T is &Thread { return 1 }
	$else $if T is &&Thread { return 2 }
	$else { return 0 }
}

fn forwarded_cas[T](mut slot T, expected T, desired T) bool {
	return cas(mut slot, expected, desired)
}

fn identity[T](value T) T { return value }

fn forwarded_identity[T](mut value T) T { return identity(value) }

fn read[T](value &T) T { return *value }

fn forwarded_read[T](mut value T) T { return read(&value) }

fn read_pointer_value[T](mut value T) u64 {
	copied := read(value)
	assert sizeof(copied) == sizeof(Thread)
	return copied.value
}

fn append_values(mut values []string, remaining int) {
	if remaining == 0 { return }
	values << "item"
	append_values(mut values, remaining - 1)
}

fn fill_values(mut values map[string]string, remaining int) {
	if remaining == 0 { return }
	values["item"] = "filled"
	fill_values(mut values, remaining - 1)
}

fn values_len(values []string) int { return values.len }

fn append_and_read(mut values []string) int {
	append_values(mut values, 3)
	return values_len(values)
}

fn main() {
	mut state := State{}
	assert cas[bool](mut &state.flag, false, true)
	assert state.flag
	assert state.byte == 99
	assert cas[u32](mut &state.number, u32(0), u32(513))
	assert state.number == 513
	wide := int(1) << 40
	assert cas[int](mut &state.integer, 0, wide)
	assert state.integer == wide
	first := &Thread{value: 17}
	second := &Thread{value: 18}
	assert cas[&Thread](mut &state.slot, unsafe { nil }, first)
	assert uint(state.slot) == uint(first)
	assert !cas(mut &state.slot, unsafe { nil }, second)
	assert uint(state.slot) == uint(first)
	assert cas(mut &state.slot, first, second)
	assert uint(state.slot) == uint(second)
	assert state.guard == 0x123456789abcdef0
	mut pointer := first
	// Explicit T selects pointer-slot mutation; an inferred bare mut pointer
	// refers to its pointee under the ordinary V generic inference rules.
	assert cas[&Thread](mut pointer, first, second)
	assert uint(pointer) == uint(second)
	assert forwarded_cas[&Thread](mut pointer, second, first)
	assert uint(pointer) == uint(first)
	mut other := second
	mut slot := &pointer
	assert cas[&&Thread](mut &slot, &pointer, &other)
	assert uint(slot) == uint(&other)
	assert uint(identity(second)) == uint(second)
	assert uint(forwarded_identity[&Thread](mut pointer)) == uint(pointer)
	copied_thread := forwarded_identity(mut pointer)
	assert sizeof(copied_thread) == sizeof(Thread)
	assert copied_thread.value == 17
	assert copied_thread.guard == 0
	assert forwarded_identity[int](mut state.integer) == wide
	assert uint(forwarded_read[&Thread](mut pointer)) == uint(pointer)
	assert forwarded_read[int](mut state.integer) == wide
	assert read_pointer_value[&Thread](mut pointer) == 17
	assert first.value == 17
	assert second.value == 18
	mut counter := Counter(3)
	assert cas[Counter](mut &counter, Counter(3), Counter(5))
	assert counter == Counter(5)
	mut bits := u64(0)
	mut entry := optional_reference(&bits) or { panic("missing entry") }
	assert !bts(mut entry, u8(10))
	assert bits == u64(1) << 10
	assert bts(mut entry, u8(10))
	mut copied_entry := entry
	assert !bts(mut copied_entry, u8(55))
	assert bits == (u64(1) << 10) | (u64(1) << 55)
	assert uint(entry) == uint(&bits)
	assert uint(copied_entry) == uint(&bits)
	assert !bts(mut &state.pending_signals, u8(55))
	assert state.pending_signals == u64(1) << 55
	assert bts(mut &state.pending_signals, u8(55))
	assert state.guard == 0x123456789abcdef0
	mut number_entry := &state.number
	assert !bts(mut number_entry, u8(20))
	assert state.number == 513 | (u32(1) << 20)
	assert selected_width(false) == 1
	assert selected_width(u32(1)) == 4
	assert selected_width(wide) == 8
	assert selected_width(counter) == 4
	assert selected_width(&counter) == sizeof(voidptr)
	assert selected_width(second) == sizeof(voidptr)
	assert pointer_depth(second) == 1
	assert pointer_depth(&second) == 2
	mut values := []string{}
	assert append_and_read(mut values) == 3
	assert values.len == 3
	assert values[2] == "item"
	mut mapped := map[string]string{}
	fill_values(mut mapped, 3)
	assert mapped["item"] == "filled"
	println("atomic generics work")
}
') or { panic(err) }
	vroot := os.real_path(os.join_path(@DIR, '../../../..'))
	for arch in ['amd64', 'arm64'] {
		c_path := os.join_path(root, 'atomic_${arch}.c')
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache',
			'-target-libc-headers', '-os', 'vinix', '-arch', arch, '-gc', 'none', '-manualfree',
			'-nofloat', '-d', 'no_backtrace', '-exclude', '@vlib/builtin/backtraces_nix.c.v', '-o',
			c_path, root], vroot, {
			'VEXE':    @VEXE
			'VFLAGS':  ''
			'VOSARGS': ''
		})
		assert build.exit_code == 0, '${arch}: ${build.output}'
		mut flags := ['-w', '-O2', '-fno-strict-aliasing', '-D__vinix__']
		$if macos {
			flags << ['-target',
				if arch == 'amd64' { 'x86_64-apple-darwin' } else { 'arm64-apple-darwin' }]
		}
		mut can_run := false
		$if amd64 {
			can_run = arch == 'amd64'
		}
		$if arm64 {
			can_run = arch == 'arm64'
		}
		$if macos && arm64 {
			if arch == 'amd64' {
				can_run = cmdexec.run('arch', ['-x86_64', '/usr/bin/true']).exit_code == 0
			}
		}
		if !can_run {
			$if !macos {
				continue
			}
			object := os.join_path(root, '${arch}.o')
			flags << ['-c', c_path, '-o', object]
			compiled := cmdexec.run('clang', flags)
			assert compiled.exit_code == 0, '${arch}: ${compiled.output}'
			continue
		}
		program := os.join_path(root, 'atomic_${arch}')
		flags << [c_path, '-o', program]
		compiled := cmdexec.run('clang', flags)
		assert compiled.exit_code == 0, '${arch}: ${compiled.output}'
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, '${arch}: ${run.output}'
		assert run.output.trim_space() == 'atomic generics work', run.output
	}
}

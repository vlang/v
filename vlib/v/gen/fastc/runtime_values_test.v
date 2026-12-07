import os
import time
import v.cmdexec

const fastc_runtime_values_root = os.join_path(os.vtmp_dir(),
	'fastc_runtime_values_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fastc_runtime_values_root) or {}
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

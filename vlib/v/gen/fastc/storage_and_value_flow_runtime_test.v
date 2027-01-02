import os
import time
import v.cmdexec

const fastc_storage_flow_root = os.join_path(os.vtmp_dir(),
	'fastc_storage_flow_${os.getpid()}_${time.now().unix_nano()}')

const fastc_storage_flow_marker = '__fastc_storage_flow_case__'
const fastc_storage_flow_pointer_members = ['pointer_param', 'pointer_local', 'value_local',
	'unsafe_deref', 'receiver_shapes']

fn testsuite_end() {
	os.rmdir_all(fastc_storage_flow_root) or {}
	os.rmdir_all(fastc_value_flow_root) or {}
}

fn fastc_storage_flow_program() !string {
	root := fastc_storage_flow_root
	suffix := $if windows { '.exe' } $else { '' }
	program := os.join_path(root, 'program${suffix}')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(root)!
	mut local_cases := $if macos || linux {
		{
			'aggregate_temporary':          fastc_storage_flow_aggregate_temporary
			'lock_field_initializer':       fastc_storage_flow_lock_field_initializer
			'memory_identifier':            fastc_storage_flow_memory_identifier
			'method_result_chain':          fastc_storage_flow_method_result_chain
			'missing_map_array':            fastc_storage_flow_missing_map_array
			'nested_or_fallback':           fastc_storage_flow_nested_or_fallback
			'integer_capture_and_offsetof': fastc_storage_flow_integer_capture_and_offsetof
			'option_control_flow':          fastc_storage_flow_option_control_flow
			'append_precedence':            fastc_storage_flow_append_precedence
			'c_native_array':               fastc_storage_flow_c_native_array
			'voidptr_reset':                fastc_voidptr_reset_source
		}
	} $else {
		map[string]string{}
	}
	local_cases['integer_field_offsets'] = fastc_integer_field_offsets_source
	$if linux && glibc {
		local_cases['glibc_gettid'] = fastc_glibc_gettid_source
	}
	mut cases := local_cases.clone()
	$if macos || linux {
		// Keep probes for global storage and the thread runtime in their own processes.
		cases['fixed_array_argument'] = fastc_storage_flow_fixed_array_argument
		cases['dormant_thread_handles'] = fastc_dormant_thread_handles_source
	}
	mut dispatch := 'module main
fn C.getenv(&char) &char
fn main() {
	selected := unsafe { C.getenv(c"FASTC_STORAGE_FLOW_CASE") }
	if selected == unsafe { nil } { panic("missing FastC storage flow case") }
	match unsafe { cstring_to_vstring(selected) } {
'
	for name, source in cases {
		filename := if name == 'c_native_array' { 'c_native_array.c.v' } else { '${name}.v' }
		os.write_file(os.join_path(root, filename), source)!
		dispatch += '\t\t"${name}" { check_${name}() }\n'
	}
	$if macos || linux {
		os.write_file(os.join_path(root, 'pointer_member.v'), fastc_pointer_member_source)!
		for name in fastc_storage_flow_pointer_members {
			dispatch += '\t\t"${name}" { check_${name}() }\n'
		}
		for batch, names in {
			'local_cases':     local_cases.keys()
			'pointer_members': fastc_storage_flow_pointer_members
		} {
			dispatch += '\t\t"${batch}" {\n'
			for name in names {
				dispatch += '\t\t\tprintln("${fastc_storage_flow_marker}${name}")\n\t\t\tcheck_${name}()\n'
			}
			dispatch += '\t\t\tprintln("${fastc_storage_flow_marker}end")\n\t\t}\n'
		}
	}
	dispatch += '\t\telse { panic("unknown FastC storage flow case") }\n\t}\n}\n'
	os.write_file(os.join_path(root, 'main.v'), dispatch)!
	// The nested FastC build needs its own flags when the wrapper is instrumented.
	build := cmdexec.run_in_merged_with_env(@VEXE,
		['-b', 'fastc', '-nocache', '-gc', 'none', '-o', program, root], @VEXEROOT, {
			'VEXE':    @VEXE
			'VFLAGS':  ''
			'VOSARGS': ''
		})
	assert build.exit_code == 0, build.output
	return program
}

fn run_fastc_storage_flow_case(name string) !os.Result {
	program := fastc_storage_flow_program()!
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_STORAGE_FLOW_CASE': name
	})
	assert run.exit_code == 0, '${name}: ${run.output}'
	return run
}

fn fastc_storage_flow_case_output(name string) !string {
	if os.getenv('VTEST_ONLY_FN') != '' {
		run := run_fastc_storage_flow_case(name)!
		return run.output
	}
	batch := if name in fastc_storage_flow_pointer_members {
		'pointer_members'
	} else {
		'local_cases'
	}
	output_path := os.join_path(fastc_storage_flow_root, '${batch}.out')
	output := if os.is_file(output_path) {
		os.read_file(output_path)!
	} else {
		run := run_fastc_storage_flow_case(batch)!
		assert run.output.starts_with(fastc_storage_flow_marker), run.output
		assert run.output.ends_with('${fastc_storage_flow_marker}end\n'), run.output
		os.write_file(output_path, run.output)!
		run.output
	}
	marker := '${fastc_storage_flow_marker}${name}\n'
	begin := output.index(marker) or { return error('missing output for ${name}: ${output}') }
	start := begin + marker.len
	end := output.index_after(fastc_storage_flow_marker, start) or {
		return error('missing end of output for ${name}: ${output}')
	}
	return output[start..end]
}

const fastc_storage_flow_aggregate_temporary = 'module main

struct Snapshot {
mut:
	amount int
}

struct Holder {
mut:
	value Snapshot
}

type HolderRef = &Holder

fn holder(value &Holder) &Holder {
	return value
}

fn alias_holder(value &Holder) HolderRef {
	return HolderRef(value)
}

fn snapshot() Snapshot {
	return Snapshot{amount: 42}
}

fn read(value &Snapshot) int {
	return value.amount
}

fn (value &Snapshot) get() int {
	return value.amount
}

fn (mut value Snapshot) bump() {
	value.amount++
}

fn pair(value int) !(int, int) {
	return value, value + 1
}

fn aggregate_numbers() []int {
	return [3, 5, 8]
}

fn index() int {
	return 0
}

fn check_aggregate_temporary() {
	first, second := pair(41) or { panic(err) }
	assert first == 41
	assert second == 42
	assert read(snapshot()) == 42
	assert snapshot().get() == 42
	mut local := Snapshot{amount: 4}
	(local).bump()
	assert local.amount == 5
	mut grouped := Holder{value: Snapshot{amount: 30}}
	(grouped.value).bump()
	assert grouped.value.amount == 31
	mut items := [Snapshot{amount: 10}]
	items[index()].bump()
	assert items[0].amount == 11
	mut original := Holder{value: Snapshot{amount: 20}}
	holder(&original).value.bump()
	assert original.value.amount == 21
	alias_holder(&original).value.bump()
	assert original.value.amount == 22
	values := aggregate_numbers()[1..].clone()
	assert values == [5, 8]
	mut tables := map[string][]int{}
	tables["answer"] = [13, 21]
	copied := tables["answer"].clone()
	assert copied == [13, 21]
	println("temporaries work")
}
'

fn test_fastc_aggregate_temporaries_have_addressable_storage() {
	$if macos || linux {
		output := fastc_storage_flow_case_output('aggregate_temporary')!
		assert output.trim_space() == 'temporaries work', output
	}
}

const fastc_storage_flow_fixed_array_argument = r'module main
const names = ["alpha", "beta"]!
__global numbers [3]u16
struct Record { names [2]string }
struct Receiver {}
fn first(values []string) string { return values[0] }
fn sum(values []u16) u16 {
	mut total := u16(0)
	for value in values { total += value }
	return total
}
fn (receiver Receiver) first(values []string) string { return first(values) }
fn from_reference(mut values [2]string) string { return first(values) }
fn make_names() [2]string { return ["gamma", "delta"]! }
fn check_fixed_array_argument() {
	assert first(names) == "alpha"
	assert Receiver{}.first(names) == "alpha"
	assert first(make_names()) == "gamma"
	mut local := ["local", "array"]!
	assert from_reference(mut local) == "local"
	mut record := Record{}
	record.names[0] = "field"
	record.names[1] = "array"
	assert first(record.names) == "field"
	assert Receiver{}.first(record.names) == "field"
	mut field_copy := record.names
	field_copy[0] = "copy"
	assert field_copy[0] == "copy"
	assert record.names[0] == "field"
	numbers[0] = 100
	numbers[1] = 200
	numbers[2] = 300
	assert sum(numbers) == 600
	assert sum((numbers)) == 600
	mut number_copy := (numbers)
	number_copy[1] = 9
	assert number_copy[1] == 9
	assert numbers[1] == 200
	println("fixed arguments work")
}
'

fn test_fastc_fixed_arrays_convert_to_dynamic_call_parameters() {
	$if macos || linux {
		run := run_fastc_storage_flow_case('fixed_array_argument')!
		assert run.output.trim_space() == 'fixed arguments work', run.output
	}
}

const fastc_storage_flow_lock_field_initializer = r'module main
import sync
type ValueId = u32
struct LockHolder {
mut:
	lock &sync.RwMutex = unsafe { nil }
	values map[string]int
	ids map[u64]ValueId
}
fn new_holder() &LockHolder {
	return &LockHolder{
		lock: sync.new_rwmutex()
		values: {"answer": 42}
		ids: map[u64]ValueId{}
	}
}
fn check(mut holder LockHolder) {
	assert !isnil(holder.lock)
	holder.lock.lock()
	assert holder.values["answer"] == 42
	holder.ids[7] = ValueId(23)
	assert holder.ids[7] == ValueId(23)
	holder.lock.unlock()
}
fn has_values(holder &LockHolder) bool {
	return !isnil(holder.lock) && holder.values["answer"] == 42
}
fn check_lock_field_initializer() {
	mut holder := new_holder()
	check(mut holder)
	assert has_values(&LockHolder{
		lock: sync.new_rwmutex()
		values: {"answer": 42}
		ids: map[u64]ValueId{}
	})
	println("lock fields work")
}
'

fn test_fastc_lock_named_fields_preserve_explicit_initializers() {
	$if macos || linux {
		output := fastc_storage_flow_case_output('lock_field_initializer')!
		assert output.trim_space() == 'lock fields work', output
	}
}

const fastc_storage_flow_memory_identifier = r'module main
struct MemoryRecord {
	name string
	values []int
}
fn check_memory_identifier() {
	memset := 3
	memcpy := 4
	memmove := 5
	mut record := MemoryRecord{}
	record.name = "memory helpers"
	record.values = [memset, memcpy, memmove]
	copy := record
	assert copy.name == "memory helpers"
	assert copy.values == [3, 4, 5]
	assert memset + memcpy + memmove == 12
	println("memory identifiers work")
}
'

fn test_fastc_locals_do_not_shadow_tinycc_memory_helpers() {
	$if macos || linux {
		output := fastc_storage_flow_case_output('memory_identifier')!
		assert output.trim_space() == 'memory identifiers work', output
	}
}

const fastc_storage_flow_method_result_chain = r'module main
import v.token
struct MethodHolder { value string }
enum MethodKind { identifier keyword }
type Alias = MethodKind
fn (kind MethodKind) is_keyword() bool { return kind == .keyword }
fn MethodKind.lookup(value string) MethodKind { return if value == "for" { .keyword } else { .identifier } }
fn lookup(value string) MethodKind { return MethodKind.lookup(value) }
fn alias_lookup(value string) Alias { return Alias(MethodKind.lookup(value)) }
fn (holder MethodHolder) node_source(index int) string { return holder.value }
fn source(value string) string { return value }
fn check_method_chain(holder MethodHolder) bool {
	return !holder.value.starts_with("@") || token.Token.from_string_tinyv(holder.value[1..]).is_keyword()
}
fn check_method_result_chain() {
	assert check_method_chain(MethodHolder{})
	assert check_method_chain(MethodHolder{value: "plain"})
	assert check_method_chain(MethodHolder{value: "@for"})
	assert !check_method_chain(MethodHolder{value: "@custom"})
	assert lookup("for").is_keyword()
	assert !lookup("custom").is_keyword()
	assert alias_lookup("for").is_keyword()
	assert MethodKind.lookup("for").is_keyword()
	keyword_holder := MethodHolder{value: "@for"}
	flag := keyword_holder.value.len > 1 && token.Token.from_string_tinyv("for").is_keyword()
	assert flag
	assert keyword_holder.value.starts_with("@") && !token.Token.from_string_tinyv("custom").is_keyword()
	assert false && token.Token.from_string_tinyv("for").is_keyword() || true
	assert true || token.Token.from_string_tinyv("custom").is_keyword() && false
	spaced_holder := MethodHolder{value: "  for  "}
	op := spaced_holder.node_source(0).trim_space()[..1]
	assert op == "f"
	assert spaced_holder.node_source(0).trim_space()[1..] == "or"
	assert source("  for  ").trim_space()[0] == u8(102)
	println("method chains work")
}
'

fn test_fastc_negated_receivers_and_enum_result_methods_short_circuit() {
	$if macos || linux {
		output := fastc_storage_flow_case_output('method_result_chain')!
		assert output.trim_space() == 'method chains work', output
	}
}

const fastc_storage_flow_missing_map_array = r'module main

type Names = []string

fn add(mut sources map[string][]string, key string, value string) {
	mut values := sources[key]
	if value !in values {
		values << value
		sources[key] = values
	}
}

fn check_missing_map_array() {
	mut sources := map[string][]string{}
	add(mut sources, "pointer", "first")
	add(mut sources, "pointer", "second")
	add(mut sources, "pointer", "first")
	assert sources["pointer"] == ["first", "second"]
	mut seen := map[string]bool{}
	for name in sources["pointer"] {
		seen[name] = true
	}
	assert "first" in seen
	assert "second" in seen
	mut named := map[string]Names{}
	mut names := named["missing"]
	names << "alias"
	named["missing"] = names
	assert named["missing"][0] == "alias"
	mut counts := map[string][]int{}
	mut count_values := counts["missing"]
	count_values << 17
	count_values << 23
	counts["missing"] = count_values
	assert counts["missing"] == [17, 23]
	println("missing map arrays work")
}
'

fn test_fastc_missing_map_array_values_keep_element_storage_when_appended_locally() {
	$if macos || linux {
		output := fastc_storage_flow_case_output('missing_map_array')!
		assert output.trim_space() == 'missing map arrays work', output
	}
}

const fastc_storage_flow_nested_or_fallback = 'module main

struct Item {
	amount int
}

type Value = Item | int

struct Calls {
mut:
	count int
}

fn resolve_type(mut calls Calls) Value {
	calls.count++
	return Value(3)
}

fn touch(mut calls Calls) int {
	calls.count++
	return calls.count
}

fn local_fallback(payload Value) Value {
	return payload
}

fn option_value(present bool, payload Value) ?Value {
	if present {
		return payload
	}
	return none
}

fn result_value(present bool, payload Value) !Value {
	if present {
		return payload
	}
	return error("missing value")
}

fn choose_option(mut calls Calls, outer bool, inner bool) Value {
	return option_value(outer, Value(Item{amount: 10})) or {
		actual := resolve_type(mut calls)
		option_value(inner, Value(Item{amount: 20})) or { actual }
	}
}

fn choose_result(mut calls Calls, outer bool, inner bool) Value {
	return result_value(outer, Value(Item{amount: 10})) or {
		actual := resolve_type(mut calls)
		result_value(inner, Value(Item{amount: 20})) or { actual }
	}
}

fn choose_call(mut calls Calls, present bool) Value {
	return result_value(present, Value(Item{amount: 10})) or {
		actual := resolve_type(mut calls)
		touch(mut calls)
		local_fallback(actual)
	}
}

fn touch_value(mut calls Calls, payload Value, index int) int {
	calls.count += score(payload) + index
	return calls.count
}

fn choose_scoped_calls(mut calls Calls, present bool) Value {
	return result_value(present, Value(Item{amount: 10})) or {
		actual := resolve_type(mut calls)
		if true {
			field := actual
			touch_value(mut calls, field, 4)
		}
		for i in 0 .. 2 {
			for j in 0 .. 2 {
				field := actual
				touch_value(mut calls, field, i + j)
			}
		}
		local_fallback(actual)
	}
}

fn score(value Value) int {
	return match value {
		Item { value.amount }
		int { value }
	}
}

fn check_nested_or_fallback() {
	mut option_calls := Calls{}
	assert score(choose_option(mut option_calls, true, false)) == 10
	assert option_calls.count == 0
	assert score(choose_option(mut option_calls, false, true)) == 20
	assert option_calls.count == 1
	assert score(choose_option(mut option_calls, false, false)) == 3
	assert option_calls.count == 2
	mut result_calls := Calls{}
	assert score(choose_result(mut result_calls, true, false)) == 10
	assert result_calls.count == 0
	assert score(choose_result(mut result_calls, false, true)) == 20
	assert result_calls.count == 1
	assert score(choose_result(mut result_calls, false, false)) == 3
	assert result_calls.count == 2
	mut call_calls := Calls{}
	assert score(choose_call(mut call_calls, true)) == 10
	assert call_calls.count == 0
	assert score(choose_call(mut call_calls, false)) == 3
	assert call_calls.count == 2
	mut scope_calls := Calls{}
	assert score(choose_scoped_calls(mut scope_calls, true)) == 10
	assert scope_calls.count == 0
	assert score(choose_scoped_calls(mut scope_calls, false)) == 3
	assert scope_calls.count == 24
	println("nested fallback works")
}
'

fn test_fastc_nested_or_preserves_outer_fallback_value() {
	$if macos || linux {
		output := fastc_storage_flow_case_output('nested_or_fallback')!
		assert output.trim_space() == 'nested fallback works', output
	}
}

const fastc_storage_flow_integer_capture_and_offsetof = r'module main

fn increment(value uint) uint {
	return value + 1
}

fn check_integer_capture_and_offsetof() {
	value := uint(7)
	scalar := fn [value] () uint { return value }
	assert scalar() == uint(7)

	values := [uint(9), 10]
	array_capture := fn [values] () uint { return values[0] + values[1] }
	assert array_capture() == uint(19)

	entries := {"value": uint(11)}
	map_capture := fn [entries] () uint { return entries["value"] }
	assert map_capture() == uint(11)

	mut pointed := uint(13)
	pointer := &pointed
	pointer_capture := fn [pointer] () uint { return *pointer }
	assert pointer_capture() == uint(13)
	pointed = uint(14)
	assert pointer_capture() == uint(14)

	callback := increment
	callback_capture := fn [callback] (argument uint) uint { return callback(argument) }
	assert callback_capture(uint(15)) == uint(16)
}
'

fn test_fastc_integer_closure_capture_source_types() {
	$if macos || linux {
		fastc_storage_flow_case_output('integer_capture_and_offsetof')!
	}
}

const fastc_storage_flow_option_control_flow = 'module main

struct Counter {}

fn (counter Counter) maximum() ?(u64, string) {
	return u64(max_i32), max_i32.str()
}

fn maybe(value bool) ?bool {
	if !value {
		return none
	}
	return value
}

fn check_option_control_flow() {
	assert (maybe(true) != none) != (maybe(false) != none)
	target := maybe(true)
	if target != none {
		copied := target
		assert copied
	} else {
		assert false
	}
	maximum, text := Counter{}.maximum() or { panic("missing maximum") }
	assert maximum == u64(2147483647)
	assert text == "2147483647"
	println("option flow works")
}
'

fn test_fastc_nested_option_comparisons_and_narrowed_values() {
	$if macos || linux {
		output := fastc_storage_flow_case_output('option_control_flow')!
		assert output.trim_space() == 'option flow works', output
	}
}

const fastc_storage_flow_append_precedence = 'module main

struct Buffer {
mut:
	lines []string
	definitions map[string][]string
}

struct Reader {
mut:
	buffer Buffer
	parsed string
}

fn load_source(value string) !string {
	if value == "" {
		return error("missing source")
	}
	return value
}

fn (mut reader Reader) parse_source(value string) {
	reader.parsed = value + "!"
}

fn (mut reader Reader) append_source(value string) {
	reader.buffer.lines << load_source(value) or {
		reader.parsed = "missing"
		return
	}
	reader.parse_source(reader.buffer.lines.last())
}

fn check_append_precedence() {
	mut reader := Reader{}
	lines := ["first", "second"]
	reader.buffer.definitions["owner"] << lines.join("\\n") + "\\n"
	reader.buffer.definitions["owner"] << "third" + "\\n"
	assert reader.buffer.definitions["owner"] == ["first\\nsecond\\n", "third\\n"]
	name := "module.method"
	dot := 6
	reader.buffer.definitions[name[..dot]] << name + "!"
	reader.buffer.definitions[name[dot + 1..]] << name
	assert reader.buffer.definitions["module"] == ["module.method!"]
	assert reader.buffer.definitions["method"] == ["module.method"]
	mut values := map[string][]int{}
	number := 4
	values["answer"] << number + 2 * 3
	values["answer"] << number * 2 + 1
	assert values["answer"] == [10, 9]
	large := int(1) << 40
	values["wide"] << large + number
	assert values["wide"] == [large + number]
	reader.append_source("source")
	assert reader.buffer.lines == ["source"]
	assert reader.parsed == "source!"
	reader.append_source("")
	assert reader.buffer.lines == ["source"]
	assert reader.parsed == "missing"
	println("append precedence works")
}
'

fn test_fastc_append_precedence_and_sliced_map_keys_runtime() {
	$if macos || linux {
		output := fastc_storage_flow_case_output('append_precedence')!
		assert output.trim_space() == 'append precedence works', output
	}
}

const fastc_storage_flow_c_native_array = r'module main
#include <sys/uio.h>
struct C.iovec {
mut:
	iov_base voidptr
	iov_len uint
}
fn check_c_native_array() {
	mut values := []C.iovec{cap: 2}
	values << C.iovec{iov_len: 11}
	values << C.iovec{iov_len: 22}
	assert values[0].iov_len == 11
	assert values[1].iov_len == 22
	fixed := [C.iovec{iov_len: 33}, C.iovec{iov_len: 44}]!
	assert fixed[0].iov_len == 33
	assert fixed[1].iov_len == 44
	println("native arrays work")
}
'

fn test_fastc_tagged_c_array_element_types_runtime() {
	$if macos || linux {
		output := fastc_storage_flow_case_output('c_native_array')!
		assert output.trim_space() == 'native arrays work', output
	}
}

const fastc_dormant_thread_handles_source = r'module main
struct DormantThreadItem { value int }
fn item(value int) DormantThreadItem { return DormantThreadItem{value: value} }
fn integer(value int) int { return value }
fn nothing() {}
fn check_dormant_thread_handles() {
	mut items := []thread DormantThreadItem{}
	mut integers := []thread int{}
	mut completed := []thread{}
	$if fastc_thread_never ? {
		items << spawn item(1)
		integers << spawn integer(2)
		completed << spawn nothing()
	}
	if items.len > 0 {
		assert items[0].wait().value == 1
	}
	values := integers.wait()
	completed.wait()
	println("waited ${items.len} ${values.len} ${completed.len}")
}
'

fn test_fastc_waits_on_thread_handles_whose_spawn_is_compiled_out() {
	$if macos || linux {
		// This project has no active spawn expressions, so waiting must provide its own support.
		run := run_fastc_storage_flow_case('dormant_thread_handles')!
		assert run.output.trim_space() == 'waited 0 0 0', run.output
	}
}

const fastc_integer_field_offsets_source = r'module main

struct Layout {
	prefix u8
	usize u64
	isize u32
}

struct Control {
	prefix u8
	unsigned_field u64
	signed_field u32
}

fn identity(value int) int { return value }
fn equal(left int, right int) bool { return left == right }

fn check_integer_field_offsets() {
	usize := 31
	isize := -17
	assert equal(identity(int(__offsetof(Layout, usize))), int(__offsetof(Control, unsigned_field)))
	assert equal(identity(int(__offsetof(Layout, isize))), int(__offsetof(Control, signed_field)))
	offsets := [int(__offsetof(Layout, usize)), int(__offsetof(Layout, isize))]
	assert offsets[0] == int(__offsetof(Control, unsigned_field))
	assert offsets[1] == int(__offsetof(Control, signed_field))
	assert equal(usize, 31)
	assert equal(isize, -17)
}
'

fn test_fastc_nested_offsetof_preserves_integer_field_names() {
	$if macos || linux {
		fastc_storage_flow_case_output('integer_field_offsets')!
	} $else {
		run_fastc_storage_flow_case('integer_field_offsets')!
	}
}

const fastc_voidptr_reset_source = $embed_file('testdata/voidptr_reset.vv').to_string().replace_once('fn main()', 'fn check_voidptr_reset()')

fn test_fastc_voidptr_fields_and_locals_can_be_reset_to_nil() {
	$if macos || linux {
		output := fastc_storage_flow_case_output('voidptr_reset')!
		assert output.trim_space() == 'voidptr resets work', output
	}
}

const fastc_pointer_member_source = 'module main

struct Foo {
	a int = 7
}

fn show(p &Foo) int {
	return p.a
}

fn check_pointer_param() {
	x := &Foo{}
	println(show(x))
}

fn check_pointer_local() {
	x := &Foo{}
	v := x.a
	println(v)
}

fn check_value_local() {
	mut z := Foo{}
	println(z.a)
}

fn check_unsafe_deref() {
	x := &Foo{}
	y := x
	v := unsafe { *y }.a
	println(v)
}

fn make_foo() &Foo {
	return &Foo{}
}

fn read_mut(mut p Foo) int {
	return p.a
}

fn check_receiver_shapes() {
	x := &Foo{}
	println(unsafe { x }.a)
	println(make_foo().a)
	mut z := Foo{}
	println(read_mut(mut z))
}

'

fn test_fastc_pointer_param_member_access_emits_arrow() {
	$if !macos && !linux {
		return
	}
	output := fastc_storage_flow_case_output('pointer_param')!
	assert output.trim_space() == '7'
}

fn test_fastc_pointer_local_member_access_emits_arrow() {
	$if !macos && !linux {
		return
	}
	output := fastc_storage_flow_case_output('pointer_local')!
	assert output.trim_space() == '7'
}

fn test_fastc_unsafe_deref_member_access_groups_the_deref() {
	$if !macos && !linux {
		return
	}
	output := fastc_storage_flow_case_output('unsafe_deref')!
	assert output.trim_space() == '7'
}

fn test_fastc_pointer_receiver_shapes_emit_arrow() {
	$if !macos && !linux {
		return
	}
	output := fastc_storage_flow_case_output('receiver_shapes')!
	assert output.split_into_lines() == ['7', '7', '7']
}

fn test_fastc_value_struct_member_access_keeps_dot() {
	$if !macos && !linux {
		return
	}
	output := fastc_storage_flow_case_output('value_local')!
	assert output.trim_space() == '7'
}

const fastc_glibc_gettid_source = 'module main
fn check_glibc_gettid() {
	assert v_gettid() == v_getpid()
	println("main thread id")
}
'

fn test_fastc_glibc_gettid_uses_the_system_call() {
	$if linux && glibc {
		output := fastc_storage_flow_case_output('glibc_gettid')!
		assert output.trim_space() == 'main thread id', output
		// glibc exports gettid only from 2.30 on, so the program must not import it.
		binary := os.read_file(fastc_storage_flow_program()!)!
		assert !binary.contains('\x00gettid\x00')
	}
}

const fastc_value_flow_root = os.join_path(os.vtmp_dir(),
	'fastc_value_flow_${os.getpid()}_${time.now().unix_nano()}')

const fastc_value_flow_marker = '__fastc_value_flow_case__'

fn fastc_value_flow_program() !string {
	root := fastc_value_flow_root
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(root)!
	cases := {
		'array_capture_clone_depth':       fastc_value_flow_array_capture_clone_depth
		'comptime_field_arguments':        fastc_value_flow_comptime_field_arguments
		'comptime_zero':                   fastc_value_flow_comptime_zero
		'fixed_array_capture':             fastc_value_flow_fixed_array_capture
		'generic_branching_argument':      fastc_value_flow_generic_branching_argument
		'generic_method_or_block':         fastc_value_flow_generic_method_or_block
		'keyword_enum':                    fastc_value_flow_keyword_enum
		'main_type_capture':               fastc_value_flow_main_type_capture
		'nested_callback_alias':           fastc_value_flow_nested_callback_alias
		'or_block_nested_final_statement': fastc_value_flow_or_block_nested_final_statement
		'parallel_fixed_array':            fastc_value_flow_parallel_fixed_array
		'parallel_fixed_array_containers': fastc_value_flow_parallel_fixed_array_containers
		'parallel_fixed_array_globals':    fastc_value_flow_parallel_fixed_array_globals
		'pointer_fixed_array_elements':    fastc_value_flow_pointer_fixed_array_elements
		'pointer_fixed_array_field':       fastc_value_flow_pointer_fixed_array_field
		'pointer_fixed_array_globals':     fastc_value_flow_pointer_fixed_array_globals
		'type_test_flow':                  fastc_value_flow_type_test_flow
	}
	mut dispatch := 'module main
fn C.getenv(&char) &char
fn main() {
	selected := unsafe { C.getenv(c"FASTC_VALUE_FLOW_CASE") }
	if selected == unsafe { nil } { panic("missing FastC value flow case") }
	match unsafe { cstring_to_vstring(selected) } {
'
	for name, source in cases {
		os.write_file(os.join_path(root, '${name}.v'), source)!
		dispatch += '\t\t"${name}" { check_${name}() }\n'
	}
	// Each probe uses its own local state. Delimit its stdout for the wrapper assertions.
	dispatch += '\t\t"local_cases" {\n'
	for name in cases.keys() {
		dispatch += '\t\t\tprintln("${fastc_value_flow_marker}${name}")\n\t\t\tcheck_${name}()\n'
	}
	dispatch += '\t\t\tprintln("${fastc_value_flow_marker}end")\n\t\t}\n'
	dispatch += '\t\telse { panic("unknown FastC value flow case") }\n\t}\n}\n'
	os.write_file(os.join_path(root, 'main.v'), dispatch)!
	// Use the original FastC configuration independently of the outer sanitizer.
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root],
		@VEXEROOT, {
			'VFLAGS':  ''
			'VOSARGS': ''
		})
	assert build.exit_code == 0, build.output
	return program
}

fn run_fastc_value_flow_program(name string) !string {
	program := fastc_value_flow_program()!
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_VALUE_FLOW_CASE': name
	})
	assert run.exit_code == 0, '${name}: ${run.output}'
	return run.output
}

fn run_fastc_value_flow_case(name string) !string {
	if os.getenv('VTEST_ONLY_FN') != '' {
		return run_fastc_value_flow_program(name)
	}
	output_path := os.join_path(fastc_value_flow_root, 'local_cases.out')
	output := if os.is_file(output_path) {
		os.read_file(output_path)!
	} else {
		combined := run_fastc_value_flow_program('local_cases')!
		assert combined.starts_with(fastc_value_flow_marker), combined
		assert combined.ends_with('${fastc_value_flow_marker}end\n'), combined
		os.write_file(output_path, combined)!
		combined
	}
	marker := '${fastc_value_flow_marker}${name}\n'
	begin := output.index(marker) or { return error('missing output for ${name}: ${output}') }
	start := begin + marker.len
	end := output.index_after(fastc_value_flow_marker, start) or {
		return error('missing end of output for ${name}: ${output}')
	}
	return output[start..end]
}

const fastc_value_flow_array_capture_clone_depth = r'module main
@[heap]
struct Target {
mut:
	active     bool
	generation u64
}
// Same layout size as a string: a pointer followed by two ints.
struct StringSized {
	target     &Target
	generation int
	marker     int
}
// Same layout size as an array: a pointer followed by five ints.
struct ArraySized {
	target &Target
	a      int
	b      int
	c      int
	d      int
	e      int
}
fn check_array_capture_clone_depth() {
    // Ensure these elements trigger both size-based paths in the old clone_to_depth(1).
    assert sizeof(StringSized) == sizeof(string)
    assert sizeof(ArraySized) == sizeof(array)
    mut target := &Target{active: true, generation: 48}
    // An old string-clone interpretation uses generation as a byte count: 8 is in bounds.
    items := [StringSized{target: target, generation: 8, marker: 99}]
    wide := [ArraySized{target: target}]
    check := fn [items, wide, target] () bool {
        return voidptr(items[0].target) == voidptr(target)
            && voidptr(wide[0].target) == voidptr(target)
            && items[0].target.active && items[0].generation == 8 && items[0].marker == 99
    }
    assert voidptr(items[0].target) == voidptr(target)
    assert voidptr(wide[0].target) == voidptr(target)
    target.active = false
    stop := fn [items] () {
        mut t := items[0].target
        t.active = true
    }
    stop()
    assert target.active
    assert check()
    mut matrix := [[1, 2], [3, 4]]
    nested := fn [matrix] () int { return matrix[1][0] }
    matrix[1][0] = 30
    assert nested() == 3
    names := ["a", "b"]
    joined := fn [names] () string { return names.join(",") }
    assert joined() == "a,b"
}
'

// A captured `[]T` is cloned one level deep only when its elements are arrays.
// Elements that merely have the size of a string or an array keep their
// pointer fields; they must not be reinterpreted and deep-copied.
fn test_closure_array_captures_clone_only_nested_arrays() {
	$if macos || linux {
		run_fastc_value_flow_case('array_capture_clone_depth')!
	}
}

const fastc_value_flow_comptime_field_arguments = r'module main

struct Entry {
	name string
	hidden string @[skip]
}

struct State {
	numbers shared map[string]int
	plain int
}

fn count(name string, attrs []string) int {
	assert name != ""
	return attrs.len
}

fn followed(attrs []string, suffix string) int {
	assert suffix == "ok"
	return attrs.len
}

fn inspect[T](value T) int {
	mut total := 0
	$for field in T.fields {
		total += count(field.name, field.attrs)
		total += followed(field.attrs, "ok")
	}
	return total
}

fn count_shared[T]() int {
	mut count := 0
	$for field in T.fields {
		$if field.is_shared { count++ }
	}
	return count
}

fn check_comptime_field_arguments() {
	assert inspect(Entry{}) == 2
	assert count_shared[Entry]() == 0
	assert count_shared[State]() == 1
}
'

fn test_fastc_comptime_field_metadata_preserves_argument_delimiters() {
	$if macos || linux {
		run_fastc_value_flow_case('comptime_field_arguments')!
	}
}

const fastc_value_flow_comptime_zero = r'module main

type Count = i64
enum ZeroState {
	ready = 7
	done
}
struct Row { count int = 3 }

fn zero[T]() T { return $zero(T) }
fn take(value i64) i64 { return value + 1 }

fn check_comptime_zero() {
	assert zero[int]() == 0
	assert zero[string]() == ""
	assert !zero[bool]()
	assert zero[Count]() == Count(0)
	assert zero[ZeroState]() == ZeroState.ready
	assert zero[Row]().count == 3
	assert isnil(zero[&Row]())
	mut values := zero[[]int]()
	values << 42
	assert values[0] == 42
	mut entries := zero[map[string]int]()
	entries["answer"] = 42
	assert entries["answer"] == 42
	assert take($zero(i64)) == 1
	assert $zero(i64) + 2 == 2
}
'

fn test_fastc_comptime_zero_preserves_types_and_usable_defaults() {
	$if macos || linux {
		run_fastc_value_flow_case('comptime_zero')!
	}
}

const fastc_value_flow_fixed_array_capture = r'module main
fn snapshot(value [4]f32) fn () f32 {
    return fn [value] () f32 { return value[0] + value[3] }
}
fn check_fixed_array_capture() {
    mut values := [f32(1), 2, 3, 4]!
    saved := snapshot(values)
    values[0] = 100
    assert saved() == 5
    increment := fn [mut values] () f32 { values[1] += 1; return values[1] }
    assert increment() == 3
    assert increment() == 4
    assert values[1] == 2
    matrix := [[1, 2]!, [3, 4]!]!
    nested := fn [matrix] () int {
        inner := fn [matrix] () int { return matrix[1][0] }
        return inner()
    }
    assert nested() == 3
}
'

fn test_fixed_array_closure_captures_keep_value_and_reference_semantics() {
	$if macos || linux {
		run_fastc_value_flow_case('fixed_array_capture')!
	}
}

const fastc_value_flow_generic_branching_argument = r'module main
import x.json2
fn describe[T](value T) string { return typeof(value).name + "=" + json2.encode(value) }
fn optional_text() ?string { return "a" }
fn missing() ?string { return none }
fn ready() !bool { return true }
fn title() string { return "doc" }
fn property(key string) !string {
    return json2.encode(match key {
        "title" { title() }
        "empty" { missing() or { "" } }
        else { return error("invalid property") }
    })
}
fn attribute(key string) !string {
    return json2.encode(optional_text() or { return error(key) })
}
fn record(key string) string {
    return json2.encode(match key {
        "mode" { json2.Any("open") }
        else { json2.Any(true) }
    })
}
fn check_generic_branching_argument() {
    flag := true
    assert describe(optional_text() or { "z" }) == "string=\"a\""
    assert describe(ready() or { false }) == "bool=true"
    assert describe(if flag { 1 } else { 2 }) == "int=1"
    assert property("title")! == "\"doc\""
    assert property("empty")! == "\"\""
    if _ := property("other") { assert false }
    assert attribute("k")! == "\"a\""
    assert record("mode") == "\"open\""
    assert record("other") == "true"
}
'

// A generic argument written as an `or`, `match` or `if` expression must select a
// concrete instance; the erased placeholder exits when it is called.
fn test_branching_generic_arguments_select_concrete_instances() {
	$if macos || linux {
		run_fastc_value_flow_case('generic_branching_argument')!
	}
}

const fastc_value_flow_generic_method_or_block = r'module main

struct Decoder {
mut:
	depth int
}

fn (mut d Decoder) check[T](mut val T, n int) ! {
	if n > 2 {
		return error("too deep: ${n}")
	}
}

fn (mut d Decoder) read[T](mut val T, n int) !int {
	d.check(mut val, n)!
	return n * 2
}

fn (mut d Decoder) nested[T](mut val T, n int) ! {
	d.depth++
	d.check(mut val, n) or {
		d.depth--
		return err
	}
	d.check[T](mut val, n) or {
		d.depth--
		return error("explicit: ${err}")
	}
	d.depth--
}

fn check_generic_method_or_block() {
	mut d := Decoder{}
	mut val := "x"
	d.nested(mut val, 1) or { panic(err) }
	d.nested(mut val, 5) or { println("${err.msg()} ${d.depth}") }
	d.check(mut val, 7) or { println(err.msg()) }
	d.check[string](mut val, 8) or { println(err.msg()) }
	println(d.read(mut val, 2) or { -1 })
	println(d.read(mut val, 3) or { -1 })
	value := d.read(mut val, 4) or {
		println(err.msg())
		0
	}
	println(value)
}
'

// A generic method call is rendered as its specialization (`d.check_mono_string(...)`).
// Its `or` block must still see the result type, so `err` is bound and `return err`
// propagates the error, as json2's `decode_sumtype` does.
fn test_fastc_generic_method_or_block_binds_err() {
	$if macos || linux {
		output := run_fastc_value_flow_case('generic_method_or_block')!
		assert output.trim_space().split_into_lines() == ['too deep: 5 0', 'too deep: 7', 'too deep: 8',
			'4', '-1', 'too deep: 4', '0'], output
	}
}

const fastc_value_flow_keyword_enum = 'module main

enum KeywordKind {
	or
	if
	match
	fn
}

struct Token {
	kind KeywordKind
	value int
}

fn check_keyword_enum() {
	mut tokens := []Token{}
	tokens << Token{.or, 10}
	tokens << Token{.if, 20}
	tokens << Token{.match, 30}
	tokens << Token{.fn, 40}
	assert tokens[0].kind == .or
	assert tokens[1].kind == .if
	assert tokens[2].kind == .match
	assert tokens[3].kind == .fn
	println(tokens[0].value + tokens[1].value + tokens[2].value + tokens[3].value)
}
'

fn test_fastc_keyword_enum_members_in_positional_struct_literals() {
	$if macos || linux {
		output := run_fastc_value_flow_case('keyword_enum')!
		assert output.trim_space() == '100', output
	}
}

const fastc_value_flow_main_type_capture = r'module main

struct Counter {
mut:
	value int
}

fn make(counter &Counter) fn (int) int {
	return fn [counter] (increment int) int {
		mut target := counter
		target.value += increment
		return target.value
	}
}

fn nested[T](value T) T {
	first := fn [value] () T {
		second := fn [value] () T {
			third := fn [value] () T { return value }
			return third()
		}
		return second()
	}
	return first()
}

fn (mut counter Counter) callback() fn () int {
	return fn [mut counter] () int {
		increment := fn [mut counter] () { counter.value++ }
		increment()
		return counter.value
	}
}

fn check_main_type_capture() {
	assert nested[int](42) == 42
	assert nested[string]("nested") == "nested"
	mut counter := &Counter{value: 40}
	first := make(counter)
	assert first(2) == 42
	second := make(counter)
	assert second(3) == 45
	assert counter.value == 45
	bump := counter.callback()
	assert bump() == 46
	assert bump() == 47
	assert counter.value == 47
	value := Counter{value: 7}
	snapshot := fn [value] () int { return value.value }
	assert snapshot() == 7
}
'

fn test_fastc_closures_capture_main_module_structs_and_pointers() {
	$if macos || linux {
		run_fastc_value_flow_case('main_type_capture')!
	}
}

const fastc_value_flow_nested_callback_alias = r'module main

type Notify = fn (int, fn ())
type Apply = fn (fn (int) int, int) int
type Nested = fn (fn (fn (int) int, int) int) int

fn notify(value int, callback fn ()) {
	assert value == 42
	callback()
}

fn done() {
	println("callback invoked")
}

fn increment(value int) int {
	return value + 1
}

fn apply(callback fn (int) int, value int) int {
	return callback(value)
}

fn invoke_nested(callback fn (fn (int) int, int) int) int {
	return callback(increment, 41)
}

fn check_nested_callback_alias() {
	callback := Notify(notify)
	callback(42, done)
	transform := Apply(apply)
	assert transform(increment, 41) == 42
	nest := Nested(invoke_nested)
	assert nest(apply) == 42
}
'

fn test_fastc_function_alias_with_nested_callback_types() {
	$if macos || linux {
		output := run_fastc_value_flow_case('nested_callback_alias')!
		assert output.trim_space() == 'callback invoked', output
	}
}

const fastc_value_flow_or_block_nested_final_statement = 'module main
struct Res {
	data     []u8
	consumed int
}
fn maybe(x int) ?int {
	if x > 2 { return x * 10 }
	return none
}
fn fails(x int) !int {
	if x < 0 { return error("neg") }
	return error("always")
}
fn decode(data []u8) ![]u8 {
	if data.len > 3 { return error("trailing") }
	if data.len < 3 { return error("truncated") }
	return data.clone()
}
fn leading(data []u8) !Res {
	whole := decode(data) or {
		if !err.msg().contains("trailing") { return err }
		mut low := 1
		mut high := data.len - 1
		for low <= high {
			middle := low + (high - low) / 2
			if decoded := decode(data[..middle]) {
				return Res{decoded, middle}
			} else {
				if err.msg().contains("trailing") { high = middle - 1 } else { low = middle + 1 }
			}
		}
		return error("not found")
	}
	return Res{whole, data.len}
}
fn final_if_guard(x int) int {
	return fails(x) or {
		if v := maybe(x) { v } else { -1 }
	}
}
fn final_match(x int) int {
	return fails(x) or {
		match x {
			1 { 100 }
			else { 200 }
		}
	}
}
fn nested_for(x int) int {
	return fails(x) or {
		mut found := 0
		for i in 0 .. 5 {
			step := i + x
			if v := maybe(step) { found += v } else { found += step }
		}
		found
	}
}
fn nested_if(x int) int {
	return fails(x) or {
		mut total := 1
		if x > 0 {
			limit := x * 2
			if v := maybe(limit) { total = v } else { total = limit }
		}
		total
	}
}
fn nested_match(x int) int {
	return fails(x) or {
		mut acc := 0
		for i in 0 .. 3 {
			k := i + x
			match k {
				2 { acc += 50 }
				else { acc += k }
			}
		}
		acc
	}
}
fn check_or_block_nested_final_statement() {
	r := leading([u8(1), 2, 3, 4, 5, 6]) or { panic(err) }
	println("\${r.data} \${r.consumed}")
	for x in [1, 2, 3] {
		println("\${final_if_guard(x)} \${final_match(x)} \${nested_for(x)} \${nested_if(x)} \${nested_match(x)}")
	}
}
'

// Only an `or` block's own final `if`/`match` is its value. One that ends a block
// nested inside the `or` block (a `for` or `if` body) is an ordinary statement of
// that block; it was hoisted out of its scope (an undeclared C variable) or dropped.
fn test_fastc_or_block_nested_final_if_and_match_stay_statements() {
	$if macos || linux {
		output := run_fastc_value_flow_case('or_block_nested_final_statement')!
		assert output.trim_space() == '[1, 2, 3] 3\n-1 100 123 2 54\n-1 200 182 40 57\n30 200 250 60 12', output
	}
}

const fastc_value_flow_type_test_flow = 'module main

struct Leaf { mut: name string }
struct Link { base Kind }
type Kind = Leaf | Link

fn name(value Kind) string {
	if value !is Leaf {
		return "other"
	} else if value.name.len > 0 {
		return value.name
	}
	return "empty"
}

fn wrong(value Kind) bool {
	return value !is Leaf || value.name != "ready"
}

fn unwrap(mut item Kind) string {
	if item is Link {
		for item is Link {
			item = item.base
		}
		if item is Leaf && item.name == "ready" {
			return item.name
		}
	}
	return "missing"
}

fn leaf_name(mut value Kind) string {
	if value !is Leaf { return "other" }
	return value.name
}

fn change_after_guard(mut value Kind) {
	if value !is Leaf { return }
	value.name = "guard"
}

fn change_in_else(mut value Kind) {
	if value !is Leaf { return } else { value.name = "else" }
}

fn repeated_test(value Kind) string {
	if value is Leaf {
		if value !is Leaf { return "other" }
		return value.name
	}
	return "other"
}

struct NodeStore { nodes []bool }
struct Store { a &NodeStore }

fn min_count(store &Store, mut nodes []bool) int {
	return if nodes.len < store.a.nodes.len { nodes.len } else { store.a.nodes.len }
}

fn maybe_leaf() ?Leaf { return Leaf{name: "optional"} }

fn optional_name(enabled bool) string {
	value := if enabled { maybe_leaf() } else { none }
	if leaf := value { return leaf.name }
	return "missing"
}

fn check_type_test_flow() {
	leaf := Kind(Leaf{name: "ready"})
	assert name(leaf) == "ready"
	assert repeated_test(leaf) == "ready"
	assert !wrong(leaf)
	assert wrong(Kind(Link{base: leaf}))
	mut item := Kind(Link{base: Kind(Link{base: leaf})})
	assert unwrap(mut item) == "ready"
	assert name(item) == "ready"
	assert leaf_name(mut item) == "ready"
	mut guarded := Kind(Leaf{name: "old"})
	change_after_guard(mut guarded)
	assert name(guarded) == "guard"
	change_in_else(mut guarded)
	assert name(guarded) == "else"
	mut local_guard := Kind(Leaf{name: "old"})
	guard_alias := &local_guard
	if local_guard !is Leaf { return }
	local_guard.name = "local guard"
	assert name(*guard_alias) == "local guard"
	mut local_else := Kind(Leaf{name: "old"})
	else_alias := &local_else
	if local_else !is Leaf { return } else { local_else.name = "local else" }
	assert name(*else_alias) == "local else"
	mut local := Kind(Link{base: leaf})
	if local is Link {
		for local is Link { local = local.base }
		assert name(local) == "ready"
	}
	store := Store{a: &NodeStore{nodes: [true, true, true]}}
	mut flags := [true, true]
	assert min_count(&store, mut flags) == 2
	assert optional_name(true) == "optional"
	assert optional_name(false) == "missing"
	println("type flow works")
}
'

fn test_fastc_type_tests_narrow_else_or_and_mutated_loop_subjects() {
	$if macos || linux {
		output := run_fastc_value_flow_case('type_test_flow')!
		assert output.trim_space() == 'type flow works', output
	}
}

const fastc_value_flow_parallel_fixed_array = 'module main

struct BezierSpec {
mut:
	tag    int
	bezier [4]f64
}

fn check_parallel_fixed_array() {
	mut a := BezierSpec{
		tag:    1
		bezier: [1.0, 2.0, 3.0, 4.0]!
	}
	mut b := BezierSpec{
		tag:    2
		bezier: [5.0, 6.0, 7.0, 8.0]!
	}
	local := [0.25, 0.5, 0.75, 1.0]!
	a.tag, a.bezier = 10, local
	assert a.tag == 10
	assert a.bezier[0] == 0.25 && a.bezier[3] == 1.0
	a.bezier, b.bezier = b.bezier, a.bezier
	assert a.bezier[0] == 5.0 && a.bezier[3] == 8.0
	assert b.bezier[0] == 0.25 && b.bezier[3] == 1.0
	b.tag, b.bezier = 20, [4]f64{}
	assert b.tag == 20
	assert b.bezier[0] == 0.0 && b.bezier[3] == 0.0
	println("parallel fixed array ok")
}
'

fn test_fastc_parallel_assignment_fixed_array_struct_fields() {
	$if macos || linux {
		output := run_fastc_value_flow_case('parallel_fixed_array')!
		assert output.trim_space() == 'parallel fixed array ok', output
	}
}

// Dynamic arrays and maps of fixed arrays, pointers to fixed arrays, and aliases of them are
// ordinary C values, even in a struct field.
const fastc_value_flow_parallel_fixed_array_containers = 'module main

type ParallelMatrix = [4]int

type ParallelMatrixPointer = &[4]int

struct ParallelContainers {
mut:
	rows     [][4]int
	by_name  map[string][4]int
	pointers []&[4]int
	pointer  ParallelMatrixPointer = unsafe { nil }
	matrix   ParallelMatrix
	matrices [2]ParallelMatrix
}

fn check_parallel_fixed_array_containers() {
	first := [1, 2, 3, 4]!
	second := [5, 6, 7, 8]!
	mut a := ParallelContainers{
		rows:     [first]
		pointers: [&first, &second]
		pointer:  &first
		matrix:   ParallelMatrix(first)
	}
	mut b := ParallelContainers{
		rows:    [second, first]
		pointer: &second
		matrix:  ParallelMatrix(second)
	}
	b.by_name["x"] = first
	a.rows, b.rows = b.rows, a.rows
	assert a.rows.len == 2 && b.rows.len == 1
	assert a.rows[0][3] == 8 && b.rows[0][3] == 4
	a.rows[0], a.rows[1] = a.rows[1], a.rows[0]
	assert a.rows[0][3] == 4 && a.rows[1][3] == 8
	a.by_name, b.by_name = b.by_name, a.by_name
	assert a.by_name.len == 1 && b.by_name.len == 0
	assert a.by_name["x"][2] == 3
	a.pointers[0], a.pointers[1] = a.pointers[1], a.pointers[0]
	assert a.pointers[0] == &second && a.pointers[1] == &first
	a.pointer, b.pointer = b.pointer, a.pointer
	assert a.pointer == &second && b.pointer == &first
	a.matrix, b.matrix = b.matrix, a.matrix
	assert a.matrix[0] == 5 && b.matrix[0] == 1
	a.matrices[0], a.matrices[1] = a.matrix, b.matrix
	a.matrices[0], a.matrices[1] = a.matrices[1], a.matrices[0]
	assert a.matrices[0][0] == 1 && a.matrices[1][0] == 5
	println("parallel fixed array containers ok")
}
'

fn test_fastc_parallel_assignment_containers_and_pointers_of_fixed_arrays() {
	$if macos || linux {
		output := run_fastc_value_flow_case('parallel_fixed_array_containers')!
		assert output.trim_space() == 'parallel fixed array containers ok', output
	}
}

const fastc_value_flow_parallel_fixed_array_globals = '@[has_globals]
module main

type ParallelGlobalMatrix = [4]int

type ParallelGlobalPointer = &[4]int

struct ParallelGlobalHolder {
mut:
	values [4]int
}

__global parallel_global_a [4]int
__global parallel_global_b [4]int
__global parallel_global_rows [][4]int
__global parallel_global_pointer_a ParallelGlobalPointer
__global parallel_global_pointer_b ParallelGlobalPointer
__global parallel_global_matrix_a ParallelGlobalMatrix
__global parallel_global_matrix_b ParallelGlobalMatrix

fn check_parallel_fixed_array_globals() {
	parallel_global_a[0] = 1
	parallel_global_b[0] = 2
	parallel_global_a, parallel_global_b = parallel_global_b, parallel_global_a
	assert parallel_global_a[0] == 2 && parallel_global_b[0] == 1
	mut holder := ParallelGlobalHolder{
		values: [7, 8, 9, 10]!
	}
	holder.values, parallel_global_a = parallel_global_a, holder.values
	assert holder.values[0] == 2 && parallel_global_a[3] == 10
	parallel_global_a, holder.values = holder.values, parallel_global_a
	assert holder.values[3] == 10 && parallel_global_a[0] == 2
	mut local, field := parallel_global_a, holder.values
	assert local[0] == 2 && field[3] == 10
	local, parallel_global_a = parallel_global_a, [3, 3, 3, 3]!
	assert local[0] == 2 && parallel_global_a[0] == 3
	mut rows := [local]
	parallel_global_rows, rows = rows, parallel_global_rows
	assert parallel_global_rows.len == 1 && rows.len == 0
	parallel_global_pointer_a = &local
	parallel_global_pointer_a, parallel_global_pointer_b = parallel_global_pointer_b, parallel_global_pointer_a
	assert parallel_global_pointer_a == unsafe { nil } && parallel_global_pointer_b == &local
	parallel_global_matrix_a[0] = 4
	parallel_global_matrix_b[0] = 5
	parallel_global_matrix_a, parallel_global_matrix_b = parallel_global_matrix_b, parallel_global_matrix_a
	assert parallel_global_matrix_a[0] == 5 && parallel_global_matrix_b[0] == 4
	println("parallel fixed array globals ok")
}
'

fn test_fastc_parallel_assignment_fixed_array_globals() {
	$if macos || linux {
		output := run_fastc_value_flow_case('parallel_fixed_array_globals')!
		assert output.trim_space() == 'parallel fixed array globals ok', output
	}
}

// A pointer to a fixed array in a struct field is a plain pointer value, not raw C array storage.
const fastc_value_flow_pointer_fixed_array_field = r'module main

struct PointerHolder {
mut:
	p &[4]int = unsafe { nil }
}

fn check_pointer_fixed_array_field() {
	x := [9, 8, 7, 6]!
	y := [3, 2, 1, 0]!
	mut a := unsafe { PointerHolder{ p: &x } }
	mut b := unsafe { PointerHolder{ p: &y } }
	assert unsafe { (*a.p)[0] } == 9
	a.p, b.p = b.p, a.p
	assert unsafe { (*a.p)[0] } == 3
	assert unsafe { (*b.p)[0] } == 9
	assert unsafe { a.p[1] } == 2
	assert !isnil(a.p)
	a.p = unsafe { &x }
	assert unsafe { (*a.p)[3] } == 6
	b.p = unsafe { nil }
	assert isnil(b.p)
	println("pointer fixed array field ok")
}
'

fn test_fastc_pointer_fixed_array_struct_field_swap() {
	$if macos || linux {
		output := run_fastc_value_flow_case('pointer_fixed_array_field')!
		assert output.trim_space() == 'pointer fixed array field ok', output
	}
}

// The wrappers of these fixed arrays need the definitions of their elements, which follow
// the structs that hold the pointers.
const fastc_value_flow_pointer_fixed_array_elements = r'module main

struct PointerRow {
	n int
}

struct PointerElements {
mut:
	rows   &[2]PointerRow = unsafe { nil }
	names  &[2]string = unsafe { nil }
	matrix &[2][3]f32 = unsafe { nil }
}

struct PointerText {
	values &[3]int = unsafe { nil }
	names  &[2]string = unsafe { nil }
}

fn maybe_pointer(values &[3]int, present bool) ?&[3]int {
	if present {
		return unsafe { values }
	}
	return none
}

fn check_pointer_fixed_array_elements() {
	rows := [PointerRow{1}, PointerRow{2}]!
	other_rows := [PointerRow{3}, PointerRow{4}]!
	names := ["a", "b"]!
	matrix := [[f32(1), 2, 3]!, [f32(4), 5, 6]!]!
	mut a := unsafe { PointerElements{ rows: &rows, names: &names, matrix: &matrix } }
	mut b := unsafe { PointerElements{ rows: &other_rows } }
	assert isnil(b.names) && isnil(b.matrix)
	a.rows, b.rows = b.rows, a.rows
	assert unsafe { a.rows[1].n } == 4 && unsafe { (*b.rows)[1].n } == 2
	assert unsafe { a.names[1] } == "b" && unsafe { (*a.names)[0] } == "a"
	assert unsafe { a.matrix[1][2] } == 6 && unsafe { (*a.matrix)[0][1] } == 2
	values := [7, 8, 9]!
	text := unsafe { PointerText{ values: &values, names: &names } }
	println("${text}")
	println("${PointerText{}}")
	present := maybe_pointer(unsafe { &values }, true)
	assert present != none
	assert present == maybe_pointer(unsafe { &values }, true)
	assert maybe_pointer(unsafe { &values }, false) == none
}
'

fn test_fastc_pointer_fixed_array_elements() {
	$if macos || linux {
		output := run_fastc_value_flow_case('pointer_fixed_array_elements')!
		assert output.trim_space() == "PointerText{
    values: &[7, 8, 9]
    names: &['a', 'b']
}
PointerText{
    values: &nil
    names: &nil
}", output
	}
}

// A global pointer to a fixed array is a plain pointer value too.
const fastc_value_flow_pointer_fixed_array_globals = r'@[has_globals]
module main

__global pointer_global_a &[4]int
__global pointer_global_b &[4]int
__global pointer_global_storage = [1, 2, 3, 4]!
__global pointer_global_inferred = &pointer_global_storage

fn check_pointer_fixed_array_globals() {
	mut x := [9, 8, 7, 6]!
	mut y := [3, 2, 1, 0]!
	pointer_global_a = unsafe { &x }
	pointer_global_b = unsafe { &y }
	assert unsafe { pointer_global_a[1] } == 8
	unsafe {
		pointer_global_a[1] = 77
	}
	assert x[1] == 77
	pointer_global_a, pointer_global_b = pointer_global_b, pointer_global_a
	assert unsafe { pointer_global_a[1] } == 2 && unsafe { (*pointer_global_b)[1] } == 77
	assert "${unsafe { pointer_global_b[1] }}" == "77"
	pointer_global_a = unsafe { nil }
	assert isnil(pointer_global_a)
	// The initializer of a global pointer runs at startup.
	assert unsafe { (*pointer_global_inferred)[1] } == 2
	unsafe {
		pointer_global_inferred[1] = 22
	}
	assert pointer_global_storage[1] == 22
}
'

fn test_fastc_pointer_fixed_array_globals() {
	$if macos || linux {
		run_fastc_value_flow_case('pointer_fixed_array_globals')!
	}
}

// No fixed array below is also used by value, so only the pointers can request their wrappers.
const fastc_pointer_only_fixed_arrays_module = r'@[has_globals]
module store

pub struct Row {
pub:
	n int
}

pub __global shared_values &[12]int
pub __global shared_rows &[13]Row
'

const fastc_pointer_only_fixed_arrays = r'module main

import store

struct Scalars {
	values  &[4]int = unsafe { nil }
	deep    &&[5]int = unsafe { nil }
	matrix  &[6][7]f32 = unsafe { nil }
	n       int
}

struct Aggregates {
	rows  &[8]store.Row = unsafe { nil }
	names &[9]string = unsafe { nil }
}

struct Generic[T] {
	values &[10]T = unsafe { nil }
}

fn same(values &[11]i64) &[11]i64 {
	return unsafe { values }
}

const empty = Scalars{
	n: 3
}

fn main() {
	scalars := Scalars{}
	aggregates := Aggregates{}
	numbers := Generic[int]{}
	words := Generic[string]{}
	assert empty.n == 3 && isnil(empty.values)
	assert isnil(scalars.values) && isnil(scalars.deep) && isnil(scalars.matrix)
	assert isnil(aggregates.rows) && isnil(aggregates.names)
	assert isnil(numbers.values) && isnil(words.values)
	assert isnil(same(unsafe { nil }))
	values := []int{len: 12, init: index * 10}
	rows := []store.Row{len: 13, init: store.Row{index}}
	assert isnil(store.shared_values) && isnil(store.shared_rows)
	store.shared_values = unsafe { values.data }
	store.shared_rows = unsafe { rows.data }
	assert unsafe { store.shared_values[11] } == 110
	unsafe {
		store.shared_values[3] = 77
	}
	assert values[3] == 77
	assert unsafe { store.shared_rows[12].n } == 12
	println("pointer only fixed arrays ok")
}
'

fn test_fastc_pointers_to_fixed_arrays_that_are_not_used_by_value() {
	$if macos || linux {
		root := os.join_path(fastc_value_flow_root, 'pointer_only')
		os.mkdir_all(os.join_path(root, 'store'))!
		os.write_file(os.join_path(root, 'store', 'store.v'), fastc_pointer_only_fixed_arrays_module)!
		os.write_file(os.join_path(root, 'main.v'), fastc_pointer_only_fixed_arrays)!
		program := os.join_path(root, 'program')
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-o', program,
			root],
			@VEXEROOT, {
				'VFLAGS':  ''
				'VOSARGS': ''
			})
		assert build.exit_code == 0, build.output
		run := cmdexec.run_in_merged_with_env(program, [], '', map[string]string{})
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'pointer only fixed arrays ok', run.output
	}
}

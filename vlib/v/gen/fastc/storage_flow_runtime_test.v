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

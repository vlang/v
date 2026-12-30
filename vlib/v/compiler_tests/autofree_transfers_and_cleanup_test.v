import arrays.parallel
import os
import v.tempname

fn run_autofree_modes(root string, source string, modes [][]string, flags []string, args ...string) []os.Result {
	return parallel.amap(modes, fn [root, source, flags, args] (mode []string) os.Result {
		// Both compilers read the same fixture but must write separate executables.
		name := if '-no-parallel' in mode { 'serial' } else { 'parallel' }
		output := os.join_path(root, name + $if windows { '.exe' } $else { '' })
		// Cases sharing a fixture reuse the executable for this mode only.
		if args.len > 0 && os.is_file(output) {
			return os.exec([output, ...args])
		}
		return os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			...flags, ...mode, '-o', output, 'run', source, ...args])
	}, workers: 2)
}

const autofree_array_pop_source = 'import strings

struct Item {
	name string
}

fn pop_string() {
	mut values := []string{}
	values << 3.str()
	value := values.pop()
	assert value == "3"
	assert values.len == 0
}

fn pop_left_string() {
	mut values := ["first".clone(), "second".clone()]
	value := values.pop_left()
	assert value == "first"
	assert values.len == 1
	assert values[0] == "second"
}

fn pop_struct() {
	mut values := [Item{"payload".clone()}]
	value := values.pop()
	assert value.name == "payload"
}

fn pop_named_string() {
	source := "named".clone()
	{
		mut values := [source]
		value := values.pop()
		assert value == "named"
	}
	assert source == "named"
}

fn return_popped() string {
	mut values := ["returned".clone()]
	return values.pop()
}

fn call_return_popped() {
	value := return_popped()
	assert value == "returned"
}

fn consume(value string) int {
	return value.len
}

fn pop_temporary() {
	mut values := ["value".clone()]
	assert consume(values.pop()) == 5
	assert values.len == 0
}

fn pop_into_builder() {
	mut values := ["value".clone()]
	mut builder := strings.new_builder(16)
	builder.write_string(values.pop())
	assert builder.len == 5
	assert values.len == 0
	// The builder is no longer used and owns its backing storage.
	unsafe { builder.free() }
}

fn check_array_pop() {
	eprintln("BEGIN temporary")
	pop_temporary()
	eprintln("END temporary")
	eprintln("BEGIN builder")
	pop_into_builder()
	eprintln("END builder")
	eprintln("BEGIN pop")
	pop_string()
	eprintln("END pop")
	eprintln("BEGIN left")
	pop_left_string()
	eprintln("END left")
	eprintln("BEGIN struct")
	pop_struct()
	eprintln("END struct")
	eprintln("BEGIN named")
	pop_named_string()
	eprintln("END named")
	eprintln("BEGIN return")
	call_return_popped()
	eprintln("END return")
}
'

const autofree_transfer_root = os.join_path(os.vtmp_dir(), 'autofree_transfer_cases_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(autofree_transfer_root) or {}
}

fn run_autofree_transfer_case(name string, modes [][]string) ![]os.Result {
	source := os.join_path(autofree_transfer_root, 'main.v')
	if !os.is_file(source) {
		os.mkdir_all(autofree_transfer_root)!
		cases := autofree_array_pop_source + autofree_outer_scope_string_copy_source +
			autofree_owned_aggregate_source
		os.write_file(source, cases + '
fn main() {
	match arguments()[1] {
		"pop" { check_array_pop() }
		"copies" { check_outer_copies() }
		"aggregates" { check_owned_aggregates() }
		else { panic("unknown transfer case") }
	}
}
')!
	}
	return run_autofree_modes(autofree_transfer_root, source, modes, ['-b', 'c', '-d', 'trace_free'], name)
}

fn test_autofree_array_pop_transfers_the_removed_element() {
	modes := [[]string{}, ['-no-parallel']]
	for i, result in run_autofree_transfer_case('pop', modes)! {
		mode := modes[i]
		assert result.exit_code == 0, '${mode}: ${result.output}'
		for region, expected in {
			'temporary': 2
			'builder':   3
			'pop':       2
			'left':      3
			'struct':    2
			'named':     3
			'return':    2
		} {
			assert result.output.contains('BEGIN ${region}\n'), result.output
			assert result.output.contains('END ${region}\n'), result.output
			trace := result.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${result.output}'
		}
	}
}

const autofree_fixed_array_slice_source = '
import encoding.binary

fn full_slice() []u8 {
	mut b := [4]u8{}
	b[0] = 1
	return b[..]
}

fn offset_slice() []int {
	values := [10, 20, 30, 40]!
	return values[1..3]
}

fn gated_slice() []int {
	values := [10, 20, 30, 40]!
	return values#[-2..]
}

fn empty_slice() []int {
	values := [10, 20]!
	return values[1..1]
}

fn pointer_slice(values &[4]u8) []u8 {
	return values[1..3]
}

fn words_slice(text string) []string {
	values := [text.clone(), text.clone()]!
	result := values[1..]
	assert values[0] == text
	assert values[1] == text
	return result
}

fn make_words() [2]string {
	return ["first".clone(), "second".clone()]!
}

fn temporary_slice() []string {
	return make_words()[1..]
}

fn use_full_slice() {
	value := full_slice()
	assert value.len == 4
	assert value[0] == 1
}

fn use_binary_slice() {
	value := binary.big_endian_get_u32(0x01020304)
	assert value.len == 4
	assert value[0] == 1
	assert value[1] == 2
	assert value[2] == 3
	assert value[3] == 4
}

fn use_offset_slices() {
	value := offset_slice()
	assert value.len == 2
	assert value[0] == 20
	assert value[1] == 30
	gated := gated_slice()
	assert gated.len == 2
	assert gated[0] == 30
	assert gated[1] == 40
	empty := empty_slice()
	assert empty.len == 0
}

fn use_pointer_slice() {
	mut values := [u8(1), 2, 3, 4]!
	value := pointer_slice(&values)
	values[1] = 99
	assert value.len == 2
	assert value[0] == 2
	assert value[1] == 3
}

fn use_words_slice() {
	words := words_slice("word")
	assert words.len == 1
	assert words[0] == "word"
}

fn use_temporary_slice() {
	words := temporary_slice()
	assert words.len == 1
	assert words[0] == "second"
}

fn main() {
	eprintln("BEGIN full")
	use_full_slice()
	eprintln("END full")
	eprintln("BEGIN binary")
	use_binary_slice()
	eprintln("END binary")
	eprintln("BEGIN offset")
	use_offset_slices()
	eprintln("END offset")
	eprintln("BEGIN pointer")
	use_pointer_slice()
	eprintln("END pointer")
	eprintln("BEGIN words")
	use_words_slice()
	eprintln("END words")
	eprintln("BEGIN temporary")
	use_temporary_slice()
	eprintln("END temporary")
}
'

fn test_autofree_fixed_array_slice_transfers_owned_copy() {
	root := os.join_path(os.vtmp_dir(), 'autofree_fixed_array_slice_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_fixed_array_slice_source)!
	modes := [['-no-parallel'], []string{}]
	for i, out in run_autofree_modes(root, source, modes, ['-no-memory-limit', '-d', 'trace_free',
		'-d', 'trace_malloc']) {
		mode := modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'full':      1
			'binary':    1
			'offset':    2
			'pointer':   1
			'words':     4
			'temporary': 4
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
			if region != 'pointer' {
				// There must be no abandoned heap copy before the final slice clone.
				assert trace.count(' total ') == expected, '${mode} ${region}: ${out.output}'
			}
		}
	}
}

// Each nested-scope owner of an outer string gets its own copy, so the source stays readable.
const autofree_outer_scope_string_copy_source = "
fn plain_in_block() {
	source := 'plain'.clone()
	{
		alias_value := source
		assert alias_value == 'plain'
	}
	assert source == 'plain'
}

fn array_in_block() {
	source := 'array'.clone()
	{
		values := [source]
		assert values[0] == 'array'
	}
	assert source == 'array'
}

fn struct_in_block() {
	source := 'struct'.clone()
	{
		item := Item{
			name: source
		}
		assert item.name == 'struct'
	}
	assert source == 'struct'
}

fn plain_in_loop() {
	source := 'loop'.clone()
	for _ in 0 .. 2 {
		alias_value := source
		assert alias_value == 'loop'
	}
	assert source == 'loop'
}

fn same_scope_alias() {
	source := 'alias'.clone()
	alias_value := source
	assert alias_value == 'alias'
	assert source == 'alias'
}

fn check_outer_copies() {
	eprintln('BEGIN plain')
	plain_in_block()
	eprintln('END plain')
	eprintln('BEGIN array')
	array_in_block()
	eprintln('END array')
	eprintln('BEGIN struct')
	struct_in_block()
	eprintln('END struct')
	eprintln('BEGIN loop')
	plain_in_loop()
	eprintln('END loop')
	eprintln('BEGIN alias')
	same_scope_alias()
	eprintln('END alias')
}
"

fn test_autofree_copies_outer_strings_into_nested_scope_owners() {
	modes := [[]string{}, ['-no-parallel']]
	for i, result in run_autofree_transfer_case('copies', modes)! {
		mode := modes[i]
		assert result.exit_code == 0, '${mode}: ${result.output}'
		// Nested copies are released with their scope; the source is released once.
		for region, expected in {
			'plain':  2
			'array':  3
			'struct': 2
			'loop':   3
			'alias':  1
		} {
			assert result.output.contains('BEGIN ${region}\n'), result.output
			assert result.output.contains('END ${region}\n'), result.output
			trace := result.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${result.output}'
		}
	}
}

// A local from a builtin number `.str()` owns its text, and `string.bytes()` returns a copy,
// so returning `local.bytes()` releases the local and the caller owns the returned array.
// A `__global` or a `static` local that receives such a string keeps it past the function.
const autofree_string_bytes_return_source = "struct Holder {
	name string
}

__global g_text string

fn id(i int) []u8 {
	number := i.str()
	return number.bytes()
}

fn local_bytes(i int) int {
	number := i.str()
	bytes := number.bytes()
	return bytes.len
}

fn stored(i int) Holder {
	number := i.str()
	return Holder{
		name: number
	}
}

fn set_direct(i int) {
	g_text = i.str()
}

fn set_from_local(i int) {
	text := i.str()
	g_text = text
}

fn set_repeat(i int) {
	g_text = 'x'.repeat(i)
}

@[unsafe]
fn remember(i int) int {
	mut static last := ''
	n := last.len
	last = i.str()
	return n
}

fn use_globals() {
	for i in 0 .. 3 {
		set_direct(i + 10)
		assert g_text == (i + 10).str()
		set_from_local(i + 20)
		assert g_text == (i + 20).str()
		set_repeat(i + 1)
		assert g_text.len == i + 1
	}
}

fn use_static() {
	for i in 0 .. 3 {
		n := unsafe { remember(i + 100) }
		assert n == if i == 0 { 0 } else { 3 }
	}
}

fn use_id() {
	for i in 0 .. 3 {
		b := id(i + 10)
		assert b == [u8(`1`), u8(`0`) + u8(i)]
	}
}

fn use_stored() {
	h := stored(56)
	assert h.name == '56'
}

fn main() {
	eprintln('BEGIN id')
	use_id()
	eprintln('END id')
	eprintln('BEGIN local')
	assert local_bytes(789) == 3
	eprintln('END local')
	eprintln('BEGIN stored')
	use_stored()
	eprintln('END stored')
	eprintln('BEGIN global')
	use_globals()
	eprintln('END global')
	assert g_text == 'xxx'
	eprintln('BEGIN static')
	use_static()
	eprintln('END static')
}
"

fn test_autofree_releases_a_string_whose_bytes_are_returned() {
	root := os.join_path(os.vtmp_dir(), 'autofree_string_bytes_return_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_string_bytes_return_source)!
	modes := [[]string{}, ['-no-parallel']]
	for i, result in run_autofree_modes(root, source, modes, ['-b', 'c', '-enable-globals', '-d',
		'trace_free']) {
		mode := modes[i]
		assert result.exit_code == 0, '${mode}: ${result.output}'
		assert !result.output.contains('double string.free'), '${mode}: ${result.output}'
		for region, expected in {
			// The string and the returned array, in each of the three iterations.
			'id':     6
			'local':  2
			// The string moves into the returned struct, which frees it once.
			'stored': 1
			// Each assignment to the global frees only the value it replaces: 9 stores, 8 frees.
			// The asserts also free the 6 strings that they compare with the global.
			'global': 14
			// The static local is replaced twice after its literal initializer.
			'static': 2
		} {
			assert result.output.contains('BEGIN ${region}\n'), result.output
			assert result.output.contains('END ${region}\n'), result.output
			trace := result.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${result.output}'
		}
	}
}

fn test_autofree_backend_override_keeps_its_own_cleanup() {
	root := os.join_path(os.vtmp_dir(), 'autofree_backend_cleanup_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'variants'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "cleanup_fixture" }')!
	os.write_file(os.join_path(root, 'variants', 'values.v'), 'module variants
pub fn value(flag bool) int {
	generic_values := [1, 2, 3]
	if flag {
		generic_text := "generic".clone()
		return generic_text.len
	}
	return generic_values.len
}
pub fn loops() {
	for _ in 0 .. 3 {
		generic_values := [1, 2]
		assert generic_values.len == 2
	}
}
pub fn empty() {
	generic_values := [1, 2]
	assert generic_values.len == 2
}
')!
	os.write_file(os.join_path(root, 'variants', 'values.c.v'), 'module variants
pub fn value(flag bool) int {
	selected_text := "selected".clone()
	if flag {
		return selected_text.len
	}
	{
		inner := "inner".clone()
		assert inner.len == 5
	}
	return selected_text.len
}
pub fn loops() {
	for i in 0 .. 3 {
		selected_text := "selected".clone()
		assert selected_text.len == 8
		if i == 1 { continue }
		if i == 2 { break }
	}
}
pub fn empty() {}
')!
	os.write_file(os.join_path(root, 'main.v'), 'import variants
import strings

@[manualfree]
fn check_repeat() {
	value := strings.repeat(`x`, 3)
	assert value == "xxx"
	repeated := strings.repeat_string("ab", 2)
	assert repeated == "abab"
	unsafe {
		value.free()
		repeated.free()
	}
}

fn main() {
	eprintln("BEGIN values")
	assert variants.value(true) == 8
	assert variants.value(false) == 8
	eprintln("END values")
	eprintln("BEGIN loops")
	variants.loops()
	eprintln("END loops")
	eprintln("BEGIN empty")
	variants.empty()
	eprintln("END empty")
	check_repeat()
}
')!
	modes := [['-no-parallel'], []string{}]
	for i, out in run_autofree_modes(root, root, modes, ['-no-memory-limit', '-d', 'trace_free']) {
		mode := modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'values': 3
			'loops':  3
			'empty':  0
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}

fn test_autofree_flag_enum_method_with_same_named_function() {
	root := os.join_path(os.vtmp_dir(), 'autofree_flag_enum_method_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, "import strings

fn set(n int) !bool {
	if n < 0 {
		return error('negative')
	}
	return true
}

fn main() {
	assert set(1)!
	mut sb := strings.new_builder(4)
	sb.write_string('abc')
	assert sb.str() == 'abc'
}
")!
	out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
		'-no-parallel', 'run', source])
	assert out.exit_code == 0, out.output
}

const autofree_if_guard_multi_return_header = r'#include "@VEXEROOT/vlib/math/big/testdata/arithmetic_heap_tracking.h"

fn C.big_heap_start()
fn C.big_heap_stop()
fn C.big_heap_live_count() int
fn C.big_heap_live_bytes() u64

fn assert_no_allocations(region string) {
	remaining := C.big_heap_live_count()
	bytes := C.big_heap_live_bytes()
	C.big_heap_stop()
	assert remaining == 0, "${region} retained ${remaining} allocations (${bytes} bytes)"
}
'

// Struct payloads are owned by their type, so every checker mode frees them.
const autofree_if_guard_multi_return_struct_source = r"
struct Entry {
	name string
	cat  string
}

fn find(n int) ?(Entry, string) {
	if n < 0 {
		return none
	}
	e := Entry{
		name: 'x'.repeat(n)
		cat:  'y'.repeat(n)
	}
	// The second slot gets a copy because the first retains the field.
	return e, e.cat
}

fn find_result(n int) !(Entry, int) {
	if n < 0 {
		return error('negative')
	}
	return Entry{
		name: 'r'.repeat(n)
		cat:  'c'.repeat(n)
	}, n
}

fn reversed(n int) ?(string, Entry) {
	if n < 0 {
		return none
	}
	e := Entry{
		name: 'x'.repeat(n)
		cat:  'y'.repeat(n)
	}
	return (e.cat), e
}

fn struct_guards() {
	if c, e := reversed(2) {
		assert c == 'yy' && e.name == 'xx'
	}
	if _, _ := reversed(5) {
	}

	if e, c := find(3) {
		assert e.name == 'xxx'
		assert c == 'yyy'
	}
	if _, c := find(4) {
		assert c == 'yyyy'
	}
	if e, _ := find(5) {
		assert e.cat == 'yyyyy'
	}
	if _, _ := find(6) {
	}
	if _, n := find_result(2) {
		assert n == 2
	}
	if _, _ := find(-1) {
		assert false
	}
}

fn value_guard() int {
	return if _, c := find(2) { c.len } else { 0 }
}

fn escaping() []string {
	mut out := []string{}
	if _, c := find(2) {
		out << c
	}
	return out
}

fn check_struct_guards() {
	C.big_heap_start()
	for _ in 0 .. 3 {
		struct_guards()
		assert value_guard() == 2
	}
	assert_no_allocations('struct guards')
	// The pushed copy must outlive the guard.
	assert escaping() == ['yy']
}
"

// The string and array slots are owned according to the return summaries of `pair` and
// `shared`, which a serial check computes before checking their callers.
const autofree_if_guard_multi_return_summary_source = r"
fn pair(n int) ?(string, []int) {
	if n < 0 {
		return none
	}
	mut a := []int{len: n}
	return 'x'.repeat(n), a
}

fn shared(n int) ?(string, string) {
	name := 'n'.repeat(n)
	return name, name
}

fn borrowed(s string) ?(string, string) {
	return s, 'b'.repeat(2)
}

fn summary_guards() {
	if s, a := pair(7) {
		assert s.len == 7
		assert a.len == 7
	}
	if _, b := pair(8) {
		assert b.len == 8
	}
	if s, _ := pair(9) {
		assert s.len == 9
	}
	if _, _ := pair(10) {
	}
	if a, b := shared(2) {
		assert a == b
	}
	if _, b := shared(3) {
		assert b == 'nnn'
	}
	if _, _ := shared(4) {
	}
	src := 'k'.repeat(3)
	if a, _ := borrowed(src) {
		assert a == 'kkk'
	}
	assert src == 'kkk'
}

fn check_summary_guards() {
	C.big_heap_start()
	for _ in 0 .. 3 {
		summary_guards()
	}
	assert_no_allocations('summary guards')
}
"

// Both cases use the serial build. Only the struct case runs in parallel mode.
fn run_autofree_guard_case(name string, modes [][]string) ! {
	root := os.join_path(autofree_transfer_root, 'guards')
	source := os.join_path(root, 'main.c.v')
	if !os.is_file(source) {
		os.mkdir_all(root)!
		cases := autofree_if_guard_multi_return_header + autofree_if_guard_multi_return_struct_source +
			autofree_if_guard_multi_return_summary_source
		os.write_file(source, cases + '
fn main() {
	match arguments()[1] {
		"struct" { check_struct_guards() }
		"summary" { check_summary_guards() }
		else { panic("unknown guard case") }
	}
}
')!
	}
	compiler := os.getenv('VTEST_CC')
	compiler_flags := if compiler == '' { []string{} } else { ['-cc', compiler] }
	cflags := os.getenv('VTEST_CFLAGS')
	cflags_args := if cflags == '' { []string{} } else { ['-cflags', cflags] }
	for i, out in run_autofree_modes(root, source, modes, ['-no-memory-limit', '-d', 'track_heap',
		...compiler_flags, ...cflags_args], name) {
		mode := modes[i]
		assert out.exit_code == 0, '${name} ${mode}: ${out.output}'
	}
}

fn test_autofree_releases_if_guard_struct_slots() {
	run_autofree_guard_case('struct', [['-no-parallel'], []string{}])!
}

fn test_autofree_releases_if_guard_slots_owned_by_return_summaries() {
	run_autofree_guard_case('summary', [['-no-parallel']])!
}

const autofree_owned_aggregate_source = r"struct Box {
 data []int
 text string
}
fn owned_array() {
 a := [1, 2, 3]
 assert a[1] == 2
}
fn nested_arrays() {
 a := [[1, 2], [3]]
 assert a[0][1] == 2
}
fn boxed_alias(n int) {
 a := Box{[1, 2], 'x'.repeat(n)}
 b := a
 assert a.text == 'xx'
 assert b.data[1] == 2
}
fn identity(a Box) Box { return a }
fn returned_alias(n int) {
 a := Box{[1, 2], 'y'.repeat(n)}
 if n > 0 {
  b := identity(a)
  assert b.data[1] == 2
 }
 assert a.text == 'yy'
}
fn return_alias(n int) Box {
 a := Box{[1, 2], 'z'.repeat(n)}
 return identity(a)
}
fn returned_local(n int) {
 a := return_alias(n)
 assert a.text == 'zz'
 assert a.data[1] == 2
}
fn reverse_alias(n int) {
 mut b := Box{[1, 2], 'q'.repeat(n)}
 if n > 0 {
  a := Box{[1, 2], 'r'.repeat(n)}
  b = identity(a)
 }
 assert b.text == 'rr'
 assert b.data[1] == 2
}
fn direct_nested_alias(n int) {
 a := Box{[1, 2], 'd'.repeat(n)}
 if n > 0 {
  b := a
  assert b.text == 'dd'
 }
 assert a.data[1] == 2
 assert a.text == 'dd'
}
fn borrowed_pointer(n int) {
 a := Box{[1, 2], 'p'.repeat(n)}
 if n > 0 {
  b := &a
  assert b.text == 'pp'
 }
 assert a.text == 'pp'
}
fn check_owned_aggregates() {
 eprintln('BEGIN directnested')
 direct_nested_alias(2)
 eprintln('END directnested')
 eprintln('BEGIN pointer')
 borrowed_pointer(2)
 eprintln('END pointer')
 eprintln('BEGIN reverse')
 reverse_alias(2)
 eprintln('END reverse')
 eprintln('BEGIN returnedlocal')
 returned_local(2)
 eprintln('END returnedlocal')
 eprintln('BEGIN array')
 owned_array()
 eprintln('END array')
 eprintln('BEGIN nested')
 nested_arrays()
 eprintln('END nested')
 eprintln('BEGIN alias')
 boxed_alias(2)
 eprintln('END alias')
 eprintln('BEGIN returned')
 returned_alias(2)
 eprintln('END returned')
}
"

fn test_autofree_drops_owned_aggregate_storage_and_retains_aliases() {
	modes := [['-no-parallel'], []string{}]
	for i, out in run_autofree_transfer_case('aggregates', modes)! {
		mode := modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'array':         1
			'nested':        3
			'alias':         4
			'returned':      4
			'reverse':       6
			'returnedlocal': 2
			'directnested':  4
			'pointer':       2
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}

const autofree_owned_field_read_source = r"struct Plain {
mut:
	values []string
}

struct Optional {
mut:
	values ?[]string
}

fn plain_read(n int) {
	mut holder := Plain{
		values: []string{cap: 4}
	}
	holder.values << 'a'.repeat(n)
	values := holder.values
	holder.values << 'b'.repeat(n)
	assert values == ['aa']
	assert holder.values == ['aa', 'bb']
}

fn optional_read(n int) ! {
	mut holder := Optional{
		values: []string{cap: 4}
	}
	holder.values or { return error('none') } << 'c'.repeat(n)
	values := holder.values or { return error('none') }
	holder.values or { return error('none') } << 'd'.repeat(n)
	assert values == ['cc']
	assert holder.values or { return error('none') } == ['cc', 'dd']
}

fn branch_read(n int, flag bool) {
	mut holder := Plain{
		values: []string{cap: 4}
	}
	holder.values << 'e'.repeat(n)
	values := if flag { holder.values } else { ['f'.repeat(n)] }
	holder.values << 'g'.repeat(n)
	assert values == if flag { ['ee'] } else { ['ff'] }
	assert holder.values == ['ee', 'gg']
}

fn main() {
	plain_read(2)
	optional_read(2) or { panic(err) }
	branch_read(2, true)
	branch_read(2, false)
	println('done')
}
"

fn test_autofree_clones_owned_field_reads_of_live_aggregates() {
	root := os.join_path(os.vtmp_dir(), 'autofree_owned_field_read_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_owned_field_read_source)!
	modes := [['-no-parallel'], []string{}]
	for i, out in run_autofree_modes(root, source, modes, ['-no-memory-limit']) {
		mode := modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space() == 'done', '${mode}: ${out.output}'
	}
}

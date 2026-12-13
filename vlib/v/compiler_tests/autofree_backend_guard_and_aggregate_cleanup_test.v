import os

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
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, 'run', root])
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
	// Both slots share the storage of `e.cat`.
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

fn guards() {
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

fn main() {
	C.big_heap_start()
	for _ in 0 .. 3 {
		guards()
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

fn guards() {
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

fn main() {
	C.big_heap_start()
	for _ in 0 .. 3 {
		guards()
	}
	assert_no_allocations('summary guards')
}
"

fn run_autofree_heap_source(name string, source_text string, modes [][]string) {
	root := os.join_path(os.vtmp_dir(), 'autofree_if_guard_multi_return_${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, autofree_if_guard_multi_return_header + source_text) or { panic(err) }
	compiler := os.getenv('VTEST_CC')
	compiler_flags := if compiler == '' { []string{} } else { ['-cc', compiler] }
	cflags := os.getenv('VTEST_CFLAGS')
	cflags_args := if cflags == '' { []string{} } else { ['-cflags', cflags] }
	for mode in modes {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'track_heap', ...compiler_flags, ...cflags_args, ...mode, 'run',
			source])
		assert out.exit_code == 0, '${name} ${mode}: ${out.output}'
	}
}

fn test_autofree_releases_if_guard_struct_slots() {
	run_autofree_heap_source('struct', autofree_if_guard_multi_return_struct_source, [
		['-no-parallel'],
		[]string{},
	])
}

fn test_autofree_releases_if_guard_slots_owned_by_return_summaries() {
	run_autofree_heap_source('summary', autofree_if_guard_multi_return_summary_source, [
		['-no-parallel'],
	])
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
fn main() {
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
	root := os.join_path(os.vtmp_dir(), 'autofree_owned_aggregates_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_owned_aggregate_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			'-d', 'trace_free', ...mode, 'run', source])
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
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space() == 'done', '${mode}: ${out.output}'
	}
}

import os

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

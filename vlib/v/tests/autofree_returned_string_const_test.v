import os

// With -autofree, a function that returns a string constant returns a clone of it, which
// its callers own and free. The constants themselves stay intact.
const autofree_returned_string_const_source = "module main

const opt_a = 'alpha'
const computed = 'be'.repeat(3)

struct Conn {}

fn (c &Conn) enabled(name string) bool {
	return name.len > 2
}

fn kind(i int) string {
	if i < 0 {
		return 'neg'
	}
	return opt_a
}

fn kind2(i int) string {
	if i < 0 {
		return 'neg'
	}
	return computed
}

fn only() string {
	return opt_a
}

fn folds(c &Conn, constant bool, i int) bool {
	return constant && c.enabled(kind(i))
}

fn plain(c &Conn, i int) bool {
	return c.enabled(kind2(i))
}

fn main() {
	c := Conn{}
	mut total := 0
	eprintln('BEGIN and')
	for i in 0 .. 3 {
		if folds(&c, true, i) {
			total++
		}
	}
	eprintln('END and')
	eprintln('BEGIN computed')
	for i in 0 .. 3 {
		if plain(&c, i) {
			total++
		}
		k := kind2(i)
		total += k.len
	}
	eprintln('END computed')
	eprintln('BEGIN only')
	for _ in 0 .. 3 {
		if c.enabled(only()) {
			total++
		}
	}
	eprintln('END only')
	assert computed == 'bebebe'
	assert opt_a == 'alpha'
	println(total)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_string_const() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_string_const_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_string_const_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['and', 'computed', 'only'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

// These returns are not cloned, so no caller may free their result: a constant read through
// `unsafe`, a constant returned by a specialized generic body, and a local view of borrowed
// storage that has the name of a constant of its own module or of main.
const autofree_uncloned_string_return_source = "module main

import os
import helper

const opt_a = 'alpha'.repeat(os.args.len)
const label = 'lbl'.repeat(os.args.len)

type Event = Named(string) | Unnamed

struct Box[T] {
	x T
}

fn (b Box[T]) name() string {
	return opt_a
}

struct Conn {
	buf []u8
}

fn (c &Conn) view() string {
	label := unsafe { tos(c.buf.data, c.buf.len) }
	return label
}

fn (c &Conn) nested_view() string {
	if c.buf.len > 0 {
		label := unsafe { tos(c.buf.data, c.buf.len) }
		return label
	}
	return 'none'
}

fn event_name(e Event) string {
	match e {
		Event.Named(label) { return label }
		Event.Unnamed { return 'none' }
	}
	return ''
}

fn size(name string) int {
	return name.len
}

fn unsafe_const() string {
	return unsafe { opt_a }
}

fn generic_const[T](x T) string {
	_ = x
	return opt_a
}

fn wraps_generic() string {
	return generic_const(1)
}

fn main() {
	box := Box[int]{}
	conn := Conn{
		buf: [u8(65), 66, 67]
	}
	h := helper.new()
	e := Event.Named('payload'.repeat(os.args.len))
	mut total := 0
	eprintln('BEGIN unsafe')
	for _ in 0 .. 3 {
		total += size(unsafe_const())
	}
	eprintln('END unsafe')
	eprintln('BEGIN generic')
	for _ in 0 .. 3 {
		total += size(generic_const(2))
		total += size(box.name())
		total += size(wraps_generic())
	}
	eprintln('END generic')
	eprintln('BEGIN shadow')
	for _ in 0 .. 3 {
		total += size(conn.view())
		total += size(conn.nested_view())
	}
	eprintln('END shadow')
	eprintln('BEGIN module')
	for _ in 0 .. 3 {
		total += size(h.view())
	}
	eprintln('END module')
	for _ in 0 .. 3 {
		total += size(event_name(e))
	}
	assert total == 15 + 45 + 18 + 9 + 21
	assert opt_a == 'alpha'
	assert label == 'lbl'
	assert conn.buf == [u8(65), 66, 67]
	assert h.buf == [u8(65), 66, 67]
	assert event_name(e) == 'payload'
	println('ok')
}
"

const autofree_uncloned_string_return_helper = 'module helper

pub struct Holder {
pub:
	buf []u8
}

pub fn new() Holder {
	return Holder{
		buf: [u8(65), 66, 67]
	}
}

// view returns a view of the buffer through a local that has the name of a constant of main.
pub fn (h &Holder) view() string {
	label := unsafe { tos(h.buf.data, h.buf.len) }
	return label
}
'

fn test_autofree_keeps_uncloned_string_returns() {
	root := os.join_path(os.vtmp_dir(), 'autofree_uncloned_string_return_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'helper')) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'uncloned' }\n") or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), autofree_uncloned_string_return_source) or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'helper', 'helper.v'), autofree_uncloned_string_return_helper) or {
		panic(err)
	}
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', 'run', root])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['unsafe', 'generic', 'shadow', 'module'] {
			assert region(out.output, name).count('free ptr:') == 0, '${jobs} ${name}: ${out.output}'
		}
	}
}

// A stored local that is read again is copied by the store, so each later store has a buffer of its
// own, and the local stays valid after its container frees the stored value.
const autofree_stored_local_read_again_source = "module main

import os

const opt_a = 'alpha'.repeat(os.args.len)

struct Holder {
mut:
	s string
	a []string
}

fn returned_const(_ int) string {
	return opt_a
}

fn returned_concat(i int) string {
	return 'item' + i.str()
}

fn returned_list(i int) []string {
	return [returned_concat(i), returned_const(i)]
}

fn const_stores() {
	mut keep := []string{}
	mut h := Holder{}
	mut m := map[string]string{}
	for i in 0 .. 4 {
		x := returned_const(i)
		keep << x
		h.s = x
		assert h.s.str != keep[i].str
		w := returned_const(i)
		mut own := []string{}
		own << w
		m[w] = w
		m['k'] = w
		assert m[opt_a].str != own[0].str
		assert m['k'].str != own[0].str
		assert m['k'].str != m[opt_a].str
		assert own == ['alpha']
	}
	assert keep == ['alpha', 'alpha', 'alpha', 'alpha']
	assert h.s == 'alpha'
	assert m == {
		'alpha': 'alpha'
		'k':     'alpha'
	}
}

fn concat_stores() {
	mut keep := []string{}
	mut h := Holder{}
	mut m := map[string]string{}
	mut arr := [returned_concat(9)]
	for i in 0 .. 4 {
		x := returned_concat(i)
		keep << x
		h.s = x
		h.s = x
		m['k'] = x
		m['k'] = x
		m[x] = x
		arr[0] = x
		assert h.s.str != keep[i].str
		assert m['k'].str != keep[i].str
		assert arr[0].str != keep[i].str
	}
	assert keep == ['item0', 'item1', 'item2', 'item3']
	assert h.s == 'item3'
	assert arr == ['item3']
	assert m == {
		'k':     'item3'
		'item0': 'item0'
		'item1': 'item1'
		'item2': 'item2'
		'item3': 'item3'
	}
}

fn list_stores() {
	mut keep := [][]string{}
	mut h := Holder{}
	mut m := map[string][]string{}
	for i in 0 .. 3 {
		x := returned_list(i)
		keep << x
		h.a = x
		m['k'] = x
		assert h.a[0].str != keep[i][0].str
		assert m['k'][0].str != keep[i][0].str
	}
	assert keep == [['item0', 'alpha'], ['item1', 'alpha'], ['item2', 'alpha']]
	assert h.a == ['item2', 'alpha']
	assert m['k'] == ['item2', 'alpha']
}

fn read_after_owner_frees() {
	mut h := Holder{}
	mut keep := []string{}
	for i in 0 .. 3 {
		x := returned_const(i)
		h.s = x
		h.s = returned_concat(i)
		assert x == 'alpha'
		y := returned_concat(i)
		keep << y
		keep.delete_last()
		keep << 'other'.repeat(1)
		assert y == 'item' + i.str()
	}
	x := returned_const(0)
	defer {
		assert x == 'alpha'
	}
	h.s = x
	h.s = 'other'.repeat(1)
}

fn main() {
	const_stores()
	read_after_owner_frees()
	concat_stores()
	list_stores()
	assert opt_a == 'alpha'
	println('ok')
}
"

fn test_autofree_copies_a_stored_local_that_is_read_again() {
	root := os.join_path(os.vtmp_dir(), 'autofree_stored_local_read_again_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_stored_local_read_again_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
}

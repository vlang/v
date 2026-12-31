import os
import time

// `if mut v := x.field {` has its own copy of the value if the block replaces a part
// of it.
const autofree_mut_if_guard_source = "import os

struct Last {
mut:
	code string
	tags []string
	n    int
}

struct Conn {
mut:
	last  ?Last
	text  ?string
	items []Last
	names map[string]Last
	maybe map[string]?Last
	ref   ?&Last
	pages map[int][]u8
}

fn (mut l Last) set(s string) {
	l.code = s
	l.tags << s
}

fn new_last(n int) Last {
	return Last{
		code: 'a'.repeat(n)
		tags: ['t'.repeat(n)]
	}
}

// This reuses storage that was freed by mistake.
fn reuse(n int) {
	other := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n)]
	assert other.len == 3
}

fn set_code(mut l Last, s string) {
	l.set(s)
}

fn put(mut page []u8) {
	page[1] = 8
}

fn (mut c Conn) update(s string) {
	if mut last := c.last {
		last.code = s.repeat(1)
		c.last = last
	}
}

fn (c &Conn) check_code(code string) {
	last := c.last or { Last{} }
	assert last.code == code
}

fn check(n int) {
	a := 'a'.repeat(n)
	b := 'b'.repeat(n)
	mut c := Conn{
		last:  new_last(n)
		text:  a.repeat(1)
		items: [new_last(n)]
		ref:   &Last{
			code: a.repeat(1)
		}
	}
	c.names['x'] = new_last(n)
	c.maybe['x'] = new_last(n)

	// The block replaces only its copy of the code.
	if mut last := c.last {
		last.code = b.repeat(1)
		last.tags[0] = b.repeat(1)
		assert last.code == b
	}
	if mut last := c.last {
		last.set(b.repeat(1))
		assert last.tags.len == 2
	}
	if mut last := c.last {
		set_code(mut last, b.repeat(1))
		assert last.code == b
	}
	if mut text := c.text {
		text = b.repeat(1)
		assert text == b
	}
	if mut last := c.items[0] {
		last.code = b.repeat(1)
	}
	if mut last := c.names['x'] {
		last.code = b.repeat(1)
	}
	if mut last := c.maybe['x'] {
		last.code = b.repeat(1)
	}
	code := if mut last := c.names['x'] {
		last.code = b.repeat(1)
		last.code
	} else {
		''
	}
	reuse(n)
	assert code == b
	c.check_code(a)
	// The write in place reached the shared tags.
	assert (c.last or { Last{} }).tags == [b]
	assert (c.text or { '' }) == a
	assert c.items[0].code == a
	assert c.names['x'].code == a
	if last := c.maybe['x'] {
		assert last.code == a
	}

	// The block stores its copy.
	c.update(b)
	c.update('c'.repeat(n))
	c.update('d'.repeat(n))
	if mut last := c.names['x'] {
		last.code = b.repeat(1)
		c.names['x'] = last
	}
	if mut last := c.last {
		last.n = 5
		c.last = last
	}
	// Writes in place and through a reference still reach the original value.
	c.pages[1] = [u8(1), 2]
	if mut page := c.pages[1] {
		page[0] = 7
	}
	if mut page := c.pages[1] {
		put(mut page)
	}
	assert c.pages[1] == [u8(7), 8]
	if mut last := c.ref {
		last.code = b.repeat(1)
	}
	reuse(n)
	c.check_code('d'.repeat(n))
	assert (c.last or { Last{} }).n == 5
	assert c.names['x'].code == b
	if last := c.ref {
		assert last.code == b
	}
}

fn main() {
	n := os.args.len + 3
	for _ in 0 .. 3 {
		check(n)
	}
	println('ok')
}
"

// The variable of the guard still shares what the block does not replace.
const autofree_shared_if_guard_source = "import os

struct Base {
mut:
	title string
}

fn (mut b Base) retitle(s string) {
	b.title = s
}

struct Rec {
	Base
mut:
	status string
	cells  []int
	tags   []string
	sub    Sub
}

struct Sub {
mut:
	name  string
	cells []int
}

struct Holder {
mut:
	rec  ?Rec
	recs []Rec
	m    map[string]Rec
	ref  &Rec = unsafe { nil }
	n    int
}

type Text = Sub | string

struct Shown {
mut:
	text Text
	sub  ?Sub
}

fn text(s string, n int) string {
	return s.repeat(n)
}

fn new_rec(n int) Rec {
	return Rec{
		Base:   Base{
			title: text('t', n)
		}
		status: text('i', n)
		cells:  [1, 2]
		tags:   [text('v', n), text('w', n)]
		sub:    Sub{
			name:  text('s', n)
			cells: [1]
		}
	}
}

fn new_holder(n int) Holder {
	return Holder{
		rec:  new_rec(n)
		recs: [new_rec(n)]
		m:    {
			'k': new_rec(n)
		}
	}
}

// This reuses storage that was freed by mistake.
fn reuse(n int) {
	for _ in 0 .. 4 {
		other := [text('x', n), text('y', n), text('z', n)]
		assert other.len == 3
	}
}

fn (mut r Rec) step(s string) {
	r.status = s
	r.cells[0]++
}

fn (mut h Holder) apply(mut r Rec, s string) {
	r.status = s
	r.cells[1]++
	h.n++
}

fn update_param(mut rec ?Rec, s string) {
	if mut r := rec {
		r.status = s.repeat(1)
	}
}

fn take_rec(mut h Holder, s string) Rec {
	if mut r := h.rec {
		r.cells[0]++
		r.status = s.repeat(1)
		return r
	}
	return Rec{}
}

fn check_param(n int) {
	mut rec := ?Rec(new_rec(n))
	update_param(mut rec, text('b', n))
	update_param(mut rec, text('c', n))
	reuse(n)
	if r := rec {
		assert r.status == text('c', n)
		assert r.tags == [text('v', n), text('w', n)]
	} else {
		assert false
	}
}

fn check_in_place(n int) {
	b := text('b', n)
	mut h := new_holder(n)
	if mut r := h.rec {
		r.status = b.repeat(1)
		r.cells[0]++
		r.sub.name = b.repeat(1)
		r.sub.cells[0] = 6
		r.title = b.repeat(1)
		assert r.status == b && r.sub.name == b && r.title == b
	}
	if mut r := h.rec {
		r.retitle(b.repeat(1))
		assert r.title == b
	}
	if mut r := h.recs[0] {
		r.step(b.repeat(1))
		h.apply(mut r, b.repeat(1))
		assert r.status == b
	}
	if mut r := h.m['k'] {
		r.cells[0] = 7
		r.status = b.repeat(1)
		for mut c in r.cells {
			c++
		}
	}
	mut keep := Rec{}
	if mut r := h.rec {
		r.cells[1] = 9
		keep = r
	}
	taken := take_rec(mut h, b)
	reuse(n)
	assert keep.cells[1] == 9
	assert taken.cells == [3, 9]
	assert taken.status == b
	old := text('i', n)
	if r := h.rec {
		assert r.cells == [3, 9]
		assert r.sub.cells == [6]
		assert r.status == old && r.sub.name == text('s', n) && r.title == text('t', n)
	}
	assert h.recs[0].cells == [2, 3]
	assert h.recs[0].status == old
	assert h.m['k'].cells == [8, 3]
	assert h.m['k'].status == old

	// These stores need a copy of all parts.
	for i in 0 .. 3 {
		if mut r := h.rec {
			r.tags << b.repeat(1)
			r.cells[0] = i
			h.rec = r
		}
		if mut r := h.m['k'] {
			r.tags[0] = b.repeat(1)
			h.m['k'] = r
		}
	}
	reuse(n)
	if r := h.rec {
		assert r.tags == [text('v', n), text('w', n), b, b, b]
		assert r.cells[0] == 2
	}
	assert h.m['k'].tags == [b, text('w', n)]
}

fn check_closures(n int) {
	b := text('b', n)
	mut h := new_holder(n)
	if mut r := h.rec {
		r.cells[0] = 7
		f := fn [b] () int {
			mut r := Rec{}
			r.status = b.repeat(1)
			return r.status.len
		}
		assert f() == n
	}
	if mut r := h.rec {
		r.cells[1] = 8
		f := fn [b] (mut r Rec) {
			r.status = b.repeat(1)
		}
		mut other := Rec{}
		f(mut other)
		assert other.status == b
	}
	if r := h.rec {
		assert r.cells == [7, 8]
	}
}

fn check_references(n int) {
	b := text('b', n)
	mut h := new_holder(n)
	mut refs := []&Rec{}
	if mut r := h.recs[0] {
		r.status = b.repeat(1)
		refs << &r
	}
	if mut r := h.rec {
		r.status = b.repeat(1)
		ref := &r
		h.ref = ref
	}
	reuse(n)
	tags := [text('v', n), text('w', n)]
	assert refs[0].tags == tags && refs[0].status == b
	assert h.ref.tags == tags && h.ref.status == b
	list := if mut r := h.rec {
		r.status = b.repeat(1)
		[r.tags]
	} else {
		[][]string{}
	}
	names := if mut r := h.recs[0] {
		r.status = b.repeat(1)
		{
			'a': r.tags
		}
	} else {
		map[string][]string{}
	}
	reuse(n)
	assert list == [tags]
	assert names['a'] == tags
	assert h.recs[0].tags == tags
	if r := h.rec {
		assert r.tags == tags && r.status == text('i', n)
	}
}

// The branches that print `text` have no local variables of the function.
fn check_shown(n int) {
	mut k := Shown{
		text: Text(text('b', n))
		sub:  Sub{
			name: text('e', n)
		}
	}
	println(k.text)
	if mut sub := k.sub {
		sub.name = text('x', n)
		println(sub.name)
	}
}

fn main() {
	n := os.args.len + 20
	for _ in 0 .. 3 {
		check_param(n)
		check_in_place(n)
		check_closures(n)
		check_references(n)
	}
	check_shown(3)
	println('ok')
}
"

fn run_autofree(source string) os.Result {
	return os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none', 'run',
		source])
}

fn test_autofree_mut_if_guard() {
	root := os.join_path(os.vtmp_dir(), 'autofree_mut_if_guard_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_mut_if_guard_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := run_autofree(source)
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
}

fn test_autofree_shared_if_guard() {
	root := os.join_path(os.vtmp_dir(), 'autofree_shared_if_guard_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_shared_if_guard_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := run_autofree(source)
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.replace('\r\n', '\n') == "Text('bbb')\nxxx\nok\n", '${jobs}: ${out.output}'
	}
}

// Each of the methods calls most of the others, so there are too many call chains to follow each.
fn test_autofree_if_guard_with_recursive_methods() {
	root := os.join_path(os.vtmp_dir(), 'autofree_recursive_if_guard_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	count := 20
	code := 'struct R {\nmut:\n\tn int\n\tname string\n\ttags []int\n}\n\nstruct H {\nmut:\n\tr ?R\n}\n\n'
	for calls in [1, 9] {
		mut methods := ''
		for i in 0 .. count {
			methods += 'fn (mut r R) f${i}(d int) {\n\tif d <= 0 {\n\t\treturn\n\t}\n'
			for call in 1 .. calls + 1 {
				methods += '\tr.f${(i + call) % count}(d - 1)\n'
			}
			methods += '\tr.n++\n}\n\n'
		}
		methods += "fn (mut r R) rename() {
	r.name = 'b'.repeat(4)
	if r.n > 1000 {
		r.rename()
	}
}

fn main() {
	mut h := H{
		r: R{
			name: 'a'.repeat(4)
			tags: [1]
		}
	}
	if mut r := h.r {
		r.f0(2)
		r.rename()
		println(r.name)
	}
	if r := h.r {
		println(r.name)
		println(r.tags)
	}
}
"
		os.write_file(os.join_path(root, 'calls${calls}.v'), code + methods) or { panic(err) }
	}
	// The first run can also build the compiler for `-autofree`.
	mut times := []i64{}
	for calls in [1, 1, 9] {
		start := time.new_stopwatch()
		out := run_autofree(os.join_path(root, 'calls${calls}.v'))
		times << start.elapsed().milliseconds()
		assert out.exit_code == 0, out.output
		assert out.output.replace('\r\n', '\n') == 'bbbb\naaaa\n[1]\n'
	}
	assert times[2] < 8 * times[1] + 2000
}

// Only some runs of these blocks store the value back, or write it through `unsafe`.
const autofree_stored_if_guard_source = "import os

struct Rec {
mut:
	name  string
	cells []int
	tags  []string
}

struct Holder {
mut:
	rec   ?Rec
	recs  []Rec
	m     map[string]Rec
	list  ?[]int
	lists [][]int
	other ?Rec
}

fn text(s string, n int) string {
	return s.repeat(n)
}

fn new_rec(n int) Rec {
	return Rec{
		name:  text('a', n)
		cells: [1, 2]
		tags:  [text('t', n)]
	}
}

fn new_holder(n int) Holder {
	return Holder{
		rec:   new_rec(n)
		recs:  [new_rec(n)]
		m:     {
			'k': new_rec(n)
		}
		list:  [1, 2]
		lists: [[1, 2]]
	}
}

// This reuses storage that was freed by mistake.
fn reuse(n int) {
	for _ in 0 .. 4 {
		other := [text('x', n), text('y', n), text('z', n)]
		assert other.len == 3
	}
}

fn (mut h Holder) store_if(n int, store bool) {
	if mut r := h.rec {
		r.cells[0]++
		r.tags[0] = text('u', n)
		if store {
			h.rec = r
		}
	}
	if mut r := h.recs[0] {
		r.cells[0]++
		r.tags[0] = text('u', n)
		if store {
			h.recs[0] = r
		}
		r.cells[1]++
		assert r.tags[0] == text('u', n)
	}
	if mut r := h.m['k'] {
		r.cells[0]++
		r.tags[0] = text('u', n)
		if store {
			h.m['k'] = r
		}
		assert r.cells[0] > 1 && r.tags[0] == text('u', n)
	}
	if mut l := h.list {
		l[0]++
		if store {
			h.list = l
		}
	}
	if mut l := h.lists[0] {
		l[0]++
		if store {
			h.lists[0] = l
		}
	}
}

fn fail_if(fails bool) ! {
	if fails {
		return error('no store')
	}
}

fn (mut h Holder) store_or_return(n int, store bool) {
	if mut r := h.rec {
		r.cells[0]++
		if !store {
			return
		}
		r.name = text('b', n)
		h.rec = r
	}
}

fn (mut h Holder) store_or_fail(n int, store bool) ! {
	if mut r := h.m['k'] {
		r.cells[0]++
		r.name = text('b', n)
		fail_if(!store)!
		h.m['k'] = r
	}
}

fn check(n int, store bool) {
	mut h := new_holder(n)
	for i in 0 .. 3 {
		h.store_if(n, store)
		reuse(n)
		if r := h.rec {
			assert r.cells == [i + 2, 2] && r.tags == [text('u', n)]
		}
		assert h.recs[0].cells[0] == i + 2 && h.recs[0].tags == [text('u', n)]
		assert h.m['k'].cells == [i + 2, 2] && h.m['k'].tags == [text('u', n)]
		assert h.lists == [[i + 2, 2]]
		if l := h.list {
			assert l == [i + 2, 2]
		}
	}
	name := text(if store { 'b' } else { 'a' }, n)
	h = new_holder(n)
	for i in 0 .. 3 {
		h.store_or_return(n, store)
		h.store_or_fail(n, store) or { assert !store }
		reuse(n)
		if r := h.rec {
			assert r.cells == [i + 2, 2] && r.name == name
		}
		assert h.m['k'].cells == [i + 2, 2] && h.m['k'].name == name
	}
}

fn (mut r Rec) rename(s string) {
	r.name = s
}

// The option has the previous name of the variable, so a new name must not free it.
fn check_new_part_after_store(n int, store bool) {
	mut h := new_holder(n)
	if mut r := h.rec {
		r.cells[0]++
		if store {
			h.rec = r
		}
		r.name = 'b'
	}
	if mut r := h.rec {
		r.cells[0]++
		h.rec = r
		r.name = text('b', n)
		assert r.name == text('b', n)
	}
	if mut r := h.rec {
		r.cells[0]++
		if store {
			h.rec = r
		}
		r.rename(text('c', n))
	}
	if mut r := h.rec {
		r.name = text('a', n)
		h.rec = r
		r.cells[0] = 9
		r.name = 'b'
		r.cells[1]++
	}
	reuse(n)
	if r := h.rec {
		assert r.name == text('a', n) && r.cells == [9, 3] && r.tags == [text('t', n)]
	}
	if mut r := h.rec {
		for i in 0 .. 4 {
			r.cells[0]++
			if store && i < 3 {
				h.rec = r
			}
			r.name = 'step ' + i.str()
		}
	}
	reuse(n)
	if r := h.rec {
		assert r.cells == [13, 3]
		assert r.name == if store { 'step 1' } else { text('a', n) }
	}
}

interface Storage {
	keep(mut h Holder, r Rec)
}

struct FieldStorage {}

fn (o FieldStorage) keep(mut h Holder, r Rec) {
	h.other = r
}

struct Box {
	rec Rec
}

fn (mut h Holder) put(r Rec) {
	h.rec = r
}

fn (mut h Holder) put_later(r Rec) {
	h.put(r)
}

fn (mut h Holder) put_box(b Box) {
	h.other = b.rec
}

fn (mut h Holder) put_first(list []Rec) {
	h.other = list[0]
}

fn put_other(mut h Holder, r Rec) {
	h.other = r
}

fn (mut h Holder) check_rec(name string) {
	reuse(name.len)
	assert (h.rec or { Rec{} }).name == name
	assert (h.rec or { Rec{} }).tags.len == 1
}

fn (mut h Holder) check_other(name string) {
	reuse(name.len)
	assert (h.other or { Rec{} }).name == name
	assert (h.other or { Rec{} }).tags.len == 1
	h.other = none
}

// A function that gets the variable stores it, so the block must not free it.
fn check_callee_store(n int) {
	b := text('b', n)
	c := text('c', n)
	mut h := new_holder(n)
	if mut r := h.rec {
		r.name = b.repeat(1)
		h.put(r)
	}
	h.check_rec(b)
	if mut r := h.rec {
		r.name = c.repeat(1)
		h.put_later(r)
		r.name = 'x'.repeat(n)
	}
	h.check_rec(c)
	if mut r := h.rec {
		r.cells[0]++
		r.name = b.repeat(1)
		h.put(r)
		r.name = 'x'
	}
	h.check_rec(b)
	assert (h.rec or { Rec{} }).cells == [2, 2]
	if mut r := h.recs[0] {
		r.name = c.repeat(1)
		put_other(mut h, r)
	}
	h.check_other(c)
	if mut r := h.recs[0] {
		r.name = c.repeat(1)
		store := put_other
		store(mut h, r)
	}
	h.check_other(c)
	if mut r := h.m['k'] {
		r.name = c.repeat(1)
		storage := Storage(FieldStorage{})
		storage.keep(mut h, r)
	}
	h.check_other(c)
	if mut r := h.recs[0] {
		r.name = c.repeat(1)
		h.put_box(Box{ rec: r })
	}
	h.check_other(c)
	if mut r := h.recs[0] {
		r.name = c.repeat(1)
		h.put_first([r])
	}
	h.check_other(c)
	assert h.recs[0].name == text('a', n) && h.m['k'].name == text('a', n)
}

fn check_unsafe(n int) {
	mut h := new_holder(n)
	if mut r := h.rec {
		mut cells := unsafe { r.cells }
		cells[0] = 5
		r.name = text('b', n)
	}
	if mut r := h.m['k'] {
		r.name = text('b', n)
		mut parts := unsafe { [r.cells] }
		parts[0][0] = 6
	}
	reuse(n)
	if r := h.rec {
		assert r.cells == [5, 2] && r.name == text('a', n)
	}
	assert h.m['k'].cells == [6, 2] && h.m['k'].name == text('a', n)
}

fn main() {
	n := os.args.len + 20
	check(n, false)
	check(n, true)
	check_new_part_after_store(n, false)
	check_new_part_after_store(n, true)
	check_callee_store(n)
	check_unsafe(n)
	println('ok')
}
"

const autofree_if_guard_module_source = 'module sub

pub struct Emb {
pub mut:
	title string
	cells []int
}

pub fn (mut e Emb) set_title(s string) {
	fill(mut e, s)
}

fn fill(mut e Emb, s string) {
	e.title = s.repeat(20)
}

pub fn change(mut e Emb, s string) {
	fill(mut e, s)
	e.cells[0]++
}
'

const autofree_if_guard_main_source = "module main

import sub as other

struct Rec {
	other.Emb
mut:
	part other.Emb
}

struct Store {
mut:
	rec ?Rec
}

fn main() {
	old := 'a'.repeat(20)
	mut s := Store{
		rec: Rec{
			Emb:  other.Emb{
				title: 'a'.repeat(20)
				cells: [1]
			}
			part: other.Emb{
				title: 'a'.repeat(20)
				cells: [1]
			}
		}
	}
	for _ in 0 .. 3 {
		if mut r := s.rec {
			r.set_title('b')
			r.cells[0]++
			assert r.title == 'b'.repeat(20)
		}
		if mut r := s.rec {
			r.Emb.set_title('c')
			other.change(mut r.part, 'd')
			assert r.title == 'c'.repeat(20)
			assert r.part.title == 'd'.repeat(20)
		}
	}
	reused := ['x'.repeat(20), 'y'.repeat(20)]
	assert reused.len == 2
	if r := s.rec {
		assert r.title == old && r.part.title == old
		assert r.cells == [4] && r.part.cells == [4]
	}
	println('ok')
}
"

fn test_autofree_stored_if_guard() {
	root := os.join_path(os.vtmp_dir(), 'autofree_stored_if_guard_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_stored_if_guard_source) or { panic(err) }
	out := run_autofree(source)
	assert out.exit_code == 0, out.output
	assert out.output.contains('ok'), out.output
}

fn test_autofree_if_guard_with_embedded_struct_of_a_module() {
	root := os.join_path(os.vtmp_dir(), 'autofree_module_if_guard_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'sub')) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'guard_modules' }\n") or { panic(err) }
	os.write_file(os.join_path(root, 'sub', 'sub.v'), autofree_if_guard_module_source) or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'main.v'), autofree_if_guard_main_source) or { panic(err) }
	out := run_autofree(root)
	assert out.exit_code == 0, out.output
	assert out.output.contains('ok'), out.output
}

// The methods `f0` to `f29` call each other, so there are too many paths of calls to follow each
// one. They replace nothing. `a1` replaces a string only through a cycle of calls, and `s0` only at
// the end of a long chain.
fn autofree_mut_if_guard_recursion_source() string {
	mut src := "import os

struct State {
mut:
	name string
	nums []int
	pos  int
}

struct Parser {
mut:
	state ?State
}

fn (mut s State) a0(d int, n int) {
	if d > 0 {
		s.a1(d - 1, n)
	}
	s.a2(d, n)
}

fn (mut s State) a1(d int, n int) {
	s.a0(d, n)
}

fn (mut s State) a2(d int, n int) {
	if d > 0 {
		s.a1(d - 1, n)
	}
	s.name = 'z'.repeat(n)
}

fn (mut s State) s40(n int) {
	s.name = 'y'.repeat(n)
}
"
	for i in 0 .. 40 {
		src += '
fn (mut s State) s${i}(n int) {
	s.s${i + 1}(n)
}
'
	}
	for i in 0 .. 30 {
		src += '
fn (mut s State) f${i}(d int) {
	if d <= 0 {
		return
	}
'
		for j in 0 .. 30 {
			src += '\ts.f${j}(d - ${j + 1})\n'
		}
		src += '\ts.nums[0]++\n\ts.pos++\n}\n'
	}
	src += "
fn check(n int) {
	name := 'n'.repeat(n)
	mut p := Parser{
		state: State{
			name: name.repeat(1)
			nums: [0]
		}
	}
	// Nothing is replaced, so the block shares the items of the original.
	if mut s := p.state {
		s.f0(2)
		assert s.pos == 2
	}
	assert (p.state or { State{} }).nums == [2]
	// `a0` calls `a1`, which reaches the assignment only through `a0`. The search from `a0` must
	// not make the later block take `a1` for a method that replaces nothing.
	if mut s := p.state {
		s.a0(2, n)
		assert s.name == 'z'.repeat(n)
	}
	if mut s := p.state {
		s.a1(2, n)
		assert s.name == 'z'.repeat(n)
	}
	if mut s := p.state {
		s.s0(n)
		assert s.name == 'y'.repeat(n)
	}
	other := ['p'.repeat(n), 'q'.repeat(n), 'r'.repeat(n)]
	assert other.len == 3
	assert (p.state or { State{} }).name == name
}

fn main() {
	for _ in 0 .. 3 {
		check(os.args.len + 3)
	}
	println('ok')
}
"
	return src
}

fn test_autofree_mut_if_guard_recursion() {
	root := os.join_path(os.vtmp_dir(), 'autofree_mut_if_guard_recursion_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_mut_if_guard_recursion_source()) or { panic(err) }
	out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none', 'run',
		source])
	assert out.exit_code == 0, out.output
	assert out.output.contains('ok'), out.output
}

const autofree_mut_if_guard_module_source = 'module part

pub struct Part {
pub mut:
	name string
}

pub fn (mut p Part) set(s string) {
	set_name(mut p, s)
}

fn set_name(mut p Part, s string) {
	p.name = s
}
'

const autofree_mut_if_guard_module_main_source = "module main

import os
import part

struct Holder {
mut:
	part ?part.Part
}

fn check(n int) {
	mut h := Holder{
		part: part.Part{
			name: 'a'.repeat(n)
		}
	}
	if mut p := h.part {
		p.set('b'.repeat(n))
		assert p.name == 'b'.repeat(n)
	}
	other := ['x'.repeat(n), 'y'.repeat(n)]
	assert other.len == 2
	assert (h.part or { part.Part{} }).name == 'a'.repeat(n)
}

fn main() {
	for _ in 0 .. 3 {
		check(os.args.len + 3)
	}
	println('ok')
}
"

// The method is in another module than the block, and calls a private function of that module.
fn test_autofree_mut_if_guard_module() {
	root := os.join_path(os.vtmp_dir(), 'autofree_mut_if_guard_module_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'part')) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'guard' }") or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), autofree_mut_if_guard_module_main_source) or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'part', 'part.v'), autofree_mut_if_guard_module_source) or {
		panic(err)
	}
	out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none', 'run',
		root])
	assert out.exit_code == 0, out.output
	assert out.output.contains('ok'), out.output
}

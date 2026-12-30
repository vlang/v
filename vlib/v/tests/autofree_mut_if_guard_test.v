import os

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

	// The block changes only its copy.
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
	assert (c.last or { Last{} }).tags == ['t'.repeat(n)]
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

fn test_autofree_mut_if_guard() {
	root := os.join_path(os.vtmp_dir(), 'autofree_mut_if_guard_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_mut_if_guard_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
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

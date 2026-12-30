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

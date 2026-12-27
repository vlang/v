import os

// `l << c` stores a clone of `c`, also if the struct has a reference field and a field with its own
// `clone()`, or if `c` is a loop variable that `if c is T` narrows. So the caller owns `list(c)`.
const autofree_append_reference_source = "struct Ref {
	n int
}

const one = Ref{1}

struct Name {
	text string
}

fn (n Name) clone() Name {
	return Name{n.text.clone()}
}

struct Column {
	id   string
	ref  &Ref = &one
	name Name
}

struct Other {
	id string
}

type Element = Column | Other | string

struct Number {
mut:
	p &int = unsafe { nil }
}

fn (v Number) clone() Number {
	return Number{unsafe { &int(memdup(v.p, int(sizeof(int)))) }}
}

fn (mut v Number) free() {
	unsafe { free(v.p) }
}

fn number(n int) Number {
	return Number{unsafe { &int(memdup(&n, int(sizeof(int)))) }}
}

type Choice = Number | int | string

// clone() copies the pointer of the source, so the pointer does not refer to the copy.
struct Link {
	name string
	ref  &Ref
}

fn (l Link) clone() Link {
	return Link{
		name: l.name.clone()
		ref:  l.ref
	}
}

fn links(l Link) []Link {
	mut all := []Link{}
	all << l
	return all
}

// Count is the number of copies of a Handle.
struct Count {
mut:
	n int
}

struct Handle {
mut:
	c &Count = unsafe { nil }
}

fn (h Handle) clone() Handle {
	mut c := unsafe { h.c }
	c.n++
	return Handle{c}
}

fn (mut h Handle) free() {
	h.c.n--
}

struct Box {
	handles map[string]Handle
}

fn boxes(b Box) []Box {
	mut all := []Box{}
	all << b
	return all
}

fn choices(c Choice) []Choice {
	mut l := []Choice{}
	l << c
	return l
}

struct Table {
	elements []Element
}

struct Keep {
mut:
	all []Column
}

fn list(c Column) []Column {
	mut l := []Column{}
	l << c
	return l
}

fn (t Table) columns() []Column {
	mut l := []Column{}
	for e in t.elements {
		if e is Column {
			l << e
		}
	}
	return l
}

fn (t Table) named(name string) []Column {
	mut l := []Column{}
	for e in t.elements {
		if e is Column && e.id == name {
			l << e
		}
	}
	return l
}

fn (t Table) twice() []Column {
	mut l := []Column{}
	for e in t.elements {
		if e is Column {
			l << e
			l << e
		}
	}
	return l
}

fn (t Table) texts() []string {
	mut l := []string{}
	for e in t.elements {
		if e is string {
			l << e
		}
	}
	return l
}

fn (t Table) keep(mut k Keep) []Column {
	mut l := []Column{}
	for e in t.elements {
		if e is Column {
			l << e
			k.all << e
		}
	}
	return l
}

fn size(columns []Column) int {
	mut n := 0
	for c in columns {
		n += c.id.len + c.name.text.len
	}
	return n
}

fn run(names []string) int {
	c := Column{
		id:   names[0].clone()
		name: Name{names[1].clone()}
	}
	mut n := list(c).len + size(list(c))
	t := Table{[Element(c), Other{names[0].clone()}, names[1].clone(),
		Column{
			id: names[1].clone()
		}]}
	n += t.columns().len + size(t.columns())
	n += size(t.named('aaa'))
	n += t.texts().len
	link := Link{names[1].clone(), &one}
	n += links(link).len + links(link)[0].name.len
	n += choices(Choice(5)).len + choices(Choice(names[0])).len
	return n
}

fn main() {
	names := ['a'.repeat(3), 'b'.repeat(4)]
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += run(names)
	}
	eprintln('END')
	mut k := Keep{}
	t := Table{[Element(Column{
		id: names[0].clone()
	})]}
	assert size(t.keep(mut k)) == 3 && size(t.twice()) == 6
	// A buffer that was freed too early is used again here.
	more := ['x'.repeat(3), 'y'.repeat(3), 'z'.repeat(4), 'w'.repeat(4)]
	assert more.len == 4 && size(k.all) == 3 && size(t.columns()) == 3
	v := number(7)
	c := choices(Choice(v))
	value := c[0]
	assert value is Number && unsafe { *value.p } == 7 && unsafe { *v.p } == 7
	mut count := &Count{}
	box := Box{
		handles: {
			'a': Handle{count}
		}
	}
	before := count.n
	for _ in 0 .. 3 {
		assert boxes(box).len == 1
	}
	assert count.n == before
	assert links(Link{'l'.repeat(2), &one})[0].ref == &one
	assert names == ['aaa', 'bbbb']
	assert total == 108
	println('ok')
}
"

fn test_autofree_frees_an_array_of_clones_with_references() {
	root := os.join_path(os.vtmp_dir(), 'autofree_append_ref_clone_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_append_reference_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		lines := out.output.all_after('BEGIN').all_before('END').split_into_lines()
		allocations := lines.filter(it.starts_with('_v_malloc') || it.starts_with('malloc_noscan')
			|| it.starts_with('vcalloc ')).len
		frees := lines.filter(it.contains('free ptr:')).len
		assert allocations > 0, '${jobs}: ${out.output}'
		assert frees == allocations, '${jobs}: ${frees} of ${allocations} freed'
	}
}

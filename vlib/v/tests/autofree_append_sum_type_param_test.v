import os

// `l << b` clones a parameter, also if its type has a sum type or its own `clone()`. The caller of the
// function must free the array that it returns.
const autofree_append_sum_type_param_source = "struct Text {
	text string
}

struct Many {
	names []string
	inner []Bound
}

struct Empty {}

type Data = Empty | Many | Text | int | string

struct Bound {
	data Data
	args []Bound
	op   string
}

struct Shared {
	text string
}

type Link = &Shared | Text

struct Linked {
	link Link
}

struct Keep {
mut:
	all []Bound
}

fn list(a Bound, b Bound, both bool) []Bound {
	mut l := []Bound{cap: 2}
	l << a
	if both {
		l << b
		l << a
	}
	return l
}

fn (mut k Keep) store(a Bound) []Bound {
	mut l := []Bound{}
	l << a
	k.all << a
	return l
}

fn datas(d Data) []Data {
	mut l := []Data{}
	l << d
	l << d
	return l
}

fn links(a Linked) []Linked {
	mut l := []Linked{}
	l << a
	return l
}

// Each copy of a Counted counts as one reference. The last free leaves none.
struct Counted {
	text string
	refs &int
}

fn (c Counted) clone() Counted {
	unsafe {
		*c.refs = *c.refs + 1
	}
	return Counted{c.text.clone(), c.refs}
}

fn (mut c Counted) free() {
	unsafe {
		*c.refs = *c.refs - 1
		c.text.free()
	}
}

type CountedData = Counted | Empty

struct CountedBound {
	data CountedData
	op   string
}

fn counted_list(a CountedBound, b CountedBound) []CountedBound {
	mut l := []CountedBound{}
	l << a
	l << b
	l << a
	return l
}

fn counted_size(b CountedBound) int {
	return match b.data {
		Counted { b.data.text.len + b.op.len }
		Empty { b.op.len }
	}
}

fn counted_total(names []string, refs &int) int {
	unsafe {
		*refs = *refs + 1
	}
	a := CountedBound{Counted{names[0].clone(), refs}, names[1].clone()}
	b := CountedBound{Empty{}, names[1].clone()}
	l := counted_list(a, b)
	mut n := counted_size(a) + counted_size(b)
	for i in 0 .. l.len {
		n += counted_size(l[i])
	}
	return n
}

fn size(b Bound) int {
	mut n := match b.data {
		Text { b.data.text.len }
		Many { b.data.names.len + b.data.inner.len }
		string { b.data.len }
		int { b.data }
		Empty { 0 }
	}
	for x in b.args {
		n += size(x)
	}
	return n + b.op.len
}

fn list_total(names []string) int {
	a := Bound{
		data: Text{names[0].clone()}
		op:   'op'
	}
	b := Bound{
		data: Many{names.clone(), [a]}
		args: [a, a]
	}
	mut n := 0
	for both in [true, false] {
		l := list(a, b, both)
		for x in l {
			n += size(x)
		}
		n += list(b, a, both).len
	}
	return n + size(a) + size(b)
}

fn store_total(names []string) int {
	a := Bound{
		data: Many{names.clone(), []Bound{}}
		op:   names[1].clone()
	}
	mut k := Keep{}
	l := k.store(a)
	m := k.store(a)
	return size(l[0]) + size(m[0]) + size(k.all[1]) + size(a)
}

fn data_total(names []string) int {
	d := Data(names[1].clone())
	l := datas(d)
	e := l[1]
	return l.len + (if e is string { e.len } else { 0 }) + (if d is string { d.len } else { 0 })
}

fn link_total(names []string) int {
	s := &Shared{names[0].clone()}
	a := Linked{Link(s)}
	l := links(a)
	first := l[0].link
	return s.text.len + (if first is &Shared { first.text.len } else { 0 })
}

fn main() {
	names := ['a'.repeat(3), 'b'.repeat(4)]
	eprintln('BEGIN')
	refs := 0
	mut total := 0
	for _ in 0 .. 3 {
		total += list_total(names) + store_total(names) + data_total(names) + counted_total(names, &refs)
	}
	eprintln('END')
	// A buffer that was freed too early is used again here.
	more := ['x'.repeat(3), 'y'.repeat(3), 'z'.repeat(4), 'w'.repeat(4)]
	assert more.len == 4
	assert names == ['aaa', 'bbbb']
	assert total == 339
	assert refs == 0
	// A clone of Link shares the struct that it refers to, so only the values count.
	assert link_total(names) == 6
	println('ok')
}
"

fn test_autofree_frees_a_returned_array_of_sum_type_parameters() {
	root := os.join_path(os.vtmp_dir(), 'autofree_append_sum_type_param_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_append_sum_type_param_source) or { panic(err) }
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

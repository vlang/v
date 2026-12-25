import os

// With -autofree, a field read through an `or` block from the result of a function
// that returns a loop value, which is a copy of the element, frees the result.
// A function can also return a view of its argument, such as `string.substr_unsafe`,
// so a result without a proof that it is a copy is not freed (the `view` region).
const autofree_owned_result_projection_source = "module main

struct Column {
	name string
	tags []string
}

struct Table {
	columns []Column
}

// The result is a copy of a loop value, which the function owns and returns.
fn (t Table) find(name string) ?Column {
	for col in t.columns {
		if col.name == name {
			return col
		}
	}
	return none
}

// A map value and an indexed array value are copies too, and so is a loop value returned
// next to a new one.
fn lookup(m map[string]Column, min int) ?Column {
	for _, col in m {
		if col.tags.len >= min && col.name != '' {
			return col
		}
	}
	return none
}

fn (t Table) at_or_new(n int) Column {
	for i, col in t.columns {
		if i == n {
			return col
		}
	}
	return Column{
		name: 'n'.repeat(n)
	}
}

struct View {
	s string
}

// The result shares the bytes of `s`, so it must not be freed.
fn view_of(s string) View {
	return View{
		s: unsafe { tos(s.str, 1) }
	}
}

fn tag_count(t Table, name string) int {
	return (t.find(name) or { return 0 }).tags.len
}

fn name_len(t Table, name string) int {
	n := (t.find(name) or { return 0 }).name
	return n.len
}

struct Item {
	name string
	kind int
}

struct Store {
mut:
	items map[string]Item
}

// The order of the declarations matters: the callee is lowered before its callers.
fn (s &Store) items_of(kind int) ![]Item {
	if kind < 0 {
		return error('bad kind')
	}
	mut out := []Item{}
	for _, item in s.items {
		if item.kind == kind {
			out << item
		}
	}
	out.sort(a.name < b.name)
	return out
}

fn (s &Store) looped(kind int) !int {
	mut n := 0
	for item in s.items_of(kind)! {
		n += item.name.len
	}
	return n
}

fn main() {
	t := Table{[Column{'a'.repeat(1), ['x'.repeat(2)]}, Column{'b'.repeat(1), []}]}
	mut n := 0
	eprintln('BEGIN scalar')
	for _ in 0 .. 3 {
		n += tag_count(t, 'a')
	}
	eprintln('END scalar')
	eprintln('BEGIN field')
	for _ in 0 .. 3 {
		n += name_len(t, 'b')
	}
	eprintln('END field')
	m2 := {
		'k': Column{'k'.repeat(1), ['z'.repeat(3)]}
	}
	mut k := 0
	eprintln('BEGIN others')
	for i in 0 .. 3 {
		k += (lookup(m2, 1) or { return }).name.len
		k += t.at_or_new(i).name.len
	}
	eprintln('END others')
	assert k == 7
	assert m2['k'].tags == ['zzz']
	src := '-12'.repeat(1)
	mut m := i64(0)
	eprintln('BEGIN view')
	for _ in 0 .. 3 {
		m += src.i64()
		m += src.substr_unsafe(1, src.len).clone().len
		m += view_of(src).s.len
	}
	eprintln('END view')
	mut s := Store{}
	for i in 0 .. 6 {
		s.items['k\${i}'] = Item{'name\${i}', i % 2}
	}
	mut looped := 0
	eprintln('BEGIN looped')
	for _ in 0 .. 3 {
		looped += s.looped(1) or { panic(err) }
	}
	eprintln('END looped')
	assert looped == 45
	assert m == -27
	assert src == '-12'
	assert t.columns[0].tags == ['xx']
	assert n == 6
	println(n)
	println('ok')
}
"

// None of these results is a proven copy: each one can share the storage of an argument,
// through a wrapper that has no `unsafe` block itself or through a changed loop value. The
// caller keeps them, so the argument must stay intact.
const autofree_shared_result_projection_source = "module main

struct View {
	s string
}

fn view_of(s string) View {
	return View{
		s: unsafe { tos(s.str, 3) }
	}
}

fn outer(s string) View {
	return view_of(s)
}

fn outer_ref(s &string) View {
	return view_of(*s)
}

fn outer_local(s string) ?View {
	v := view_of(s)
	return v
}

fn outer_loop(s string) View {
	for _ in 0 .. 1 {
		v := view_of(s)
		return v
	}
	return View{}
}

fn first_opt[T](x []T) ?T {
	if x.len == 0 {
		return none
	}
	return x[0]
}

fn first_or(a []View) View {
	return first_opt[View](a) or { View{} }
}

struct Views {
	items []View
}

// The loop variable refers to the element.
fn (mut v Views) first_mut() View {
	for mut item in v.items {
		return item
	}
	return View{}
}

// The loop value is copied, but the other return gives a view.
fn (v Views) find_or_view(s string, i int) View {
	for item in v.items {
		if item.s.len == i {
			return item
		}
	}
	return view_of(s)
}

// One element is a view, so the array does not own all of them.
fn (v Views) with_view(s string) []View {
	mut out := []View{}
	for item in v.items {
		out << item
	}
	out << view_of(s)
	return out
}

// Each loop value is appended more than once.
fn (v Views) repeated() []View {
	mut out := []View{}
	for item in v.items {
		for _ in 0 .. 2 {
			out << item
		}
	}
	return out
}

fn main() {
	src := 'abcdef'.repeat(2)
	mut views := Views{[View{'v'.repeat(4)}]}
	mut n := 0
	eprintln('BEGIN shared')
	for _ in 0 .. 3 {
		n += outer(src).s.len
		n += outer_ref(&src).s.len
		n += (outer_local(src) or { return }).s.len
		n += outer_loop(src).s.len
		n += first_or(views.items).s.len
		n += views.first_mut().s.len
		n += views.find_or_view(src, 4).s.len
		n += views.find_or_view(src, 5).s.len
		for item in views.with_view(src) {
			n += item.s.len
		}
		for item in views.repeated() {
			n += item.s.len
		}
		n += views.with_view(src).len + views.repeated().len
	}
	eprintln('END shared')
	assert views.items[0].s == 'vvvv'
	println('\${n} \${src}')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_owned_result_projection() {
	root := os.join_path(os.vtmp_dir(), 'autofree_owned_result_projection_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_owned_result_projection_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['scalar', 'field', 'others', 'view', 'looped'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

fn test_autofree_shared_result_projection_is_kept() {
	root := os.join_path(os.vtmp_dir(), 'autofree_shared_result_projection_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_shared_result_projection_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('138 abcdefabcdef'), out.output
		// The loop only reads its arguments, so it cannot free more than it allocates.
		r := region(out.output, 'shared')
		allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
			|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
		assert r.count('free ptr:') <= allocs, '${jobs}: ${out.output}'
	}
}

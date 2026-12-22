import os

// With -autofree, a field read through an `or` block from the result of a function
// that returns an owned value, such as a copy of a loop value, frees the result.
// A function with an `unsafe` block can return a view of its argument, such as
// `string.substr_unsafe`, so its result is not freed (the `view` region).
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
		for name in ['scalar', 'field', 'view', 'looped'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

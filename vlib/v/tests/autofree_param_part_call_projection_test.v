import os

// With -autofree, a method that returns a part of its by-value receiver
// (`return t.columns[i]`) returns a copy, which shares only reference fields. A field
// read from that result through an `or` block, such as
// `(t.column(name) or { return none }).typ`, frees the copy.
const autofree_param_part_call_projection_source = "module main

struct Type {
	size int
	cs   string
}

struct Extra {
	v int
}

// The copy that `column` returns shares `ex` with the table.
struct Column {
	name string
	typ  Type
	ex   ?&Extra
}

struct Table {
	columns []Column
}

fn (t Table) column(name string) !Column {
	for i in 0 .. t.columns.len {
		if name == t.columns[i].name {
			return t.columns[i]
		}
	}
	return error('no column \${name}')
}

// Both return paths give the caller a value of its own.
fn (t Table) column_or_new(i int) Column {
	if i < t.columns.len {
		return t.columns[i]
	}
	return Column{
		name: 'c'.repeat(i)
	}
}

// A clone() defines what a copy of a type with a custom free() owns.
struct Handle {
	name string
	ex   &Extra
}

fn (h &Handle) clone() Handle {
	return Handle{h.name.clone(), &Extra{h.ex.v}}
}

fn (h &Handle) free() {
	unsafe {
		h.name.free()
		free(h.ex)
	}
}

struct Handles {
	items []Handle
}

fn (h Handles) get(i int) Handle {
	return h.items[i]
}

fn type_sizes(t Table, names []string) ?int {
	mut n := 0
	for name in names {
		typ := (t.column(name) or { return none }).typ
		n += typ.size + typ.cs.len
	}
	return n
}

fn main() {
	t := Table{[Column{'a'.repeat(1), Type{1, 'x'.repeat(2)}, &Extra{3}},
		Column{'b'.repeat(1), Type{2, 'y'.repeat(2)}, none}]}
	names := ['a', 'b']
	mut n := 0
	eprintln('BEGIN field')
	for _ in 0 .. 2 {
		n += type_sizes(t, names) or { 0 }
	}
	eprintln('END field')
	eprintln('BEGIN mixed')
	for i in 0 .. 4 {
		name := t.column_or_new(i).name
		assert name.len == if i < 2 { 1 } else { i }
	}
	eprintln('END mixed')
	h := Handles{[Handle{'h'.repeat(3), &Extra{4}}]}
	eprintln('BEGIN handle')
	for _ in 0 .. 2 {
		name := h.get(0).name
		assert name == 'hhh'
	}
	eprintln('END handle')
	assert h.items[0].name == 'hhh' && h.items[0].ex.v == 4
	assert t.columns[0].typ.cs == 'xx' && t.columns[1].name == 'b'
	if ex := t.columns[0].ex {
		assert ex.v == 3
	}
	assert n == 14
	println(n)
	println('ok')
}
"

// A copy that shares a reference cannot be freed when a custom free() releases what the
// reference points to. Neither can a result that is a view on another return path.
// The caller keeps these results; the table must stay intact.
const autofree_param_part_call_kept_source = "module main

struct Res {
	s string
}

struct A {
	name string
	res  &Res
}

fn (a &A) free() {
	unsafe {
		a.name.free()
		a.res.s.free()
		free(a.res)
	}
}

struct Table {
	items []A
}

fn (t Table) get(i int) !A {
	if i < t.items.len {
		return t.items[i]
	}
	return error('no item')
}

struct Holder {
	res &Res
}

fn (h &Holder) free() {
	unsafe {
		h.res.s.free()
		free(h.res)
	}
}

struct Nested {
	name string
	h    Holder
}

struct NestedTable {
	items []Nested
}

fn (t NestedTable) get(i int) Nested {
	return t.items[i]
}

struct Col {
	name string
}

struct Mixed {
	cols []Col
	buf  []u8
}

fn (t Mixed) view(i int) Col {
	if i < t.cols.len {
		return t.cols[i]
	}
	return Col{
		name: unsafe { tos(t.buf.data, t.buf.len) }
	}
}

fn custom_free() {
	t := Table{[A{'a'.repeat(3), &Res{'r'.repeat(3)}}]}
	eprintln('BEGIN custom')
	for _ in 0 .. 2 {
		name := (t.get(0) or { return }).name
		other := t.get(0) or { return }.name
		assert name == 'aaa' && other == 'aaa'
	}
	eprintln('END custom')
	assert t.items[0].name + t.items[0].res.s == 'aaarrr'
}

fn nested_free() {
	t := NestedTable{[Nested{'b'.repeat(3), Holder{&Res{'s'.repeat(3)}}}]}
	eprintln('BEGIN nested')
	for _ in 0 .. 2 {
		name := t.get(0).name
		assert name == 'bbb'
	}
	eprintln('END nested')
	assert t.items[0].name + t.items[0].h.res.s == 'bbbsss'
}

fn mixed_return() {
	t := Mixed{[Col{'c'.repeat(3)}], 'view'.bytes()}
	eprintln('BEGIN mixed')
	for i in 0 .. 4 {
		name := t.view(i % 2).name
		assert name == if i % 2 == 0 { 'ccc' } else { 'view' }
	}
	eprintln('END mixed')
	assert t.cols[0].name == 'ccc' && t.buf.bytestr() == 'view'
}

fn main() {
	custom_free()
	nested_free()
	mixed_return()
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn allocations(output string) int {
	return output.split_into_lines().filter(it.starts_with('_v_malloc')
		|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
}

fn test_autofree_param_part_call_projection() {
	root := os.join_path(os.vtmp_dir(), 'autofree_param_part_call_projection_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_param_part_call_projection_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['field', 'mixed', 'handle'] {
			r := region(out.output, name)
			allocs := allocations(r)
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

fn test_autofree_param_part_call_projection_keeps_shared_storage() {
	root := os.join_path(os.vtmp_dir(), 'autofree_param_part_call_kept_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_param_part_call_kept_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['custom', 'nested', 'mixed'] {
			// The loop only reads the table, so it cannot free more than it allocates.
			r := region(out.output, name)
			allocs := allocations(r)
			assert allocs > 0, out.output
			assert r.count('free ptr:') <= allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

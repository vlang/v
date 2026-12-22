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
	assert t.columns[0].typ.cs == 'xx' && t.columns[1].name == 'b'
	if ex := t.columns[0].ex {
		assert ex.v == 3
	}
	assert n == 14
	println(n)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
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
		for name in ['field'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

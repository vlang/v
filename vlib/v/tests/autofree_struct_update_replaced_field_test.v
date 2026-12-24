import os

// With -autofree, a struct update frees the copy of a field that it replaces, also when the new
// value reads the old one, and when the base is the result of a call.
const autofree_struct_update_replaced_field_source = "import os

struct Column {
	name string
	typ  string
}

struct Id {
	name   string
	schema string
}

struct Table {
	id   Id
	rows int
}

fn (t Table) clone() Table {
	return Table{Id{t.id.name.clone(), t.id.schema.clone()}, t.rows}
}

fn new_table(n int) Table {
	return Table{Id{'n'.repeat(n), 's'.repeat(n)}, n}
}

fn resolve(s string) !string {
	if s.len < 3 {
		return error('short')
	}
	return s + '?'
}

fn same(s string) string {
	return s
}

fn length(columns []Column) int {
	mut total := 0
	for column in columns {
		c := Column{
			...column
			typ: 'z'.repeat(column.typ.len)
		}
		total += c.typ.len
	}
	return total
}

fn concat(columns []Column) int {
	mut total := 0
	for column in columns {
		c := Column{
			...column
			typ: column.typ + '!'
		}
		total += c.typ.len
	}
	return total
}

fn call(columns []Column) !int {
	mut total := 0
	for column in columns {
		c := Column{
			...column
			typ: resolve(column.typ)!
		}
		total += c.typ.len
	}
	return total
}

fn read_later(columns []Column, names []string) int {
	mut total := 0
	for column in columns {
		c := Column{
			...column
			typ: column.typ + '!'
		}
		if column.typ.len == 0 || column.typ in names || column.typ == 'x' {
			break
		}
		total += c.typ.len
	}
	return total
}

// The new value can be the old one, so the update must not free it.
fn kept(columns []Column) []Column {
	mut out := []Column{}
	for column in columns {
		out << Column{
			...column
			typ: same(column.typ)
		}
	}
	for column in columns {
		out << Column{
			...column
			typ:  column.name
			name: column.typ
		}
	}
	return out
}

fn main() {
	n := os.args.len + 5
	columns := [Column{'a'.repeat(n), 'b'.repeat(n)}, Column{'c'.repeat(n), 'd'.repeat(n)}]
	table := new_table(n)
	names := ['q', 'r']
	mut total := 0
	eprintln('BEGIN length')
	for _ in 0 .. 3 {
		total += length(columns)
	}
	eprintln('END length')
	eprintln('BEGIN concat')
	for _ in 0 .. 3 {
		total += concat(columns)
	}
	eprintln('END concat')
	eprintln('BEGIN call')
	for _ in 0 .. 3 {
		total += call(columns) or { 0 }
	}
	eprintln('END call')
	eprintln('BEGIN later')
	for _ in 0 .. 3 {
		total += read_later(columns, names)
	}
	eprintln('END later')
	eprintln('BEGIN base')
	for _ in 0 .. 3 {
		t := Table{
			...table.clone()
			id: Id{'x'.repeat(n), 'y'.repeat(n)}
		}
		u := Table{
			...new_table(n)
			id: Id{'x'.repeat(n), 'y'.repeat(n)}
		}
		total += t.id.name.len + u.id.schema.len
	}
	eprintln('END base')
	assert total == 6 * n + 3 * 6 * (n + 1) + 6 * n, '\${total}'
	out := kept(columns)
	assert out[0] == columns[0] && out[1] == columns[1]
	assert out[3] == Column{'d'.repeat(n), 'c'.repeat(n)}
	assert columns[0] == Column{'a'.repeat(n), 'b'.repeat(n)}
	assert table.id == Id{'n'.repeat(n), 's'.repeat(n)}
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_struct_update_replaced_field() {
	root := os.join_path(os.vtmp_dir(), 'autofree_struct_update_replaced_field_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_struct_update_replaced_field_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['length', 'concat', 'call', 'later', 'base'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

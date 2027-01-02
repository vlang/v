import os

// A local has its own copy of a part of a guard variable and of a value that `?T(...)` wraps.
const autofree_guard_element_source = "struct Table {
	rows  [][]int
	names []string
}

struct Holder {
	table Table
}

fn double(text string) string {
	return text.repeat(2)
}

fn use_guard(option ?Table, index int) {
	mut row := []int{}
	mut name := double('q')
	mut names := []string{}
	if table := option {
		row = table.rows[index]
		name = table.names[index]
		names = table.names
	}
	assert row.len == 2 - index
	assert name == if index == 0 { 'aa' } else { 'bb' }
	assert names == ['aa', 'bb']
}

fn use_map_guard(tables map[string]Table) {
	mut row := []int{}
	if table := tables['t'] {
		row = table.rows[0]
	}
	assert row.len == 2 && row[1] == 2
	if table := tables['none'] {
		row = table.rows[1]
	}
	assert row.len == 2 && row[1] == 2
}

fn use_wrapped(table Table, holder Holder, tables []Table) {
	first := ?Table(table)
	if value := first {
		assert value.names[0] == 'aa'
	}
	second := ?Table(holder.table)
	if value := second {
		assert value.names[1] == 'bb'
	}
	third := ?Table(tables[0])
	if value := third {
		assert value.rows[1][0] == 3
	}
	mut fourth := ?Table(none)
	fourth = ?Table(table)
	assert fourth != none
}

fn wrapped(table Table) ?Table {
	option := ?Table(table)
	return option
}

fn use_returned(table Table) {
	result := wrapped(table) or { Table{} }
	assert result.names == ['aa', 'bb']
}

fn main() {
	table := Table{
		rows:  [[1, 2], [3]]
		names: [double('a'), double('b')]
	}
	holder := Holder{table}
	tables := [table]
	table_map := {
		't': table
	}
	option := ?Table(table)
	eprintln('BEGIN guard')
	use_guard(option, 0)
	use_guard(option, 1)
	eprintln('END guard')
	eprintln('BEGIN map_guard')
	use_map_guard(table_map)
	use_map_guard(table_map)
	eprintln('END map_guard')
	eprintln('BEGIN wrapped')
	use_wrapped(table, holder, tables)
	use_wrapped(table, holder, tables)
	eprintln('END wrapped')
	eprintln('BEGIN returned')
	use_returned(table)
	use_returned(table)
	eprintln('END returned')
	assert table.rows == [[1, 2], [3]] && table.names == ['aa', 'bb']
	assert holder.table.names == ['aa', 'bb'] && tables[0].names == ['aa', 'bb']
	assert table_map['t'].rows[0] == [1, 2]
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_guard_element() {
	root := os.join_path(os.vtmp_dir(), 'autofree_guard_element_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_guard_element_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['guard', 'map_guard', 'wrapped', 'returned'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

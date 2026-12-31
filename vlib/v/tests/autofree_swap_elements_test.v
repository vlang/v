import os

// A swap of elements or fields moves the values, so nothing is copied or lost.
const autofree_swap_elements_source = "struct Row {
mut:
	name string
	tags []string
	next int
}

struct Table {
mut:
	rows  []Row
	first string
	last  string
}

fn double(text string) string {
	return text.repeat(2)
}

fn reverse(mut list []string) {
	for i in 0 .. list.len / 2 {
		list[i], list[list.len - 1 - i] = list[list.len - 1 - i], list[i]
	}
}

fn (mut table Table) flip() {
	table.first, table.last = table.last, table.first
	table.rows[0], table.rows[1] = table.rows[1], table.rows[0]
	table.rows[0].tags[0], table.rows[1].tags[0] = table.rows[1].tags[0], table.rows[0].tags[0]
}

fn use_elements() {
	mut list := [double('a'), double('b'), double('c')]
	reverse(mut list)
	assert list[0] == 'cc' && list[1] == 'bb' && list[2] == 'aa'
	list[0], list[1], list[2] = list[1], list[2], list[0]
	assert list[0] == 'bb' && list[1] == 'aa' && list[2] == 'cc'
	i, j := 1, 1
	list[i], list[j] = list[j], list[i]
	assert list[1] == 'aa'
}

fn use_fields() {
	mut table := Table{
		rows:  [Row{double('p'), [double('x')], 0}, Row{double('q'), [double('y')], 0}]
		first: double('f')
		last:  double('l')
	}
	table.flip()
	assert table.first == 'll' && table.last == 'ff'
	assert table.rows[0].name == 'qq' && table.rows[1].name == 'pp'
	assert table.rows[0].tags[0] == 'xx' && table.rows[1].tags[0] == 'yy'
}

// The second target is another row after the first assignment.
fn use_changed_index() {
	mut rows := [Row{double('p'), [], 1}, Row{double('q'), [], 2}, Row{double('r'), [], 0}]
	rows[0], rows[rows[0].next] = rows[rows[0].next], rows[0]
	for row in rows {
		assert row.name.len == 2
	}
}

fn main() {
	eprintln('BEGIN elements')
	use_elements()
	eprintln('END elements')
	eprintln('BEGIN fields')
	use_fields()
	eprintln('END fields')
	use_changed_index()
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_swap_elements() {
	root := os.join_path(os.vtmp_dir(), 'autofree_swap_elements_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_swap_elements_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['elements', 'fields'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

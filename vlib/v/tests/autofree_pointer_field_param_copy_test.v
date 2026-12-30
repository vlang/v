import os

// A function that returns its parameter or a new value returns a copy of the parameter.
const autofree_pointer_field_param_copy_source = "struct Keys {
	n int
}

struct Row {
	keys   &Keys
	values []string
}

fn row(mut keys Keys, n int) Row {
	return Row{
		keys:   unsafe { &keys }
		values: ['row \${n}']
	}
}

fn filter(size ?int, rows []Row) ![]Row {
	n := size or { return rows }
	mut result := []Row{}
	for r in rows {
		if r.values.len == n {
			result << r
		}
	}
	return result
}

fn find(r Row, n int) ?Row {
	if n == 1 {
		return none
	}
	return r
}

fn use_filter(rows []Row) {
	a := filter(none, rows) or { return }
	b := filter(1, rows) or { return }
	assert a[0].values == b[0].values
}

fn use_find(r Row) {
	for n in 0 .. 3 {
		if found := find(r, n) {
			assert found.values[0] == r.values[0]
		}
	}
}

fn run(rows []Row) {
	eprintln('BEGIN filter')
	use_filter(rows)
	eprintln('END filter')
	eprintln('BEGIN find')
	use_find(rows[0])
	eprintln('END find')
}

fn main() {
	mut keys := &Keys{5}
	rows := [row(mut keys, 1), row(mut keys, 2)]
	for _ in 0 .. 3 {
		run(rows)
		// This reuses storage that was freed by mistake.
		other := ['x'.repeat(5), 'y'.repeat(5)]
		assert other.len == 2
		assert rows.map(it.values[0]) == ['row 1', 'row 2']
		assert rows[0].keys.n == 5
	}
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_pointer_field_param_copy() {
	root := os.join_path(os.vtmp_dir(), 'autofree_pointer_field_param_copy_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_pointer_field_param_copy_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['filter', 'find'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

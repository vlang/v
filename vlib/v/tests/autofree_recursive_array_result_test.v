import os

// The caller frees an array that a recursive function builds from copies.
const autofree_recursive_array_result_source = "struct Row {
	name string
	tags []string
}

struct Store {
mut:
	kept []Row
}

fn row(name string) Row {
	return Row{
		name: name.repeat(3)
		tags: [name.repeat(5)]
	}
}

fn find(rows []Row, n int) []Row {
	mut found := []Row{}
	found << rows[n]
	if n > 0 {
		found << find(rows, n - 1)
	}
	return found
}

fn find_local(rows []Row, n int) []Row {
	mut found := []Row{}
	first := rows[n]
	found << first
	if n > 0 {
		found << find_local(rows, n - 1)
	}
	return found
}

fn (mut s Store) keep(rows []Row, n int) []Row {
	mut found := []Row{}
	found << rows[n]
	if n > 0 {
		inner := s.keep(rows, n - 1)
		s.kept << inner
		found << inner
	}
	return found
}

fn use_find(rows []Row) {
	found := find(rows, 1)
	assert found.len == 2
}

fn use_find_local(rows []Row) {
	found := find_local(rows, 1)
	assert found.len == 2
}

fn run(rows []Row) {
	eprintln('BEGIN find')
	use_find(rows)
	eprintln('END find')
	eprintln('BEGIN local')
	use_find_local(rows)
	eprintln('END local')
}

fn main() {
	rows := [row('a'), row('b')]
	run(rows)
	mut s := Store{}
	for _ in 0 .. 3 {
		found := s.keep(rows, 1)
		assert found.map(it.name) == ['bbb', 'aaa']
		assert find(rows, 1).map(it.tags[0]) == ['bbbbb', 'aaaaa']
		// This reuses storage that was freed by mistake.
		other := ['x'.repeat(3), 'y'.repeat(5)]
		assert other.len == 2
	}
	assert s.kept.map(it.name) == ['aaa', 'aaa', 'aaa']
	assert s.kept.map(it.tags[0]) == ['aaaaa', 'aaaaa', 'aaaaa']
	assert rows.map(it.name) == ['aaa', 'bbb']
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_recursive_array_result() {
	root := os.join_path(os.vtmp_dir(), 'autofree_recursive_array_result_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_recursive_array_result_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['find', 'local'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

import os

// With -autofree, a recursive function that returns an array of copied elements
// owns the array and its elements, so its callers free them.
const autofree_recursive_append_return_source = "struct Row {
	name string
}

fn rows(all []Row, n int) []Row {
	mut found := []Row{}
	found << all[n]
	if n > 0 {
		found << rows(all, n - 1)
	}
	return found
}

fn rows_append_after(all []Row, n int) []Row {
	mut found := []Row{}
	if n > 0 {
		found << rows_append_after(all, n - 1)
	}
	found << all[n]
	return found
}

fn main() {
	all := [Row{
		name: 'a'.repeat(3)
	}, Row{
		name: 'b'.repeat(3)
	}]
	eprintln('BEGIN recursive')
	for _ in 0 .. 5 {
		found := rows(all, 1)
		assert found.len == 2
		assert found[0].name == 'b'.repeat(3)
		assert found[1].name == 'a'.repeat(3)
		after := rows_append_after(all, 1)
		assert after.len == 2
		assert after[0].name == 'a'.repeat(3)
		assert after[1].name == 'b'.repeat(3)
		println(found.len)
	}
	eprintln('END recursive')
	assert all[0].name == 'a'.repeat(3)
	assert all[1].name == 'b'.repeat(3)
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_frees_array_of_recursive_function() {
	root := os.join_path(os.vtmp_dir(), 'autofree_recursive_append_return_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_recursive_append_return_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('2\n'), out.output
		r := region(out.output, 'recursive')
		allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
			|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
		assert allocs > 0, out.output
		assert r.count('free ptr:') == allocs, '${jobs}: ${out.output}'
	}
}

import os

// A string slice is a new string (substr allocates), so appending it moves it
// into the array instead of cloning it, which leaked the slice. builtin split()
// appends its last part this way.
const autofree_append_string_slice_source = 'fn tails(s string) int {
	mut a := []string{cap: 4}
	a << s[2..]
	a << s[..3]
	a << s#[1..4]
	return a.len
}

fn last_part(s string) int {
	parts := s.split(".")
	return parts.len
}

fn main() {
	s := "abcdef".repeat(2)
	eprintln("BEGIN tails")
	assert tails(s) == 3
	eprintln("END tails")
	d := "ab.cd.ef".repeat(2)
	eprintln("BEGIN split")
	assert last_part(d) == 5
	eprintln("END split")
}
'

fn frees_in(output string, name string) int {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n').count('free ptr:')
}

fn allocs_in(output string, name string) int {
	assert output.contains('BEGIN ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n').split_into_lines().filter(it.starts_with('_v_malloc') || it.starts_with('malloc_noscan')).len
}

fn test_autofree_append_string_slice_moves_it() {
	root := os.join_path(os.vtmp_dir(), 'autofree_append_string_slice_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_append_string_slice_source)!
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		for name in ['tails', 'split'] {
			assert frees_in(out.output, name) == allocs_in(out.output, name), '${jobs} ${name}: ${out.output}'
		}
	}
}

import os

// `s.runes().len` reads only the length of the array that `runes()` returns,
// so the array is a temporary that is freed after the read, as the array from
// `s.bytes()` is.
const autofree_runes_len_source = "fn runes_len(s string) bool {
	return s.runes().len > 1
}

fn bytes_len(s string) bool {
	return s.bytes().len > 1
}

fn main() {
	s := 'abc'
	eprintln('BEGIN runes')
	assert runes_len(s)
	eprintln('END runes')
	eprintln('BEGIN bytes')
	assert bytes_len(s)
	eprintln('END bytes')
}
"

fn test_autofree_frees_runes_temporary() {
	root := os.join_path(os.vtmp_dir(), 'autofree_runes_len_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_runes_len_source)!
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-d', 'trace_free', 'run', source])
	assert out.exit_code == 0, out.output
	for region in ['runes', 'bytes'] {
		assert out.output.contains('BEGIN ${region}\n'), out.output
		assert out.output.contains('END ${region}\n'), out.output
		trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
		assert trace.count('free ptr:') == 1, '${region}: ${out.output}'
	}
}

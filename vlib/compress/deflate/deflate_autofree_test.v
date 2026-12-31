module deflate

import os

fn test_one_shot_compression_frees_scratch_tables() {
	root := os.join_path(os.vtmp_dir(), 'deflate_autofree_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import compress.deflate

fn main() {
	data := "hello hello hello".bytes()
	for level in [0, 6] {
		eprintln("BEGIN \${level}")
		out := deflate.compress(data, level: level)!
		eprintln("END \${level}")
		assert out.len > 0
		assert !out.flags.has(.is_slice)
		eprintln("BEGIN GZIP \${level}")
		gz := deflate.compress(data, format: .gzip, level: level)!
		eprintln("END GZIP \${level}")
		assert gz.len > 0
		assert !gz.flags.has(.is_slice)
		assert data[0] == `h`
	}
}
')!
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-d', 'trace_free', 'run', source])
	assert out.exit_code == 0, out.output
	for level in [0, 6] {
		begin := 'BEGIN ${level}\n'
		end := 'END ${level}\n'
		assert out.output.contains(begin), out.output
		assert out.output.contains(end), out.output
		// The constructor allocates at least fourteen scratch arrays, even at level 0.
		// The one-shot call must release at least those buffers before returning.
		assert out.output.all_after(begin).all_before(end).count('free ptr:') >= 14, out.output
		gzip_begin := 'BEGIN GZIP ${level}\n'
		gzip_end := 'END GZIP ${level}\n'
		assert out.output.contains(gzip_begin), out.output
		assert out.output.contains(gzip_end), out.output
		gzip_trace := out.output.all_after(gzip_begin).all_before(gzip_end)
		assert gzip_trace.count('free ptr:') >= 14, out.output
	}
}

import os

const autofree_deflate_compressor_source = "import compress.gzip

fn main() {
	for _ in 0 .. 3 {
		data := gzip.compress('hello hello hello'.bytes())!
		println(data.len)
	}
}
"

// One-shot deflate/gzip compression must free the scratch tables of its
// compressor under -autofree (#35993).
fn test_autofree_deflate_frees_compressor_tables() {
	root := os.join_path(os.vtmp_dir(), 'autofree_deflate_compressor_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_deflate_compressor_source)!
	mut args := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-autofree', '-gc', 'none',
		'-d', 'trace_free', '-d', 'trace_malloc']
	$if windows {
		args << '-cc'
		args << 'gcc'
	}
	args << 'run'
	args << source
	out := os.exec(args)
	assert out.exit_code == 0, out.output
	assert out.output.contains('27'), out.output
	assert out.output.count('free ptr:') >= 90, 'expected compressor tables to be freed: ${out.output}'
}

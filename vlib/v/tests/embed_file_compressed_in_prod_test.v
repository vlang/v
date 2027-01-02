import os

// A -prod build stores a compressed `$embed_file` payload in the program. Without an import of
// v.embed_file in the sources, the decoders were not registered, and reading the file panicked.
fn test_a_compressed_file_is_readable_in_a_prod_build() {
	dir := os.join_path(os.vtmp_dir(), 'embed_file_compressed_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	text := 'the same line again\n'.repeat(200)
	os.write_file(os.join_path(dir, 'data.txt'), text)!
	source := os.join_path(dir, 'main.v')
	os.write_file(source, "const zipped = \$embed_file('data.txt', .zlib)
const text = zipped.to_string()

fn main() {
	print(text)
	print(\$embed_file('data.txt', .gzip).to_string())
}
")!
	program := os.join_path(dir, 'program')
	build := os.exec([@VEXE, '-prod', '-o', program, source])
	assert build.exit_code == 0, build.output
	run := os.exec([program])
	assert run.exit_code == 0, run.output
	assert run.output == text + text
}

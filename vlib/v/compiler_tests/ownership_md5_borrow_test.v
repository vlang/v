import os

fn test_ownership_md5_hexhash_borrows_owned_strings() {
	root := os.join_path(os.vtmp_dir(), 'ownership_md5_borrow_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import crypto.md5

fn main() {
	text := "one".to_owned()
	assert md5.hexhash(text) == "f97c5d29941bfb1b2fdab0874906ab82"
	assert text == "one"
	assert md5.hexhash(text) == "f97c5d29941bfb1b2fdab0874906ab82"
}
')!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'none', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
	}
}

import os

fn test_ownership_sha256_hexhash_borrows_owned_strings() {
	root := os.join_path(os.vtmp_dir(), 'ownership_sha256_borrow_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import crypto.sha256

fn main() {
	text := "one".to_owned()
	assert sha256.hexhash(text) == "7692c3ad3540bb803c020b3aee66cd8887123234ea0c6e7143c0add73ff431ed"
	assert text == "one"
	assert sha256.hexhash(text) == "7692c3ad3540bb803c020b3aee66cd8887123234ea0c6e7143c0add73ff431ed"
}
')!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'none', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
	}
}

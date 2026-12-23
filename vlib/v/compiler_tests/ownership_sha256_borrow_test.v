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
	modes := [['-no-parallel'], []string{}]
	mut jobs := []thread os.Result{}
	for i, mode in modes {
		output := os.join_path(root, 'program_${i}')
		jobs << spawn os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'none', ...mode, '-o', output,
			'run', source])
	}
	results := jobs.wait()
	for i, out in results {
		assert out.exit_code == 0, '${modes[i]}: ${out.output}'
	}
}

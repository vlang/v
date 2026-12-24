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

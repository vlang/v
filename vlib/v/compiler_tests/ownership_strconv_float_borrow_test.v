import os

fn test_ownership_strconv_float_parsers_borrow_owned_strings() {
	root := os.join_path(os.vtmp_dir(), 'ownership_strconv_float_borrow_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import strconv

fn main() {
	text := "1.5".to_owned()
	assert strconv.atof64(text)! == 1.5
	assert text == "1.5"
	quick := "2.5".to_owned()
	assert strconv.atof_quick(quick) == 2.5
	assert quick == "2.5"
	bad := "invalid".to_owned()
	if _ := strconv.atof64(bad) {
		panic("expected a parse error")
	}
	assert bad == "invalid"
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

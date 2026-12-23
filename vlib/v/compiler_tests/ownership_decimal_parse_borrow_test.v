import os

fn test_ownership_decimal_parser_borrows_owned_strings() {
	root := os.join_path(os.vtmp_dir(), 'ownership_decimal_parse_borrow_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import math.decimal

fn main() {
	text := "123.45".to_owned()
	value := decimal.from_string(text)!
	assert text == "123.45"
	assert value.str() == "123.45"
	assert decimal.from_string(text)!.str() == "123.45"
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

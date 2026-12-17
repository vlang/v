import os

fn test_ownership_big_integer_parser_borrows_owned_strings() {
	root := os.join_path(os.vtmp_dir(), 'ownership_big_parse_borrow_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import math.big

fn main() {
	text := "12345678901234567890".to_owned()
	value := big.integer_from_string(text)!
	assert text == "12345678901234567890"
	assert value.str() == "12345678901234567890"
	assert big.integer_from_string(text)!.str() == "12345678901234567890"
}
')!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'none', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
	}
}

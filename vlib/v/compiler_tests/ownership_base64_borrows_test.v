import os

fn test_ownership_base64_preserves_inputs() {
	root := os.join_path(os.vtmp_dir(), 'ownership_base64_borrows_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import encoding.base64

fn main() {
	data := "b25l".to_owned()
	decoded := base64.decode(data)
	assert data == "b25l"
	assert base64.decode(data) == decoded
	assert decoded == [u8(111), 110, 101]
	assert base64.encode(decoded) == "b25l"
	assert base64.encode(decoded) == "b25l"
	assert decoded.len == 3
	empty := []u8{}
	assert base64.encode(empty) == ""
	assert empty.len == 0
	empty_text := "".to_owned()
	assert base64.decode(empty_text).len == 0
	assert empty_text.len == 0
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

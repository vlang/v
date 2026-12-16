import os

fn test_ownership_hex_preserves_inputs() {
	root := os.join_path(os.vtmp_dir(), 'ownership_hex_borrows_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import encoding.hex

fn main() {
	data := "0x0102ab".to_owned()
	decoded := hex.decode(data)!
	assert data == "0x0102ab"
	assert hex.encode(decoded) == "0102ab"
	assert hex.encode(decoded, uppercase: true, with_prefix: "0x") == "0x0102AB"
	assert decoded == [u8(1), 2, 171]
	empty := []u8{}
	assert hex.encode(empty) == ""
	assert empty.len == 0
	invalid := "xx".to_owned()
	hex.decode(invalid) or { assert err.msg().contains("invalid hex char") }
	assert invalid == "xx"
}
')!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'none', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
	}
}

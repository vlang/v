import os

fn test_ownership_crc32_borrows_owned_bytes() {
	root := os.join_path(os.vtmp_dir(), 'ownership_crc32_borrow_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import hash.crc32

fn main() {
	data := [u8(1), 2, 3]
	assert crc32.sum(data) == u32(0x55bc801d)
	assert data == [u8(1), 2, 3]
	assert crc32.sum(data) == u32(0x55bc801d)
}
')!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'none', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
	}
}

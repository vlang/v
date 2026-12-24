import os

fn test_ownership_binary_readers_preserve_input() {
	root := os.join_path(os.vtmp_dir(), 'ownership_binary_reader_borrows_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import encoding.binary

fn main() {
	data := [u8(1), 2, 3, 4, 5, 6, 7, 8]
	assert binary.big_endian_u16(data) == 0x0102
	assert binary.big_endian_u16_at(data, 2) == 0x0304
	assert binary.big_endian_u16_end(data) == 0x0708
	assert binary.big_endian_u32(data) == 0x01020304
	assert binary.big_endian_u32_at(data, 1) == 0x02030405
	assert binary.big_endian_u32_end(data) == 0x05060708
	assert binary.big_endian_u64(data) == u64(0x0102030405060708)
	assert binary.big_endian_u64_at(data, 0) == u64(0x0102030405060708)
	assert binary.big_endian_u64_end(data) == u64(0x0102030405060708)
	assert binary.little_endian_u16(data) == 0x0201
	assert binary.little_endian_u16_at(data, 2) == 0x0403
	assert binary.little_endian_u16_end(data) == 0x0807
	assert binary.little_endian_u32(data) == 0x04030201
	assert binary.little_endian_u32_at(data, 1) == 0x05040302
	assert binary.little_endian_u32_end(data) == 0x08070605
	assert binary.little_endian_u64(data) == u64(0x0807060504030201)
	assert binary.little_endian_u64_at(data, 0) == u64(0x0807060504030201)
	assert binary.little_endian_u64_end(data) == u64(0x0807060504030201)
	assert data == [u8(1), 2, 3, 4, 5, 6, 7, 8]
	floats := [u8(0x3f), 0x80, 0, 0, 0, 0, 0xf0, 0x3f]
	assert binary.big_endian_f32_at(floats, 0) == 1.0
	assert binary.little_endian_f64_at(floats, 0) > 1.0
	assert floats.len == 8
	little := [u8(0), 0, 0x80, 0x3f]
	assert binary.little_endian_f32_at(little, 0) == 1.0
	assert little.len == 4
	big := [u8(0x3f), 0xf0, 0, 0, 0, 0, 0, 0]
	assert binary.big_endian_f64_at(big, 0) == 1.0
	assert big.len == 8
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

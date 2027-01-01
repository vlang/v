// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module zip

import encoding.binary
import hash.crc32

fn read_fails(data []u8) bool {
	_ = reader(data) or { return true }
	return false
}

fn read_with_limits_fails(data []u8, limits Limits) bool {
	_ = reader_with_limits(data, limits) or { return true }
	return false
}

fn extract_fails(a Archive, name string) bool {
	_ = a.extract(name) or { return true }
	return false
}

fn path_fails(name string) bool {
	_ = validate_entry_path(name) or { return true }
	return false
}

fn write_fails(mut w Writer, name string, data []u8) bool {
	w.write_entry(name, data) or { return true }
	return false
}

fn test_round_trip_store_and_deflate() {
	payloads := [
		WriteEntry{'hello.txt', 'hello, zip world'.bytes()}
		WriteEntry{'empty.bin', []u8{}}
		WriteEntry{'binary.dat', [u8(0), 1, 2, 3, 255, 128, 0, 0, 42]}
		WriteEntry{'compressible.txt', 'a'.repeat(4096).bytes()}
		WriteEntry{'dir/nested/file.txt', 'nested'.bytes()}
	]
	data := write(payloads)!
	assert data.len > 0
	a := reader(data)!
	assert a.entries() == ['hello.txt', 'empty.bin', 'binary.dat', 'compressible.txt',
		'dir/nested/file.txt']
	for want in payloads {
		got := a.extract(want.name)!
		assert got == want.data, 'content mismatch for ${want.name}'
		info := a.entry_info(want.name)!
		assert info.crc32 == crc32.sum(want.data)
		assert info.uncompressed_size == u64(want.data.len)
	}
	// Compressible data must use Deflate, tiny data uses Store.
	assert a.entry_info('compressible.txt')!.method == .deflate
	assert a.entry_info('hello.txt')!.method == .store
	assert extract_fails(a, 'does-not-exist.txt')
}

fn test_writer_method_store_and_directory_entry() {
	mut w := new_writer(.store)
	w.write_entry('dir/', []u8{})!
	w.write_entry('dir/a.txt', 'abc'.bytes())!
	data := w.finish()!
	a := reader(data)!
	assert a.entry_info('dir/')!.is_dir
	assert a.entry_info('dir/a.txt')!.method == .store
	assert a.extract('dir/a.txt')! == 'abc'.bytes()
	// Directory entries cannot be extracted as files.
	assert extract_fails(a, 'dir/')
	mut bad_dir := new_writer(.store)
	assert write_fails(mut bad_dir, 'dir/', 'not empty'.bytes())
}

fn test_writer_rejects_duplicates() {
	mut w := new_writer(.deflate)
	w.write_entry('a.txt', 'one'.bytes())!
	assert write_fails(mut w, 'a.txt', 'two'.bytes())
}

fn test_path_traversal_rejected() {
	bad_names := ['../evil.txt', 'dir/../../evil.txt', '/etc/passwd', 'C:/windows/x', '..\\evil.txt',
		'dir\\..\\evil.txt', 'a\x00b', '', '.', '..', 'C:secret']
	for name in bad_names {
		assert path_fails(name), 'accepted bad name "${name}"'
	}
	assert validate_entry_path('dir\\sub/file.txt')! == 'dir/sub/file.txt'
	assert validate_entry_path('dir/')! == 'dir/'
	// A valid archive with a malicious name must be rejected at reader() time.
	mut w := new_writer(.store)
	w.write_entry('good.txt', 'ok'.bytes())!
	good := w.finish()!
	evil := good.bytestr().replace('good.txt', '../evill').bytes()
	assert read_fails(evil)
}

fn test_malformed_archives() {
	assert read_fails([]u8{})
	assert read_fails('not a zip archive at all, just some bytes'.bytes())
	valid := write([WriteEntry{'a.txt', 'hello'.bytes()}])!
	assert read_fails(valid[..valid.len - 1])
	assert read_fails(valid[..10])

	// Corrupt CRC-32 in the central directory.
	mut bad_crc := valid.clone()
	eocd := bad_crc.len - 22
	cd_offset := int(binary.little_endian_u32_at(bad_crc, eocd + 16))
	binary.little_endian_put_u32_at(mut bad_crc, 0xdeadbeef, cd_offset + 16)
	a := reader(bad_crc)!
	assert extract_fails(a, 'a.txt')

	// Corrupt CRC-32 in the local header.
	mut bad_local_crc := valid.clone()
	binary.little_endian_put_u32_at(mut bad_local_crc, 0xdeadbeef, 14)
	a2 := reader(bad_local_crc)!
	assert extract_fails(a2, 'a.txt')

	// Local name differs from central directory name.
	mut bad_local_name := valid.clone()
	bad_local_name[30] = `X`
	a3 := reader(bad_local_name)!
	assert extract_fails(a3, 'a.txt')

	// Declared central directory size does not match the deflate output.
	mut bad_size := valid.clone()
	binary.little_endian_put_u32_at(mut bad_size, 99, cd_offset + 24)
	a4 := reader(bad_size)!
	assert extract_fails(a4, 'a.txt')

	// Unsupported compression method in the central directory.
	mut bad_method := valid.clone()
	binary.little_endian_put_u16_at(mut bad_method, 99, cd_offset + 10)
	assert read_fails(bad_method)

	// Encrypted entry flag.
	mut encrypted := valid.clone()
	binary.little_endian_put_u16_at(mut encrypted, 1, cd_offset + 8)
	assert read_fails(encrypted)

	// Central directory signature destroyed.
	mut bad_sig := valid.clone()
	binary.little_endian_put_u32_at(mut bad_sig, 0, cd_offset)
	assert read_fails(bad_sig)

	// Local header signature destroyed.
	mut bad_local_sig := valid.clone()
	binary.little_endian_put_u32_at(mut bad_local_sig, 0, 0)
	assert extract_fails(reader(bad_local_sig)!, 'a.txt')
}

fn test_limits() {
	// 64 KiB of zeros compresses to a few dozen bytes: a huge expansion ratio.
	zeros := []u8{len: 64 * 1024}
	data := write([WriteEntry{'zeros.bin', zeros}])!
	a := reader(data)!
	assert a.extract('zeros.bin')! == zeros
	assert read_with_limits_fails(data, Limits{
		max_ratio:       10
		min_ratio_input: 1
	})
	assert read_with_limits_fails(data, Limits{
		max_entry_size: 1024
	})
	assert read_with_limits_fails(data, Limits{
		max_total_size: 1024
	})
	two := write([WriteEntry{'a', 'x'.bytes()}, WriteEntry{'b', 'y'.bytes()}])!
	assert read_with_limits_fails(two, Limits{
		max_entries: 1
	})
	// A generous ratio allows the same entry.
	assert reader_with_limits(data, Limits{
		max_ratio:       10000
		min_ratio_input: 1
	})!.extract('zeros.bin')! == zeros
}

fn test_zip64_extra_field() {
	data := write([WriteEntry{'z64.txt', 'zip64 extra'.bytes()}])!
	eocd := data.len - 22
	cd_offset := int(binary.little_endian_u32_at(data, eocd + 16))
	cd_size := int(binary.little_endian_u32_at(data, eocd + 12))
	name_len := int(binary.little_endian_u16_at(data, cd_offset + 28))
	extra_pos := cd_offset + 46 + name_len
	// Insert a ZIP64 extra field carrying the uncompressed size and set the
	// central directory's uncompressed size to the 0xffffffff sentinel.
	mut patched := data[..extra_pos].clone()
	patched << [u8(1), 0, 8, 0] // header id 1, length 8
	patched << binary.little_endian_get_u64(11)
	patched << data[extra_pos..]
	binary.little_endian_put_u32_at(mut patched, 0xffffffff, cd_offset + 24)
	binary.little_endian_put_u16_at(mut patched, 12, cd_offset + 30)
	// The EOCD shifted by 12 bytes; only the central directory size grows.
	binary.little_endian_put_u32_at(mut patched, u32(cd_size + 12), eocd + 24)
	a := reader(patched)!
	assert a.entry_info('z64.txt')!.uncompressed_size == 11
	assert a.extract('z64.txt')! == 'zip64 extra'.bytes()
}

module archive

import compress.deflate
import compress.gzip
import compress.szip
import hash.crc32
import io.fs
import os
import path
import strconv

fn archive_test_dir(name string) !string {
	root := os.join_path(os.vtmp_dir(), 'io_fs_archive_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	return root
}

fn archive_entry_names(entries []fs.DirEntry) []string {
	mut names := []string{cap: entries.len}
	for entry in entries {
		names << entry.name()
	}
	return names
}

fn put_tar_field(mut block []u8, offset int, value string) {
	for i, byte in value.bytes() {
		if offset + i >= block.len {
			break
		}
		block[offset + i] = byte
	}
}

fn tar_octal(value i64, width int) string {
	mut digits := strconv.format_int(value, 8)
	for digits.len < width - 1 {
		digits = '0' + digits
	}
	return digits + '\x00'
}

fn tar_checksum_field(sum i64) string {
	mut digits := strconv.format_int(sum, 8)
	for digits.len < 6 {
		digits = '0' + digits
	}
	return digits + '\x00 '
}

fn tar_block(name string, content string, is_dir bool) []u8 {
	mut block := []u8{len: 512}
	mut name_bytes := name.bytes()
	if is_dir && !name.ends_with('/') {
		name_bytes << `/`
	}
	for i, byte in name_bytes {
		if i >= 100 {
			break
		}
		block[i] = byte
	}
	permissions := if is_dir { i64(0o755) } else { i64(0o644) }
	put_tar_field(mut block, 100, tar_octal(permissions, 8))
	put_tar_field(mut block, 108, tar_octal(0, 8))
	put_tar_field(mut block, 116, tar_octal(0, 8))
	put_tar_field(mut block, 124, tar_octal(i64(content.len), 12))
	put_tar_field(mut block, 136, tar_octal(0, 12))
	block[156] = if is_dir { `5` } else { `0` }
	put_tar_field(mut block, 257, 'ustar')
	put_tar_field(mut block, 263, '00')
	for i in 148 .. 156 {
		block[i] = ` `
	}
	mut sum := i64(0)
	for byte in block {
		sum += i64(byte)
	}
	put_tar_field(mut block, 148, tar_checksum_field(sum))
	return block
}

fn build_tar(files map[string]string) []u8 {
	mut dirs := map[string]bool{}
	for name in files.keys() {
		mut dir := path.dir(name)
		for dir != '.' && dir != '/' {
			if fs.valid_path(dir) {
				dirs[dir] = true
			}
			dir = path.dir(dir)
		}
	}
	mut data := []u8{}
	mut dir_names := dirs.keys()
	dir_names.sort()
	for dir in dir_names {
		data << tar_block(dir, '', true)
	}
	mut names := files.keys()
	names.sort()
	for name in names {
		content := files[name]
		data << tar_block(name, content, false)
		padded := (content.len + 511) / 512 * 512
		mut payload := []u8{len: padded}
		copy(mut payload, content.bytes())
		data << payload
	}
	data << []u8{len: 1024}
	return data
}

fn test_tar_bytes_round_trip() {
	files := {
		'a.txt':        'alpha'
		'nested/b.txt': 'beta'
	}
	data := build_tar(files)
	filesystem := tar_bytes(data)!
	assert fs.read_file(filesystem, 'a.txt')! == 'alpha'.bytes()
	assert fs.read_file(filesystem, 'nested/b.txt')! == 'beta'.bytes()
	assert archive_entry_names(fs.read_dir(filesystem, '.')!) == ['a.txt', 'nested']
	assert archive_entry_names(fs.read_dir(filesystem, 'nested')!) == ['b.txt']
	info := fs.stat(filesystem, 'a.txt')!
	assert info.size() == u64(5)
	if _ := fs.read_file(filesystem, '../a.txt') {
		assert false
	}
}

fn test_tar_file_round_trip() {
	root := archive_test_dir('tar_file')!
	defer {
		os.rmdir_all(root) or {}
	}
	archive_path := os.join_path(root, 'test.tar')
	os.write_file_array(archive_path, build_tar({
		'only.txt': 'content'
	}))!
	filesystem := tar_file(archive_path)!
	assert fs.read_file(filesystem, 'only.txt')! == 'content'.bytes()
}

fn test_tar_gz_bytes_round_trip() {
	data := build_tar({
		'gz.txt': 'gzipped'
	})
	compressed := gzip.compress(data)!
	filesystem := tar_gz_bytes(compressed)!
	assert fs.read_file(filesystem, 'gz.txt')! == 'gzipped'.bytes()
}

fn test_tar_skips_unsafe_names() {
	data := build_tar({
		'../evil.txt':   'evil'
		'/absolute.txt': 'evil'
		'ok.txt':        'ok'
	})
	filesystem := tar_bytes(data)!
	assert fs.read_file(filesystem, 'ok.txt')! == 'ok'.bytes()
	if _ := fs.read_file(filesystem, 'evil.txt') {
		assert false
	}
	if _ := fs.read_file(filesystem, 'absolute.txt') {
		assert false
	}
	assert archive_entry_names(fs.read_dir(filesystem, '.')!) == ['ok.txt']
}

fn test_zip_file_round_trip() {
	root := archive_test_dir('zip')!
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(root, 'src')
	os.mkdir_all(os.join_path(src, 'nested'))!
	os.write_file(os.join_path(src, 'a.txt'), 'alpha')!
	os.write_file(os.join_path(src, 'nested', 'b.txt'), 'beta')!
	archive_path := os.join_path(root, 'test.zip')
	szip.zip_folder(src, archive_path, szip.ZipFolderOptions{})!
	filesystem := zip_file(archive_path)!
	assert fs.read_file(filesystem, 'a.txt')! == 'alpha'.bytes()
	assert fs.read_file(filesystem, 'nested/b.txt')! == 'beta'.bytes()
	assert archive_entry_names(fs.read_dir(filesystem, 'nested')!) == ['b.txt']
	assert fs.stat(filesystem, 'nested')!.is_dir()
	if _ := fs.read_file(filesystem, '../a.txt') {
		assert false
	}
}

// ZipTestEntry describes one member written by build_zip.
struct ZipTestEntry {
	name    string
	content string
	method  int // 0 = stored, 8 = deflate
	flags   int
}

fn put_zip_u16(mut out []u8, value u16) {
	out << u8(value)
	out << u8(value >> 8)
}

fn put_zip_u32(mut out []u8, value u32) {
	out << u8(value)
	out << u8(value >> 8)
	out << u8(value >> 16)
	out << u8(value >> 24)
}

fn zip_test_payload(entry ZipTestEntry) ![]u8 {
	raw := entry.content.bytes()
	if entry.method == 8 {
		return deflate.compress_raw(raw)
	}
	return raw
}

// build_zip writes a ZIP archive of `entries` in memory, without directory
// entries, so tests control the compression method and the general purpose flags.
fn build_zip(entries []ZipTestEntry) ![]u8 {
	mut out := []u8{}
	mut offsets := []u32{cap: entries.len}
	for entry in entries {
		offsets << u32(out.len)
		raw := entry.content.bytes()
		payload := zip_test_payload(entry)!
		put_zip_u32(mut out, u32(0x04034b50))
		put_zip_u16(mut out, u16(20)) // version needed
		put_zip_u16(mut out, u16(entry.flags))
		put_zip_u16(mut out, u16(entry.method))
		put_zip_u16(mut out, u16(0)) // modification time
		put_zip_u16(mut out, u16(0)) // modification date
		put_zip_u32(mut out, crc32.sum(raw))
		put_zip_u32(mut out, u32(payload.len))
		put_zip_u32(mut out, u32(raw.len))
		put_zip_u16(mut out, u16(entry.name.len))
		put_zip_u16(mut out, u16(0)) // extra field length
		out << entry.name.bytes()
		out << payload
	}
	directory_offset := u32(out.len)
	for i, entry in entries {
		raw := entry.content.bytes()
		payload := zip_test_payload(entry)!
		put_zip_u32(mut out, u32(0x02014b50))
		put_zip_u16(mut out, u16(20)) // version made by
		put_zip_u16(mut out, u16(20)) // version needed
		put_zip_u16(mut out, u16(entry.flags))
		put_zip_u16(mut out, u16(entry.method))
		put_zip_u16(mut out, u16(0)) // modification time
		put_zip_u16(mut out, u16(0)) // modification date
		put_zip_u32(mut out, crc32.sum(raw))
		put_zip_u32(mut out, u32(payload.len))
		put_zip_u32(mut out, u32(raw.len))
		put_zip_u16(mut out, u16(entry.name.len))
		put_zip_u16(mut out, u16(0)) // extra field length
		put_zip_u16(mut out, u16(0)) // comment length
		put_zip_u16(mut out, u16(0)) // disk number
		put_zip_u16(mut out, u16(0)) // internal attributes
		put_zip_u32(mut out, u32(0)) // external attributes
		put_zip_u32(mut out, offsets[i])
		out << entry.name.bytes()
	}
	directory_size := u32(out.len) - directory_offset
	put_zip_u32(mut out, u32(0x06054b50))
	put_zip_u16(mut out, u16(0)) // disk number
	put_zip_u16(mut out, u16(0)) // disk with the central directory
	put_zip_u16(mut out, u16(entries.len))
	put_zip_u16(mut out, u16(entries.len))
	put_zip_u32(mut out, directory_size)
	put_zip_u32(mut out, directory_offset)
	put_zip_u16(mut out, u16(0)) // comment length
	return out
}

fn test_zip_bytes_round_trip() {
	root := archive_test_dir('zip_bytes')!
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(root, 'src')
	os.mkdir_all(os.join_path(src, 'nested'))!
	os.write_file(os.join_path(src, 'a.txt'), 'alpha')!
	os.write_file(os.join_path(src, 'nested', 'b.txt'), 'beta')!
	archive_path := os.join_path(root, 'test.zip')
	// zip_folder writes every entry stored, so this also covers method 0.
	szip.zip_folder(src, archive_path, szip.ZipFolderOptions{})!
	filesystem := zip_bytes(os.read_bytes(archive_path)!)!
	assert fs.read_file(filesystem, 'a.txt')! == 'alpha'.bytes()
	assert fs.read_file(filesystem, 'nested/b.txt')! == 'beta'.bytes()
	assert archive_entry_names(fs.read_dir(filesystem, '.')!) == ['a.txt', 'nested']
	assert archive_entry_names(fs.read_dir(filesystem, 'nested')!) == ['b.txt']
	assert fs.stat(filesystem, 'nested')!.is_dir()
	if _ := fs.read_file(filesystem, '../a.txt') {
		assert false
	}
}

fn test_zip_bytes_stored_and_deflated() {
	content := 'the quick brown fox jumps over the lazy dog, then some more text to deflate'
	data := build_zip([
		ZipTestEntry{
			name:    'stored.txt'
			content: 'stored content'
			method:  0
		},
		ZipTestEntry{
			name:    'deflated.txt'
			content: content
			method:  8
		},
	])!
	filesystem := zip_bytes(data)!
	assert fs.read_file(filesystem, 'stored.txt')! == 'stored content'.bytes()
	assert fs.read_file(filesystem, 'deflated.txt')! == content.bytes()
	assert archive_entry_names(fs.read_dir(filesystem, '.')!) == ['deflated.txt', 'stored.txt']
}

fn test_zip_bytes_skips_unsafe_names() {
	data := build_zip([
		ZipTestEntry{
			name:    '../evil.txt'
			content: 'evil'
			method:  0
		},
		ZipTestEntry{
			name:    '/absolute.txt'
			content: 'evil'
			method:  0
		},
		ZipTestEntry{
			name:    'ok.txt'
			content: 'ok'
			method:  0
		},
	])!
	filesystem := zip_bytes(data)!
	assert fs.read_file(filesystem, 'ok.txt')! == 'ok'.bytes()
	if _ := fs.read_file(filesystem, 'evil.txt') {
		assert false
	}
	if _ := fs.read_file(filesystem, 'absolute.txt') {
		assert false
	}
	assert archive_entry_names(fs.read_dir(filesystem, '.')!) == ['ok.txt']
}

fn test_zip_bytes_rejects_invalid_data() {
	if _ := zip_bytes([]u8{}) {
		assert false
	}
	if _ := zip_bytes('not a ZIP archive'.bytes()) {
		assert false
	}
	valid := build_zip([
		ZipTestEntry{
			name:    'a.txt'
			content: 'alpha'
			method:  8
		},
	])!
	// Truncated inside the end of central directory record.
	if _ := zip_bytes(valid[..valid.len - 8]) {
		assert false
	}
	// Broken local header signature.
	mut broken_local := valid.clone()
	broken_local[0] = 0
	if _ := zip_bytes(broken_local) {
		assert false
	}
	// Unsupported compression method.
	if _ := zip_bytes(build_zip([
		ZipTestEntry{
			name:    'a.txt'
			content: 'alpha'
			method:  12
		},
	])!) {
		assert false
	}
	// Encrypted entry.
	if _ := zip_bytes(build_zip([
		ZipTestEntry{
			name:    'a.txt'
			content: 'alpha'
			method:  0
			flags:   1
		},
	])!) {
		assert false
	}
}

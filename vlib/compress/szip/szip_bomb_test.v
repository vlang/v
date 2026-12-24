import compress.deflate
import compress.szip
import hash.crc32
import os

const bomb_fixture_root = os.join_path(os.vtmp_dir(), 'szip_bomb_${os.getpid()}_fixtures')

fn testsuite_begin() {
	if os.exists(bomb_fixture_root) {
		os.rmdir_all(bomb_fixture_root) or { panic(err) }
	}
	os.mkdir_all(bomb_fixture_root) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(bomb_fixture_root) or {}
}

fn bomb_write_archive(path string, level szip.CompressionLevel, entries map[string][]u8) {
	mut z := szip.open(path, level, .write) or { panic(err) }
	for name, data in entries {
		z.open_entry(name) or { panic(err) }
		z.write_entry(data) or { panic(err) }
		z.close_entry()
	}
	z.close()
}

// bomb_limit_of names the bound an error hit, or returns '' for other errors.
fn bomb_limit_of(err IError) string {
	if err is szip.LimitExceeded {
		return err.limit
	}
	return ''
}

fn bomb_u32(data []u8, pos int) u32 {
	return u32(data[pos]) | (u32(data[pos + 1]) << 8) | (u32(data[pos + 2]) << 16) | (u32(data[pos + 3]) << 24)
}

fn bomb_put_u32(mut data []u8, pos int, value u32) {
	data[pos] = u8(value)
	data[pos + 1] = u8(value >> 8)
	data[pos + 2] = u8(value >> 16)
	data[pos + 3] = u8(value >> 24)
}

const ratio_path = os.join_path(bomb_fixture_root, 'ratio.zip')

// ratio_archive holds 4 MiB of zeros, which DEFLATE shrinks to a few KiB.
fn ratio_archive() string {
	if !os.exists(ratio_path) {
		bomb_write_archive(ratio_path, .default_compression, {
			'zeros.bin': []u8{len: 4 << 20}
		})
	}
	return ratio_path
}

fn stream_payload() []u8 {
	return []u8{len: 1 << 20, init: `s`}
}

fn test_a_high_ratio_entry_hits_the_ratio_limit() {
	path := ratio_archive()
	assert os.file_size(path) < u64(64 << 10)
	mut z := szip.open(path, .no_compression, .read_only)!
	defer { z.close() }
	z.open_entry('zeros.bin')!
	z.read_entry_bytes() or {
		assert bomb_limit_of(err) == 'max_ratio', err.msg()
		return
	}
	assert false, 'a 4 MiB entry of zeros was read with the default limits'
}

fn test_raised_limits_read_the_high_ratio_entry() {
	mut z := szip.open_with_limits(ratio_archive(), .no_compression, .read_only, max_ratio: 5000.0)!
	defer { z.close() }
	z.open_entry('zeros.bin')!
	data := z.read_entry_bytes()!
	z.close_entry()
	assert data.len == 4 << 20
	assert data[0] == 0 && data[data.len - 1] == 0
}

fn test_max_entry_size_is_enforced() {
	path := os.join_path(bomb_fixture_root, 'entry_size.zip')
	bomb_write_archive(path, .no_compression, {
		'big.bin': []u8{len: 4096, init: `x`}
	})
	mut z := szip.open_with_limits(path, .no_compression, .read_only, max_entry_size: 1024)!
	defer { z.close() }
	z.open_entry('big.bin')!
	z.read_entry_bytes() or {
		assert bomb_limit_of(err) == 'max_entry_size', err.msg()
		return
	}
	assert false, 'an entry larger than max_entry_size was read'
}

fn test_max_total_size_is_enforced_across_entries() {
	path := os.join_path(bomb_fixture_root, 'total.zip')
	bomb_write_archive(path, .no_compression, {
		'a.bin': []u8{len: 4096, init: `a`}
		'b.bin': []u8{len: 4096, init: `b`}
	})
	mut z := szip.open_with_limits(path, .no_compression, .read_only, max_total_size: 6000)!
	defer { z.close() }
	z.open_entry('a.bin')!
	assert z.read_entry_bytes()!.len == 4096
	z.close_entry()
	z.open_entry('b.bin')!
	z.read_entry_bytes() or {
		assert bomb_limit_of(err) == 'max_total_size', err.msg()
		return
	}
	assert false, 'reading past max_total_size was allowed'
}

fn test_streaming_extraction_stops_at_max_entry_size_without_a_file() {
	path := os.join_path(bomb_fixture_root, 'stream.zip')
	bomb_write_archive(path, .default_compression, {
		'payload.bin': stream_payload()
	})
	out := os.join_path(bomb_fixture_root, 'stream_tiny.bin')
	mut z := szip.open_with_limits(path, .no_compression, .read_only,
		max_ratio:      100_000.0
		max_entry_size: 1024
	)!
	z.open_entry('payload.bin')!
	mut rejected := false
	z.extract_entry_streaming(out) or { rejected = true }
	z.close()
	assert rejected
	assert !os.exists(out)
}

fn test_streaming_extraction_writes_the_same_payload() {
	payload := stream_payload()
	path := os.join_path(bomb_fixture_root, 'stream_full.zip')
	bomb_write_archive(path, .default_compression, {
		'payload.bin': payload
	})
	out := os.join_path(bomb_fixture_root, 'stream_full.bin')
	mut z := szip.open_with_limits(path, .no_compression, .read_only, max_ratio: 100_000.0)!
	z.open_entry('payload.bin')!
	z.extract_entry_streaming(out)!
	z.close()
	assert os.read_bytes(out)! == payload
}

fn test_streaming_extraction_removes_a_partial_file_on_checksum_failure() {
	path := os.join_path(bomb_fixture_root, 'stream_bad_crc.zip')
	bomb_write_archive(path, .default_compression, {
		'payload.bin': []u8{len: 4096, init: `p`}
	})
	mut bytes := os.read_bytes(path)!
	// Damage the checksum in both headers so the archive still parses and the
	// entry decodes, and only the checksum of the decoded bytes can fail.
	central := bomb_u32(bytes, bytes.len - 6)
	bomb_put_u32(mut bytes, 14, u32(0xdeadbeef))
	bomb_put_u32(mut bytes, int(central) + 16, u32(0xdeadbeef))
	os.write_file_array(path, bytes)!
	out := os.join_path(bomb_fixture_root, 'stream_partial.bin')
	mut z := szip.open(path, .no_compression, .read_only)!
	z.open_entry('payload.bin')!
	mut rejected := false
	z.extract_entry_streaming(out) or { rejected = true }
	z.close()
	assert rejected
	assert !os.exists(out)
}

fn test_untrusted_limits_are_tight() {
	l := szip.untrusted_limits()
	assert l.max_entry_size == u64(256) << 20
	assert l.max_compressed_size == u64(64) << 20
	assert l.max_total_size == u64(1) << 30
	assert l.max_ratio == 100.0
	assert l.max_entries == 100_000
	assert l.max_name_size == 4096
	assert l.max_extra_size == 8192
	assert l.max_comment_size == 8192
}

// bomb_raw_archive builds a one-entry archive whose method 8 payload is stored
// as given, with headers that declare the size and `crc` of `plain`.
fn bomb_raw_archive(name string, payload []u8, plain []u8, crc u32) []u8 {
	mut fields := []u8{len: 26}
	fields[0] = 20 // version needed
	fields[4] = 8 // method
	fields[8] = 0x21 // 1980-01-01
	bomb_put_u32(mut fields, 10, crc)
	bomb_put_u32(mut fields, 14, u32(payload.len))
	bomb_put_u32(mut fields, 18, u32(plain.len))
	fields[22] = u8(name.len)
	mut out := [u8(`P`), `K`, 3, 4]
	out << fields
	out << name.bytes()
	out << payload
	central := out.len
	out << [u8(`P`), `K`, 1, 2, 20, 0]
	out << fields
	out << []u8{len: 14} // comment, disk, attributes and local header offset 0
	out << name.bytes()
	mut end := []u8{len: 22}
	end[0] = `P`
	end[1] = `K`
	end[2] = 5
	end[3] = 6
	end[8] = 1
	end[10] = 1
	bomb_put_u32(mut end, 12, u32(out.len - central))
	bomb_put_u32(mut end, 16, u32(central))
	out << end
	return out
}

// bomb_new_dir creates an empty directory for the outputs of one test.
fn bomb_new_dir(name string) string {
	dir := os.join_path(bomb_fixture_root, name)
	os.mkdir_all(dir) or { panic(err) }
	return dir
}

fn test_extraction_rejects_payloads_that_are_not_one_raw_deflate_stream() {
	plain := 'the payload of an entry '.repeat(200).bytes()
	crc := crc32.sum(plain)
	raw := deflate.compress_raw(plain)!
	mut trailing := raw.clone()
	trailing << 'JUNKJUNK'.bytes()
	path := os.join_path(bomb_fixture_root, 'payloads.zip')
	dir := bomb_new_dir('payloads')
	target := os.join_path(dir, 'f.txt')
	// The builder itself is sound: the untouched payload extracts.
	os.write_file_array(path, bomb_raw_archive('f.txt', raw, plain, crc))!
	assert szip.extract_zip_to_dir(path, dir)!
	assert os.read_bytes(target)! == plain
	os.rm(target)!

	for name, payload in {
		'trailing': trailing
		'zlib':     deflate.compress_zlib(plain)!
		'gzip':     deflate.compress_gzip(plain)!
	} {
		os.write_file_array(path, bomb_raw_archive('f.txt', payload, plain, crc))!
		mut message := ''
		szip.extract_zip_to_dir(path, dir) or { message = err.msg() }
		assert message != '', name
		if name == 'trailing' {
			assert message == 'szip: compressed size mismatch'
		}
		assert os.ls(dir)! == [], name
	}
}

fn test_failed_extraction_keeps_the_existing_file() {
	plain := 'replacement'.repeat(100).bytes()
	raw := deflate.compress_raw(plain)!
	path := os.join_path(bomb_fixture_root, 'keep.zip')
	dir := bomb_new_dir('keep')
	target := os.join_path(dir, 'f.txt')
	os.write_file(target, 'PRECIOUS')!
	os.write_file_array(path, bomb_raw_archive('f.txt', raw, plain, crc32.sum(plain) ^ 1))!
	mut message := ''
	szip.extract_zip_to_dir(path, dir) or { message = err.msg() }
	assert message == 'szip: entry size or checksum mismatch'
	assert os.read_file(target)! == 'PRECIOUS'
	assert os.ls(dir)! == ['f.txt']
}

fn test_streaming_extraction_replaces_an_existing_file() {
	plain := 'replacement'.repeat(100).bytes()
	data := bomb_raw_archive('f.txt', deflate.compress_raw(plain)!, plain, crc32.sum(plain))
	dir := bomb_new_dir('replace')
	target := os.join_path(dir, 'f.txt')
	os.write_file(target, 'old')!
	$if !windows {
		os.chmod(target, 0o600)!
	}
	mut z := szip.open_bytes(data)!
	defer { z.close() }
	z.open_entry('f.txt')!
	z.extract_entry_streaming(target)!
	assert os.read_bytes(target)! == plain
	assert os.ls(dir)! == ['f.txt']
	$if !windows {
		assert os.stat(target)!.mode & 0o777 == 0o600
		// A symbolic link is written through, as by extract_entry.
		link := os.join_path(dir, 'link.txt')
		os.write_file(target, 'old')!
		os.symlink(target, link)!
		z.extract_entry_streaming(link)!
		assert os.is_link(link)
		assert os.read_bytes(target)! == plain
	}
}

fn test_streaming_extraction_from_an_archive_in_memory() {
	mut w := szip.create_bytes(.default_compression)!
	payload := stream_payload()
	stored := [u8(1), 2, 3]
	w.open_entry('deflated.bin')!
	w.write_entry(payload)!
	w.close_entry()
	w.open_entry('stored.bin')!
	w.write_entry(stored)!
	w.close_entry()
	w.open_entry('empty.bin')!
	w.close_entry()
	mut z := szip.open_bytes_with_limits(w.to_bytes()!, max_ratio: 100_000.0)!
	defer { z.close() }
	dir := bomb_new_dir('memory')
	for name, expected in {
		'deflated.bin': payload
		'stored.bin':   stored
		'empty.bin':    []u8{}
	} {
		out := os.join_path(dir, name)
		z.open_entry(name)!
		z.extract_entry_streaming(out)!
		z.close_entry()
		assert os.read_bytes(out)! == expected, name
	}
}

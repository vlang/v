import compress.szip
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

import compress.szip
import os
import time

const hello_payload = literal_bytes('hello')

fn literal_bytes(text string) []u8 {
	// These fixtures only borrow static literals. write_entry copies the bytes.
	return unsafe { text.str.vbytes(text.len) }
}

const limits_fixture_root = os.join_path(os.vtmp_dir(), 'szip_limits_${os.getpid()}_fixtures')

fn testsuite_begin() {
	if os.exists(limits_fixture_root) {
		os.rmdir_all(limits_fixture_root) or { panic(err) }
	}
	os.mkdir_all(limits_fixture_root) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(limits_fixture_root) or {}
}

fn write_archive(path string, level szip.CompressionLevel, entries map[string][]u8) {
	mut z := szip.open(path, level, .write) or { panic(err) }
	for name, data in entries {
		z.open_entry(name) or { panic(err) }
		z.write_entry(data) or { panic(err) }
		z.close_entry()
	}
	z.close()
}

fn read_named(mut z szip.Zip, name string) ![]u8 {
	z.open_entry(name)!
	mut buf := []u8{len: int(z.size())}
	n := z.read_entry_buf(buf.data, buf.len)!
	z.close_entry()
	return buf[..n]
}

fn le_u32(data []u8, pos int) int {
	return int(u32(data[pos]) | (u32(data[pos + 1]) << 8) | (u32(data[pos + 2]) << 16) | (u32(data[pos + 3]) << 24))
}

fn put_u32(mut data []u8, pos int, v u32) {
	data[pos] = u8(v)
	data[pos + 1] = u8(v >> 8)
	data[pos + 2] = u8(v >> 16)
	data[pos + 3] = u8(v >> 24)
}

const bomb_path = os.join_path(limits_fixture_root, 'bomb.zip')

fn bomb_archive() string {
	path := bomb_path
	if !os.exists(path) {
		write_archive(path, .default_compression, {
			'readme.txt': hello_payload
			'zeros.bin':  []u8{len: 4 << 20}
		})
	}
	return path
}

fn test_a_bomb_does_not_stop_the_other_entries_from_being_read() {
	path := bomb_archive()
	// Opening reads only the central directory, whatever the entries expand to.
	mut z := szip.open(path, .no_compression, .read_only)!
	defer { z.close() }
	assert read_named(mut z, 'readme.txt')! == hello_payload
	read_named(mut z, 'zeros.bin') or {
		assert err is szip.LimitExceeded
		assert err.msg().contains('max_ratio')
		return
	}
	assert false, 'an entry expanding by more than 500:1 was read'
}

fn test_raised_limits_read_the_same_entry() {
	path := bomb_archive()
	mut z := szip.open_with_limits(path, .no_compression, .read_only, max_ratio: 5000.0)!
	defer { z.close() }
	z.open_entry('zeros.bin')!
	assert z.read_entry_bytes()!.len == 4 << 20
	z.close_entry()
}

fn test_an_entry_larger_than_its_header_says_is_rejected_while_decompressing() {
	path := os.join_path(limits_fixture_root, 'liar.zip')
	mut w := szip.open(path, .default_compression, .write)!
	w.open_entry('data.txt')!
	w.write_entry(literal_bytes('abc').repeat(100_000))!
	w.close_entry()
	w.close()
	mut bytes := os.read_bytes(path)!
	// Claim 1000 bytes in both the local header and the central directory.
	put_u32(mut bytes, 22, 1000)
	central := le_u32(bytes, bytes.len - 6)
	put_u32(mut bytes, central + 24, 1000)
	os.write_file_array(path, bytes)!
	mut z := szip.open(path, .no_compression, .read_only)!
	defer { z.close() }
	read_named(mut z, 'data.txt') or {
		assert err.msg().contains('exceeds 1000 bytes'), err.msg()
		return
	}
	assert false, 'an entry decompressing past its declared size was read'
}

fn test_entry_count_and_total_size_are_bounded() {
	path := os.join_path(limits_fixture_root, 'three.zip')
	write_archive(path, .default_compression, {
		'a.txt': []u8{len: 1000, init: `a`}
		'b.txt': []u8{len: 1000, init: `b`}
		'c.txt': []u8{len: 1000, init: `c`}
	})
	if _ := szip.open_with_limits(path, .no_compression, .read_only, max_entries: 2) {
		assert false, 'three entries were accepted with max_entries: 2'
	} else {
		assert err is szip.LimitExceeded
		assert err.msg().contains('max_entries')
	}
	mut z := szip.open_with_limits(path, .no_compression, .read_only, max_total_size: 2500)!
	defer { z.close() }
	buf := []u8{len: 1000}
	for name in ['a.txt', 'b.txt']! {
		z.open_entry(name)!
		z.read_entry_buf(buf.data, buf.len)!
		z.close_entry()
	}
	z.open_entry('c.txt')!
	z.read_entry_buf(buf.data, buf.len) or {
		assert err.msg().contains('max_total_size')
		return
	}
	assert false, 'reading past max_total_size was allowed'
}

// Each worker owns its writer. Open archives serially to generate temporary names.
fn finish_archive(mut z szip.Zip) {
	z.close_entry()
	z.close()
}

fn test_writing_in_chunks_gives_the_same_archive_as_one_write() {
	data := literal_bytes('chunked contents\n').repeat(20_000)
	defer {
		// Both write paths and the read-back check share this owned input.
		unsafe { data.free() }
	}
	// Both archives need the same entry timestamp for the byte comparison.
	entry_time := time.unix(1_600_000_001)
	whole := os.join_path(limits_fixture_root, 'whole.zip')
	mut whole_writer := szip.open(whole, .default_compression, .write)!
	whole_writer.open_entry('data.txt')!
	whole_writer.entries[whole_writer.current].modified = entry_time
	whole_writer.write_entry(data)!
	chunked := os.join_path(limits_fixture_root, 'chunked.zip')
	mut z := szip.open(chunked, .default_compression, .write)!
	whole_job := spawn finish_archive(mut whole_writer)
	z.open_entry('data.txt')!
	z.entries[z.current].modified = entry_time
	mut i := 0
	for i < data.len {
		end := if i + 4096 > data.len { data.len } else { i + 4096 }
		z.write_entry(data[i..end])!
		i = end
	}
	z.close_entry()
	z.close()
	whole_job.wait()
	{
		// The comparison only borrows the owned file buffers.
		chunked_bytes := os.read_bytes(chunked)!
		defer { unsafe { chunked_bytes.free() } }
		whole_bytes := os.read_bytes(whole)!
		defer { unsafe { whole_bytes.free() } }
		assert chunked_bytes == whole_bytes
	}
	mut r := szip.open(chunked, .no_compression, .read_only)!
	defer { r.close() }
	r.open_entry('data.txt')!
	buf := []u8{len: int(r.size())}
	defer {
		// This test owns the buffer filled by read_entry_buf.
		unsafe { buf.free() }
	}
	n := r.read_entry_buf(buf.data, buf.len)!
	r.close_entry()
	assert buf[..n] == data
}

fn test_the_compression_level_is_honoured() {
	mut data := []u8{len: 200_000}
	mut state := u32(1)
	for i in 0 .. data.len {
		state = state * 1103515245 + 12345
		data[i] = 'abcdefghijklmnop'[int(state >> 16) % 16]
	}
	buf := []u8{len: data.len}
	defer {
		// The input and read buffer belong to this test.
		unsafe {
			buf.free()
			data.free()
		}
	}
	mut jobs := []thread{cap: 3}
	mut paths := map[string]string{}
	for name, level in {
		'stored':  szip.CompressionLevel.no_compression
		'fastest': .best_speed
		'best':    .best_compression
	} {
		path := os.join_path(limits_fixture_root, '${name}.zip')
		paths[name] = path
		mut writer := szip.open(path, level, .write)!
		writer.open_entry('data.txt')!
		writer.write_entry(data)!
		jobs << spawn finish_archive(mut writer)
	}
	jobs.wait()
	mut sizes := map[string]u64{}
	for name, path in paths {
		sizes[name] = os.file_size(path)
		mut z := szip.open(path, .no_compression, .read_only)!
		z.open_entry('data.txt')!
		entry := buf[..int(z.size())]
		// Clear the reused buffer so a partial read cannot match old bytes.
		unsafe { vmemset(entry.data, 0, entry.len) }
		n := z.read_entry_buf(entry.data, entry.len)!
		z.close_entry()
		assert entry[..n] == data
		z.close()
	}
	assert sizes['stored'] > u64(data.len)
	assert sizes['fastest'] < sizes['stored']
	assert sizes['best'] < sizes['fastest']
}

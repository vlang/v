import compress.szip
import os

// SliceSource is a minimal random-access source over bytes, like os.File.
struct SliceSource {
	data []u8
}

fn (s &SliceSource) read_from(pos u64, mut buf []u8) !int {
	start := int(pos)
	if start >= s.data.len || buf.len == 0 {
		return 0
	}
	n := if buf.len < s.data.len - start { buf.len } else { s.data.len - start }
	for i in 0 .. n {
		buf[i] = s.data[start + i]
	}
	return n
}

// ServedBytes counts the bytes read from a CountingSource. It is held by
// reference because `read_from` has an immutable receiver.
@[heap]
struct ServedBytes {
mut:
	total int
}

// CountingSource is a SliceSource that records how many bytes it served.
struct CountingSource {
	source SliceSource
mut:
	served &ServedBytes
}

fn (s &CountingSource) read_from(pos u64, mut buf []u8) !int {
	n := s.source.read_from(pos, mut buf)!
	mut served := s.served
	served.total += n
	return n
}

fn pseudo_random_bytes(n int) []u8 {
	mut out := []u8{len: n}
	mut x := u32(123456789)
	for i in 0 .. n {
		x = x * 1664525 + 1013904223
		out[i] = u8(x >> 16)
	}
	return out
}

fn find_bytes(haystack []u8, needle []u8) int {
	for i in 0 .. haystack.len - needle.len + 1 {
		mut ok := true
		for j in 0 .. needle.len {
			if haystack[i + j] != needle[j] {
				ok = false
				break
			}
		}
		if ok {
			return i
		}
	}
	return -1
}

const big_entry_size = 2 * 1024 * 1024

fn big_bytes() []u8 {
	return pseudo_random_bytes(big_entry_size)
}

// corrupted_big_first_archive returns an archive whose first entry is 2 MiB
// with one corrupted data byte, followed by a small valid entry.
fn corrupted_big_first_archive() ![]u8 {
	big := big_bytes()
	mut z := szip.create_bytes(.no_compression)!
	z.open_entry('big.bin')!
	z.write_entry(big)!
	z.close_entry()
	z.open_entry('small.txt')!
	z.write_entry('hello from the small entry'.bytes())!
	z.close_entry()
	data := z.to_bytes()!
	z.close()
	mut corrupted := data.clone()
	pos := find_bytes(corrupted, big[..16])
	if pos < 0 {
		return error('big entry data not found in the archive')
	}
	corrupted[pos + 100] ^= 0xff
	return corrupted
}

fn test_random_reader_only_reads_what_is_needed() {
	data := corrupted_big_first_archive()!
	assert data.len > big_entry_size
	mut served := &ServedBytes{}
	mut archive := szip.open_random_reader(&CountingSource{
		source: SliceSource{
			data: data
		}
		served: served
	}, u64(data.len))!
	defer { archive.close() }
	assert archive.total()! == 2
	assert served.total > 0
	archive.open_entry_by_index(1)!
	assert archive.read_entry_bytes()!.bytestr() == 'hello from the small entry'
	// Opening searches the tail for the end record, at most 64 KiB and a bit.
	assert served.total < big_entry_size / 8, 'served ${served.total} of ${data.len} bytes'
	// The big entry is only read, and its corruption only detected, on request.
	archive.open_entry_by_index(0)!
	mut corrupt_rejected := false
	archive.read_entry_bytes() or { corrupt_rejected = true }
	assert corrupt_rejected, 'the corrupt entry was not detected when it was read'
	assert served.total > big_entry_size
}

fn test_random_reader_with_limits_bounds_entries() {
	data := corrupted_big_first_archive()!
	mut archive := szip.open_random_reader_with_limits(&SliceSource{
		data: data
	}, u64(data.len), max_entry_size: 1024)!
	defer { archive.close() }
	archive.open_entry_by_index(0)!
	mut rejected := false
	archive.read_entry_bytes() or {
		assert err.msg().contains('max_entry_size')
		rejected = true
	}
	assert rejected, 'oversized entry was accepted from a random-access source'
}

fn test_random_reader_accepts_an_open_file() {
	big := big_bytes()
	mut z := szip.create_bytes(.default_compression)!
	z.open_entry('big.bin')!
	z.write_entry(big)!
	z.close_entry()
	data := z.to_bytes()!
	z.close()
	path := os.join_path(os.vtmp_dir(), 'szip_random_source_${os.getpid()}.zip')
	os.write_file_array(path, data)!
	defer {
		os.rm(path) or {}
	}
	mut file := os.open(path)!
	mut archive := szip.open_random_reader(&file, u64(data.len))!
	archive.open_entry_by_index(0)!
	assert archive.read_entry_bytes()! == big
	archive.close()
	file.close()
}

fn test_random_reader_rejects_truncated_source() {
	data := corrupted_big_first_archive()!
	truncated := data[..data.len / 2].clone()
	mut rejected := false
	szip.open_random_reader(&SliceSource{
		data: truncated
	}, u64(truncated.len)) or { rejected = true }
	assert rejected, 'truncated archive was accepted from a random-access source'
}

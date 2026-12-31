import compress.szip
import os

const validation_fixture_root = os.join_path(os.vtmp_dir(), 'szip_validation_${os.getpid()}_fixtures')

const validation_payload = 'archive contents'.repeat(20).bytes()

fn write_text(mut z szip.Zip, text string) ! {
	// write_entry copies the bytes before returning.
	data := unsafe { text.str.vbytes(text.len) }
	z.write_entry(data)!
}

fn testsuite_begin() {
	if os.exists(validation_fixture_root) {
		os.rmdir_all(validation_fixture_root) or { panic(err) }
	}
	os.mkdir_all(validation_fixture_root) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(validation_fixture_root) or {}
}

fn validation_archive(path string, name string, level szip.CompressionLevel) {
	mut z := szip.open(path, level, .write) or { panic(err) }
	z.open_entry(name) or { panic(err) }
	z.write_entry(validation_payload) or { panic(err) }
	z.close()
}

fn validation_u32(data []u8, pos int) int {
	return int(u32(data[pos]) | (u32(data[pos + 1]) << 8) | (u32(data[pos + 2]) << 16) | (u32(data[pos + 3]) << 24))
}

fn write_corrupted_archive(path string, mut bytes []u8, pos int) ! {
	bytes[pos] ^= 0xff
	defer { bytes[pos] ^= 0xff }
	os.write_file_array(path, bytes[..])!
}

fn test_invalid_archive_metadata_and_payload_return_errors() {
	path := os.join_path(validation_fixture_root, 'metadata.zip')
	validation_archive(path, 'entry.txt', .no_compression)
	mut bytes := os.read_bytes(path)!
	central := validation_u32(bytes, bytes.len - 6)
	// Damage to the central directory, the record count or the name bounds, is
	// reported when the archive is opened.
	for pos in [bytes.len - 12, central + 28] {
		write_corrupted_archive(path, mut bytes, pos)!
		mut rejected := false
		szip.open(path, .no_compression, .read_only) or { rejected = true }
		assert rejected, 'invalid archive byte at ${pos} was accepted'
	}
	// Entries are only read when asked for, so damage to the local header or
	// the payload is reported when the entry is read.
	payload_start := 30 + int(validation_u16(bytes, 26)) + int(validation_u16(bytes, 28))
	for pos in [0, payload_start] {
		write_corrupted_archive(path, mut bytes, pos)!
		mut z := szip.open(path, .no_compression, .read_only)!
		z.open_entry('entry.txt')!
		mut rejected := false
		z.read_entry() or { rejected = true }
		z.close()
		assert rejected, 'invalid archive byte at ${pos} was accepted'
	}
}

fn test_deflated_entries_validate_and_roundtrip() {
	path := os.join_path(validation_fixture_root, 'deflated.zip')
	validation_archive(path, 'entry.txt', .best_compression)
	mut z := szip.open(path, .no_compression, .read_only)!
	z.open_entry('entry.txt')!
	mut data := []u8{len: int(z.size())}
	assert z.read_entry_buf(data.data, data.len)! == data.len
	assert data == validation_payload
}

fn test_extraction_rejects_non_relative_names_and_existing_links() {
	path := os.join_path(validation_fixture_root, 'paths.zip')
	destination := os.join_path(validation_fixture_root, 'paths_out')
	os.mkdir(destination)!
	for name in ['../invalid.txt', '/absolute.txt', 'C:\\absolute.txt', 'sub/../invalid.txt'] {
		validation_archive(path, name, .no_compression)
		mut rejected := false
		szip.extract_zip_to_dir(path, destination) or { rejected = true }
		assert rejected, '${name} was accepted'
	}
	$if !windows {
		other := os.join_path(validation_fixture_root, 'other')
		os.mkdir(other)!
		os.symlink(other, os.join_path(destination, 'linked'))!
		validation_archive(path, 'linked/entry.txt', .no_compression)
		mut rejected := false
		szip.extract_zip_to_dir(path, destination) or { rejected = true }
		assert rejected
		assert !os.exists(os.join_path(other, 'entry.txt'))
	}
}

fn test_zip_folder_round_trips_posix_colons() {
	archive := os.join_path(validation_fixture_root, 'times.zip')
	destination := os.join_path(validation_fixture_root, 'times_out')
	os.mkdir(destination)!
	$if windows {
		validation_archive(archive, '12:30.txt', .no_compression)
		if _ := szip.extract_zip_to_dir(archive, destination) {
			assert false, 'Windows must reject filenames containing colons'
		}
	} $else {
		source := os.join_path(validation_fixture_root, 'times')
		os.mkdir_all(os.join_path(source, 'day:one'))!
		os.write_file(os.join_path(source, 'day:one', '12:30.txt'), 'lunch')!
		szip.zip_folder(source, archive)!
		assert szip.extract_zip_to_dir(archive, destination)!
		assert os.read_file(os.join_path(destination, 'day:one', '12:30.txt'))! == 'lunch'
	}
}

fn test_archive_helpers_report_filesystem_errors() {
	path := os.join_path(validation_fixture_root, 'io.zip')
	validation_archive(path, 'blocked/entry.txt', .no_compression)
	destination := os.join_path(validation_fixture_root, 'io_out')
	os.mkdir(destination)!
	os.write_file(os.join_path(destination, 'blocked'), 'regular file')!
	mut rejected := false
	szip.extract_zip_to_dir(path, destination) or { rejected = true }
	assert rejected
	mut write_rejected := false
	szip.zip_files([path], os.join_path(validation_fixture_root, 'missing', 'output.zip')) or { write_rejected = true }
	assert write_rejected
}

fn test_chunked_writes_duplicates_names_and_append_preserve_entries() {
	path := os.join_path(validation_fixture_root, 'chunks.zip')
	mut z := szip.open(path, .best_compression, .write)!
	z.open_entry('sub\\Entry.txt')!
	first := 'first'.repeat(50)
	write_text(mut z, first)!
	z.write_entry([]u8{})!
	write_text(mut z, 'second')!
	z.open_entry('empty.txt')!
	z.write_entry([]u8{})!
	z.close()
	mut appended := szip.open(path, .no_compression, .append)!
	appended.open_entry('sub/Entry.txt')!
	write_text(mut appended, 'duplicate')!
	appended.close()
	mut r := szip.open(path, .no_compression, .read_only)!
	assert r.total()! == 3
	r.open_entry('SUB/ENTRY.TXT')!
	assert r.name() == 'sub/Entry.txt'
	mut bytes := []u8{len: int(r.size())}
	assert r.read_entry_buf(bytes.data, bytes.len)! == bytes.len
	assert bytes.bytestr() == first + 'second'
	r.open_entry_by_index(1)!
	assert r.size() == 0
	assert r.read_entry_buf(unsafe { nil }, 0)! == 0
	r.open_entry_by_index(2)!
	bytes = []u8{len: int(r.size())}
	r.read_entry_buf(bytes.data, bytes.len)!
	assert bytes.bytestr() == 'duplicate'
}

fn validation_set_u32(mut bytes []u8, pos int, value int) {
	for i in 0 .. 4 {
		bytes[pos + i] = u8(u32(value) >> (8 * i))
	}
}

// Keep the source archive unchanged. Each caller gets its own bytes to patch.
fn utf8_archive_bytes() ![]u8 {
	path := os.join_path(validation_fixture_root, 'utf8.zip')
	if !os.exists(path) {
		validation_archive(path, 'résumé/東京.txt', .no_compression)
	}
	return os.read_bytes(path)
}

fn test_entries_with_data_descriptors_roundtrip() {
	path := os.join_path(validation_fixture_root, 'descriptor.zip')
	original := utf8_archive_bytes()!
	central := validation_u32(original, original.len - 6)
	for signature in [false, true]! {
		mut bytes := []u8{cap: original.len + 16}
		bytes << original[..central]
		if signature { bytes << [u8(0x50), 0x4b, 0x07, 0x08] }
		bytes << original[14..26]
		new_central := bytes.len
		bytes << original[central..]
		bytes[6] |= 8
		bytes[7] |= 8
		for i in 14 .. 26 { bytes[i] = 0 }
		bytes[new_central + 8] |= 8
		bytes[new_central + 9] |= 8
		validation_set_u32(mut bytes, bytes.len - 6, new_central)
		os.write_file_array(path, bytes)!
		mut z := szip.open(path, .no_compression, .read_only)!
		z.open_entry('résumé/東京.txt')!
		mut contents := []u8{len: int(z.size())}
		z.read_entry_buf(contents.data, contents.len)!
		assert contents == validation_payload
		z.close()
		mut appended := szip.open(path, .no_compression, .append)!
		appended.open_entry('added.txt')!
		write_text(mut appended, 'added')!
		appended.close()
		flushed := os.read_bytes(path)!
		flushed_central := validation_u32(flushed, flushed.len - 6)
		// Appending rewrites descriptors into header metadata, retaining UTF-8 names.
		assert validation_u16(flushed, 6) == 0x0800
		assert validation_u16(flushed, flushed_central + 8) == 0x0800
		mut reader := szip.open(path, .no_compression, .read_only)!
		defer { reader.close() }
		reader.open_entry('résumé/東京.txt')!
		reader.read_entry_buf(contents.data, contents.len)!
		assert contents == validation_payload
	}
}

fn validation_u16(data []u8, pos int) u16 {
	return u16(data[pos]) | (u16(data[pos + 1]) << 8)
}

fn test_written_utf8_names_are_marked_in_both_headers() {
	bytes := utf8_archive_bytes()!
	central := validation_u32(bytes, bytes.len - 6)
	// ZIP readers decode names as CP437 unless general-purpose flag bit 11 is set.
	assert validation_u16(bytes, 6) & 0x0800 != 0
	assert validation_u16(bytes, central + 8) & 0x0800 != 0
}

fn test_append_preserves_existing_name_encoding() {
	path := os.join_path(validation_fixture_root, 'utf8_append.zip')
	source := utf8_archive_bytes()!
	central := validation_u32(source, source.len - 6)
	for utf8 in [false, true]! {
		mut original := source.clone()
		// Simulate an external archive, including legacy CP437 names kept as raw bytes.
		original[6] = 0
		original[central + 8] = 0
		original[7] = if utf8 { u8(8) } else { u8(0) }
		original[central + 9] = original[7]
		if !utf8 {
			original[30] = 0x82
			original[central + 46] = 0x82
		}
		os.write_file_array(path, original)!
		mut appended := szip.open(path, .no_compression, .append)!
		appended.open_entry('new.txt')!
		write_text(mut appended, 'new payload')!
		appended.close()
		bytes := os.read_bytes(path)!
		new_central := validation_u32(bytes, bytes.len - 6)
		expected := if utf8 { u16(0x0800) } else { u16(0) }
		assert validation_u16(bytes, 6) == expected
		assert validation_u16(bytes, new_central + 8) == expected
		assert bytes[30..30 + 'résumé/東京.txt'.len] == original[30..30 + 'résumé/東京.txt'.len]
		mut reader := szip.open(path, .no_compression, .read_only)!
		defer { reader.close() }
		reader.open_entry('new.txt')!
		mut contents := []u8{len: int(reader.size())}
		reader.read_entry_buf(contents.data, contents.len)!
		assert contents.bytestr() == 'new payload'
	}
}

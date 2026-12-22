import compress.szip
import encoding.binary
import encoding.hex
import os
import time

const hello_payload = literal_bytes('hello')

fn literal_bytes(text string) []u8 {
	// These fixtures only borrow static literals. write_entry copies the bytes.
	return unsafe { text.str.vbytes(text.len) }
}

// open_lazy lists entries without decoding any of them, and decodes
// correctly on demand when an entry is actually read.
fn test_open_lazy_lists_and_reads() ! {
	zip_path := os.join_path(os.vtmp_dir(), 'szip_lazy_${os.getpid()}.zip')
	defer { os.rm(zip_path) or {} }
	mut z := szip.open(zip_path, .default_compression, .write)!
	z.open_entry('a.txt')!
	z.write_entry(hello_payload)!
	z.close_entry()
	z.open_entry('dir/b.bin')!
	z.write_entry([]u8{len: 4096, init: 65})!
	z.close_entry()
	z.close()

	mut r := szip.open_lazy(zip_path)!
	assert r.total()! == 2
	// Listing comes from the central directory only.
	r.open_entry_by_index(0)!
	assert r.name() == 'a.txt'
	assert r.size() == 5
	r.open_entry_by_index(1)!
	assert r.name() == 'dir/b.bin'
	assert !r.is_dir()!
	// Reading decodes the single entry on demand.
	r.open_entry('a.txt')!
	mut buf := []u8{len: 5}
	r.read_entry_buf(buf.data, buf.len)!
	assert buf == hello_payload
	r.open_entry('dir/b.bin')!
	assert r.size() == 4096
	r.close()
}

fn local_zip64_fixture() []u8 {
	// Python zipfile.open(..., 'w', force_zip64=True), using DEFLATE and
	// a seekable stream: ZIP64 local sizes, ordinary central-directory sizes.
	return hex.decode('504b03042d000000080000002100d6ec00f4ffffffffffffffff09001400656e7472792e747874010010000d000000000000000f00000000000000abca2c3033512848acccc94f4c0100504b01022d032d000000080000002100d6ec00f40f0000000d000000090000000000000000000000800100000000656e7472792e747874504b05060000000001000100370000004a0000000000') or {
		panic(err)
	}
}

const local_zip64 = local_zip64_fixture()

fn local_zip64_with_extra(extra []u8) []u8 {
	original := local_zip64
	mut bytes := []u8{cap: original.len - 20 + extra.len}
	bytes << original[..39]
	bytes << extra
	bytes << original[59..]
	binary.little_endian_put_u16(mut bytes[28..30], u16(extra.len))
	central := binary.little_endian_u32(original[original.len - 6..])
	binary.little_endian_put_u32(mut bytes[bytes.len - 6..], u32(int(central) + extra.len - 20))
	return bytes
}

fn test_zip64_local_sizes_with_ordinary_central_directory() {
	path := os.join_path(os.vtmp_dir(), 'szip_local_zip64_${os.getpid()}.zip')
	defer { os.rm(path) or {} }
	mut extra := [u8(0xef), 0xbe, 2, 0, 3, 4]
	extra << local_zip64[39..59]
	for fixture in [local_zip64, local_zip64_with_extra(extra)]! {
		os.write_file_array(path, fixture)!
		mut archive := szip.open(path, .no_compression, .read_only)!
		archive.open_entry('entry.txt')!
		assert archive.size() == 13
		mut contents := []u8{len: 13}
		assert archive.read_entry_buf(contents.data, contents.len)! == contents.len
		assert contents == literal_bytes('zip64 payload')
		archive.close()
	}
}

fn test_invalid_zip64_local_sizes_are_rejected() {
	path := os.join_path(os.vtmp_dir(), 'szip_local_zip64_invalid_${os.getpid()}.zip')
	defer { os.rm(path) or {} }
	valid := local_zip64[39..59]
	mut short_field := valid[..12].clone()
	short_field[2] = 8
	mut wrong_size := valid.clone()
	wrong_size[4]++
	mut wrong_csize := valid.clone()
	wrong_csize[12]++
	mut large_size := valid.clone()
	large_size[8] = 1
	for extra in [
		[]u8{},
		[u8(0xef), 0xbe, 0, 0],
		[u8(1), 0, 16],
		valid[..12],
		short_field,
		wrong_size,
		wrong_csize,
		large_size,
		valid.repeat(2),
	]! {
		os.write_file_array(path, local_zip64_with_extra(extra))!
		// `open` only reads the central directory: a local header is checked when
		// its entry is read.
		mut archive := szip.open(path, .no_compression, .read_only)!
		archive.open_entry('entry.txt')!
		mut rejected := false
		archive.read_entry_bytes() or { rejected = true }
		archive.close()
		assert rejected, 'invalid ZIP64 local extra field ${extra} was accepted'
	}
}

// Regression test for read_entry_bytes(): the uncompressed size stored in the
// central directory is untrusted. A crafted archive can declare a plausible
// size there (below any allocation cap) while its local header keeps the true,
// much smaller size. read_entry_bytes() must reject the entry during
// validation instead of letting a caller preallocate from the fake size.
fn test_read_entry_bytes_rejects_inconsistent_central_size() ! {
	dir := os.join_path(os.temp_dir(), 'szip_size_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}

	src := os.join_path(dir, 'a.txt')
	os.write_file(src, 'hello world')!
	archive := os.join_path(dir, 'ok.zip')
	szip.zip_files([src], archive)!

	mut data := os.read_bytes(archive)!
	defer {
		unsafe { data.free() }
	}

	// Find the central-directory entry (PK\x01\x02) and inflate its declared
	// uncompressed size (u32 at header offset 24) to 384 MiB. The local header
	// still declares the real 11 bytes, so the two disagree.
	mut cd := -1
	for i in 0 .. data.len - 4 {
		if data[i] == 0x50 && data[i + 1] == 0x4b && data[i + 2] == 0x01 && data[i + 3] == 0x02 {
			cd = i
			break
		}
	}
	assert cd >= 0
	data[cd + 24] = 0x00
	data[cd + 25] = 0x00
	data[cd + 26] = 0x18 // 0x18000000 == 384 MiB
	data[cd + 27] = 0x00

	bad := os.join_path(dir, 'bad.zip')
	os.write_bytes(bad, data)!

	mut z := szip.open_lazy(bad)!
	defer {
		z.close()
	}
	assert z.total()! == 1
	z.open_entry_by_index(0)!

	mut errored := false
	res := z.read_entry_bytes() or {
		errored = true
		[]u8{}
	}
	assert errored // must fail validation, not allocate 384 MiB
	unsafe { res.free() }
}

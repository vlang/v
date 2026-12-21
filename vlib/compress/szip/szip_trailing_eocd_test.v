import compress.szip
import os

const hello_payload = literal_bytes('hello')

fn literal_bytes(text string) []u8 {
	// These fixtures only borrow static literals. write_entry copies the bytes.
	return unsafe { text.str.vbytes(text.len) }
}

const trailing_root = os.join_path(os.vtmp_dir(), 'szip_trailing_${os.getpid()}')

fn testsuite_begin() {
	if os.exists(trailing_root) {
		os.rmdir_all(trailing_root) or { panic(err) }
	}
	os.mkdir_all(trailing_root) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(trailing_root) or {}
}

// Archives with a few trailing bytes after the end record (interrupted
// downloads, appended markers) must still open: WinRAR and 7-Zip accept
// them, and rejecting them hides perfectly valid archives from users.
fn test_open_archive_with_trailing_bytes() ! {
	zip_path := os.join_path(trailing_root, 'trailing.zip')
	mut z := szip.open(zip_path, .no_compression, .write)!
	z.open_entry('a.txt')!
	z.write_entry(hello_payload)!
	z.close_entry()
	z.close()
	// Append garbage after the end-of-central-directory record.
	os.truncate(zip_path, os.file_size(zip_path) + 8)!
	mut r := szip.open(zip_path, .no_compression, .read_only)!
	assert r.total()! == 1
	r.open_entry_by_index(0)!
	assert r.name() == 'a.txt'
	assert r.size() == 5
	mut buf := []u8{len: 5}
	r.read_entry_buf(buf.data, buf.len)!
	assert buf == hello_payload
	r.close()
}

// A file without any end record is still rejected.
fn test_rejects_file_without_end_record() ! {
	bad := os.join_path(trailing_root, 'bad.zip')
	os.write_bytes(bad, []u8{len: 4096, init: 0xab})!
	mut rejected := false
	szip.open(bad, .no_compression, .read_only) or {
		rejected = true
	}
	assert rejected
}

// An archive whose own end record was stripped must not be accepted just
// because a stored entry happens to be an empty zip (whose 22-byte end
// record is the only signature left in the file): opening such a file as a
// zero-entry archive turns a later append into silent data loss.
fn test_rejects_embedded_empty_eocd() ! {
	// An empty archive: exactly the 22-byte end record.
	inner_path := os.join_path(trailing_root, 'inner.zip')
	mut zi := szip.open(inner_path, .no_compression, .write)!
	zi.close()
	assert os.file_size(inner_path) == 22
	// Outer archive: the empty inner zip stored verbatim plus one more file.
	outer_path := os.join_path(trailing_root, 'outer.zip')
	mut zo := szip.open(outer_path, .no_compression, .write)!
	zo.open_entry('inner.zip')!
	zo.write_entry(os.read_bytes(inner_path)!)!
	zo.close_entry()
	zo.open_entry('photo.jpg')!
	zo.write_entry(literal_bytes('jpegdata'))!
	zo.close_entry()
	zo.close()
	// Strip the outer end record: only the embedded empty zip's signature
	// remains inside the file.
	os.truncate(outer_path, os.file_size(outer_path) - 22)!
	mut rejected := false
	szip.open(outer_path, .no_compression, .read_only) or {
		rejected = true
	}
	assert rejected
	mut rejected_lazy := false
	szip.open_lazy(outer_path) or {
		rejected_lazy = true
	}
	assert rejected_lazy
}

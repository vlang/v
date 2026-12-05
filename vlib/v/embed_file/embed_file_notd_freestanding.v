module embed_file

import os

@[manualfree]
fn reload_from_file_at_runtime(mut ed EmbedFileData) {
	resource_path := os.resource_abs_path(ed.path)
	defer { unsafe { resource_path.free() } }
	mut path := resource_path
	if !os.is_file(path) {
		path = ed.apath
		if !os.is_file(path) {
			panic('EmbedFileData error: files "${ed.path}" and "${ed.apath}" do not exist')
		}
	}
	bytes := os.read_bytes(path) or {
		panic('EmbedFileData error: "${path}" could not be read: ${err}')
	}
	// read_bytes returns an array-managed buffer, not a raw allocation.
	// EmbedFileData.free releases its owned payload as a raw pointer.
	defer { unsafe { bytes.free() } }
	ed.uncompressed = unsafe { &u8(memdup(bytes.data, bytes.len)) }
	ed.free_uncompressed = true
	// The file can differ from the one that was there when the program was compiled.
	// Callers copy `len` bytes from `uncompressed`, so a stale size would cut a file
	// that grew, and read past the end of one that shrank. `len` is read-only for the
	// users of an `EmbedFileData`, hence the pointer.
	unsafe {
		mut size := &int(&ed.len)
		*size = bytes.len
	}
}

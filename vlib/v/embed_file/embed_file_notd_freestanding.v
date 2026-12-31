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
	load_runtime_payload(mut ed, path)
}

// Transfer the file buffer to ed. A string owns its allocation directly, so
// EmbedFileData.free can release it without an array header.
@[manualfree]
fn load_runtime_payload(mut ed EmbedFileData, path string) {
	bytes := os.read_file(path) or {
		panic('EmbedFileData error: "${path}" could not be read: ${err}')
	}
	ed.uncompressed = bytes.str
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

module container

import browser.fs
import encoding.base64
import json2

// RootfsFile is one file sent to the container worker. `base64` keeps binary
// contents intact through JSON.
pub struct RootfsFile {
pub:
	base64 string
}

// rootfs_files_json encodes a memory rootfs as the `files` object accepted by
// container_start. Every file is base64 encoded so binary layers survive.
pub fn rootfs_files_json(vfs &fs.MemoryFileSystem) string {
	mut files := map[string]RootfsFile{}
	for entry in vfs.entries() {
		files[entry.path] = RootfsFile{
			base64: base64.encode(entry.data)
		}
	}
	return json2.encode(files)
}

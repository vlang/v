module container

import browser.fs
import encoding.base64
import json2

fn test_rootfs_files_json_roundtrip() {
	mut vfs := fs.new_memory()
	vfs.write_text('etc/os-release', 'NAME=test')!
	vfs.write('bin/guest', [u8(0), u8(0x7f), u8(0xff)])!
	encoded := rootfs_files_json(vfs)
	files := json2.decode[map[string]RootfsFile](encoded)!
	assert files.len == 2
	assert base64.decode(files['etc/os-release'].base64) == 'NAME=test'.bytes()
	assert base64.decode(files['bin/guest'].base64) == [u8(0), u8(0x7f), u8(0xff)]
}

fn test_rootfs_files_json_empty() {
	vfs := fs.new_memory()
	assert rootfs_files_json(vfs) == '{}'
}

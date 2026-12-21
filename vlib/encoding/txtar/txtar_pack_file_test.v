import encoding.txtar
import os

// pack takes the single-file path when the source is a file, not a folder.
fn test_pack_single_file() {
	path := os.join_path(os.vtmp_dir(), 'txtar_pack_single_${os.getpid()}.txt')
	content := 'one\ntwo\n'
	os.write_file(path, content)!
	defer {
		os.rm(path) or {}
	}
	a := txtar.pack(path, 'single file')!
	assert a.comment == 'single file'
	assert a.files.len == 1
	assert a.files[0].path == os.file_name(path)
	assert a.files[0].content == content
}

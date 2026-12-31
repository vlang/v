// vtest vflags: -autofree -nocache
import os

fn test_mmap_bytes_preserves_shared_view_with_autofree() ! {
	path := os.join_path(os.vtmp_dir(), 'mmap_view_autofree_${os.getpid()}.bin')
	defer { os.rm(path) or {} }
	os.write_file(path, 'hello')!
	mut mapping := os.mmap_open(path, .read_write)!
	defer { mapping.close() }
	mut first := unsafe { mapping.bytes() }
	second := unsafe { mapping.bytes() }
	first[0] = `J`
	assert second[0] == `J`
	mapping.sync()!
	assert os.read_file(path)! == 'Jello'
}

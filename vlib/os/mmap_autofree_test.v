// vtest vflags: -autofree -gc none -nocache
import os

fn close_empty_mapping() {
	mut mapping := os.Mmap{}
	mapping.close()
	mapping.close()
	assert mapping.len() == 0
}

fn test_mmap_value_cleanup_does_not_call_terminal_release() {
	close_empty_mapping()
}

fn test_mmap_constructor_wrapper_can_be_released_with_autofree() ! {
	path := os.join_path(os.vtmp_dir(), 'mmap_autofree_${os.getpid()}.bin')
	defer { os.rm(path) or {} }
	mut mapping := os.mmap_create(path, 4)!
	assert mapping.len() == 4
	unsafe { mapping.release() }
}

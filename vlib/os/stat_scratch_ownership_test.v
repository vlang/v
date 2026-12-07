module os

fn test_stat_scratch_ownership() {
	$if !windows && !freestanding && !syscalls {
		file := stat(@FILE)!
		assert file.get_filetype() == .regular
		assert file.size > 0
		link_info := lstat(@FILE)!
		assert link_info.inode == file.inode
		assert link_info.size == file.size
		assert is_dir('.')
		assert is_file(@FILE)
	}
}

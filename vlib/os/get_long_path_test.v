module os

// temp_dir frees the path that it passes to get_long_path, also in the C code for `-os cross`,
// which has the get_long_path of the system that it was made on.
fn test_get_long_path_returns_a_copy() ! {
	path := join_path('a', 'folder')
	long_path := get_long_path(path)!
	assert long_path == path
	assert voidptr(long_path.str) != voidptr(path.str)
}

import os

fn test_windows_extended_path_adds_the_prefix_to_absolute_paths() {
	assert os.windows_extended_path(r'C:\dir\file.txt') == r'\\?\C:\dir\file.txt'
	assert os.windows_extended_path('C:/dir/file.txt') == r'\\?\C:\dir\file.txt'
	assert os.windows_extended_path(r'\\server\share\file.txt') == r'\\?\UNC\server\share\file.txt'
}

fn test_windows_extended_path_keeps_what_already_has_a_prefix() {
	for path in [r'\\?\C:\dir', r'\\?\UNC\server\share\dir', r'\\.\pipe\name'] {
		assert os.windows_extended_path(path) == path
	}
}

fn test_windows_extended_path_keeps_paths_that_the_prefix_cannot_spell() {
	for path in ['', 'file.txt', r'dir\file.txt', r'C:file.txt', r'\dir\file.txt'] {
		assert os.windows_extended_path(path) == path
	}
}

// With the prefix each of these could name another item than the plain path does.
fn test_windows_extended_path_keeps_paths_that_windows_would_change() {
	for path in [r'C:\dir\file.', r'C:\dir\file ', r'C:\dir.\file', r'C:\dir\..\file', r'C:\.\file',
		r'C:\dir\\file', r'C:\dir\NUL', r'C:\dir\nul.txt', r'C:\com1\file'] {
		assert os.windows_extended_path(path) == path
	}
}

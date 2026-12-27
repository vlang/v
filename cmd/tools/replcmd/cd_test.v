module replcmd

fn test_windows_cd_preserves_unc_paths() {
	assert cd_directory(r'\\server\share', true)! == r'\\server\share'
	assert cd_directory(r'"\\server\my share"', true)! == r'\\server\my share'
	assert cd_directory(r"'\\server\my share'", true)! == r'\\server\my share'
	assert cd_directory(r'"\\server\my share\"', true)! == r'\\server\my share\'
}

fn test_unix_cd_keeps_backslash_escapes() {
	assert cd_directory(r'my\ folder', false)! == 'my folder'
	assert cd_directory(r'\\folder', false)! == r'\folder'
}

import os

// All inode tests share one temporary directory, removed at the end of the suite.
const tfolder = os.join_path(os.vtmp_dir(), 'inode_tests_${os.getpid()}')

const owner_file = os.join_path(tfolder, 'owner.txt')

fn testsuite_begin() {
	eprintln('inode test directory = ${tfolder}')
	os.rmdir_all(tfolder) or {}
	assert !os.is_dir(tfolder)
	os.mkdir(tfolder)!
	assert os.is_dir(tfolder)
	mut file := os.open_file(owner_file, 'w', 0o600)!
	file.close()
}

fn testsuite_end() {
	os.rmdir_all(tfolder) or { panic(err) }
	assert !os.is_dir(tfolder)
}

fn test_inode_file_type() {
	mode := os.inode(owner_file)
	assert mode.typ == .regular
}

fn test_inode_file_owner_permission() {
	mode := os.inode(owner_file)
	assert mode.owner.read
	assert mode.owner.write
	assert !mode.owner.execute
}

fn test_inode_file_permissions_bitmask() {
	if os.user_os() == 'windows' {
		println('> skipping ${@FN} on windows')
		return
	}
	filename := os.join_path(tfolder, 'test3.txt')
	mut file := os.open_file(filename, 'w', 0o641) or { return }
	file.close()
	mode := os.inode(filename)
	os.rm(filename) or {}
	assert mode.bitmask() == 0o641
}

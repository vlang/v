import os

const root = os.join_path(os.vtmp_dir(), 'mkdir_all_network_${os.getpid()}')

// share_host is another name for this computer. `\\127.0.0.1\C$\dir` is `C:\dir`, reached
// through the share that Windows keeps for each drive.
const share_host = '127.0.0.1'

fn testsuite_begin() {
	os.rmdir_all(root) or {}
	os.mkdir(root)!
}

fn testsuite_end() {
	os.chdir(os.vtmp_dir())!
	os.rmdir_all(root) or {}
}

// share_of returns the network spelling of `root`, or none where this account can't use
// the drive shares.
fn share_of() ?string {
	if root.len < 3 || root[1] != `:` {
		return none
	}
	share := '\\\\${share_host}\\${root[..1]}$\\${root[3..]}'
	if !os.is_dir(share) {
		eprintln('skipping, `${share}` can not be reached')
		return none
	}
	return share
}

// check_makes expects `spelling` to make `name\a\b` in `root`, also when it is there already.
fn check_makes(spelling string, name string) {
	os.mkdir_all(spelling) or {
		assert false, 'mkdir_all(`${spelling}`): ${err}'
		return
	}
	made := os.join_path(root, name, 'a', 'b')
	assert os.is_dir(made), 'mkdir_all(`${spelling}`) did not make `${made}`'
	os.mkdir_all(spelling) or { assert false, 'mkdir_all(`${spelling}`) again: ${err}' }
}

fn test_every_spelling_of_a_network_path() {
	share := share_of() or { return }
	check_makes('${share}\\plain\\a\\b', 'plain')
	check_makes('${share}\\trailing\\a\\b\\', 'trailing')
	check_makes('${share}\\\\doubled\\\\a\\b', 'doubled')
	check_makes('${share}/forward/a/b'.replace('\\', '/'), 'forward')
	check_makes('/\\${share[2..]}/mixed\\a/b', 'mixed')
}

// mkdir drops the `\\?\` prefix, and with it the dot that the prefix is there to keep. Until it
// does not, mkdir_all refuses these paths rather than make `name` for `name.`.
fn test_a_path_with_a_device_prefix_makes_no_other_folder() {
	for prefix in ['\\\\?\\', '\\\\.\\', '//?/'] {
		mut failed := false
		os.mkdir_all('${prefix}${root}\\dotted.\\a') or { failed = true }
		assert failed, '`${prefix}` was accepted'
		assert !os.exists(os.join_path(root, 'dotted')), '`${prefix}` made another folder'
	}
	// What follows the prefix is no drive here, so it must not become a folder on this drive.
	os.chdir(root)!
	name := 'v_mkdir_all_${os.getpid()}'
	for prefix in ['\\\\.\\', '//./', '\\\\?\\'] {
		check_fails('${prefix}${name}\\a', '\\${name}')
		check_fails('${prefix}${name}', '\\${name}')
	}
}

// These start with at most one separator, or with more than two, so they name no server.
fn test_paths_without_a_server_keep_their_meaning() {
	if root.len < 3 || root[1] != `:` {
		return
	}
	os.chdir(root)!
	check_makes('${root}\\drive\\a\\b', 'drive')
	check_makes('${root[2..]}\\rooted\\a\\b', 'rooted')
	check_makes('\\\\${root[2..]}\\three\\a\\b', 'three')
	check_makes('${root[..2]}drive_relative\\a\\b', 'drive_relative')
	check_makes('relative\\a\\b', 'relative')
}

// check_fails expects mkdir_all to refuse `path`, and to leave no `stray` on the current
// drive, which is where a path that lost one of its two first separators ends up.
fn check_fails(path string, stray string) {
	mut failed := false
	os.mkdir_all(path) or { failed = true }
	made_stray := os.exists(stray)
	if made_stray {
		os.rmdir_all(stray) or {}
	}
	assert !made_stray, 'mkdir_all(`${path}`) made `${stray}`'
	assert failed, 'mkdir_all(`${path}`) reported no error'
}

fn test_a_missing_share_is_an_error() {
	os.chdir(root)!
	share := 'v_mkdir_all_${os.getpid()}'
	check_fails('\\\\${share_host}\\${share}\\a\\b', '\\${share_host}\\${share}')
	check_fails('\\\\${share_host}\\${share}', '\\${share_host}\\${share}')
}

// A path with a server and no share names no folder.
fn test_a_server_without_a_share_is_an_error() {
	os.chdir(root)!
	host := 'v-mkdir-all-${os.getpid()}.invalid'
	check_fails('\\\\${host}', '\\${host}')
	check_fails('\\\\${host}\\', '\\${host}')
	check_fails('//${host}', '\\${host}')
	// This one starts like the `\\.\` prefix, and is a server all the same.
	check_fails('\\\\.${host}', '\\.${host}')
}

// These names look like the start of a `\\?\` or `\\.\` path and are servers, so the error is
// the one that Windows gives for a server it can't find, not the one for a prefix.
fn test_a_server_that_looks_like_a_prefix_is_a_server() {
	prefix_error := error_message('\\\\?\\v_mkdir_all\\a').all_after('error: ')
	assert prefix_error != ''
	for server in ['.v-mkdir-all-${os.getpid()}', 'q'] {
		message := error_message('\\\\${server}\\v_mkdir_all\\a')
		assert message != '', server
		assert !message.contains(prefix_error), message
	}
}

fn error_message(path string) string {
	os.mkdir_all(path) or { return err.msg() }
	return ''
}

// Nothing follows the two separators or the prefix, so there is no folder to make.
fn test_the_start_of_a_network_path_alone_is_an_error() {
	for path in ['\\\\', '//', '\\\\?', '\\\\?\\', '\\\\.', '\\\\.\\'] {
		mut failed := false
		os.mkdir_all(path) or { failed = true }
		assert failed, 'mkdir_all(`${path}`) reported no error'
	}
}

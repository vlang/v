import os

const opts_root = os.join_path(os.vtmp_dir(), 'os_open_file_opts_${os.getpid()}')

fn testsuite_begin() {
	os.rmdir_all(opts_root) or {}
	os.mkdir_all(opts_root)!
}

fn testsuite_end() {
	os.rmdir_all(opts_root) or {}
}

fn in_opts_root(parts ...string) string {
	mut path := opts_root
	for part in parts {
		path = os.join_path_single(path, part)
	}
	return path
}

// make_dir_link makes `link` a link to the folder `target`, and reports whether it could.
// On Windows it makes a junction, which unlike a symlink needs no privileges.
fn make_dir_link(target string, link string) bool {
	$if windows {
		return os.exec(['cmd', '/c', 'mklink', '/J', link, target]).exit_code == 0
	} $else {
		os.symlink(target, link) or { return false }
		return true
	}
}

fn remove_dir_link(link string) {
	$if windows {
		os.rmdir(link) or {}
	} $else {
		os.rm(link) or {}
	}
}

fn test_open_file_opts_defaults_to_read_mode() {
	path := in_opts_root('default.txt')
	os.write_file(path, 'default')!
	mut f := os.open_file_opts(path, os.OpenOptions{})!
	content := f.read_bytes(7).bytestr()
	f.close()
	assert content == 'default'
}

fn test_open_file_opts_creates_and_appends() {
	path := in_opts_root('modes.txt')
	os.rm(path) or {}
	mut w := os.open_file_opts(path, os.OpenOptions{ mode: 'w' })!
	w.write_string('one')!
	w.close()
	mut a := os.open_file_opts(path, os.OpenOptions{ mode: 'a' })!
	a.write_string('-two')!
	a.close()
	assert os.read_file(path)! == 'one-two'
}

fn test_open_file_opts_reports_a_bad_mode() {
	if _ := os.open_file_opts(in_opts_root('bad.txt'), os.OpenOptions{ mode: 'x' }) {
		assert false, 'mode `x` alone must fail'
	} else {
		assert err.msg().contains('must be combined with `w` or `a`')
	}
}

fn test_open_file_opts_no_follow_opens_a_regular_file() {
	path := in_opts_root('regular.txt')
	os.write_file(path, 'regular')!
	mut f := os.open_file_opts(path, os.OpenOptions{ no_follow: true })!
	st := f.stat()!
	f.close()
	assert st.get_filetype() == .regular
	assert st.size == 7
}

fn test_open_file_opts_no_follow_rejects_a_directory_link() {
	target := in_opts_root('linked_target')
	os.mkdir_all(target)!
	link := in_opts_root('dir_link')
	remove_dir_link(link)
	if !make_dir_link(target, link) {
		eprintln('> skipping ${@FN}: could not create a directory link in ${opts_root}')
		return
	}
	if _ := os.open_file_opts(link, os.OpenOptions{ no_follow: true }) {
		assert false, 'no_follow opened a link'
	}
}

// no_follow only changes how a link is treated: a plain directory opens, or fails to
// open, the same way with and without it (on Windows, _wopen refuses a directory).
fn test_open_file_opts_no_follow_treats_a_plain_directory_like_open_file() {
	dir := in_opts_root('plain_dir')
	os.mkdir_all(dir)!
	mut plain_opened := false
	if mut f := os.open_file_opts(dir, os.OpenOptions{}) {
		f.close()
		plain_opened = true
	}
	mut no_follow_opened := false
	if mut f := os.open_file_opts(dir, os.OpenOptions{ no_follow: true }) {
		f.close()
		no_follow_opened = true
	}
	assert no_follow_opened == plain_opened
	$if windows {
		assert !no_follow_opened
	}
}

fn test_open_file_opts_no_follow_rejects_a_file_link_and_follows_it_without() {
	$if windows {
		// A file symlink needs a privilege, so the directory link test above covers
		// no_follow on Windows.
		return
	}
	target := in_opts_root('file_target.txt')
	os.write_file(target, 'target')!
	link := in_opts_root('file_link.txt')
	os.rm(link) or {}
	os.symlink(target, link)!
	if _ := os.open_file_opts(link, os.OpenOptions{ no_follow: true }) {
		assert false, 'no_follow opened a symlink'
	}
	mut f := os.open_file_opts(link, os.OpenOptions{})!
	content := f.read_bytes(6).bytestr()
	f.close()
	assert content == 'target'
}

// A reader that resolved a path, checked that it is inside its root, and then opens it,
// must not reach a link that was swapped in after the check.
fn test_open_file_opts_no_follow_never_opens_a_swapped_link() {
	root := in_opts_root('jail')
	outside := in_opts_root('outside')
	os.rmdir_all(root) or {}
	os.rmdir_all(outside) or {}
	os.mkdir_all(root)!
	os.mkdir_all(outside)!
	os.write_file(os.join_path_single(outside, 'secret.txt'), 'secret')!
	path := os.join_path_single(root, 'entry')
	os.write_file(path, 'inside')!
	assert os.real_path(path).starts_with(os.real_path(root))
	// The swap: the path is now a link out of the root.
	os.rm(path)!
	if !make_dir_link(outside, path) {
		eprintln('> skipping ${@FN}: could not create a directory link in ${root}')
		return
	}
	if mut f := os.open_file_opts(path, os.OpenOptions{ no_follow: true }) {
		f.close()
		assert false, 'the link swapped in after the check was followed'
	}
}

fn test_file_stat_matches_the_path_stat() {
	path := in_opts_root('stat.txt')
	os.write_file(path, 'twelve chars')!
	mut f := os.open(path)!
	st := f.stat()!
	f.close()
	pst := os.stat(path)!
	assert st.get_filetype() == .regular
	assert st.size == 12
	assert st.size == pst.size
	assert st.mode == pst.mode
	$if !windows {
		lst := os.lstat(path)!
		assert st.dev == lst.dev
		assert st.inode == lst.inode
	}
}

fn test_file_stat_describes_the_opened_file_after_a_swap() {
	path := in_opts_root('swap.txt')
	moved := in_opts_root('swap_old.txt')
	os.rm(moved) or {}
	os.write_file(path, 'short')!
	// no_follow shares the file for renaming on Windows, where a plain open does not.
	mut f := os.open_file_opts(path, os.OpenOptions{ no_follow: true })!
	defer {
		f.close()
	}
	before := f.stat()!
	os.rename(path, moved) or {
		eprintln('> skipping ${@FN}: cannot rename an open file here: ${err}')
		return
	}
	os.write_file(path, 'a much longer replacement')!
	after := f.stat()!
	assert before.size == 5
	assert after.size == 5
	assert after.inode == before.inode
}

fn test_file_stat_of_a_closed_file_fails() {
	path := in_opts_root('closed.txt')
	os.write_file(path, 'closed')!
	mut f := os.open(path)!
	f.close()
	if _ := f.stat() {
		assert false, 'stat of a closed file must fail'
	}
}

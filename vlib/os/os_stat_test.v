import os
import rand
import time

fn test_stat() {
	start_time := time.utc().add(-2 * time.second)

	temp_dir := os.join_path(os.temp_dir(), rand.ulid())
	os.mkdir(temp_dir)!
	defer {
		os.rmdir(temp_dir) or {}
	}

	test_file := os.join_path(temp_dir, rand.ulid())
	test_content := rand.ulid()
	os.write_file(test_file, test_content)!
	defer {
		os.rm(test_file) or {}
	}

	end_time := time.utc()

	mut fstat := os.stat(test_file)!
	eprintln(@LOCATION)
	eprintln(' |  start_time: ${start_time.unix()}\n |    end_time: ${end_time.unix()}\n | fstat.ctime: ${fstat.ctime}\n | fstat.mtime: ${fstat.mtime}')
	assert fstat.get_filetype() == .regular
	assert fstat.size == u64(test_content.len)
	assert fstat.ctime >= start_time.unix()
	assert fstat.ctime <= end_time.unix()
	assert fstat.mtime >= start_time.unix()
	assert fstat.mtime <= end_time.unix()

	$if !windows {
		os.chmod(test_file, 0o600)!
		fstat = os.stat(test_file)!

		mut fmode := fstat.get_mode()
		assert fmode.typ == .regular
		assert fmode.owner.read && fmode.owner.write && !fmode.owner.execute
		assert !fmode.group.read && !fmode.group.write && !fmode.group.execute
		assert !fmode.others.read && !fmode.others.write && !fmode.others.execute

		os.chmod(test_file, 0o421)!
		fstat = os.stat(test_file)!
		fmode = fstat.get_mode()
		assert fmode.owner.read && !fmode.owner.write && !fmode.owner.execute
		assert !fmode.group.read && fmode.group.write && !fmode.group.execute
		assert !fmode.others.read && !fmode.others.write && fmode.others.execute

		os.chmod(test_file, 0o600)!
	}

	// When using the Time struct, allow for up to 1 second difference due to nanoseconds
	// which are not captured in the timestamp
	dstat := os.stat(temp_dir)!
	assert dstat.get_filetype() == .directory
	assert fstat.dev == dstat.dev, 'File and directory should be created on same device'
	$if !freebsd && !openbsd {
		assert fstat.rdev == dstat.rdev, 'File and directory should have same device ID'
	} $else {
		// On FreeBSD and OpenBSD, the rdev values are not necessarily the same for non-devices
		// such as regular files and directories.
		//    assert fstat.rdev != dstat.rdev, 'File and directory should not have same device ID'
		// However, see also https://discord.com/channels/592103645835821068/592114487759470596/1222322061217632347 :
		// > They may be different but don't have to be.
		// > On zfs it seems to be 0.
		// Once upon a time (Unix v7) it was (major<<8)|minor to indicate the underlying raw device but those days are long gone.
	}
}

// A private temp root, named with the pid so two runs on the same host cannot
// collide over the same directory.
fn file_meta_root() string {
	root := os.join_path(os.vtmp_dir(), 'os_file_meta_tests_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir(root) or { panic(err) }
	return root
}

fn test_posix_get_error_msg_renders_errno_codes() {
	assert os.posix_get_error_msg(0) != ''
	assert os.posix_get_error_msg(1) != ''
	assert os.posix_get_error_msg(2) == 'No such file or directory'
	// An unknown code must not call strerror(NULL) either.
	assert os.posix_get_error_msg(-1) != ''
}

fn test_stat_and_lstat_agree_on_a_regular_file() {
	root := file_meta_root()
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'data.txt')
	content := 'a file with a few bytes'
	os.write_file(path, content)!

	st := os.stat(path)!
	lst := os.lstat(path)!
	assert st.size == u64(content.len)
	assert lst.size == u64(content.len)
	assert st.mtime > 0
	assert lst.mtime == st.mtime
	assert st.mode == lst.mode
	assert st.inode == lst.inode
}

fn test_utime_sets_access_and_modification_times() {
	root := file_meta_root()
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'timed.txt')
	os.write_file(path, 't')!

	os.utime(path, 1000000, 2000000)!
	assert os.lstat(path)!.atime == 1000000
	assert os.lstat(path)!.mtime == 2000000

	os.utime(os.join_path(root, 'missing.txt'), 1000, 1000) or {
		assert err.code() == 2 // ENOENT
		return
	}
	assert false, 'utime() on a missing file should have failed'
}

fn test_walk_ext_finds_matching_files_recursively() {
	root := file_meta_root()
	defer {
		os.rmdir_all(root) or {}
	}
	nested := os.join_path(root, 'nested')
	deep := os.join_path(nested, 'deeper')
	os.mkdir(nested)!
	os.mkdir(deep)!
	os.write_file(os.join_path(root, 'top.v'), 'a')!
	os.write_file(os.join_path(root, 'top.txt'), 'b')!
	os.write_file(os.join_path(deep, 'deep.v'), 'c')!
	os.write_file(os.join_path(root, '.hidden.v'), 'd')!

	assert os.walk_ext(root, '.zzz', os.WalkParams{}).len == 0

	names := os.walk_ext(root, '.v', os.WalkParams{}).map(os.file_name(it))
	assert 'top.v' in names
	assert 'deep.v' in names
	assert 'top.txt' !in names
	// Hidden entries are skipped unless the option asks for them.
	assert '.hidden.v' !in names

	with_hidden := os.walk_ext(root, '.v', hidden: true).map(os.file_name(it))
	assert '.hidden.v' in with_hidden
	assert 'top.v' in with_hidden

	// A path that is not a directory has nothing to walk.
	assert os.walk_ext(os.join_path(root, 'top.v'), '.v', os.WalkParams{}).len == 0
}

fn test_cp_all_copies_a_tree_and_rejects_a_missing_source() {
	root := file_meta_root()
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(root, 'src')
	src_sub := os.join_path(src, 'sub')
	os.mkdir(src)!
	os.mkdir(src_sub)!
	os.write_file(os.join_path(src, 'x.txt'), 'X')!
	os.write_file(os.join_path(src_sub, 'y.txt'), 'Y')!

	dst := os.join_path(root, 'dst')
	os.cp_all(src, dst, true)!
	assert os.read_file(os.join_path(dst, 'x.txt'))! == 'X'
	assert os.read_file(os.join_path(dst, 'sub', 'y.txt'))! == 'Y'
	// Re-copying with overwrite is allowed and leaves the tree intact.
	os.cp_all(src, dst, true)!
	assert os.read_file(os.join_path(dst, 'sub', 'y.txt'))! == 'Y'

	missing := os.join_path(root, 'nope')
	os.cp_all(missing, dst, true) or {
		assert err.msg() == "Source path doesn't exist: ${missing}"
		return
	}
	assert false, 'cp_all() on a missing source should have failed'
}

fn test_cp_all_rejects_a_destination_inside_the_source() {
	root := file_meta_root()
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(root, 'src')
	os.mkdir_all(os.join_path(src, 'sub'))!
	os.write_file(os.join_path(src, 'x.txt'), 'X')!

	for dst in [src, os.join_path(src, 'backup'), os.join_path(src, 'sub', 'deep', 'backup')] {
		os.cp_all(src, dst, true) or {
			assert err.msg() == 'cp_all: cannot copy a directory into itself', err.msg()
			continue
		}
		assert false, 'cp_all() accepted a destination inside the source: ${dst}'
	}
	dot_dot_dst := os.join_path(src, '..', 'src', 'backup')
	os.cp_all(src, dot_dot_dst, true) or {
		assert err.msg() == 'cp_all: cannot copy a directory into itself', err.msg()
	}
	assert !os.exists(os.join_path(src, 'backup'))
	// A relative destination resolves against the current folder.
	old_wd := os.getwd()
	os.chdir(src)!
	defer {
		os.chdir(old_wd) or {}
	}
	os.cp_all(src, 'backup', true) or {
		assert err.msg() == 'cp_all: cannot copy a directory into itself', err.msg()
	}
	assert !os.exists(os.join_path(src, 'backup'))
	// A destination reached through a link to the source is inside it too.
	link_dst := os.join_path(root, 'link')
	$if !windows && !js {
		os.symlink(src, link_dst)!
		os.cp_all(src, os.join_path(link_dst, 'backup'), true) or {
			assert err.msg() == 'cp_all: cannot copy a directory into itself', err.msg()
		}
		assert !os.exists(os.join_path(src, 'backup'))
		// Also through a link to a subfolder of the source.
		sub_link := os.join_path(root, 'sub_link')
		os.symlink(os.join_path(src, 'sub'), sub_link)!
		os.cp_all(src, os.join_path(sub_link, 'backup'), true) or {
			assert err.msg() == 'cp_all: cannot copy a directory into itself', err.msg()
		}
		assert !os.exists(os.join_path(src, 'sub', 'backup'))
	}
	mut names := os.ls(src)!
	names.sort()
	assert names == ['sub', 'x.txt']

	// A sibling whose name starts with the source name is not inside it.
	sibling := os.join_path(root, 'src_copy')
	os.cp_all(src, sibling, true)!
	assert os.read_file(os.join_path(sibling, 'x.txt'))! == 'X'
}

// If a child copy fails, cleanup can also fail because the destination already
// contains files. Preserve the original copy error.
fn test_cp_all_preserves_child_error_when_destination_is_nonempty() {
	root := file_meta_root()
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(root, 'src')
	dst := os.join_path(root, 'dst')
	src_child := os.join_path(src, 'child')
	dst_child := os.join_path(dst, 'child')
	os.mkdir(src)!
	os.mkdir(src_child)!
	os.mkdir(dst)!
	os.mkdir(dst_child)!
	os.write_file(os.join_path(dst_child, 'sentinel.txt'), 'retained') or { panic(err) }
	// A file conflict stops the child copy. The populated destination
	// child makes the outer directory cleanup fail as well.
	os.write_file(os.join_path(src_child, 'sentinel.txt'), 'replacement')!
	os.cp_all(src, dst, false) or {
		assert err.msg() == 'Destination file path already exist', err.msg()
		assert os.read_file(os.join_path(dst_child, 'sentinel.txt'))! == 'retained'
		return
	}
	assert false, 'an existing file should prevent copying without overwrite'
}

fn test_mv_by_cp_moves_files_and_folders() {
	root := file_meta_root()
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(root, 'mvdir')
	os.mkdir(src)!
	os.write_file(os.join_path(src, 'z.txt'), 'Z')!

	dst := os.join_path(root, 'moved')
	os.mv_by_cp(src, dst, overwrite: true)!
	assert os.read_file(os.join_path(dst, 'z.txt'))! == 'Z'
	assert !os.exists(src)

	single := os.join_path(root, 'single.txt')
	os.write_file(single, 'S')!
	single_dst := os.join_path(root, 'single_moved.txt')
	os.mv_by_cp(single, single_dst, overwrite: true)!
	assert os.read_file(single_dst)! == 'S'
	assert !os.exists(single)
}

fn test_disk_usage_reports_free_and_total_space() {
	usage := os.disk_usage(os.vtmp_dir())!
	assert usage.total > 0
	assert usage.available > 0
	assert usage.available <= usage.total
	assert usage.used > 0

	os.disk_usage(os.join_path(os.vtmp_dir(), 'no-such-directory-${os.getpid()}')) or {
		assert err.msg() == 'cannot get disk usage of path'
		return
	}
	assert false, 'disk_usage() on a missing path should have failed'
}

// statvfs counts f_blocks in f_frsize units. f_bsize, the preferred I/O size, is
// far larger on macOS, FreeBSD and Solaris, so a total computed from it overstates
// the disk size. The total must match the 1024-blocks column of `df -Pk`.
fn test_disk_usage_total_matches_df() {
	$if windows {
		return
	}
	dir := os.vtmp_dir()
	res := os.exec(['df', '-Pk', dir])
	if res.exit_code != 0 {
		eprintln('skipping: `df -Pk` failed: ${res.output}')
		return
	}
	lines := res.output.trim_space().split_into_lines()
	fields := lines.last().fields()
	// Find the capacity column (`NN%`); the 1024-blocks column is three before it.
	// Searching for it keeps spaces in the file system name or mount point harmless.
	mut df_total := u64(0)
	for i, field in fields {
		if i >= 3 && field.len > 1 && field.ends_with('%') && field#[..-1].is_int() {
			df_total = fields[i - 3].u64() * 1024
			break
		}
	}
	if df_total == 0 {
		eprintln('skipping: cannot parse `df -Pk` output: ${res.output}')
		return
	}
	total := os.disk_usage(dir)!.total
	diff := if total > df_total { total - df_total } else { df_total - total }
	assert diff * 100 <= df_total, 'disk_usage total ${total} vs df ${df_total}'
}

fn test_utime_directory() {
	dir := os.join_path(os.vtmp_dir(), 'utime_directory_${os.getpid()}')
	os.mkdir(dir)!
	defer {
		os.rmdir_all(dir) or { panic(err) }
	}
	child := os.join_path(dir, 'child.txt')
	os.write_file(child, 'keep the directory contents')!
	atime := i64(2_147_483_648)
	mtime := i64(2_306_102_494)
	os.utime(dir, atime, mtime)!
	assert os.file_last_mod_unix(dir) == mtime
	$if !windows {
		assert (os.stat(dir)!).atime == atime
	}
	assert os.read_file(child)! == 'keep the directory contents'
	os.utime(dir, atime, 1_704_067_200)!
	assert os.file_last_mod_unix(dir) == 1_704_067_200
}

fn test_utime_unicode_file_and_directory() {
	dir := os.join_path(os.vtmp_dir(), 'utime_世界_${os.getpid()}')
	os.mkdir(dir)!
	defer {
		os.rmdir_all(dir) or { panic(err) }
	}
	file := os.join_path(dir, 'étoile.txt')
	os.write_file(file, 'contents')!
	mtime := i64(2_306_102_494)
	os.utime(file, 1_704_067_200, mtime)!
	assert os.file_last_mod_unix(file) == mtime
	assert os.read_file(file)! == 'contents'
	os.utime(dir, 1_704_067_200, mtime)!
	assert os.file_last_mod_unix(dir) == mtime
}

fn test_utime_missing_path() {
	missing := os.join_path(os.vtmp_dir(), 'utime_missing_${os.getpid()}', 'file.txt')
	assert !os.exists(missing)
	if _ := os.utime(missing, 1_704_067_200, 1_704_067_200) {
		assert false, 'utime must not create a missing file'
	} else {
		assert os.is_not_exist(err)
	}
	assert !os.exists(missing)
}

fn test_data_dir() {
	d := os.data_dir()
	assert d.len > 0
}

fn test_state_dir() {
	d := os.state_dir()
	assert d.len > 0
}

fn test_local_bin_dir() {
	d := os.local_bin_dir()
	assert d.len > 0
}

fn test_mv_directory_fallback_keeps_source_name() {
	root := file_meta_root()
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(root, 'pkg')
	target := os.join_path(root, 'into')
	dst := os.join_path(target, 'pkg')
	os.mkdir(src)!
	os.mkdir_all(dst)!
	// A nonempty destination prevents rename even on the same filesystem.
	os.write_file(os.join_path(dst, 'old.txt'), 'old')!
	os.write_file(os.join_path(target, 'data.txt'), 'unrelated')!
	os.write_file(os.join_path(src, 'data.txt'), 'new')!
	os.mv(src, target)!
	assert os.read_file(os.join_path(target, 'data.txt'))! == 'unrelated'
	assert os.read_file(os.join_path(dst, 'data.txt'))! == 'new'
	assert os.read_file(os.join_path(dst, 'old.txt'))! == 'old'
	assert !os.exists(src)
}

fn test_mv_directory_fallback_does_not_follow_destination_link() {
	$if windows {
		return
	}
	root := file_meta_root()
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(root, 'pkg')
	target := os.join_path(root, 'into')
	other := os.join_path(root, 'other')
	os.mkdir(src)!
	os.mkdir(target)!
	os.mkdir(other)!
	os.write_file(os.join_path(src, 'data.txt'), 'new')!
	os.symlink(other, os.join_path(target, 'pkg'))!
	os.mv(src, target) or {
		assert os.read_file(os.join_path(src, 'data.txt'))! == 'new'
		assert os.ls(other)!.len == 0
		return
	}
	assert false, 'mv should not merge a directory through a symlink'
}

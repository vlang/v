module root_test

import os
import os.root

fn new_root_dir(name string) !string {
	dir := os.join_path(os.vtmp_dir(), 'os_root_${os.getpid()}_${name}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	return os.real_path(dir)
}

fn test_open_root_and_root_path() ! {
	base := new_root_dir('open')!
	defer {
		os.rmdir_all(base) or {}
	}
	r := root.open_root(base)!
	assert r.root_path() == base

	// A file is not a valid root.
	file := os.join_path(base, 'file.txt')
	os.write_file(file, 'x')!
	if _ := root.open_root(file) {
		assert false, 'a file must not be a root'
	}
	if _ := root.open_root(os.join_path(base, 'missing')) {
		assert false, 'a missing path must not be a root'
	}
	if _ := root.open_root('') {
		assert false, 'an empty path must not be a root'
	}
}

fn test_file_operations() ! {
	base := new_root_dir('files')!
	defer {
		os.rmdir_all(base) or {}
	}
	r := root.open_root(base)!

	r.write_file('hello.txt', 'hello root')!
	assert r.read_file('hello.txt')! == 'hello root'

	mut created := r.create('created.txt')!
	created.write_string('created')!
	created.close()
	assert r.read_file('created.txt')! == 'created'

	mut appended := r.open_file('appended.txt', 'ab')!
	appended.write_string('line1\n')!
	appended.close()
	mut appended2 := r.open_file('appended.txt', 'ab')!
	appended2.write_string('line2')!
	appended2.close()
	assert r.read_file('appended.txt')! == 'line1\nline2'

	mut opened := r.open('hello.txt')!
	mut buf := []u8{len: 10}
	n := opened.read(mut buf)!
	opened.close()
	assert n == 10
	assert buf[0] == `h`
	assert buf[9] == `t`

	st := r.stat('hello.txt')!
	assert st.size == 10
	assert r.stat('.')!.mode != 0
	assert r.lstat('hello.txt')!.size == 10

	r.rename('hello.txt', 'renamed.txt')!
	assert r.read_file('renamed.txt')! == 'hello root'
	if _ := r.stat('hello.txt') {
		assert false, 'renamed source should be gone'
	}

	r.link('renamed.txt', 'hard.txt')!
	assert r.read_file('hard.txt')! == 'hello root'

	r.remove('hard.txt')!
	if _ := r.stat('hard.txt') {
		assert false, 'removed file should be gone'
	}

	r.mkdir('dir')!
	r.remove('dir')!
	r.mkdir_all('nested/inner/deep')!
	r.write_file('nested/inner/deep/data.txt', 'deep')!
	assert r.read_file('nested/../nested/inner/deep/data.txt')! == 'deep'
	r.remove_all('nested')!
	if _ := r.stat('nested') {
		assert false, 'remove_all should remove the tree'
	}
}

fn test_metadata_operations() ! {
	base := new_root_dir('metadata')!
	defer {
		os.rmdir_all(base) or {}
	}
	r := root.open_root(base)!
	r.write_file('meta.txt', 'data')!

	r.chmod('meta.txt', 0o600)!
	$if !windows {
		assert r.stat('meta.txt')!.mode & 0o777 == 0o600
		// -1 leaves the owner and group unchanged on POSIX.
		r.chown('meta.txt', -1, -1)!
		r.lchown('meta.txt', -1, -1)!
	}

	r.chtimes('meta.txt', 1_700_000_000, 1_700_000_000)!
	$if !windows {
		assert r.stat('meta.txt')!.mtime == 1_700_000_000
	}
}

fn test_absolute_and_dotdot_escapes() ! {
	base := new_root_dir('escapes')!
	defer {
		os.rmdir_all(base) or {}
	}
	r := root.open_root(base)!
	outside := os.join_path(os.dir(base), 'os_root_outside_${os.getpid()}')
	os.write_file(outside, 'secret')!
	defer {
		os.rm(outside) or {}
	}

	mut bad_paths := [
		'..',
		'../${os.base(outside)}',
		'a/../../${os.base(outside)}',
		'a/b/../../../${os.base(outside)}',
		'/etc/passwd',
		os.join_path(base, 'hello.txt'),
	]
	$if windows {
		bad_paths << ['\\outside.txt', 'C:outside.txt', '\\\\server\\share\\x']
	}
	for bad in bad_paths {
		if _ := r.stat(bad) {
			assert false, 'stat should reject `${bad}`'
		} else {
			assert err.msg().contains('escapes root'), '${bad}: ${err.msg()}'
		}
		if _ := r.write_file(bad, 'bad') {
			assert false, 'write_file should reject `${bad}`'
		} else {
			assert err.msg().contains('escapes root'), '${bad}: ${err.msg()}'
		}
		if _ := r.mkdir_all(bad) {
			assert false, 'mkdir_all should reject `${bad}`'
		} else {
			assert err.msg().contains('escapes root'), '${bad}: ${err.msg()}'
		}
		if _ := r.remove(bad) {
			assert false, 'remove should reject `${bad}`'
		} else {
			assert err.msg().contains('escapes root'), '${bad}: ${err.msg()}'
		}
	}
	assert os.read_file(outside)! == 'secret'
}

fn test_symlink_escapes() ! {
	base := new_root_dir('links')!
	defer {
		os.rmdir_all(base) or {}
	}
	outside := new_root_dir('links_outside')!
	defer {
		os.rmdir_all(outside) or {}
	}
	secret := os.join_path(outside, 'secret.txt')
	os.write_file(secret, 'secret')!

	r := root.open_root(base)!

	file_link := os.join_path(base, 'escape_file')
	os.symlink(secret, file_link) or {
		eprintln('skipping symlink escape tests: ${err}')
		return
	}
	if _ := r.read_file('escape_file') {
		assert false, 'symlink to an outside file must be rejected'
	} else {
		assert err.msg().contains('escapes root'), err.msg()
	}
	if _ := r.stat('escape_file') {
		assert false, 'stat through an outside symlink must be rejected'
	} else {
		assert err.msg().contains('escapes root'), err.msg()
	}
	// Operations on the link itself do not follow it.
	assert r.lstat('escape_file')!.mode != 0
	assert r.readlink('escape_file')! == secret
	r.remove('escape_file')!

	// An intermediate directory symlink pointing outside must be rejected,
	// both for reading and for creating a new file below it.
	dir_link := os.join_path(base, 'escape_dir')
	os.symlink(outside, dir_link) or { return }
	if _ := r.read_file('escape_dir/secret.txt') {
		assert false, 'intermediate symlink dir must be rejected'
	} else {
		assert err.msg().contains('escapes root'), err.msg()
	}
	if _ := r.write_file('escape_dir/new.txt', 'bad') {
		assert false, 'write through intermediate symlink dir must be rejected'
	} else {
		assert err.msg().contains('escapes root'), err.msg()
	}
	if _ := r.mkdir('escape_dir/sub') {
		assert false, 'mkdir through intermediate symlink dir must be rejected'
	} else {
		assert err.msg().contains('escapes root'), err.msg()
	}
	assert os.read_file(secret)! == 'secret'

	// A relative symlink that climbs out of the root is rejected too.
	dotdot_link := os.join_path(base, 'dotdot_link')
	os.symlink('../${os.base(outside)}/secret.txt', dotdot_link) or { return }
	if _ := r.read_file('dotdot_link') {
		assert false, 'relative symlink escaping root must be rejected'
	} else {
		assert err.msg().contains('escapes root'), err.msg()
	}
	r.remove('dotdot_link')!

	// A symlink that stays inside the root works normally.
	r.mkdir('real')!
	r.write_file('real/ok.txt', 'inside')!
	os.symlink(os.join_path(base, 'real'), os.join_path(base, 'good_dir')) or {
		eprintln('skipping internal symlink test: ${err}')
		return
	}
	assert r.read_file('good_dir/ok.txt')! == 'inside'
	assert r.stat('good_dir/ok.txt')!.size == 6
}

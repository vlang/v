import os

const fd_test_root = os.join_path(os.vtmp_dir(), 'os_fd_tests_${os.getpid()}')

fn testsuite_begin() {
	os.rmdir_all(fd_test_root) or {}
	os.mkdir(fd_test_root)!
}

fn testsuite_end() {
	os.rmdir_all(fd_test_root) or {}
}

fn test_vfopen_fileno_fd_write_fd_slurp_roundtrip() {
	path := os.join_path(fd_test_root, 'payload.bin')

	// NOTE: the mode is binary on purpose. `vfopen(path, 'w+')` opens in *text*
	// mode on Windows, so `\n` is written as `\r\n` and the byte count is off by
	// the number of newlines in the payload.
	fw := os.vfopen(path, 'wb+')!
	wfd := os.fileno(fw)
	assert wfd > 0
	os.fd_write(wfd, 'the quick brown fox\n')
	os.fd_write(wfd, 'and one more line')
	// Windows can keep the path's file size stale while the writer is open.
	assert os.fd_close(wfd) == 0
	assert os.file_size(path) == 'the quick brown fox\nand one more line'.len

	fr := os.vfopen(path, 'rb')!
	rfd := os.fileno(fr)
	assert rfd > 0
	assert os.fd_slurp(rfd).join('') == 'the quick brown fox\nand one more line'
	// The descriptor is exhausted, so a second slurp reads nothing.
	assert os.fd_slurp(rfd) == []string{}
	assert os.fd_close(rfd) == 0
	assert os.is_file(path)
}

fn test_vfopen_rejects_empty_path_and_missing_file() {
	if _ := os.vfopen('', 'r') {
		assert false, 'vfopen("") should have failed'
	} else {
		assert err.msg() == 'vfopen called with ""'
	}

	missing := os.join_path(fd_test_root, 'missing.bin')
	os.vfopen(missing, 'r') or {
		assert err.msg() == 'failed to open file "${missing}"'
		assert err.code() == 2 // ENOENT is 2 on every supported platform
		return
	}
	assert false, 'vfopen() on a missing file should have failed'
}

fn test_fd_is_pending_follows_bytes_waiting_in_a_pipe() {
	mut p := os.pipe()!
	defer {
		p.close()
	}
	assert !os.fd_is_pending(p.read_fd)
	os.fd_write(p.write_fd, 'abc')
	assert os.fd_is_pending(p.read_fd)
	s, n := os.fd_read(p.read_fd, 2)
	assert s == 'ab'
	assert n == 2
	assert os.fd_is_pending(p.read_fd)
	// A short read returns fewer bytes than requested, and then the pipe is empty.
	t, tn := os.fd_read(p.read_fd, 10)
	assert t[..tn] == 'c'
	assert !os.fd_is_pending(p.read_fd)
}

fn test_fd_dup_writes_through_a_duplicated_descriptor() {
	mut p := os.pipe()!
	defer {
		p.close()
	}
	os.fd_write(p.write_fd, 'abc')
	dupfd := os.fd_dup(p.write_fd)
	assert dupfd > 0
	// A duplicate refers to the same underlying pipe, so it continues the stream.
	os.fd_write(dupfd, 'de')
	assert os.fd_close(dupfd) == 0

	s, n := os.fd_read(p.read_fd, 10)
	assert s[..n] == 'abcde'
}

fn test_fd_helpers_treat_invalid_descriptors_as_no_ops() {
	// Invalid descriptors are recorded, not reported, so none of these panic.
	os.fd_write(-1, 'ignored')
	assert os.fd_slurp(-1) == []string{}
	assert os.fd_close(-1) == 0
	assert !os.fd_is_pending(-1)
	assert !os.fd_is_pending(-2)
}

fn test_create_sets_a_real_fd() {
	path := os.join_path(fd_test_root, 'created.log')
	mut f := os.create(path) or {
		assert false, 'create: ${err}'
		return
	}
	fd := f.fd
	if fd > 2 {
		os.fd_write(fd, 'through the fd')
	}
	f.close()
	assert fd > 2, 'File.fd is ${fd}'
	assert os.read_file(path) or { err.msg() } == 'through the fd'
}

fn test_open_append_and_open_set_a_real_fd() {
	path := os.join_path(fd_test_root, 'append.log')
	os.write_file(path, 'first\n')!

	// os.open_append must carry the descriptor, not the zero default.
	mut a := os.open_append(path)!
	assert a.fd > 2
	os.fd_write(a.fd, 'second\n')
	a.close()
	assert os.read_file(path)! == 'first\nsecond\n'

	mut r := os.open(path)!
	assert r.fd > 2
	assert os.fd_slurp(r.fd).join('') == 'first\nsecond\n'
	r.close()

	devnull := $if windows { 'NUL' } $else { '/dev/null' }
	mut n := os.open(devnull)!
	assert n.fd > 2
	n.close()
}

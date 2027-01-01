import os

fn test_fd_read_into() {
	path := os.join_path(os.vtmp_dir(), 'v_fd_read_into_${os.getpid()}.txt')
	os.write_file(path, 'abcdef')!
	defer {
		os.rm(path) or {}
	}
	mut f := os.open(path)!
	mut buf := []u8{len: 4}
	n := os.fd_read_into(f.fd, mut buf)!
	assert n == 4
	assert buf.bytestr() == 'abcd'

	mut empty := []u8{len: 0}
	assert os.fd_read_into(f.fd, mut empty)! == 0
	f.close()

	// Reading from a closed descriptor returns a result error instead of -1.
	os.fd_read_into(f.fd, mut buf) or {
		assert err.msg().contains('read failed')
		return
	}
	assert false
}

fn test_result_release() {
	mut res := os.Result{
		exit_code: 0
		output:    'result output to release'
	}
	res.release()
	assert res.output == ''
	// A second release and a later drop must not double free.
	res.release()
}

fn test_process_release() {
	mut p := os.new_process('v')
	p.set_args(['version'])
	p.release()
	assert p.filename == ''
	assert p.args.len == 0
	assert p.status == .closed
	p.release()
}

fn test_mmap_bytes_range() {
	path := os.join_path(os.vtmp_dir(), 'v_mmap_range_${os.getpid()}.bin')
	os.write_file(path, '0123456789')!
	defer {
		os.rm(path) or {}
	}
	mut m := os.mmap_open(path, .read_only)!
	view := m.bytes_range(3, 4)!
	assert view.bytestr() == '3456'
	assert m.bytes_range(0, 10)!.bytestr() == '0123456789'
	m.close()
	// The owned copy outlives the mapping.
	assert view.bytestr() == '3456'
	m.bytes_range(0, 1) or {
		assert err.msg().contains('closed')
		return
	}
	assert false
}

fn test_mmap_bytes_range_bounds() {
	path := os.join_path(os.vtmp_dir(), 'v_mmap_bounds_${os.getpid()}.bin')
	os.write_file(path, '0123456789')!
	defer {
		os.rm(path) or {}
	}
	mut m := os.mmap_open(path, .read_only)!
	defer {
		m.close()
	}
	for pair in [[-1, 1], [0, -1], [0, 11], [8, 3], [11, 0]] {
		m.bytes_range(pair[0], pair[1]) or {
			assert err.msg().contains('out of bounds')
			continue
		}
		assert false
	}
}

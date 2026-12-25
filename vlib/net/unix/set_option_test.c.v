module unix

import os

fn send_buf_size(conn &StreamConn) !i32 {
	mut size := i32(0)
	mut len := u32(sizeof(size))
	if C.getsockopt(conn.sock.handle, C.SOL_SOCKET, C.SO_SNDBUF, voidptr(&size), voidptr(&len)) != 0 {
		return error('getsockopt SO_SNDBUF failed')
	}
	return size
}

fn test_set_option_int_reaches_the_socket() ! {
	// A relative name keeps the socket path within sun_path.
	os.chdir(os.vtmp_dir())!
	path := 'v_unix_set_option_${os.getpid()}.sock'
	os.rm(path) or {}
	mut listener := listen_stream(path)!
	defer {
		listener.close() or {}
		os.rm(path) or {}
	}
	mut conn := connect_stream(path)!
	defer {
		conn.close() or {}
	}
	// Two sizes, so a call that changes nothing reads the same size twice,
	// whatever the default is.
	conn.sock.set_option_int(.send_buf_size, 16384)!
	small := send_buf_size(conn)!
	conn.sock.set_option_int(.send_buf_size, 32768)!
	large := send_buf_size(conn)!
	assert large > small, 'SO_SNDBUF read ${small}, then ${large}'
}

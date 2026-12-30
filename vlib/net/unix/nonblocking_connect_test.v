// vtest vflags: -d net_nonblocking_sockets
module unix

import os

// The flag above builds the connect path for non-blocking sockets, which no other test builds.
fn test_connect_and_echo_with_non_blocking_sockets() ! {
	// A relative name keeps the socket path within sun_path.
	os.chdir(os.vtmp_dir())!
	path := 'v_unix_nonblocking_${os.getpid()}.sock'
	os.rm(path) or {}
	mut listener := listen_stream(path)!
	defer {
		listener.close() or {}
		os.rm(path) or {}
	}
	mut client := connect_stream(path)!
	defer {
		client.close() or {}
	}
	mut server := listener.accept()!
	defer {
		server.close() or {}
	}
	client.write_string('ping')!
	mut buf := []u8{len: 4}
	n := server.read(mut buf)!
	assert buf[..n].bytestr() == 'ping'
}

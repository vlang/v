// vtest vflags: -d net_nonblocking_sockets
import net

// The flag above builds the connect path for non-blocking sockets, which no other test builds.
fn test_dial_and_echo_with_non_blocking_sockets() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer {
		listener.close() or {}
	}
	addr := listener.addr()!
	mut client := net.dial_tcp(addr.str())!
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

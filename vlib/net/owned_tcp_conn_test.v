// vtest ownership
// vtest vflags: -ownership
module main

import io
import net
import time

fn test_owned_tcp_conn_scope_exit() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	{
		mut client := net.dial_tcp_owned(listener.addr()!.str())!
		assert client.write_string('x')! == 1
	}
	mut peer := listener.accept()!
	defer { peer.close() or {} }
	peer.set_read_timeout(time.second)
	mut buf := []u8{len: 1}
	assert peer.read(mut buf)! == 1
	assert buf[0] == `x`
	peer.read(mut buf) or {
		assert err is io.Eof
		return
	}
	assert false
}

fn test_owned_tcp_conn_early_close() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	address := listener.addr()!
	mut first := net.dial_tcp_owned(address.str())!
	mut peer := listener.accept()!
	defer { peer.close() or {} }
	first.close()!
	mut replacement := net.dial_tcp_owned(address.str())!
	first.close()!
	first.drop()
	mut server := listener.accept()!
	defer { server.close() or {} }
	assert replacement.write([u8(42)])! == 1
	mut buf := []u8{len: 1}
	assert server.read(mut buf)! == 1
	assert buf[0] == 42
	assert server.write_string('y')! == 1
	assert replacement.read(mut buf)! == 1
	assert buf[0] == `y`
}

fn test_owned_tcp_conn_closed_io() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	mut client := net.dial_tcp_owned(listener.addr()!.str())!
	mut peer := listener.accept()!
	defer { peer.close() or {} }
	client.close()!
	mut buf := []u8{len: 1}
	if _ := client.write_string('x') {
		assert false
	} else {
		assert err.msg() == 'TCP connection is closed'
	}
	if _ := client.write([u8(42)]) {
		assert false
	} else {
		assert err.msg() == 'TCP connection is closed'
	}
	if _ := client.read(mut buf) {
		assert false
	} else {
		assert err.msg() == 'TCP connection is closed'
	}
}

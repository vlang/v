// vtest ownership
// vtest vflags: -ownership -gc none
module main

import net

fn test_owned_tcp_listener_releases_port_at_scope_exit() ! {
	mut outer := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { outer.close() or {} }
	mut port := u16(0)
	{
		listener := net.listen_tcp_owned(.ip, '127.0.0.1:0') or { panic(err) }
		port = listener.addr()!.port()!
		assert listener.addr()!.port()! == port
	}
	rebound := net.listen_tcp_owned(.ip, '127.0.0.1:${port}')!
	assert rebound.addr()!.port()! == port
}

fn test_owned_tcp_listener_early_close_spares_replacement() ! {
	mut listener := net.listen_tcp_owned(.ip, '127.0.0.1:0')!
	addr := listener.addr()!.str()
	listener.close()!
	mut replacement := net.listen_tcp_owned(.ip, addr.clone())!
	listener.close()!
	listener.drop()
	assert replacement.addr()!.str() == addr
	mut client := net.dial_tcp(addr)!
	defer { client.close() or {} }
	mut peer := replacement.accept()!
	peer.close()!
}

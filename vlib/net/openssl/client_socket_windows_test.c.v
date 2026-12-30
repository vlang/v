// vtest build: windows && present_openssl? && !tinyc
module openssl

// Child processes must not inherit the socket that SSLConn.dial opens.
import os

fn C.GetHandleInformation(hObject voidptr, lpdwFlags voidptr) bool

fn accept_one(mut listener SSLListener) {
	mut conn := listener.accept() or { return }
	mut buf := []u8{len: 16}
	conn.read(mut buf) or {}
	conn.shutdown() or {}
}

fn test_dialed_socket_is_not_inheritable() ! {
	cert_dir := os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert')
	mut listener := new_ssl_listener('127.0.0.1:0', SSLConnectConfig{
		cert:     os.join_path(cert_dir, 'server.crt')
		cert_key: os.join_path(cert_dir, 'server.key')
	})!
	port := int(listener.tcp_listener.addr()!.port()!)
	server := spawn accept_one(mut listener)
	mut conn := new_ssl_conn(validate: false)!
	conn.dial('127.0.0.1', port)!
	mut flags := u32(0)
	assert C.GetHandleInformation(voidptr(uint(conn.handle)), voidptr(&flags))
	conn.shutdown()!
	server.wait()
	listener.shutdown()!
	assert flags & u32(C.HANDLE_FLAG_INHERIT) == 0, 'the dialed socket is inheritable'
}
